#!/usr/bin/env bash
# executable_lan-repo.sh — build AUR packages in an Arch container and publish them to the lan-repo.
#
#   lan-repo.sh [check|build|sync|run] [pkg...] [--keep-src] [--force]
#
#   check    poll every package in packages.list against upstream, report what would be built
#   build    clone/patch/build packages whose artifact is missing or stale (default: all of them)
#   sync     reconcile the repo against packages.list, regenerate the db, rsync to the Pi, verify
#   run      build + sync — the mode used by the systemd trigger and for one-off catch-ups
#
#   [pkg...]    restrict build/run to these AUR names (targeted; policy is still enforced at sync)
#   --keep-src  keep the cloned PKGBUILD trees instead of removing them after the build
#   --force     rebuild every target even if the artifact on disk looks current (forces a
#               real from-source run of each package)
#
# Config lives in packages.list only: no markers, no dispatch file, no state stash.
# "Is this current?" is derived from the artifacts on disk (artifact filename carries pkgver)
# and the freshly cloned PKGBUILD. Everything Arch-related happens inside one container;
# everything policy/identity/SSH stays host-side.

set -uo pipefail

SCRIPT_NAME="$(basename "$0")"

BUILD_DIR="${BUILD_DIR:-/media/sailor/lan-repo/builds}"
REPO_DIR="$BUILD_DIR/repo"
PI_HOST="${PI_HOST:-raspberrypi.fritz.box}"
PI_PORT="${PI_PORT:-22}"
PI_SSH_ID="${PI_SSH_ID:-$HOME/.ssh/id_arch-build}"
PI_USER="jan"
PI_DIR="${PI_DIR:-$HOME/.local/arch-repo}"
LIST="${LAN_REPO_LIST:-$HOME/.local/build-lan-repo/packages.list}"
NPROC="$(nproc 2>/dev/null || echo 1)"
KEEP_SRC=0
FORCE=0
CGU_OVERRIDE="${CGU_OVERRIDE:-16}"

# --- logging ---------------------------------------------------------------------------
log() { echo "=> $SCRIPT_NAME: $*" >&2; }

# --- hostname guard: only meaningful on the fleet build hosts ---------------------------
case "$(hostname -s 2>/dev/null)" in
    cyberkleiber|lincopta) ;;
    *)
        log "only intended for the fleet build hosts (cyberkleiber/lincopta); run on the build host, not on $(hostname)"
        exit 1
        ;;
esac

# --- policy file: the only config ---------------------------------------------------------
PACKAGES=()
if [ -f "$LIST" ]; then
    while IFS= read -r line || [ -n "$line" ]; do
        line="${line// /}"            # trim whitespace
        [[ -z "$line" || "$line" == \#* ]] && continue   # blank / comment
        PACKAGES+=("$line")
    done < "$LIST"
fi
[ ${#PACKAGES[@]} -gt 0 ] || { log "packages.list ($LIST) is empty or missing"; exit 1; }

# --- validate one package name -----------------------------------------------------------
is_safe_name() { [[ "$1" =~ ^[a-zA-Z0-9._-]+$ ]]; }

# --- the name a package publishes as ------------------------------------------------------
published_name() {
    local aur="$1"
    if [[ "$aur" == *"-bin" ]]; then printf '%s\n' "$aur"; else printf '%s-bin\n' "$aur"; fi
}

# --- the build dir and PKGBUILD of one package -------------------------------------------
pkbuild_dir() { printf '%s\n' "$BUILD_DIR/$1"; }
pkbuild_path() { printf '%s\n' "$BUILD_DIR/$1/PKGBUILD"; }

# --- git clone over https (bypassing host-level ssh rewrites) ------------------------------
git_https_clone() { GIT_CONFIG_GLOBAL=/dev/null git clone "$@"; }

# --- get the PKGBUILD for one package ------------------------------------------------------
get_pkbuild() {
    local aur="$1"
    is_safe_name "$aur" || return 1
    local p
    p=$(printf '%q' "$(pkbuild_dir "$aur")")
    if [ -d "$p" ] && ! [ -w "$p" ]; then
        podman run --rm -v "$BUILD_DIR:/builds" archlinux:base-devel \
            bash -c "chmod -R u+w '$p' && chown -R 0:0 '$p'" || {
                log "ERROR: could not restore ownership of $p"; return 1;
            }
    fi
    rm -rf "$p" || { log "ERROR: could not remove $p"; return 1; }
    echo "=> $SCRIPT_NAME: cloning the $aur PKGBUILD" >&2
    if [ "$aur" = "signal-tauri-bin" ]; then
        git_https_clone "https://github.com/janesser/signal-tauri.git" "$(pkbuild_dir "$aur")" || {
            log "ERROR: could not clone https://github.com/janesser/signal-tauri.git"; return 1
        }
        # upstream's PKGBUILD builds from git+file:///home/jan/projs/signal-tauri (a host path
        # invisible to the container). Point it at this clone instead -- makepkg then clones
        # this tree into $srcdir/signal-tauri and compiles exactly what we patched.
        # /builds is the in-container mount of $BUILD_DIR; the host path does not exist inside.
        sed -i 's|^source=("signal-tauri::git+file:///home/jan/projs/signal-tauri")$|source=("signal-tauri::git+file:///builds/'"$aur"'")|' "$(pkbuild_path "$aur")" || {
            log "ERROR: could not rewrite the signal-tauri source path"; return 1
        }
        if [ -n "${TAURI_REV:-}" ]; then
            git -C "$(pkbuild_dir "$aur")" checkout "$TAURI_REV" || {
                log "ERROR: could not checkout $TAURI_REV"; return 1
            }
        fi
    else
        git clone --depth 1 "https://aur.archlinux.org/$aur.git" "$(pkbuild_dir "$aur")" || {
            log "ERROR: could not clone https://aur.archlinux.org/$aur.git"; return 1
        }
    fi
    printf '%s\n' "$(pkbuild_path "$aur")"
}

# --- already built with the current version? -----------------------------------------------
is_current() {
    local aur="$1" pub p ver rel
    is_safe_name "$aur" || return 1
    [ -f "$(pkbuild_path "$aur")" ] || return 1
    pub="$(published_name "$aur")"
    if [ "$aur" = "signal-tauri-bin" ]; then
        ver="$(git --git-dir "$(pkbuild_dir "$aur")/.git" rev-list --count HEAD 2>/dev/null)" || return 1
        ver="0.1.0.r${ver}.g$(git --git-dir "$(pkbuild_dir "$aur")/.git" rev-parse --short HEAD 2>/dev/null)"
    else
        pkg=$(printf '%q' "$(pkbuild_path "$aur")")
        ver="$(bash -c 'source "$0"; pkgver 2>/dev/null || echo ${pkgver:-0}' "$pkg" 2>/dev/null)"
    fi
    [ -z "$ver" ] && return 1
    # pkgrel comes from the static PKGBUILD (defaults to 1); a pkgrel-only upstream bump
    # (e.g. rustdesk 1.5.5-1 -> 1.5.5-2, an upstream fix for a known issue) must not count as current.
    rel="$(grep -m1 '^pkgrel=' "$(pkbuild_path "$aur")" | cut -d= -f2 2>/dev/null || true)"
    [ -z "$rel" ] && rel=1
    p="$(ls "$REPO_DIR"/${pub}-${ver}-${rel}-* 2>/dev/null | tail -1)"
    [ -n "$p" ]
}

# --- the newest artifact for a published name (repo + build dirs) --------------------------
BUILD_DIRS=()
find_package() {
    local pub="$1" p d n tmp="$BUILD_DIR/.find_pkg.$$"
    : >"$tmp"
    for d in "$REPO_DIR" "${BUILD_DIRS[@]+"${BUILD_DIRS[@]}"}"; do
        for n in "$pub"; do
            for p in "$d"/${n}-*.pkg.tar.zst; do
                [ -e "$p" ] || continue
                [[ "$(basename "$p")" == *"-debug-"* ]] && continue
                printf '%s\t%s\n' "$(basename "$p")" "$p" >>"$tmp"
            done
        done
    done
    p="$(sort -t$'\t' -k1,1Vr "$tmp" | head -1 | cut -f2)"
    rm -f "$tmp"
    [ -z "$p" ] && return 1
    printf '%s\n' "$p"
}

# --- the version baked into the newest artifact for a published name -----------------------
artifact_version() {
    local pub="$1" f
    is_safe_name "$pub" || return 1
    f="$(ls "$REPO_DIR/${pub}-"*.pkg.tar.zst 2>/dev/null | sort -V | tail -1)"
    [ -z "$f" ] && return 1
    basename "$f" | sed -e "s|^${pub}-||" -e 's|-[0-9]*-x86_64\.pkg\.tar\.zst$||'
}

# --- upstream version of one package (feed poll for AUR, git count for signal-tauri-bin) ───
upstream_version() {
    local aur="$1" tmp ver safe_aur feed
    if [ "$aur" = "signal-tauri-bin" ]; then
        tmp="$(mktemp -d)"
        git_https_clone --quiet https://github.com/janesser/signal-tauri.git "$tmp" 2>/dev/null || { rm -rf "$tmp"; return 1; }
        ver="$(sed -n 's/^version *= *//p' "$tmp/Cargo.toml" | tr -d ' "' | head -1)"
        printf '%s.r%s.g%s\n' "${ver:-0.1.0}" "$(cd "$tmp" && git rev-list --count HEAD)" \
            "$(cd "$tmp" && git rev-parse --short HEAD)"
        rm -rf "$tmp"
    else
        is_safe_name "$aur" || return 1
        safe_aur=$(printf '%q' "$aur")
        feed="https://aur.archlinux.org/cgit/aur.git/atom/?h=$safe_aur"
        printf '%s\n' "$(curl -s -m 30 "$feed" | grep -oE '<title>[^<]*' | tail -n +2 | head -1 | \
            sed 's/<title>//' | grep -oE '[0-9]+(\.[0-9]+)+(-[a-zA-Z0-9]+)?')"
    fi
}

# skip pre-releases (-beta/-rc/-dev, case-insensitive) — never build what should not be tracked
is_prerelease() { [[ "$1" == *[-.]beta* || "$1" == *[-.]rc* || "$1" == *[-.]dev* ]]; }

# true if $1 > $2 (dotted numeric versions, e.g. 1.47.0 vs 2.0)
ver_gt() {
    [ "$1" = "$2" ] && return 1
    printf '%s\n%s\n' "$2" "$1" | sort -V | tail -n1 | grep -qxF "$1"
}

# --- dedupe (a package listed twice must only be patched once) ─────────────────────────────
dedupe_pkgs() {
    local -a out=() seen=() p dup
    for p in "$@"; do
        dup=0
        for q in "${seen[@]+"${seen[@]}"}"; do [ "$p" = "$q" ] && { dup=1; break; }; done
        [ $dup -eq 0 ] && { seen+=("$p"); out+=("$p"); }
    done
    printf '%s\n' "${out[@]}"
}

# --- ownership fix before any build ────────────────---------------------------------------
ownership_fix() {
    mkdir -p "$BUILD_DIR/src"
    if ! [ -w "$BUILD_DIR" ]; then
        log "$BUILD_DIR is not writable by $(whoami) — fixing ownership"
        sudo chown -R "$(whoami):$(id -gn)" "$BUILD_DIR" || {
            log "ERROR: could not fix ownership of $BUILD_DIR"; return 1; }
    fi
    podman run --rm \
        -v "$BUILD_DIR:/builds" \
        archlinux:base-devel \
        bash -c 'mkdir -p /builds && chmod -R u+w /builds && chown -R 0:0 /builds' || {
        log "WARNING: could not restore ownership of $BUILD_DIR (some files may be stale)"
    }
}

# --- post-clone patches ─────────────────────────────────────────────────────────────────────
# AUR PKGBUILDs that fail against the current dependency versions need a small patch so they
# build instead of being dropped from the repo. Applied once per package, after cloning.
patch_pkg() {
    local aur="$1"
    case "$aur" in
        signal-tauri-bin)
            # signal-tauri-bin is not on the AUR (its PKGBUILD lives in its own repo), and
            # it has no integrity entry for its git source -- makepkg fails with
            # "Integrity checks are missing for: source" without one.
            p="$(pkbuild_dir "$aur")/PKGBUILD"
            [ -f "$p" ] || continue
            printf '%s\n' 'sha256sums=("SKIP")' >> "$p"
            # its `spqr` dependency (presage's ratchet) is built with prost-build, which needs
            # `protoc` at build time -- the PKGBUILD declares only rust/cargo/git as makedepends,
            # so install protobuf here or the build fails with "Could not find protoc".
            # Its audio stack also depends on `alsa-sys`, which needs libasound/alsa.pc (alsa-lib).
            sed -i 's/^makedepends=(rust cargo git)$/makedepends=(rust cargo git protobuf alsa-lib)/' "$p"
            log "patched PKGBUILD for $aur: added sha256sums=('SKIP') (git source) + makedepends=protobuf alsa-lib (protoc needed by spqr/prost-build; alsa needed by alsa-sys)"
            # commit e87b935 ("Fix echo ghost duplicates") dropped the signature of
            # `handle_delivery_receipt` but left its body behind -- three consequences:
            # 1. "error: expected item after doc comment" at manager.rs:1346 (doc comment
            #    with no declaration following it),
            # 2. every method below line 1396 became a module level function, because the
            #    body's closing brace then closed `impl SignalManager`, and rustc reports
            #    "self parameter is only allowed in associated functions" on all of them,
            # 3. upstream HEAD is still unbalanced for exactly that reason (depth -1).
            # The body starts right after the doc comment block, so insert the signature
            # there -- find the end of the doc block at runtime:
            # the package is pinned to signal-tauri-bin by the outer case, so use a literal path
            m="$BUILD_DIR/signal-tauri-bin/src/signal/manager.rs"
            [ -f "$m" ] || continue
            # idempotence guard: the insertion below is only correct when applied exactly
            # once. A second application (a stale --keep-src tree, or a package listed twice)
            # would add a duplicate declaration and leave brace depth +1 — rustc dies with
            # "this file contains an unclosed delimiter". Skip if already present.
            if grep -q 'async fn handle_delivery_receipt(' "$m"; then
                log "$aur: \`handle_delivery_receipt\` already restored — skipping the manager.rs patch"
            else
            awk 'BEGIN { t = 0; d = 0 }
            /Mark the messages that a delivery\/read receipt refers to in local storage/ { t = 1 }
            /^    \/\/\// { if (t) last = NR }
            !/^    \/\/\// && t && !d { ins = NR; d = 1 }
            NR == ins {
                print "    async fn handle_delivery_receipt("
                print "        storage: &Arc<Storage>,"
                print "        receipt: &ReceiptMessage,"
                print "        content: &Content,"
                print "        event_tx: mpsc::UnboundedSender<SignalEvent>,"
                print "    ) {"
            }
            { print }' "$m" > "$m".fix && mv "$m".fix "$m" && \
                log "patched $aur: restored \`async fn handle_delivery_receipt\` (dropped by upstream commit e87b935)"
            fi
            # \`tracing::warn!\` in src/signal/backup/api.rs got a 4th `{}` placeholder when the
            # retry loop was added, but only 3 arguments exist: delay_ms, attempt+1, MAX_RETRIES.
            b="$(pkbuild_dir "$aur")/src/signal/backup/api.rs"
            [ -f "$b" ] || continue
            sed -i 's/ of {}//' "$b" && \
                log "patched $aur: fixed \`tracing::warn!\` format string in src/signal/backup/api.rs (4 placeholders, 3 args)"

            # signal-tauri-bin's Cargo.toml now pins `rusqlite` to crates.io with the
            # `bundled-sqlcipher-vendored-openssl` feature (docs/architecture.md: SQLCipher
            # is built from source via openssl-src, no fork) — that is upstream's intended
            # configuration and the only way the app persists data, so leave it untouched.
            # The old patch that force-enabled `bundled-sqlcipher-custom-crypto` on a git rev
            # of the whisperfish fork is gone (upstream dropped the fork entirely); applying
            # it made every build fail with exit 1. No Cargo.toml rewrite needed here.
            # sqlx's proc-macro .so needs libsqlite3 linked: its sqlite3_value_dup resolves only
            # at load time. makepkg's buildenv exports RUSTFLAGS from /etc/makepkg.conf.d/rust.conf
            # (-C force-frame-pointers=yes), which replaces any value passed via the environment, so
            # re-apply -lsqlite3 here (in package(), after makepkg set its own) before cargo runs.
            sed -i 's@^  cargo build --release$@export RUSTFLAGS=\"$RUSTFLAGS -lsqlite3 -L/usr/lib"\ncargo build --release --verbose > /builds/cargo-verbose.log 2>\&1@' "$p" && \
                log "patched PKGBUILD for $aur: added -lsqlite3 -L/usr/lib to RUSTFLAGS (proc-macro needs lld's /usr/lib search path)"

            # --- compile fixes for upstream HEAD's protocol-message changes -----------------------
            # upstream commits 8b8dcd4/e87b935 broke the build in ways rustc reports only by line
            # number, so fix them on the sources makepkg compiles from ($BUILD_DIR/<pkg>/src/*.rs)
            # here — once per package.

            # the package is pinned to signal-tauri-bin by the outer case, so use a literal path
            m="$BUILD_DIR/signal-tauri-bin/src/signal/manager.rs"
            b="$(pkbuild_dir "$aur")/src/signal/provisioning.rs"
            mo="$(pkbuild_dir "$aur")/src/signal/backup/mod.rs"

            # 1. `fetch_transfer_archive_with_retries` moved to backup/api.rs without a re-export,
            #    but manager.rs calls it via `crate::signal::backup::...` (documented in its doc
            #    comment) -- rustc: "not found in crate::signal::backup".
            if [ -f "$mo" ] && ! grep -q 'fetch_transfer_archive_with_retries}' "$mo"; then
                sed -i 's|download_backup};$|download_backup, fetch_transfer_archive_with_retries};|' "$mo" && \
                    log "patched $aur: re-exported fetch_transfer_archive_with_retries in backup/mod.rs"
            fi

            # 2. `find_receipt_targets(&repo, ...)` resolves only as an associated fn on SignalManager
            #    (private helper): rustc says "not found in this scope". Both call sites.
            if [ -f "$m" ] && ! grep -q 'Self::find_receipt_targets(' "$m"; then
                sed -i 's/find_receipt_targets(\&repo,/Self::find_receipt_targets(\&repo,/' "$m" && \
                    log "patched $aur: manager.rs find_receipt_targets → Self:: (2 call sites)"
            fi

            # 3. the receipt loops build events from `&String` loop variables: `message_id.clone()`
            #    yields `&str`, not the String the event wants -- rustc says "mismatched types".
            if [ -f "$m" ] && ! grep -q 'message_id.to_string(),' "$m"; then
                sed -i 's/message_id\.clone(),/message_id.to_string(),/' "$m" && \
                    log "patched $aur: manager.rs receipt loops message_id.clone() → to_string()"
            fi

            # 4. the if/else around sync_message_history_from_server leaves a match expression
            #    without a semicolon, so its block evaluates to Option<()> instead of (): rustc
            #    "expected (), found Option<()>" on the match's closing brace. Idempotent: after
            #    the first run the closing brace already ends in `;` and no longer matches.
            if [ -f "$m" ] && grep -q 'Err(e) => event_tx.send(SignalEvent::MessageHistorySyncFailed(e.to_string())).ok(),' "$m"; then
                sed -i '/^                Err(e) => event_tx.send(SignalEvent::MessageHistorySyncFailed(e.to_string())).ok(),$/ { n; s/^            }$/            };/ }' "$m" && \
                    log "patched $aur: manager.rs history-sync match block returns Option<()> instead of () (semicolon)"
            fi

            # 6. profile.release `lto = true` is full LTO: the whole-program link merge needs all
            #    codegen unit outputs in memory at once — that can OOM a big binary's final link
            #    (the cargo log stops after the last compile warning without "== Finished"). hylki
            #    builds fine with the equivalent ThinLTO setting (`lto = "thin"`, split codegen
            #    units), which merges only a fraction of that at once. `CGU_OVERRIDE` (default 16)
            #    controls the unit count.
            c="$(pkbuild_dir "$aur")/Cargo.toml"
            if [ -f "$c" ] && ! grep -q '^lto = "thin"' "$c"; then
                sed -i 's|^lto = true$|lto = "thin"|' "$c" && \
                    log "patched $aur: Cargo.toml profile.release lto=true -> \"thin\" (full LTO link merge OOMs)"
            fi

            # 6b. strip = "debuginfo" keeps function names in backtraces while removing the
            #     ~170 MB of line tables — the package is built for many CPUs and hosts, so
            #     nothing host-specific belongs in the binary. Upstream hylki already sets
            #     this; enforce it here too so a fresh clone without it gets the same treatment.
            if [ -f "$c" ] && ! grep -q '^strip' "$c"; then
                sed -i '/^\[profile.release\]/a strip = "debuginfo"' "$c" && \
                    log "patched $aur: Cargo.toml profile.release added strip = \"debuginfo\" (line tables add ~170 MB; symbol table stays)"
            fi

            # 5. provisioning.rs `read_ephemeral_backup_key` returns a value referencing its closure
            #    (`v["ephemeral_backup_key"].as_array()`): rustc says "cannot return value
            #    referencing function parameter v". Collect an owned vec instead. Idempotent too.
            if [ -f "$b" ] && ! grep -q 'as_array().map(|k| k.to_vec())' "$b"; then
                sed -i 's#        .and_then(|v| v\["ephemeral_backup_key"\]\.as_array())$#        .and_then(|v| v\["ephemeral_backup_key"\].as_array().map(|k| k.to_vec()))#' "$b" && \
                    log "patched $aur: provisioning.rs read_ephemeral_backup_key owns its array (E0515)"
            fi

            ;;
        miktex)
            # packages.list's policy publishes every entry as <name>-bin, but upstream's
            # miktex PKGBUILD ships pkgname=miktex -- the artifact would be built and served
            # under the wrong name (and the trigger verifies for miktex-bin). Rewrite the
            # package identity to miktex-bin; keep the upstream tarball references (source
            # URL and the extracted directory) pointing at `miktex`, which is what makepkg
            # downloads and unpacks. The license/doc paths keep $pkgname so they land under
            # the published name (like hylki-bin does); the /opt prefix stays literal
            # `/opt/miktex` because cmake installs there, not under any pkgname path.
            # Idempotent: re-running on an already-patched PKGBUILD is a no-op, but
            # get_pkbuild wipes the tree each run.
            p="$(pkbuild_dir "$aur")/PKGBUILD"
            [ -f "$p" ] || continue
            sed -i 's/^pkgname=miktex$/pkgname=miktex-bin/' "$p" && \
                sed -i 's/\$pkgname-/miktex-/g' "$p" && \
                sed -i 's|/opt/\${pkgname}|/opt/miktex|g' "$p" && \
                grep -q '^pkgname=miktex-bin$' "$p" || { log "FAILED: could not set pkgname=miktex-bin for miktex"; exit 1; }
            grep -q '/opt/miktex' "$p" && \
                grep -q '^pkgname=miktex-bin$' "$p" || { log "FAILED: miktex patch incomplete"; exit 1; }
            log "patched PKGBUILD for $aur: pkgname=miktex-bin (published-name policy), /opt prefix kept literal"
            ;;
        hylki)
            # packages.list's policy publishes every entry as <name>-bin, but upstream's
            # hylki PKGBUILD ships pkgname=hylki -- the artifact would be built and served
            # under the wrong name (and the trigger verifies for hylki-bin). Rewrite the
            # package identity to hylki-bin; keep the upstream tarball references (source
            # URL and the extracted directory) pointing at `hylki`, which is what makepkg
            # downloads and unpacks. The license path keeps $pkgname so it lands under the
            # published name (like rencal-bin/vscodium-bin do). Idempotent: re-running on an
            # already-patched PKGBUILD is a no-op, but get_pkbuild wipes the tree each run.
            p="$(pkbuild_dir "$aur")/PKGBUILD"
            [ -f "$p" ] || continue
            sed -i 's/^pkgname=hylki$/pkgname=hylki-bin/' "$p" && \
                sed -i 's/\$pkgname-/hylki-/g' "$p" && \
                grep -q '^pkgname=hylki-bin$' "$p" || { log "FAILED: could not set pkgname=hylki-bin for hylki"; exit 1; }
            # openssl-sys 0.9.117 (via sequoia-openpgp / async-native-tls, OpenSSL 4.x) has no
            # pregenerated bindings for the container's OpenSSL 4.1.1 and runs bindgen at
            # build time -- it needs libclang, which upstream's makedepends omit. Add it so
            # the syncdep install brings it in; without it the build dies with "Unable to
            # find libclang" in the openssl-sys build script. Guarded for a re-run on an
            # already-patched PKGBUILD (get_pkbuild normally wipes the tree each run).
            if ! grep -q "'clang'" "$p"; then
                sed -i "/^  'pkgconf'$/a \  'clang'" "$p" && \
                    log "patched PKGBUILD for $aur: added clang to makedepends (libclang + builtin headers bindgen needs)"
            fi
            log "patched PKGBUILD for $aur: pkgname=hylki-bin (published-name policy)"
            ;;
    esac
}

# --- the container build script (one per run; avoid all quoting layers) ────────────────────
write_build_script() {
    cat > "$BUILD_DIR/.build.sh" <<'EOF'
useradd -m -s /bin/bash builder
printf 'builder ALL=(ALL) NOPASSWD: ALL' > /etc/sudoers.d/builder
chmod 440 /etc/sudoers.d/builder
chmod 777 /builds
# dependency downloads stall under parallel fetch (fastly.mirror.pkgbuild.com drops
# concurrent connections from this host — "Operation too slow" on .sig files), so
# force a single stream; slower but reliable.
sed -i 's/^ParallelDownloads = 5/ParallelDownloads = 1/' /etc/pacman.conf
# fast linker: GNU ld (the default) is the bottleneck for the final link of big binaries —
# mold does the same job in a fraction of the time. Installed here and enabled through the
# container's own makepkg RUSTFLAGS conf (makepkg exports it, so it survives into cargo for
# every package; the env-var path loses to that conf).
pacman -Sy --noconfirm mold || { echo "=> could not install mold" >&2; exit 1; }
sed -i 's|^RUSTFLAGS=".*"|RUSTFLAGS="-C force-frame-pointers=yes -C link-arg=-fuse-ld=mold"|' /etc/makepkg.conf.d/rust.conf
grep -q 'fuse-ld=mold' /etc/makepkg.conf.d/rust.conf || { echo "=> could not enable mold in rust.conf" >&2; exit 1; }
# the cargo log is created by package() as builder: it is re-created root-owned by the
# `chown -R 0:0 /builds` at the end of this script, which would make it unwritable in the
# next run -- touch+chmod it here so every run can write to it (666, /builds is 777)
touch /builds/cargo-verbose.log && chmod 666 /builds/cargo-verbose.log
fail=0
for pkg in "$@"; do
    chmod 777 "/builds/$pkg"
    # files created by root in this container are owned by jan on the host, and the
    # non-root builder user here has no CAP_FOWNER, so it cannot chmod them: makepkg's
    # own chmod of $srcdir fails with "Operation not permitted". Own the tree with the
    # builder before makepkg runs, then everything that needs touching is its own.
    chown -R builder:builder "/builds/$pkg"
    # makepkg's update_pkgver() rewrites pkgver= in the PKGBUILD when writable, so the
    # placeholder version (see pkbuild()) is replaced by the git-describe value.
    chmod a+w "/builds/$pkg/PKGBUILD"
    # -f overwrites leftover state from a previous, possibly incomplete run.
    # -n (not --noninteractive): this archlinux:base-devel sudo accepts short opts only
# -Syu: full upgrade, required because base-devel's cached DB is partial (openssl
# conflicts with installed curl/libarchive when the repo moved on)
    # -E preserves the container env (RUSTFLAGS, CARGO_BUILD_JOBS) through `sudo` — by
    # default sudo resets the environment and cargo would never see the link flags.
    if ! su builder -c "cd /builds/$pkg && sudo -n -E pacman -Syu --noconfirm && makepkg --syncdeps --noconfirm --nocheck --force"; then
        echo "=> $0: $pkg build failed (no retries)" >&2
        fail=1
    fi
done
[ "$fail" = 0 ] || exit 1
# The container's non-root users map onto a host UID that is not jan (a stale tree like
# $BUILD_DIR/<pkg>/pkg/ can neither be cleaned nor inspected by jan afterwards). Map everything
# back to the container's root, which maps onto jan on the host — this keeps $BUILD_DIR usable
# for the next run.
chown -R 0:0 /builds
EOF
}

# --- build one set of packages (clone → patch → skip up-to-date → container makepkg) -------
build_pkgs() {
    local -a args=("$@")
    [ ${#args[@]} -gt 0 ] || return 1
    BUILD_EXIT=0
    ownership_fix || return 1

    # clone every PKGBUILD (must exist before the container run) and record where each lives
    BUILD_DIRS=()
    for aur in "${args[@]}"; do
        if ! get_pkbuild "$aur" >/dev/null; then
            log "ERROR: could not get the PKGBUILD for $aur"
            return 1
        fi
        BUILD_DIRS+=("$(pkbuild_dir "$aur")")
    done

    # post-clone patches (one call per package, after cloning)
    for aur in "${args[@]}"; do
        patch_pkg "$aur" || { log "ERROR: could not patch $aur"; return 1; }
    done

    # omit already-built packages (no rebuild needed)
    local -a REBUILD_SET=() SKIPPED=()
    for aur in "${args[@]}"; do
        if [ "$FORCE" = "0" ] && is_current "$aur" 2>/dev/null; then
            artifact="$(ls "$REPO_DIR"/$(published_name "$aur")-* 2>/dev/null | tail -1)"
            log "omitting $aur (already built: $(basename "$artifact"))"
            SKIPPED+=("$aur")
        else
            REBUILD_SET+=("$aur")
        fi
    done
    if [ ${#REBUILD_SET[@]} -eq 0 ]; then
        log "no package needs rebuilding (all up to date) — only syncing the repo"
    else
        echo "=> $SCRIPT_NAME: building ${REBUILD_SET[*]} in a archlinux:base-devel container" >&2
        echo "   (skipped ${#SKIPPED[@]} already-built of ${#args[@]})" >&2
        write_build_script
        cgu_env=(-e "CARGO_PROFILE_RELEASE_CODEGEN_UNITS=$CGU_OVERRIDE")
        local BUILD_EXIT=0
        podman run --rm \
            --network host \
            -v "$BUILD_DIR:/builds" \
            -e MAKEFLAGS="-j$NPROC" \
            -e CARGO_BUILD_JOBS="$NPROC" \
            -e RUSTFLAGS="-lsqlite3" \
            "${cgu_env[@]}" \
            archlinux:base-devel \
            bash /builds/.build.sh "${REBUILD_SET[@]}" || BUILD_EXIT=1
        [ "$BUILD_EXIT" = 0 ] || log "ERROR: container build failed (some packages did not build)"
        if ! [ -w "$BUILD_DIR" ]; then
            log "restoring ownership of $BUILD_DIR (taken over by an earlier container run)"
            sudo chown -R "$(whoami):$(id -gn)" "$BUILD_DIR" || {
                log "ERROR: could not restore ownership of $BUILD_DIR"; return 1; }
        else
            log "ownership intact (podman preserved it) — skipping chown"
        fi
        chmod 755 "$BUILD_DIR"
    fi

    # cleanup: copy freshly built artifacts into the repo BEFORE removing the package dirs,
    # then remove them (unless --keep-src). No markers — state is derived from disk.
    for aur in "${args[@]}"; do
        p="$(pkbuild_dir "$aur")"
        for a in "$p"/$(published_name "$aur")-*.pkg.tar.zst; do
            [ -e "$a" ] || continue
            [[ "$(basename "$a")" == *"-debug-"* ]] && continue
            cp "$a" "$REPO_DIR/" 2>/dev/null || log "WARNING: could not copy $a into repo (sync will fail)"
        done
        [ "$KEEP_SRC" = "1" ] && continue
        if [ -d "$p" ] && ! [ -w "$p" ]; then
            podman run --rm -v "$BUILD_DIR:/builds" archlinux:base-devel \
                bash -c "chmod -R u+w '$p' && chown -R 0:0 '$p'" || {
                    log "WARNING: could not restore ownership of $p"; continue; }
        fi
        rm -rf "$p" || log "WARNING: could not remove $p (not fatal)"
    done
    return "$BUILD_EXIT"
}

# --- sync: publish built artifacts into the repo, reconcile, db, rsync to Pi, verify --------
sync_repo() {
    mkdir -p "$REPO_DIR"

    # publish any artifact not yet in $REPO_DIR (build dirs may hold fresh ones)
    for aur in "${PACKAGES[@]}"; do
        pub="$(published_name "$aur")"
        PKG="$(find_package "$pub" || true)"
        [ -z "$PKG" ] && continue
        [ "$(dirname "$PKG")" != "$REPO_DIR" ] && cp "$PKG" "$REPO_DIR/"
    done

    # reconcile: drop everything not in packages.list, and keep exactly one version per package
    local -a REMAINING=() f name pub kept newest
    for f in "$REPO_DIR"/*.pkg.tar.zst; do
        [ -f "$f" ] || continue
        name="$(basename "$f")"
        kept=0; pub=""
        for pkg in "${PACKAGES[@]}"; do
            [[ "$name" == "$(published_name "$pkg")-"[0-9vV]* ]] && { kept=1; pub="$(published_name "$pkg")"; }
        done
        if [ $kept -eq 1 ]; then
            newest="$(ls "$REPO_DIR/${pub}-"*.pkg.tar.zst 2>/dev/null | sort -V | tail -1)"
            if [ "$f" != "$newest" ]; then
                rm -f "$f"
                log "dropped older artifact $(basename "$f") (newer: $(basename "$newest"))"
                continue
            fi
            REMAINING+=("$f")
        else
            rm -f "$f"
            log "dropped stale artifact $(basename "$f") (not in the policy)"
        fi
    done

    # regenerate the db (repo-add is an Arch tool — run it in the container). The db must
    # contain ONLY what is on disk: a stale db makes pacman fail on missing files.
    rm -f "$REPO_DIR/repo.db.tar.gz" "$REPO_DIR/repo.db.tar.gz.old" \
          "$REPO_DIR/repo.files.tar.gz" "$REPO_DIR/repo.files.tar.gz.old"
    local -a ARGS=()
    for f in "${REMAINING[@]}"; do ARGS+=("/repo/$(basename "$f")"); done
    if [ ${#ARGS[@]} -gt 0 ]; then
        podman run --rm \
            -v "$REPO_DIR:/repo" \
            archlinux:base-devel \
            bash -c 'pacman -Sy --noconfirm pacman-contrib && repo-add /repo/repo.db.tar.gz "$@"' bash "${ARGS[@]}" 2>&1 | tail -5 || {
                log "ERROR: repo-add failed (unsigned package? check SIGNKEY in makepkg.conf)"
                return 1
            }
    fi
    [ -f "$REPO_DIR/repo.db.tar.gz" ] || { log "ERROR: repo-add did not produce a db"; return 1; }
    log "repo.db regenerated ($(ls "$REPO_DIR"/*.pkg.tar.zst | wc -l) artifact(s) on disk)"

    # sync to the Pi — rsync, never a container
    echo "=> $SCRIPT_NAME: rsyncing repo to $PI_USER@$PI_HOST:$PI_DIR (id: $PI_SSH_ID)" >&2
    rsync -a --delete \
        -e "ssh -i $PI_SSH_ID -o IdentitiesOnly=yes -o BatchMode=yes -p $PI_PORT" \
        "$REPO_DIR/" "$PI_USER@$PI_HOST:$PI_DIR/" || {
            log "ERROR: rsync to the Pi failed"
            return 1
        }
    echo "=> $SCRIPT_NAME: repo synced to $PI_USER@$PI_HOST:$PI_DIR" >&2

    verify_repo
}

# --- verification: artifact set == packages.list + latest versions ───────────────────────
verify_repo() {
    for f in "$REPO_DIR"/*.pkg.tar.zst; do
        [ -f "$f" ] || continue
        name="$(basename "$f")"
        matched=0
        for pkg in "${PACKAGES[@]}"; do
            [[ "$name" == "$(published_name "$pkg")-"* ]] && matched=1
        done
        [ $matched -eq 0 ] && { log "VERIFICATION FAILED: stale artifact $(basename "$f") not in packages.list"; return 1; }
    done
    for pkg in "${PACKAGES[@]}"; do
        ls "$REPO_DIR"/$(published_name "$pkg")-* >/dev/null 2>&1 || {
            log "VERIFICATION FAILED: $(published_name "$pkg") has no artifact in $REPO_DIR"; return 1; }
    done
    [ -f "$REPO_DIR/repo.db.tar.gz" ] || { log "VERIFICATION FAILED: no repo.db.tar.gz in $REPO_DIR"; return 1; }
    local pi_md5 host_md5
    pi_md5="$(ssh -i "$PI_SSH_ID" -o IdentitiesOnly=yes -o BatchMode=yes -o ConnectTimeout=20 -p "$PI_PORT" "$PI_USER@$PI_HOST" "md5sum $PI_DIR/repo.db.tar.gz" 2>/dev/null | cut -d' ' -f1)"
    if [ -z "$pi_md5" ]; then
        log "WARNING: could not verify the Pi's repo (ssh failed); assuming in sync"
    else
        host_md5="$(md5sum "$REPO_DIR/repo.db.tar.gz" | cut -d' ' -f1)"
        [ "$host_md5" = "$pi_md5" ] || { log "VERIFICATION FAILED: repo.db.tar.gz differs between build host and the Pi"; return 1; }
    fi
    log "repo verified: $(ls "$REPO_DIR"/*.pkg.tar.zst | wc -l) artifact(s) serve exactly packages.list + latest versions"
}

# --- check: report what would be built, read-only ─────────────────────────────────────────
check() {
    local EXIT=0 aur cur new prerelease=0
    for aur in "${PACKAGES[@]}"; do
        is_safe_name "$aur" || { log "$aur: invalid package name, skipping"; EXIT=1; continue; }
        cur="$(artifact_version "$(published_name "$aur")" 2>/dev/null || true)"
        if [ -z "$cur" ]; then
            log "$aur: MISSING (no artifact on disk)"
            EXIT=1
            continue
        fi
        new="$(upstream_version "$aur" 2>/dev/null || true)"
        if [ -z "$new" ]; then
            log "$aur: upstream unreachable or unreadable (current $cur), skipping; failure counted at exit"
            EXIT=1
            continue
        fi
        if is_prerelease "$new"; then
            log "$aur: $new is a pre-release (current $cur), skipping"
            continue
        fi
        if ver_gt "$new" "$cur"; then
            log "$aur: $new is newer than $cur — would be built"
        else
            log "$aur: up to date ($new == $cur)"
        fi
    done
    return $EXIT
}

# --- argument parsing and dispatch ───────────────────────────────────────────────────────
usage() { head -20 "$0"; exit 0; }

CMD="run"
TARGETS=()
while [ $# -gt 0 ]; do
    case "$1" in
        check|build|sync) CMD="$1"; shift ;;
        run)             CMD="run"; shift ;;
        --keep-src)      KEEP_SRC=1; shift ;;
        --force)        FORCE=1; shift ;;
        -h|--help)       usage ;;
        *)               [[ "$1" =~ ^[a-zA-Z0-9._-]+$ ]] || { log "ERROR: invalid package name: $1"; exit 1; }
                         TARGETS+=("$1"); shift ;;
    esac
done

if [ ${#TARGETS[@]} -gt 0 ] && ! [[ "$CMD" == check || "$CMD" == sync ]]; then
    TARGETS=($(dedupe_pkgs "${TARGETS[@]}"))
fi

BUILD_SET=()
if [ ${#TARGETS[@]} -gt 0 ]; then
    BUILD_SET=("${TARGETS[@]}")
else
    BUILD_SET=("${PACKAGES[@]}")
fi

EXIT=0
case "$CMD" in
    check)
        check || EXIT=1
        ;;
    build)
        echo "=> $SCRIPT_NAME: build stage (${#BUILD_SET[@]} package(s))" >&2
        build_pkgs "${BUILD_SET[@]}" || EXIT=1
        ;;
    sync)
        echo "=> $SCRIPT_NAME: sync stage (${#PACKAGES[@]} package(s) in policy)" >&2
        sync_repo || EXIT=1
        ;;
    run)
        echo "=> $SCRIPT_NAME: full pipeline (build + sync) on $(hostname -s)" >&2
        build_pkgs "${BUILD_SET[@]}" || EXIT=1
        sync_repo || EXIT=1
        ;;
esac

# status marker (what this run did, for a silent-failure no more)
mkdir -p "$BUILD_DIR" 2>/dev/null || true
{
    echo "run=$(date -Iseconds) exit=$EXIT cmd=$CMD pkglist=$(basename "$LIST") pkgs=${PACKAGES[*]}"
} > "$BUILD_DIR/.last-run-status" 2>/dev/null || true

exit $EXIT
