#!/usr/bin/env bash
# executable_build-lan-repo-build.sh — clone, patch and build AUR packages in a memory-capped
# Arch container on the fleet build host (cyberkleiber/lincopta).
#
#   executable_build-lan-repo-build.sh <flags>
#
# Flags are the same as for the family entry point: --build <pkg>, --keep-src, --repo-only
# and --reconcile. The package set, mode and flags also come from the config file written by
# build-lan-repo.sh ($BUILD_DIR/.build-lan-repo-config) so this stage can run standalone once
# that file exists (a rebuild of a dropped or partially built package without re-running the
# publish stage). Explicit flags override the config.
#
# On exit: $BUILD_DIR/<pkg> holds the PKGBUILD + build state for every package it processed;
# makepkg artifacts land next to each PKGBUILD inside the same dir.

SCRIPT_DIR="$(dirname "${BASH_SOURCE[0]}")"
source "$SCRIPT_DIR/build-lan-repo-common.sh"

set -uo pipefail

CONFIG="$BUILD_DIR/.build-lan-repo-config"

# --- read the entry's config (mode, flags, package set) ----------------------------------
MODE="full"
REPO_ONLY=0
RECONCILE_ONLY=0
KEEP_SRC=0
BUILD_SET=()
if [ -f "$CONFIG" ]; then
    while IFS='=' read -r key value || [ -n "$key" ]; do
        case "$key" in
            MODE)              MODE="$value" ;;
            KEEP_SRC)          KEEP_SRC="$value" ;;
            REPO_ONLY)         REPO_ONLY="$value" ;;
            RECONCILE_ONLY)    RECONCILE_ONLY="$value" ;;
            *)                 [ -n "$key" ] && BUILD_SET+=("$key") ;;
        esac
    done < <(sed 's/^\(.*\)=\(.*\)$/\1=\2/' "$CONFIG" 2>/dev/null)
fi

# --- parse flags (same family format as the entry point, overrides the config) -----------
while [ $# -gt 0 ]; do
    case "$1" in
        --build)     [[ $2 =~ ^[a-zA-Z0-9._-]+$ ]] || { log "ERROR: invalid package name: $2"; exit 1; }
                    BUILD_SET+=("$2"); shift 2 ;;
        --package)   [[ $2 =~ ^[a-zA-Z0-9._-]+$ ]] || { log "ERROR: invalid package name: $2"; exit 1; }
                    BUILD_SET+=("$2"); shift 2 ;;   # backwards compatible --build
        --keep-src)  KEEP_SRC=1; shift ;;
        --repo-only) REPO_ONLY=1; shift ;;
        --reconcile) RECONCILE_ONLY=1; shift ;;
        -h|--help)   head -8 "$0"; exit 0 ;;
        *)           log "WARNING: unknown flag $1 (ignored)"; shift ;;
    esac
done

[ ${#BUILD_SET[@]} -gt 0 ] || { log "ERROR: no packages to build (no --build, no config)"; exit 1; }

# --- dedupe -----------------------------------------------------------------------------
# `--build <pkg>` adds on top of the config's entries, so a package named in both lands in
# BUILD_SET twice. The clone loop then wipes and re-clones it once, but every patch below is
# applied once PER ENTRY — the signal-tauri-bin manager.rs restore ran twice and left the
# file at brace depth +1 (rustc: "this file contains an unclosed delimiter"). Collapse
# duplicates, keeping first-seen order.
if [ ${#BUILD_SET[@]} -gt 1 ]; then
    UNIQUE=()
    for p in "${BUILD_SET[@]}"; do
        dup=0
        for q in "${UNIQUE[@]}"; do [ "$p" = "$q" ] && { dup=1; break; }; done
        [ $dup -eq 0 ] && UNIQUE+=("$p")
    done
    BUILD_SET=("${UNIQUE[@]}")
fi

echo "=> $0: build stage ($MODE, ${#BUILD_SET[@]} package(s))"
for p in "${BUILD_SET[@]}"; do echo "   -> $p"; done

# --- the build dir must be owned by us: a previous container run hands the ownership of
#     $BUILD_DIR over to a container-internal UID (podman rootless maps UIDs onto another
#     host range), which silently kills the script — sed -i and the package lookup both fail
#     on an unreadable tree.
mkdir -p "$BUILD_DIR/src"

if ! [ -w "$BUILD_DIR" ]; then
    log "$BUILD_DIR is not writable by $(whoami) — fixing ownership"
    sudo chown -R "$(whoami):$(id -gn)" "$BUILD_DIR" || {
        log "ERROR: could not fix ownership of $BUILD_DIR"; exit 1;
    }
fi

# --- restore jan's ownership over the whole build dir -------------------------------------
# A previous run leaves files under $BUILD_DIR owned by the container's non-root builder
# user, which maps onto a host UID that is not jan — jan cannot remove or chown them.
# Inside this rootless container, the container's root maps onto jan on the host, so
# chmod + chown everything to 0:0 there makes jan the owner of every file again. The mount
# point needs to be activated first (idmapped mount quirk).
podman run --rm \
    -v "$BUILD_DIR:/builds" \
    archlinux:base-devel \
    bash -c 'mkdir -p /builds && chmod -R u+w /builds && chown -R 0:0 /builds' || {
        log "WARNING: could not restore ownership of $BUILD_DIR (some files may be stale)"
    }

# --- clone every PKGBUILD (must exist before the container run) ---------------------------
# and record where each one lives so its artifact can be found afterwards.
# --reconcile only drops stale artifacts: it needs no PKGBUILDs at all, so skip the AUR
# clones (everything it can drop is already on disk in $REPO_DIR).
if [ "$RECONCILE_ONLY" != "1" ]; then
    for aur in "${BUILD_SET[@]}"; do
        if ! get_pkbuild "$aur" >/dev/null; then
            log "ERROR: could not get the PKGBUILD for $aur"
            exit 1
        fi
        # makepkg writes the artifact into the build dir root (next to PKGBUILD, e.g.
        # vscodium-bin-1.143.17232-1-x86_64.pkg.tar.zst); $BUILD_DIR/<pkg>/pkg is only
        # the fakeroot install tree. Search the build dir for artifacts.
        BUILD_DIRS+=("$(pkbuild_dir "$aur")")
    done
else
    echo "=> $0: --reconcile — skipping AUR clones" >&2
fi

# --- post-clone patches --------------------------------------------------------------------
# AUR PKGBUILDs that fail with the current versions of their dependencies (e.g. gitahead
# vendors libssh2 with an old CMakeLists.txt — `cmake_minimum_required(VERSION < 3.5)` is
# rejected by CMake 4) need a small patch so they build instead of being dropped from the
# repo. Apply it here, after cloning.
for aur in "${BUILD_SET[@]}"; do
    case "$aur" in
        gitahead)
            p="$(pkbuild_dir "$aur")/PKGBUILD"
            [ -f "$p" ] || continue
            # add the CMake 4 compat flag to the cmake invocation in build()
            awk '/^\tcmake \\$/ {printf "%s\n\t\t-DCMAKE_POLICY_VERSION_MINIMUM=3.5 \\\n", $0; next} {print}' "$p" > "$(dirname "$p")/PKGBUILD.tmp" && mv "$(dirname "$p")/PKGBUILD.tmp" "$p"
            # vendored cmark sets `cmake_policy(SET CMP0048 OLD)` — unsupported by CMake 4.x
            for f in $(find "$BUILD_DIR/src/$aur" "$p" -name "CMakeLists.txt" 2>/dev/null); do
                sed -i 's/cmake_policy(SET CMP0048 OLD)/cmake_policy(SET CMP0048 NEW)/' "$f" 2>/dev/null || true
            done
            log "patched PKGBUILD for $aur: cmake 4 compat (-DCMAKE_POLICY_VERSION_MINIMUM=3.5, cmark policy)"
            ;;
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
            m="$(pkbuild_dir "$aur")/src/signal/manager.rs"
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

            # signal-tauri-bin's own Cargo.toml pins `rusqlite` to an old rev of the
            # whisperfish fork of rusqlite (rev 2a42b335) plus `[patch.crates-io]` entries
            # for `rusqlite` and `libsqlite3-sys`. That resolves fine (`libsqlite3-sys 0.36`
            # satisfies both the fork's requirement and presage-store-sqlite's `^0.36.0`) —
            # that is the working configuration already.
            # The rev's vendored SQLCipher is only actually built when the
            # `bundled-sqlcipher-custom-crypto` feature is enabled on that line: without it,
            # `libsqlite3-sys` compiles plain SQLite (the fork's `-DSQLCIPHER_CRYPTO_CUSTOM=...`
            # setup never runs) and presage's encryption stack is broken. Master of the fork
            # dropped SQLCipher entirely, so moving anything there breaks it. Only the feature
            # needs enabling; `[patch.crates-io]` already points at the same rev, so nothing
            # else on this line needs touching.
            c="$(pkbuild_dir "$aur")/Cargo.toml"
            [ -f "$c" ] || continue
            sed -i 's|^rusqlite = { git = "https://github.com/whisperfish/rusqlite", rev = "[0-9a-f]*", features = \["bundled-sqlcipher"\] }$|rusqlite = { git = "https://github.com/whisperfish/rusqlite", rev = "2a42b3354c9194700d08aa070f70a131a470e7dc", features = ["bundled-sqlcipher-custom-crypto"] }|' "$c"
            grep -q '^rusqlite = { git = "https://github.com/whisperfish/rusqlite", rev = "2a42b3354c9194700d08aa070f70a131a470e7dc", features = \["bundled-sqlcipher-custom-crypto"\] }' "$c" || { log "FAILED: could not enable the bundled-sqlcipher-custom-crypto feature for signal-tauri-bin"; exit 1; }
            echo "=== [PATCHED] signal-tauri-bin Cargo.toml (debug) ===" >&2
            grep -n 'rusqlite = {' "$c" | sed 's/^/  /' >&2
            echo "=== [END PATCHED] ===" >&2
            log "patched Cargo.toml for $aur: enabled bundled-sqlcipher-custom-crypto at rev 2a42b335 (fork main rev, no move needed)"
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

            m="$(pkbuild_dir "$aur")/src/signal/manager.rs"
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
            #    codegen unit outputs in memory at once — that is >16 GB for a big binary, so the
            #    container gets silently OOM-killed at the end of every build (the cargo log stops
            #    after the last compile warning without "== Finished"). hylki builds fine with the
            #    equivalent ThinLTO setting (`lto = "thin"`, split codegen units), which needs only
            #    1/16th of the link peak. `CGU_OVERRIDE` (default 16) splits the units.
            c="$(pkbuild_dir "$aur")/Cargo.toml"
            if [ -f "$c" ] && ! grep -q '^lto = "thin"' "$c"; then
                sed -i 's|^lto = true$|lto = "thin"|' "$c" && \
                    log "patched $aur: Cargo.toml profile.release lto=true -> \"thin\" (full LTO link merge OOMs at 16 g)"
            fi

            # 5. provisioning.rs `read_ephemeral_backup_key` returns a value referencing its closure
            #    (`v["ephemeral_backup_key"].as_array()`): rustc says "cannot return value
            #    referencing function parameter v". Collect an owned vec instead. Idempotent too.
            if [ -f "$b" ] && ! grep -q 'as_array().map(|k| k.to_vec())' "$b"; then
                sed -i 's#        .and_then(|v| v\["ephemeral_backup_key"\]\.as_array())$#        .and_then(|v| v\["ephemeral_backup_key"\].as_array().map(|k| k.to_vec()))#' "$b" && \
                    log "patched $aur: provisioning.rs read_ephemeral_backup_key owns its array (E0515)"
            fi

            ;;
    esac
done

# --- omit already-built packages (no rebuild needed) ----------------------------------------
# A package that was published with this exact PKGBUILD is up to date: its artifact for
# pkgver=<pkgver> sits in $REPO_DIR, so it stays on disk and in the db while nothing is
# rebuilt in the container. Only when a package moves (stale or missing artifact) does it
# get built.
ORIG_SET=("${BUILD_SET[@]+"${BUILD_SET[@]}"}")
REBUILD_SET=()
SKIPPED=()
for aur in "${BUILD_SET[@]}"; do
    if is_current "$aur" 2>/dev/null; then
        artifact="$(ls "$REPO_DIR"/$(published_name "$aur")-* 2>/dev/null | tail -1)"
        log "omitting $aur (already built: $(basename "$artifact"))"
        SKIPPED+=("$aur")
    else
        REBUILD_SET+=("$aur")
    fi
done
if [ ${#REBUILD_SET[@]} -eq 0 ]; then
    log "no package needs rebuilding (all up to date) — only reconciling the repo"
fi

# --- build all packages in one container ---------------------------------------------------
# The container's non-root builder user needs ownership of each package tree: files created
# by root in this container map onto jan on the host, and the builder has no CAP_FOWNER, so
# makepkg's own chmod of $srcdir fails with "Operation not permitted". Own the tree with the
# builder before makepkg runs, then everything that needs touching is its own.
if [ "$RECONCILE_ONLY" != "1" ] && [ "$REPO_ONLY" != "1" ] && [ ${#REBUILD_SET[@]} -gt 0 ]; then
    echo "=> $0: building ${REBUILD_SET[*]} in a memory-capped archlinux:base-devel container"
    echo "   (skipped ${#SKIPPED[@]} already-built of the original ${#ORIG_SET[@]})"
    # Each package is built in its own work dir, so write one build script for the container
    # (avoids all quoting layers of `bash -c` inside `bash -c`).
    cat > "$BUILD_DIR/.build.sh" <<'EOF'
useradd -m -s /bin/bash builder
printf 'builder ALL=(ALL) NOPASSWD: ALL' > /etc/sudoers.d/builder
chmod 440 /etc/sudoers.d/builder
chmod 777 /builds
# the cargo log is created by package() as builder: it is re-created root-owned by the
# `chown -R 0:0 /builds` at the end of this script, which would make it unwritable in the

# next run -- touch+chmod it here so every run can write to it (666, /builds is 777)
touch /builds/cargo-verbose.log && chmod 666 /builds/cargo-verbose.log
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
    # The dependency fetch is flaky over here (fastly.mirror.pkgbuild.com reports
    # "Operation too slow" for a .sig file and aborts the whole transaction), so retry the
    # package step a few times before giving up. Retries are cheap: an aborted transaction
    # leaves the container's DB clean, so each attempt starts from the same state.
    for _attempt in 1 2 3; do
        if su builder -c "cd /builds/$pkg && sudo -n -E pacman -Syu --noconfirm && makepkg --syncdeps --noconfirm --nocheck --force"; then
            break
        fi
        echo "=> $0: $pkg failed (attempt $_attempt, retrying)" >&2
        sleep 60
    done
done
# The container's non-root users map onto a host UID that is not jan (a stale tree like
# $BUILD_DIR/<pkg>/pkg/ can neither be cleaned nor inspected by jan afterwards). Map everything
# back to the container's root, which maps onto jan on the host — this keeps $BUILD_DIR usable
# for the next run.
chown -R 0:0 /builds

EOF

# memory cap for the build container: the default leaves room for host
# services (two llama.cpp servers hold ~20 GB at peak on this 30 GB box).
# A package that needs more can raise it via HYLKIMEM=<size> (e.g. 14g), which
# defaults back to the safe 8 g floor for every other package.
MEM_CAP=${HYLKIMEM:-8g}
    # memory: this box is a shared workstation (two llama.cpp serves hold ~20GB at peak),
    # so the build container gets a hard cap that leaves room for host services. A Rust
    # build that needs more than the cap OOM-kills inside the container — makepkg reports
    # a clean failure instead of taking the whole box with it.
    # libsqlx-sys (used by sqlx) must link sqlite3 directly: without it, the proc-macro
    # .so (sqlx_macros) has undefined symbols (e.g. sqlite3_value_dup) at load time.
    # optional cargo profile override: a crate with lto="thin" + codegen-units=1 merges
    # the whole ThinLTO graph in one codegen unit, which can need >19 GB for a large
    # binary (hylki) and gets OOM-killed inside the cap. CGU_OVERRIDE=<n> splits that
    # into n units, cutting peak memory roughly proportionally while keeping ThinLTO.
    cgu_env=()
    [ -n "${CGU_OVERRIDE:-}" ] && cgu_env+=(-e "CARGO_PROFILE_RELEASE_CODEGEN_UNITS=$CGU_OVERRIDE")

    podman run --rm \
        --memory="$MEM_CAP" --memory-swap="$MEM_CAP" \
        --network host \
        -v "$BUILD_DIR:/builds" \
        -e MAKEFLAGS="-j$NPROC" \
        -e CARGO_BUILD_JOBS="$NPROC" \
        -e RUSTFLAGS="-C target-cpu=native -lsqlite3" \
        "${cgu_env[@]}" \
        archlinux:base-devel \
        bash /builds/.build.sh "${REBUILD_SET[@]}" || {
        echo "=> $0: container build failed"
        exit 1
    }
    # a rootless container preserves jan's ownership of the bind mount, so `chown` (which
    # needs root) is only required when an earlier run took ownership away. Also fixes non-
    # interactive runs: sudo cannot prompt for a password without a TTY.
    if ! [ -w "$BUILD_DIR" ]; then
        log "restoring ownership of $BUILD_DIR (taken over by an earlier container run)"
        sudo chown -R "$(whoami):$(id -gn)" "$BUILD_DIR" || {
            log "ERROR: could not restore ownership of $BUILD_DIR"; exit 1;
        }
    else
        log "ownership intact (podman preserved it) — skipping chown"
    fi
    chmod 755 "$BUILD_DIR"
else
    echo "=> $0: skipping the container build (--repo-only/--reconcile)"
fi

# --- cleanup --------------------------------------------------------------------------
# (keep-src=0 removes the package dirs; their .last-built-pkgver marker and its stash in
# $MARKER_DIR are read by the publish stage after this one, so write both before the dir goes)
if [ "$KEEP_SRC" == "0" ]; then
    for aur in "${BUILD_SET[@]}"; do
        ver="$(grep -m1 '^pkgver=' "$(pkbuild_path "$aur")" 2>/dev/null | cut -d= -f2 || true)"
        if [ -f "$(pkbuild_dir "$aur")/.last-built-pkgver" ]; then
            # the marker already carries what was built last (a second full run re-reads it)
            ver="$(cat "$(pkbuild_dir "$aur")/.last-built-pkgver")"
        fi
        if [ -n "$ver" ]; then
            mkdir -p "$(pkbuild_dir "$aur")" 2>/dev/null || true
            echo "$ver" > "$(pkbuild_dir "$aur")/.last-built-pkgver"
            cp "$(pkbuild_dir "$aur")/.last-built-pkgver" "$MARKER_DIR/$aur" 2>/dev/null || true
        fi
        p="$(pkbuild_dir "$aur")"
        if [ -d "$p" ] && ! [ -w "$p" ]; then
            podman run --rm -v "$BUILD_DIR:/builds" archlinux:base-devel \
                bash -c "chmod -R u+w '$p' && chown -R 0:0 '$p'" || {
                    log "WARNING: could not restore ownership of $p"; continue;
                }
        fi
        rm -rf "$p" || log "WARNING: could not remove $p (not fatal)"
    done
fi
