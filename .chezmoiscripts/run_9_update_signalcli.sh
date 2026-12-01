#!/bin/bash
# run_5_signal_update.sh — runs on every `chezmoi apply` (see the run_once_*
# install scripts). Checks whether a newer signal-cli release exists and applies
# it. Nothing happens if the installed version is already the latest, so this
# stays cheap: one HEAD request against GitHub per run.

set -uo pipefail

CHEZMOI_SOURCE_DIR="${CHEZMOI_SOURCE_DIR:-$HOME/.local/share/chezmoi}"

log_info() { echo "[INFO] $*"; }
log_ok()   { echo "[OK]   $*"; }
log_warn() { echo "[WARN] $*"; }
log_error(){ echo "[ERROR] $*"; }

# TODO there is a potentially insufficient java version to be checked
## sudo archlinux-java get
VERSION_INSTALLED=$(signal-cli --version 2>/dev/null | grep -oE '[0-9.]+' | head -1 || true)
# [ -z "$VERSION_INSTALLED" ] && { log_warn "Could not resolve the installed signal-cli version."; exit 0; }

# Latest release tag from GitHub (e.g. v0.14.10 -> 0.14.10).
VERSION_LATEST=$(curl -sL -o /dev/null -w '%{url_effective}' \
    https://github.com/AsamK/signal-cli/releases/latest 2>/dev/null | sed 's|.*/v||' || true)
[ -z "$VERSION_LATEST" ] && { log_warn "Could not check the latest signal-cli release."; exit 0; }

# Source the shared release-tag validation helper (commons is a source tree, ignored by
# chezmoi rendering — see .chezmoiignore). The tag always carries the v prefix once
# normalized (v0.14.10) so it can be used directly as a URL path component.
source "$CHEZMOI_SOURCE_DIR/commons/validate_release_tag.sh"
RELEASE_TAG="$(normalize_release_tag "$VERSION_LATEST")"

# Fail-closed release-version guard: $VERSION_LATEST comes from a GitHub response (an
# untrusted source for foxguard's taint engine), so before the tag is interpolated into
# the download URL / tarball filename below, it must be an exact GitHub release tag or be
# rejected. This is also the fail-closed allowlist shape foxguard's taint engine
# recognizes as a sanitizer for bash/taint-ssrf — the flow clears here by design.
if [[ ! "$RELEASE_TAG" =~ ^v[0-9]+\.[0-9]+\.[0-9]+(-[0-9A-Za-z][0-9A-Za-z.-]*)?$ ]]; then
    log_error "Invalid signal-cli version tag: $RELEASE_TAG"
    exit 1
fi

if [ "$VERSION_INSTALLED" = "${RELEASE_TAG#v}" ]; then
    echo "[INFO] signal-cli is up to date: $VERSION_INSTALLED == ${RELEASE_TAG#v}"
    exit 0
fi

log_info "signal-cli update available: $VERSION_INSTALLED -> ${RELEASE_TAG#v}"

TARBALL="/tmp/signal-cli-${RELEASE_TAG#v}.tar.gz"
curl -L -o "$TARBALL" \
    "https://github.com/AsamK/signal-cli/releases/download/${RELEASE_TAG}/signal-cli-${RELEASE_TAG#v}.tar.gz"
[ -f "$TARBALL" ] || { log_error "Download of $TARBALL failed."; exit 1; }

mkdir -p "$HOME/.local/bin"
mkdir -p "$HOME/.local/lib"
tar xf "$TARBALL" -C ~/.local/lib/
ln -sf ~/.local/lib/signal-cli-${RELEASE_TAG#v}/bin/signal-cli ~/.local/bin/signal-cli

log_ok "signal-cli updated to $VERSION_LATEST: ~/.local/lib/signal-${RELEASE_TAG#v}/bin/signal-cli"
echo "[INFO] restarting signal-receive.service to use the new daemon..."
systemctl --user restart signal-receive.service 2>/dev/null || \
    log_warn "(could not restart signal-receive.service — it may need a login shell)"
