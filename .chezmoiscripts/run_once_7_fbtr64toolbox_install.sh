#!/bin/bash
# run_once_7_fbtr64toolbox_install.sh
#
# Install fbtr64toolbox (pinned v2.25.4) — the TR-064 client used to reboot
# the FRITZ!Repeater 3000 AX mesh units by alias (see reboot-mesh-repeater.sh).
#
# Installs: ~/.local/bin/fbtr64toolbox.sh + ~/.local/bin/eislib (required include,
# lives next to the script). Credentials stay in ~/.netrc and are never handled here.
# Dependencies (ksh, xmlstarlet + the rest of the preflight list) are checked and
# installed via apt if missing — no sudo beyond apt itself.

set -euo pipefail

if command -v apt-get; then
    echo pursuing... fbtr64toolbox install assisted by apt-get
else
    echo "unsupported without apt-get (for now)"
    exit 0
fi

VERSION="2.25.4"
URL="https://github.com/MarcusRoeckrath/fbtr64toolbox/raw/main/fbtr64toolbox-${VERSION}.tar.bz2"
DEST="${HOME}/.local/bin"
BIN="${DEST}/fbtr64toolbox.sh"
EISLIB="${DEST}/eislib"
# Pinned v2.25.4 hash of the usr/bin/fbtr64toolbox.sh file (verified at install time).
EXPECTED_SHA256="68ecc41be64821aa38d6a396e04de0d9eff060b4b3ca4959fc37e30cd0c38bb7"

if [ -x "${BIN}" ] && [ -f "${EISLIB}" ] && command -v ksh >/dev/null 2>&1 && command -v xmlstarlet >/dev/null 2>&1; then
    echo "✅ fbtr64toolbox already installed on $(hostname) — nothing to do."
    exit 0
fi

# --- dependencies -----------------------------------------------------------
missing=()
for tool in awk bc curl dos2unix grep ksh md5sum openssl sed tr wget xmlstarlet; do
    command -v "${tool}" >/dev/null 2>&1 || missing+=("${tool}")
done
if [ ${#missing[@]} -gt 0 ]; then
    echo "📦 installing missing fbtr64toolbox dependencies: ${missing[*]}"
    sudo apt-get install -y ksh xmlstarlet dos2unix
fi

# --- fetch + verify ----------------------------------------------------------
tmp="$(mktemp -d)"
trap 'rm -rf "${tmp}"' EXIT
echo "⬇️  fetching fbtr64toolbox v${VERSION}"
curl -fsSL "${URL}" -o "${tmp}/fbtr64toolbox.tar.bz2"
tar -xjf "${tmp}/fbtr64toolbox.tar.bz2" -C "${tmp}"
SRC="${tmp}/usr/bin/fbtr64toolbox.sh"
if [ ! -f "${SRC}" ]; then
    SRC="$(find "${tmp}" -path '*/usr/bin/fbtr64toolbox.sh' | head -1)"
fi
if [ -z "${SRC}" ]; then
    echo "❌ fbtr64toolbox.sh not found in tarball" >&2
    exit 1
fi
ACTUAL_SHA256="$(sha256sum "${SRC}" | cut -d' ' -f1)"
if [ "${ACTUAL_SHA256}" != "${EXPECTED_SHA256}" ]; then
    echo "❌ fbtr64toolbox.sh checksum mismatch (expected ${EXPECTED_SHA256}, got ${ACTUAL_SHA256})" >&2
    exit 1
fi
EIS="${tmp}/usr/share/doc/fbtr64toolbox/eislib"
if [ ! -f "${EIS}" ]; then
    EIS="$(find "${tmp}" -name eislib -type f | head -1)"
fi
if [ -z "${EIS}" ]; then
    echo "❌ eislib not found in tarball" >&2
    exit 1
fi

# --- install -------------------------------------------------------------------
install -m 0755 "${SRC}" "${BIN}"
install -m 0644 "${EIS}" "${EISLIB}"

# --- smoke test (no network calls) -------------------------------------------
if ! "${BIN}" --help >/dev/null 2>&1; then
    echo "❌ fbtr64toolbox.sh failed its own --help smoke test" >&2
    exit 1
fi
echo "✅ fbtr64toolbox v${VERSION} installed on $(hostname) (${BIN})"
