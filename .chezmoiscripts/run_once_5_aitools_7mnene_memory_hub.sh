#!/bin/bash
# run_once_5_aitools_7mnene_memory_hub.sh
#
# Deploy the mnene-memory-hub shared memory hub (spine AD-1/AD-2/AD-14):
#
#   code checkout   ~/projs/mnene-memory-hub                 (canonical, jan's checkout)
#   TLS material    ~/.local/share/mnene-memory-hub/tls/      (local-only)
#   store + tokens  ~/.local/share/mnene-memory-hub/          (local-only)
#   launcher        ~/.local/bin/mnene-memory-hub-serve.sh
#   unit            ~/.config/systemd/user/mnene-memory-hub.service (User=jan, session)
#
# cyberkleiber ONLY — the hub is the single brain box (spine AD-1). On any other
# host this script logs and exits 0. The hub is a SEPARATE service from the AI
# backend (AD-2): own lifecycle, own port 8083, so llama-cuda handovers never darken
# shared memory.
#
# Secrets never touch the repo (AD-5/AD-14): the local CA + server cert live under
# ~/.local/share/mnene-memory-hub/ only — the unit and the launcher carry no tokens or keys.
# Token enrollment stays a manual step on the hub box (`mnene-memory-hub enroll <box>`).
#
# Sudo is used only for commands in the scoped NOPASSWD sudoers drop-in
# (see the repo AGENTS.md).

set -euo pipefail

# User-scope units are managed by jan's own systemd user manager, which is only
# reachable via the session D-Bus bus (`$DBUS_SESSION_BUS_ADDRESS`). In `cz apply`
# run scripts neither it nor `$XDG_RUNTIME_DIR` is set, so both are supplied here
# explicitly (falling back to jan's manager socket). Without them `systemctl --user`
# talks to nothing at all — the unit cannot be enabled or started.
export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/1000}"
export DBUS_SESSION_BUS_ADDRESS="${DBUS_SESSION_BUS_ADDRESS:-unix:path=/run/user/1000/bus}"

SRC_DIR="${CHEZMOI_SOURCE_DIR:-.}"
UNIT=mnene-memory-hub.service
OLD_UNIT=pi-memory-hub.service
LAUNCHER_DEST="${HOME}/.local/bin/mnene-memory-hub-serve.sh"
HUB_SRC="${HOME}/projs/mnene-memory-hub"
HUB_DATA="${HOME}/.local/share/mnene-memory-hub"
TLS_DIR="${HUB_DATA}/tls"
PORT=8083

# --- 1. host gate (cyberkleiber only, AD-1) -----------------------------------
if [ "$(hostname)" != "cyberkleiber" ]; then
    echo "⏭️  $(hostname) is not cyberkleiber — the memory hub is cyberkleiber-only (spine AD-1)."
    exit 0
fi

# --- 2. canonical checkout -----------------------------------------------------
if [ ! -f "${HUB_SRC}/src/hub/server.ts" ]; then
    echo "⚠️  mnene checkout missing at ${HUB_SRC} — expected the canonical checkout to exist here. Skipping unit start."
    exit 1
fi
if [ ! -x "${HUB_SRC}/node_modules/.bin/tsx" ]; then
    ( cd "${HUB_SRC}" && npm ci --no-audit --no-fund --loglevel=error )
fi

# --- 3. TLS material (local-only, generated once, AD-4) ------------------------
mkdir -p "${TLS_DIR}"
if [ ! -f "${TLS_DIR}/ca.crt" ]; then
    echo "🔐 generating local CA + hub certificate in ${TLS_DIR}"
    openssl req -x509 -newkey rsa:2048 -keyout "${TLS_DIR}/ca.key" -out "${TLS_DIR}/ca.crt" \
        -days 3650 -nodes -subj "/CN=mnene-memory-hub-CA"
fi
if [ ! -f "${TLS_DIR}/hub.crt" ]; then
    LAN_IP="$(hostname -I 2>/dev/null | awk '{print $1}')"
    openssl req -newkey rsa:2048 -keyout "${TLS_DIR}/hub.key" -out "${TLS_DIR}/hub.csr" \
        -nodes -subj "/CN=cyberkleiber"
    printf "subjectAltName=DNS:cyberkleiber,DNS:localhost,IP:127.0.0.1%s\n" \
        "${LAN_IP:+,IP:${LAN_IP}}" > "${TLS_DIR}/san.cnf"
    openssl x509 -req -in "${TLS_DIR}/hub.csr" -CA "${TLS_DIR}/ca.crt" -CAkey "${TLS_DIR}/ca.key" \
        -CAcreateserial -out "${TLS_DIR}/hub.crt" -days 3650 -extfile "${TLS_DIR}/san.cnf"
    rm -f "${TLS_DIR}/hub.csr" "${TLS_DIR}/san.cnf"
    chmod 0600 "${TLS_DIR}/ca.key" "${TLS_DIR}/hub.key"
fi
mkdir -p "${HUB_DATA}"

# --- 4. launcher + user-space unit ----------------------------------------------
if [ -f "${LAUNCHER_DEST}" ] && cmp -s "${SRC_DIR}/dot_local/bin/executable_mnene-memory-hub-serve.sh" "${LAUNCHER_DEST}"; then
    echo "✅ ${LAUNCHER_DEST} up to date."
else
    install -m 0755 "${SRC_DIR}/dot_local/bin/executable_mnene-memory-hub-serve.sh" "${LAUNCHER_DEST}"
    echo "✅ installed ${LAUNCHER_DEST}"
fi

# --- 5. stop the old pi-memory-hub unit (retired) ------------------------------
if systemctl --user is-active --quiet "${OLD_UNIT}" 2>/dev/null; then
    echo "⚠️  stopping + disabling the retired ${OLD_UNIT} user unit ..."
    systemctl --user disable --now "${OLD_UNIT}" 2>/dev/null || true
fi
# Remove the stale unit file if chezmoi did not (it should have).
rm -f "${HOME}/.config/systemd/user/${OLD_UNIT}"

# --- 6. enable + start the mnene unit -------------------------------------------
systemctl --user daemon-reload || true
systemctl --user enable --now "${UNIT}" 2>/dev/null || true

# Guard on the healthz probe (not is-active): never restart a live hub.
if curl -fsS --cacert "${TLS_DIR}/ca.crt" "https://127.0.0.1:${PORT}/healthz" >/dev/null 2>&1; then
    echo "✅ hub already serving on :${PORT} — left running."
else
    systemctl --user start "${UNIT}"
    echo "✅ ${UNIT} started."
fi
