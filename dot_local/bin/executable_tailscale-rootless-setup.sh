#!/usr/bin/env bash
#
# tailscale-rootless-setup.sh — enroll this machine into the headscale mesh
# as a rootless node, no sudo required.
#
# tailscaled runs in jan's user scope with --tun=userspace-networking (no
# TUN device, no root), supervised by a user systemd unit and kept alive
# across reboots/logouts via `loginctl enable-linger`. Inbound service
# ports on the node are reachable through the mesh even without a TUN
# (proven on cyberkleiber, 2026-12-27: llama :8081 via mesh → HTTP 200).
# Outbound to other tailnet IPs has no kernel route without a TUN, so the
# unit also exposes a SOCKS5 + HTTP proxy on localhost:1055; point apps at
# it, e.g. ALL_PROXY=socks5://localhost:1055/ curl http://100.64.0.1:8081/
#
# Source: dot_local/bin/executable_tailscale-rootless-setup.sh (chezmoi).
#
# Usage:
#   tailscale-rootless-setup.sh [options]
#
# Options:
#   --auth-key KEY   Preauth key for unattended enrollment; overrides the
#                    env file. Generate on the control plane (raspberrypi):
#                      podman exec headscale headscale preauthkeys create \
#                        --user 1 --reusable --expiration 24h
#                    For tagged nodes add --tags tag:<name> there.
#   --env-file PATH  Enrollment env file read for TS_AUTH_KEY (strictly
#                    parsed, never sourced; default:
#                    ~/.config/tailscale/enroll.env, mode 0600).
#   --hostname NAME  Node name in the tailnet (default: machine hostname).
#   --dir DIR        Install/state directory (default: ~/tailscale).
#   -h, --help       This help.
#
# Env overrides: TS_VERSION, LOGIN_SERVER.
#
# Notes:
#   - The authkey belongs in the machine-specific env file (convention:
#     ~/.config/tailscale/enroll.env containing TS_AUTH_KEY="ksk-...",
#     mode 0600; age-encrypted in the chezmoi repo where it is stored),
#     never as a CLI argument — that leaks via shell history and ps.
#     The env file may also set TS_LOGIN_SERVER.
#   - Without a key (CLI or env file), enrollment is interactive:
#     `tailscale up` prints a login URL and waits for you to authorize.
#   - Idempotent: re-running keeps node identity and unit; enrollment is
#     decided by the daemon's BackendState (status --json), never by the
#     state file's existence (tailscaled creates it before first login).
#     An already-enrolled node never needs a key.
#   - TS_VERSION is a deliberate pin — the rootless-verified version.
#     Bump only after testing on one machine first.
#   - Tags are never applied here; assign them server-side (preauth key
#     --tags or headscale ACL/routes).
#   - Refuses to run where a system-wide tailscaled is already active —
#     this script is for rootless-only enrollment (fleet laptops etc.).

set -euo pipefail

TS_VERSION="${TS_VERSION:-1.106.6}"
LOGIN_SERVER="${LOGIN_SERVER:-https://spore.esserjan.de}"
BASE_DIR="${TAILSCALE_ROOTLESS_DIR:-$HOME/tailscale}"
UNIT_PATH="$HOME/.config/systemd/user/tailscaled.service"
ENV_FILE="${TAILSCALE_ENROLL_ENV:-$HOME/.config/tailscale/enroll.env}"
AUTH_KEY=""
NODE_HOSTNAME=""

log() { printf ':: %s\n' "$*"; }
die() { printf 'error: %s\n' "$*" >&2; exit 1; }

usage() {
  cat <<'USAGE'
Usage: tailscale-rootless-setup.sh [options]

  --auth-key KEY   preauth key for unattended enrollment (see header)
  --env-file PATH  enrollment env file for TS_AUTH_KEY
                   (default: ~/.config/tailscale/enroll.env)
  --hostname NAME  node name in the tailnet
  --dir DIR        install/state directory (default: ~/tailscale)
  -h, --help       this help

Env overrides: TS_VERSION, LOGIN_SERVER.
USAGE
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --auth-key) AUTH_KEY="${2:?--auth-key needs a value}"; shift 2 ;;
    --env-file) ENV_FILE="${2:?--env-file needs a value}"; shift 2 ;;
    --hostname) NODE_HOSTNAME="${2:?--hostname needs a value}"; shift 2 ;;
    --dir)      BASE_DIR="${2:?--dir needs a value}"; shift 2 ;;
    -h|--help)  usage; exit 0 ;;
    *)          usage >&2; die "unknown argument: $1" ;;
  esac
done

# --- machine-specific enrollment env file ------------------------------------
# Convention: ~/.config/tailscale/enroll.env (mode 0600), rendered from the
# age-encrypted chezmoi source, containing TS_AUTH_KEY="<token>" (headscale
# 0.29 bare-token preauth keys carry no prefix) and optionally
# TS_LOGIN_SERVER="<url>". CLI --auth-key wins over the file. The file is
# parsed through a strict allowlist of the two known keys and never sourced
# or eval'd, so a tampered file cannot execute code here.
env_file_value() {
  # $1 = variable name; prints the value of the first matching "NAME=..."
  # line with one layer of matching quotes stripped. Executes nothing.
  local line value
  line=$(grep -m1 -E "^[[:space:]]*(export[[:space:]]+)?${1}=" -- "$ENV_FILE" 2>/dev/null) || true
  value=${line#*=}
  case $value in
    \"*\") value=${value:1:${#value}-2} ;;
    \'*\') value=${value:1:${#value}-2} ;;
  esac
  printf '%s' "$value"
}

if [[ -f "$ENV_FILE" ]]; then
  log "loading enrollment env file: $ENV_FILE"
  if [[ -z "$AUTH_KEY" ]]; then
    AUTH_KEY="$(env_file_value TS_AUTH_KEY)"
  fi
  TS_LOGIN_SERVER_FROM_FILE="$(env_file_value TS_LOGIN_SERVER)"
  if [[ -n "$TS_LOGIN_SERVER_FROM_FILE" ]]; then
    LOGIN_SERVER="$TS_LOGIN_SERVER_FROM_FILE"
  fi
fi

# --- prerequisites ----------------------------------------------------------
[[ $(uname -s) == "Linux" ]] || die "Linux only"
command -v systemctl >/dev/null 2>&1 || die "systemd user manager required"
command -v curl >/dev/null 2>&1 || die "curl required"

if systemctl is-active --quiet tailscaled 2>/dev/null; then
  die "a system-scope tailscaled is already active — this script is for rootless-only machines"
fi

case $(uname -m) in
  x86_64)        TS_ARCH="amd64" ;;
  aarch64|arm64) TS_ARCH="arm64" ;;
  *)             die "unsupported architecture: $(uname -m)" ;;
esac

TS_BIN="$BASE_DIR/tailscaled"
TS_CLIENT="$BASE_DIR/tailscale"
TS_STATE="$BASE_DIR/tailscaled.state"
TS_SOCK="$BASE_DIR/tailscaled.sock"
TS_LOG="$BASE_DIR/tailscaled.log"
TS_CLI=("$TS_CLIENT" "--socket=$TS_SOCK")

mkdir -p "$BASE_DIR"

# --- binaries (pinned version) ----------------------------------------------
current_version() { "$TS_BIN" --version 2>/dev/null | grep -oE '[0-9]+\.[0-9]+\.[0-9]+' | head -1 || true; }

if [[ -x "$TS_BIN" && "$(current_version)" == "$TS_VERSION" ]]; then
  log "tailscaled $TS_VERSION already present — skipping download"
else
  tgz="tailscale_${TS_VERSION}_${TS_ARCH}.tgz"
  tmp="$(mktemp -d)"
  # shellcheck disable=SC2064
  trap "rm -rf '$tmp'" EXIT
  log "downloading $tgz"
  curl -fsSL "https://pkgs.tailscale.com/stable/$tgz" -o "$tmp/$tgz"
  tar -xzf "$tmp/$tgz" -C "$tmp"
  install -m 0755 "$tmp/tailscale_${TS_VERSION}_${TS_ARCH}/tailscaled" "$TS_BIN"
  install -m 0755 "$tmp/tailscale_${TS_VERSION}_${TS_ARCH}/tailscale" "$TS_CLIENT"
  log "installed tailscale $TS_VERSION ($TS_ARCH) into $BASE_DIR"
fi

# --- stop stale daemons from earlier (nohup) runs ----------------------------
if pgrep -f "$TS_BIN" >/dev/null 2>&1; then
  log "stopping stale tailscaled process(es) from $BASE_DIR"
  pkill -f "$TS_BIN" || true
  sleep 1
fi

# --- user systemd unit -------------------------------------------------------
log "writing $UNIT_PATH"
mkdir -p "$(dirname "$UNIT_PATH")"
# Capture the current unit so we only restart when its content actually
# changes — `enable --now` does not restart an already-running daemon.
prev_unit=""
[[ -f "$UNIT_PATH" ]] && prev_unit="$(cat "$UNIT_PATH")"
cat > "$UNIT_PATH" <<EOF
# Generated by tailscale-rootless-setup.sh (chezmoi source:
# dot_local/bin/executable_tailscale-rootless-setup.sh). Re-run that
# script to update; do not edit by hand.
# Rootless userspace-networking node for $LOGIN_SERVER

[Unit]
Description=Tailscale node (rootless, userspace networking)
Documentation=https://tailscale.com/kb/1284/rootless

[Service]
Type=exec
# Userspace mode has no TUN, so there is no kernel route to 100.64.0.0/10.
# The SOCKS5 + HTTP proxies below are how local apps reach other tailnet
# IPs, e.g. ALL_PROXY=socks5://localhost:1055/ curl http://100.64.0.1:8081/
ExecStart=$TS_BIN --tun=userspace-networking --state=$TS_STATE --socket=$TS_SOCK --socks5-server=localhost:1055 --outbound-http-proxy-listen=localhost:1055
Restart=on-failure
RestartSec=5s
NoNewPrivileges=true
PrivateTmp=true
StandardOutput=append:$TS_LOG
StandardError=append:$TS_LOG

[Install]
WantedBy=default.target
EOF

systemctl --user daemon-reload
if [[ -n "$prev_unit" && "$prev_unit" != "$(cat "$UNIT_PATH")" ]] \
   && systemctl --user is-active --quiet tailscaled.service; then
  log "unit content changed — restarting tailscaled to apply new flags"
  systemctl --user restart tailscaled.service
else
  systemctl --user enable --now tailscaled.service
fi
log "unit tailscaled.service enabled and started"

# --- linger: user manager (and this unit) at boot, no login needed -----------
if ! loginctl show-user "$(id -un)" -p Linger 2>/dev/null | grep -q '^Linger=yes'; then
  log "enabling linger for $(id -un) (boot-time start without login)"
  loginctl enable-linger "$(id -un)" \
    || log "WARNING: could not enable linger; unit only runs while a session is open"
fi

# --- wait for the daemon, then enroll ----------------------------------------
# Two traps this section has to avoid (both hit on 2026-12-28, flowerpower):
#   * `tailscale status` exits non-zero while logged out, so it cannot double
#     as a liveness probe — `status --json` answers in every backend state.
#   * tailscaled creates the state file on first daemon start, long before any
#     login — so its existence proves nothing about enrollment. BackendState
#     is the only reliable signal.
backend_state() {
  # Prints the daemon's BackendState (e.g. NeedsLogin, Running), or empty when
  # the socket is not answering yet. Never fails (set -e safe).
  local json
  json="$("${TS_CLI[@]}" status --json 2>/dev/null || true)"
  printf '%s' "$json" |
    sed -nE 's/.*"BackendState": *"([^"]+)".*/\1/p' | head -1
}

state=""
for _ in $(seq 1 15); do
  state="$(backend_state)"
  [[ -n "$state" ]] && break
  sleep 1
done
[[ -n "$state" ]] ||
  die "tailscaled did not come up — check: journalctl --user -u tailscaled, or $TS_LOG"

up_args=(up --login-server="$LOGIN_SERVER")
if [[ -n "$NODE_HOSTNAME" ]]; then
  up_args+=(--hostname "$NODE_HOSTNAME")
fi

case "$state" in
  Running|Starting)
    log "BackendState=$state — node already enrolled; daemon reconnects on its own"
    ;;
  *)
    if [[ -n "$AUTH_KEY" ]]; then
      log "enrolling with preauth key (unattended) [BackendState=$state]"
      "${TS_CLI[@]}" "${up_args[@]}" --auth-key "$AUTH_KEY"
    else
      log "interactive enrollment: a login URL will be printed below."
      log "open it in a browser to authorize this node; the script waits."
      "${TS_CLI[@]}" "${up_args[@]}"
    fi
    ;;
esac

log "done. node status:"
"${TS_CLI[@]}" status || true
log "socket: $TS_SOCK"
log "logs:   journalctl --user -u tailscaled  (also appended to $TS_LOG)"