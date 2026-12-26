#!/usr/bin/env bash
# switch-ai-backend.sh — which of the three card-2 servers holds the PCIe V100.
#
# Card 2 hosts exactly one of: llama-little-brother (llama.cpp text, :8082),
# sd-card2 (sd.cpp image server, :8085), strata-card2 (Strata/Qwen4 Ultra, :8084).
# All three are user units with Conflicts= between them, so starting one stops the others.
# Manual start only — boot starts llama-little-brother; preempting a running server is
# always the caller's choice (never do it silently from an agent).
#
#   instruct | strata | image | status
#
# Run WITHOUT leading sudo: user units route through the session bus itself.
set -uo pipefail

export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/1000}"
export DBUS_SESSION_BUS_ADDRESS="${DBUS_SESSION_BUS_ADDRESS:-unix:path=/run/user/1000/bus}"

USER_UNIT_DIR="$HOME/.config/systemd/user"
for u in llama-little-brother strata-card2 sd-card2; do
    [ -f "$USER_UNIT_DIR/$u.service" ] || { echo "switch: missing unit $USER_UNIT_DIR/$u.service — card 2 not set up?" >&2; exit 1; }
done

# Fixed URLs, never built from input — the ports are the units' own constants.
probe() {
    local i
    case "$MODE" in
        instruct) for i in $(seq 1 60); do curl -fsS http://127.0.0.1:8082/v1/models >/dev/null 2>&1 && return 0; sleep 2; done ;;
        strata)   for i in $(seq 1 60); do curl -fsS http://127.0.0.1:8084/v1/models >/dev/null 2>&1 && return 0; sleep 2; done ;;
        image)    for i in $(seq 1 60); do curl -fsS http://127.0.0.1:8085/sdcpp/v1/capabilities >/dev/null 2>&1 && return 0; sleep 2; done ;;
    esac
    return 1
}

status_units() {
    local u st
    for u in llama-little-brother strata-card2 sd-card2; do
        st="$(systemctl --user is-active "$u" 2>/dev/null)"; st="${st:-unknown}"
        printf "%-22s %s\n" "$u" "$st"
    done
}

case "${1:-status}" in
  instruct|strata|image)
    MODE="$1"; shift
    case "$MODE" in
      instruct) UNIT=llama-little-brother ;;
      strata)   UNIT=strata-card2 ;;
      image)    UNIT=sd-card2 ;;
    esac
    echo "== switching card 2 to $MODE ($UNIT) =="
    systemctl --user start "$UNIT" || { echo "switch: could not start $UNIT (see journalctl --user -xeu $UNIT)" >&2; exit 1; }
    if probe; then
        echo "switch: $UNIT healthy."
        [ "$MODE" = image ] && echo "switch: submit jobs: POST http://127.0.0.1:8085/sdcpp/v1/img_gen (see sd-cli skill)"
    else
        echo "switch: $UNIT did not answer — check journalctl --user -xeu $UNIT" >&2; exit 1
    fi
    ;;
  status|*)
    status_units
    ;;
esac
