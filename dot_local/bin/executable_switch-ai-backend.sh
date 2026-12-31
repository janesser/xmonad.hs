#!/usr/bin/env bash
# switch-ai-backend.sh — which of the four card-2 servers holds the PCIe V100.
#
# Card 2 hosts exactly one of:
#   llamacpp-card2          llama.cpp text backend                (:8082)
#   strata-card2-qwen4      Strata / Qwen4 Ultra                  (:8091)
#   strata-card2-mistral5   Strata / Mistral 5 Nano (NemoChonk)   (:8092)
#   sdcpp-card2             sd.cpp image server                   (:8070)
# All four are user units with Conflicts= between them, so starting one stops the
# others. Boot default on card 2 is sdcpp-card2 (boot-enabled since 2026-12-29;
# strata-card2-qwen4 went manual-only the same day); all four are still
# manual-switchable here and preempting a running server is always the
# caller's choice (never do it silently from an agent).
#
#   llamacpp | qwen4 | mistral5 | sdcpp | status
#
# Full unit names (llamacpp-card2, strata-card2-qwen4, strata-card2-mistral5,
# sdcpp-card2) also work as arguments. Legacy aliases: instruct -> llamacpp,
# strata -> qwen4, image -> sdcpp (kept for sd-model-setup.sh and old notes).
#
# Run WITHOUT leading sudo: user units route through the session bus itself.
set -uo pipefail

export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/1000}"
export DBUS_SESSION_BUS_ADDRESS="${DBUS_SESSION_BUS_ADDRESS:-unix:path=/run/user/1000/bus}"

USER_UNIT_DIR="$HOME/.config/systemd/user"
UNITS=(llamacpp-card2 strata-card2-qwen4 strata-card2-mistral5 sdcpp-card2)
for u in "${UNITS[@]}"; do
    [ -f "$USER_UNIT_DIR/$u.service" ] || { echo "switch: missing unit $USER_UNIT_DIR/$u.service — card 2 not set up?" >&2; exit 1; }
done

# Fixed mode -> unit mapping, never built from input.
mode_unit() {
    case "$1" in
        llamacpp|instruct|llamacpp-card2)      echo llamacpp-card2 ;;
        qwen4|strata|strata-card2-qwen4)       echo strata-card2-qwen4 ;;
        mistral5|strata-card2-mistral5)        echo strata-card2-mistral5 ;;
        sdcpp|image|sdcpp-card2)               echo sdcpp-card2 ;;
        *) return 1 ;;
    esac
}

# Fixed URLs, never built from input — the ports are the units' own constants.
# NemoChonk takes ~13 min to load (measured 760 s), so it gets the longest probe.
probe() {
    local i
    case "$1" in
        llamacpp-card2)         for i in $(seq 1 60);   do curl -fsS http://127.0.0.1:8082/v1/models >/dev/null 2>&1 && return 0; sleep 2; done ;;
        strata-card2-qwen4)     for i in $(seq 1 60);   do curl -fsS http://127.0.0.1:8091/v1/models >/dev/null 2>&1 && return 0; sleep 2; done ;;
        strata-card2-mistral5)  for i in $(seq 1 170);  do curl -fsS http://127.0.0.1:8092/v1/models >/dev/null 2>&1 && return 0; sleep 5; done ;;
        sdcpp-card2)            for i in $(seq 1 60);   do curl -fsS http://127.0.0.1:8070/sdcpp/v1/capabilities >/dev/null 2>&1 && return 0; sleep 2; done ;;
    esac
    return 1
}

status_units() {
    local u st
    for u in "${UNITS[@]}"; do
        st="$(systemctl --user is-active "$u" 2>/dev/null)"; st="${st:-unknown}"
        printf "%-26s %s\n" "$u" "$st"
    done
}

case "${1:-status}" in
  status)
    status_units
    ;;
  *)
    UNIT="$(mode_unit "$1")" || { echo "switch: unknown option '$1' — use: llamacpp | qwen4 | mistral5 | sdcpp | status" >&2; exit 1; }
    echo "== switching card 2 to $1 ($UNIT) =="
    systemctl --user start "$UNIT" || { echo "switch: could not start $UNIT (see journalctl --user -xeu $UNIT)" >&2; exit 1; }
    if probe "$UNIT"; then
        echo "switch: $UNIT healthy."
        if [ "$UNIT" = sdcpp-card2 ]; then echo "switch: submit jobs: POST http://127.0.0.1:8070/sdcpp/v1/img_gen (see image-gen skill)"; fi
    else
        echo "switch: $UNIT did not answer — check journalctl --user -xeu $UNIT" >&2; exit 1
    fi
    ;;
esac