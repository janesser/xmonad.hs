#!/bin/bash
# run_9_update_strata.sh — keep the Strata engine + Control components current
# on every `cz apply`; cheap when nothing changed (one signed-feed check).
#
# Why this is more than `strata update --yes` (the naive first version): when
# an engine is serving, the updater stops it and starts it again itself — and
# a start from a terminal or a plain script is an *orphan* process: it misses
# the systemd user unit's environment (STRATA_ALLOWED_HOSTS et al). Without
# that env the server's DNS-rebinding guard 403s every tailnet request.
# Learned the hard way 2026-12-31: `strata update` orphaned :8093 and the
# tailnet hostname was refused until the unit was restarted by hand.
#
# Correct procedure: stop the card units first (their ExecStop drains), run
# the update with nothing serving (no orphan restart is then possible), and
# start the same units back. The units carry the environment and their own
# FQDN-Host health gate, so a successful `systemctl start` proves the server
# came back whole.

set -uo pipefail

# SAFEGUARD: strata-only script. On boxes without Strata there is nothing to
# update, so skip silently instead of failing the whole `cz apply`.
command -v strata >/dev/null || exit 0

log_info() { echo "[INFO] $*"; }
log_ok()   { echo "[OK]   $*"; }
log_warn() { echo "[WARN] $*"; }
log_error(){ echo "[ERROR] $*"; }

SYSTEMCTL="systemctl --user"

# --- 1. What would change? (read-only; a feed hiccup must not fail the apply)
if ! check=$(strata update --check --json 2>/dev/null); then
    log_warn "strata update --check failed (offline?); skipping this apply"
    exit 0
fi

pend_out=$(printf '%s' "$check" | python3 -c '
import json, sys
d = json.load(sys.stdin)
rows = [("engine", d.get("engine") or {}), ("control", d.get("control") or {})]
rows += [(s.get("shape") or s.get("component") or "?", s) for s in d.get("shape_engines") or []]
pend = []
for name, r in rows:
    if r.get("status") in ("available", "install"):
        off = r.get("offered")
        ver = off.get("version") if isinstance(off, dict) else off
        pend.append(name + ": " + str(r.get("installed") or "-") + " -> " + str(ver or "?"))
print(len(pend))
print("\n".join(pend))
' 2>/dev/null) || { log_warn "could not parse the update check; skipping"; exit 0; }

mapfile -t pend_lines <<< "$pend_out"
pending=${pend_lines[0]:-0}
if [ "$pending" -eq 0 ]; then
    log_ok "strata components already current"
    exit 0
fi
log_info "updates pending:"
for line in "${pend_lines[@]:1}"; do log_info "  $line"; done

# --- 2. Stop the active card units so the update cannot orphan a server.
mapfile -t all_units < <($SYSTEMCTL list-unit-files --no-legend --type=service 'strata-card*.service' 2>/dev/null | awk '{print $1}')
stopped=()
for u in "${all_units[@]}"; do
    $SYSTEMCTL is-active --quiet "$u" && stopped+=("$u")
done

if [ ${#stopped[@]} -gt 0 ]; then
    log_info "stopping ${stopped[*]} (drain) before updating"
    for u in "${stopped[@]}"; do
        if ! $SYSTEMCTL stop "$u"; then
            log_error "could not stop $u — aborting before the update"
            exit 1
        fi
    done
else
    log_warn "no strata card unit is active"
    served=$(printf '%s' "$check" | python3 -c 'import json,sys; print(", ".join(p.get("profile","?") for p in json.load(sys.stdin).get("serving") or []))' 2>/dev/null)
    [ -n "$served" ] && log_warn "serving profile(s) [$served] with no unit behind them — hand-started? the update may wait and then refuse"
fi

# --- 3. Update. Nothing is serving now, so the updater cannot spawn an
# orphan; if it still fails, put the units back before giving up.
if ! strata update --yes; then
    log_error "strata update failed"
    for u in "${stopped[@]}"; do
        $SYSTEMCTL start "$u" || log_error "could not restart $u after the failed update"
    done
    exit 1
fi
log_ok "strata update applied"

# --- 4. Start the same units back. `systemctl start` blocks until each
# unit's ExecStartPost FQDN-Host health gate passes, so a clean return here
# means the servers are up with their full environment.
for u in "${stopped[@]}"; do
    if ! $SYSTEMCTL start "$u"; then
        log_error "$u did not come back healthy — check: journalctl --user -u $u"
        exit 1
    fi
done
[ ${#stopped[@]} -gt 0 ] && log_ok "units restarted: ${stopped[*]}"

log_ok "strata is current"