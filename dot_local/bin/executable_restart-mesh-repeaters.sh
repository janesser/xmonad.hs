#!/bin/bash
# restart-mesh-repeaters.sh — reboot all three FRITZ!Repeater 3000 AX mesh units,
# staggered by GAP seconds so the network drops one unit at a time.
#
# Calls the per-alias wrapper (credentials stay in ~/.netrc, never stored here):
#   reboot-mesh-repeater.sh <dg-mesh|sz-mesh|wz-mesh>
#
# A failure of one unit is logged and does NOT stop the remaining units —
# a nightly run must always try all three.
set -uo pipefail

GAP="${GAP:-90}"
ALIASES=(dg-mesh sz-mesh wz-mesh)

for i in "${!ALIASES[@]}"; do
    alias="${ALIASES[$i]}"
    [ "$i" -gt 0 ] && sleep "$GAP"
    echo "🔄 rebooting $alias …"
    if ! "$HOME/.local/bin/reboot-mesh-repeater.sh" "$alias"; then
        echo "⚠️  reboot of $alias failed — continuing with the remaining units" >&2
    fi
done
echo "✅ mesh repeaters processed"
