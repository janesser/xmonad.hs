#!/bin/bash
# reboot-mesh-repeater.sh — reboot one of the FRITZ!Repeater 3000 AX mesh units.
# Usage: reboot-mesh-repeater.sh <dg-mesh|sz-mesh|wz-mesh>
# Credentials are read from ~/.netrc (never stored here).
set -euo pipefail

declare -A MESH_REPEATERS=(
    [dg-mesh]=192.168.178.95
    [sz-mesh]=192.168.178.117
    [wz-mesh]=192.168.178.119
)

alias="${1:?usage: reboot-mesh-repeater.sh <dg-mesh|sz-mesh|wz-mesh>}"
if [ -z "${MESH_REPEATERS[$alias]+x}" ]; then
    echo "❌ unknown alias '$alias' — known: dg-mesh sz-mesh wz-mesh" >&2
    exit 1
fi

ip="${MESH_REPEATERS[$alias]}"
echo "🔄 rebooting $alias ($ip) via TR-064 …"
exec "$HOME/.local/bin/fbtr64toolbox.sh" reboot --fbip "$ip" --verbose
