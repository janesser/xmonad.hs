#!/bin/bash
# run_once_5_aitools_6mnene_hub_bridge.sh
#
# Enable the mnene memory hub CLIENT bridge on boxes that run the rootless
# tailscale node (userspace networking: no TUN route into the tailnet, the
# hub is only reachable through the localhost:1055 HTTP/SOCKS5 proxy — see
# tailscale-rootless-setup.sh).
#
# The opencode-mnene plugin then talks to https://localhost:18083; the bridge
# tunnels via the proxy to cyberkleiber.spore.tailnet:8083 (TLS passthrough,
# cert SANs cover localhost). Rationale + enrollment steps:
# discoveries/ai-server/mnene-hub-client-bridge.md. Hub-side provisioning is
# run_once_5_aitools_7mnene_memory_hub.sh (cyberkleiber only).
#
# No sudo, no secrets — idempotent enable+start of a user unit.

set -uo pipefail

if [ ! -S "${HOME}/tailscale/tailscaled.sock" ]; then
    echo "mnene-hub-bridge: no rootless tailscaled on this box (${HOME}/tailscale/tailscaled.sock missing) — skipping"
    exit 0
fi

systemctl --user daemon-reload
if systemctl --user enable --now mnene-hub-bridge.service; then
    echo "mnene-hub-bridge: enabled + started"
else
    echo "mnene-hub-bridge: enable/start FAILED" >&2
    exit 1
fi