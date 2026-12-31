#!/bin/bash

# mnene-hub-bridge — TLS-passthrough bridge for rootless tailscale clients
# (flowerpower: 127.0.0.1:18083 → HTTP CONNECT via the tailscaled proxy
# :1055 → hub :8083). Retired 2026-12-31: both MNENE clients grew a native
# proxy lever (client file `proxy_url` → runtime CONNECT tunneling,
# end-to-end TLS, CA pin intact), so the local bridge is obsolete.
# Idempotent, safe to run on every box at any time.
systemctl --user stop mnene-hub-bridge 2>/dev/null || true
systemctl --user disable mnene-hub-bridge 2>/dev/null || true
rm -f ~/.config/systemd/user/mnene-hub-bridge.service
systemctl --user daemon-reload 2>/dev/null || true
rm -rf ~/.local/share/mnene-hub-bridge

# The enrollment files are deliberately NOT chezmoi-managed (local-only
# secrets, 0600) — never rewrite them here. If one still points at the
# retired bridge port, that box stays in degraded mode until someone
# migrates it (hub_url + proxy_url); make the next step obvious instead.
if grep -qs 'localhost:18083' \
    ~/.config/opencode-mnene/hub-client.json \
    ~/.config/pi-hermes-memory/hub-client.json
then
  echo "mnene-hub-bridge: retired — a client file still points at the bridge port." >&2
  echo "Migrate it: hub_url to a hub-cert SAN name and proxy_url to" >&2
  echo "http://127.0.0.1:1055 (rootless tailscale boxes). Steps:" >&2
  echo "discoveries/ai-server/mnene-hub-client-bridge.md (chezmoi source)." >&2
fi
