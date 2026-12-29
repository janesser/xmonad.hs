#!/usr/bin/env bash
# headscale.sh — tailscale CLI wrapper for the rootless fleet node.
#
# Without --socket, a rootless tailscale CLI silently talks to Tailscale SaaS
# instead of the local rootless daemon. Route every invocation through the
# rootless socket when it exists; fall back to the default (system) daemon
# otherwise. Deployed on flowerpower only (see .chezmoiignore).
set -euo pipefail

SOCK="$HOME/tailscale/tailscaled.sock"

if [ -S "$SOCK" ]; then
  exec tailscale --socket="$SOCK" "$@"
fi
exec tailscale "$@"