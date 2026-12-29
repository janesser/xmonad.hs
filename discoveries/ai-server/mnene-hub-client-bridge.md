# mnene memory hub — client-side bridge (flowerpower)

**Date:** 2026-12-29 · **Box:** flowerpower (rootless tailscale client) ·
**Hub:** cyberkleiber :8083 (`mnene-memory-hub.service`, cyberkleiber only)

## Problem

The `opencode-mnene` plugin reported `SHARED MEMORY DISABLED — no hub client
configured` on flowerpower even though the hub was up. Two independent gaps:

1. **No enrollment file.** The plugin builds its `HubClient` from
   `~/.config/opencode-mnene/hub-client.json`
   (`{hub_url, machine, ca_cert_pem, token}`), created by the manual enroll
   step on the hub box (`mnene-memory-hub enroll <box>` — see the header of
   `.chezmoiscripts/run_once_5_aitools_7mnene_memory_hub.sh`). The file is a
   local-only secret: **deliberately not chezmoi-managed**, mode 0600.
2. **No route + no proxy support.** flowerpower runs tailscaled rootless in
   `--tun=userspace-networking` mode (see
   `dot_local/bin/executable_tailscale-rootless-setup.sh`): no TUN, no kernel
   route into the tailnet, and the FQDN `cyberkleiber.spore.tailnet` does not
   resolve locally. The only way out is the HTTP/SOCKS5 proxy on
   `localhost:1055`. The plugin's `HubClient` uses `node:https` directly —
   it ignores `ALL_PROXY`/`HTTPS_PROXY` and has no proxy option. The LAN IP
   `192.168.178.59` is also unreachable from this network (different
   subnet, no route).

## Solution — `mnene-hub-bridge`

A tiny TLS-passthrough bridge, all chezmoi-managed:

| Piece | Source path → target |
|---|---|
| bridge script | `dot_local/private_share/mnene-hub-bridge/bridge.mjs` → `~/.local/share/mnene-hub-bridge/bridge.mjs` |
| user unit | `dot_config/systemd/user/mnene-hub-bridge.service` → `~/.config/systemd/user/mnene-hub-bridge.service` |
| enable script | `.chezmoiscripts/run_once_5_aitools_6mnene_hub_bridge.sh` (guarded on `~/tailscale/tailscaled.sock`, no sudo) |

The bridge listens on **127.0.0.1:18083** (mnemonic: hub 8083 + 10000) and
tunnels every connection via `HTTP CONNECT` through `localhost:1055` to
`cyberkleiber.spore.tailnet:8083`. TLS stays end-to-end — the plugin still
verifies the hub cert against the CA pinned in the enrollment file. That
works on loopback because **the hub cert's SANs include `DNS:localhost` and
`IP:127.0.0.1`** (issuer `CN=mnene-memory-hub-CA`).

⇒ On this box the enrollment file must use **`hub_url = https://localhost:18083`**
(not the tailnet FQDN — that name does not resolve here, and the plugin has
no proxy support to fix it).

Verified 2026-12-29: `curl -sk https://localhost:18083/healthz` → `{"status":"ok"}`
(200); auth-protected route → 401 without token, as expected.

## Remaining manual step (per box)

Enrollment is a manual step **on the hub box** (the hub is the sole credential
authority; the mesh ACL deliberately blocks :22, so there is no remote path):

1. On cyberkleiber: run the hub's enroll CLI for this box
   (`mnene-memory-hub enroll flowerpower`), it produces the client file
   contents (`hub_url`, `machine`, `ca_cert_pem`, `token`).
2. On flowerpower: write them to `~/.config/opencode-mnene/hub-client.json`
   (dir mode 0700, file 0600), **rewriting `hub_url` to
   `https://localhost:18083`**. Re-enrolling later overwrites the file —
   redo the rewrite.
3. **Restart opencode**: the plugin creates its client once at process start
   (missing/invalid file → silent local mode), so a running server keeps the
   degraded state until restarted. After restart the session-start banner
   should show the live shared profile and `memory_search`/`memory_add` work.

## If it misbehaves

- `systemctl --user status mnene-hub-bridge` + `journalctl --user -u mnene-hub-bridge`
  (bridge dead → plugin degrades to local-only with a banner, never blocks).
- Plugin timeouts are tight by design (probe 500 ms, calls 1000 ms, export
  5 s); the mesh currently rides a headscale relay — if calls time out, check
  `tailscale status` relay latency before blaming the bridge.
- `opencode-mnene` upstream has no proxy support; if rootless tailscale boxes
  should ever talk to the hub without a local bridge, the clean fix is a
  proxy-aware agent in the plugin itself (janesser/opencode-mnene).