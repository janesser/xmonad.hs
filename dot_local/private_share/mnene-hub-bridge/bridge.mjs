#!/usr/bin/env node
/**
 * mnene-hub-bridge — local TLS-passthrough bridge to the mnene memory hub.
 *
 * Why this exists (flowerpower, 2026-12-29):
 *   This box runs tailscaled rootless in --tun=userspace-networking mode (no
 *   TUN, no kernel route into the tailnet). The only way out is the
 *   SOCKS5/HTTP proxy on localhost:1055 (see tailscale-rootless-setup.sh).
 *   The opencode-mnene plugin's HubClient uses node:https directly — no
 *   proxy support — and the tailnet FQDN does not resolve here either.
 *
 *   The bridge listens on 127.0.0.1:18083 and tunnels every connection via
 *   HTTP CONNECT through localhost:1055 to cyberkleiber.spore.tailnet:8083.
 *   TLS stays end-to-end (passthrough): the plugin still verifies the hub's
 *   cert against the CA pinned in its enrollment file. That works on
 *   loopback because the hub cert's SANs include DNS:localhost / IP 127.0.0.1.
 *
 *   => the enrollment file on this box must use
 *      hub_url = https://localhost:18083
 *      (~/.config/opencode-mnene/hub-client.json — local-only secret,
 *      deliberately NOT chezmoi-managed; mode 0600).
 *
 * Unit: ~/.config/systemd/user/mnene-hub-bridge.service
 * (mnemonic: hub port 8083 + 10000 = local bridge port 18083).
 */

import net from 'node:net';
import http from 'node:http';

const LISTEN_PORT = Number(process.env.MNENE_BRIDGE_PORT ?? 18083);
const PROXY_HOST = process.env.MNENE_BRIDGE_PROXY_HOST ?? '127.0.0.1';
const PROXY_PORT = Number(process.env.MNENE_BRIDGE_PROXY_PORT ?? 1055);
const TARGET_HOST = process.env.MNENE_BRIDGE_TARGET_HOST ?? 'cyberkleiber.spore.tailnet';
const TARGET_PORT = Number(process.env.MNENE_BRIDGE_TARGET_PORT ?? 8083);

net.createServer((sock) => {
  const req = http.request({
    host: PROXY_HOST,
    port: PROXY_PORT,
    method: 'CONNECT',
    path: `${TARGET_HOST}:${TARGET_PORT}`,
    agent: false,
  });
  req.once('connect', (res, socket) => {
    if (res.statusCode !== 200) {
      sock.destroy();
      return;
    }
    // Tear both ends down together — a dead upstream must not leave the
    // plugin's keep-alive sockets hanging.
    sock.on('error', () => sock.destroy());
    socket.on('error', () => sock.destroy());
    sock.on('close', () => socket.destroy());
    socket.on('close', () => sock.destroy());
    sock.pipe(socket);
    socket.pipe(sock);
  });
  req.once('error', () => sock.destroy());
  req.end();
})
  .on('error', (err) => {
    console.error(`mnene-hub-bridge: listen failed: ${String(err)}`);
    process.exit(1);
  })
  .listen(LISTEN_PORT, '127.0.0.1', () => {
    console.log(
      `mnene-hub-bridge: 127.0.0.1:${LISTEN_PORT} -> ${TARGET_HOST}:${TARGET_PORT} via proxy ${PROXY_HOST}:${PROXY_PORT}`,
    );
  });