// Route tailnet traffic through the rootless tailscaled SOCKS5 proxy.
//
// This box runs tailscaled with --tun=userspace-networking (see
// ~/.config/systemd/user/tailscaled.service): no TUN device, so there is
// no system route to 100.64.0.0/10 and no system DNS for the tailnet's
// MagicDNS domain (spore.tailnet, headscale @ spore.esserjan.de). The
// only way in is the SOCKS5 server on localhost:1055.
//
// Everything else stays DIRECT on purpose: this node has no exit node,
// so the proxy cannot reach the public internet.
function FindProxyForURL(url, host) {
  var TAILNET_PROXY = "SOCKS5 127.0.0.1:1055";
  if (host === "spore.tailnet" || dnsDomainIs(host, ".spore.tailnet")) {
    return TAILNET_PROXY;
  }
  if (isInNet(host, "100.64.0.0", "255.192.0.0")) {
    return TAILNET_PROXY;
  }
  return "DIRECT";
}