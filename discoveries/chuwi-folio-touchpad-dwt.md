# Chuwi folio touchpad ghost clicks — libinput DWT quirk (UBook XPro)

**Status: fixed + verified 2026-12-31** — commit `0aa2743` in
`janesser/xmonad.hs`. Host: flowerpower (chuwi_ubook_xpro).

## Symptom

Typing on the detached folio keyboard caused cursor jumps, accidental clicks,
and a "tap-slip-line" while typing: palm/finger contact on the touchpad
produced pointer motion and tap-to-click, and nothing suppressed it. The
first attempt — silencing the folio's mouse-mirror node via a mango
`device_rule` — alone was not enough ("tried, i wouldn't say we are any
better").

## Root cause

- The folio is a USB composite `1c4f:0086`: keyboard + legacy
  relative-pointer mouse mirror (`ID_INPUT_MOUSE=1`) + the real multitouch
  touchpad, each with its own evdev node.
- udev's `65-integration.rules` tags **every** USB interface
  `ID_INTEGRATION=external`.
- libinput's `tp_init_dwt()` refuses to register disable-while-typing for
  external touchpads unless `tp_is_tpkb_combo_below()` passes (a
  keyboard+touchpad combo registered with `AttrTPKComboLayout=below`). The
  folio never passes → `dwt_enabled=false` → `tp_keyboard_event()` returns on
  every keypress → nothing is suppressed.
- mangowm applies DWT correctly *when available* (`pointer.c`) — the gate is
  entirely in libinput.
- Separately, the mouse-mirror node is a second ghost-event source that DWT
  and every mangowm trackpad setting (`disable_while_typing`,
  `disable_trackpad`, …) do **not** guard — they only guard the touchpad node.

## Fix (commit `0aa2743`)

1. `usr/share/libinput/99-chuwi-folio.quirks` — matches the touchpad node
   (`MatchUdevType=touchpad`, `MatchBus=usb`, `MatchVendor=0x1C4F`,
   `MatchProduct=0x0086`) and sets `AttrTPKComboLayout=below`. Same approach
   libinput ships for the Surface Pro Flex Keyboard; `50-system-lenovo.quirks`
   documents it as the preferred alternative to keyboard-internal tagging
   (which affects lid-switch state). Effect: DWT gets registered — pairing
   with the same-VID:PID folio keyboard via `tp_want_dwt` — plus edge palm
   detection.
2. `.chezmoiscripts/run_onchange_libinput_chuwi.sh.tmpl` — deploys the quirk
   to `/usr/share/libinput/` (0644 root:root) with the embedded-SHA256
   change filter, modeled on `run_onchange_xkb_chuwi.sh.tmpl`.
3. `dot_config/mango/cfg/rules.conf` — keeps the mirror-silencing rule
   `device_rule = name:HS-CH12U-PTP-01-04-2C USB KeyBoard Mouse,send_events_mode:1`.

## Gotchas

- **Quirk hex syntax**: `MatchVendor`/`MatchProduct` require the `0x` prefix
  and only `[0-9A-F]` digits. Lowercase (`1c4f`) fails `parse_hex` and
  silently rejects the **entire** file ("Failed to load the device quirks").
- **Load time**: quirks are parsed once per libinput context (at seat
  assignment) — changes need a compositor restart / re-login, not a hotplug.
- **Pre-deploy validation** without `/dev/input` access: build a
  `libinput_udev` context with an `open_restricted` callback that refuses all
  opens, point `LIBINPUT_QUIRKS_DIR` at the test dir, install a stderr log
  handler, and watch for parse errors (the `quirktest.c` pattern from this
  session; always run a deliberately-broken control file to prove the test
  can fail).
- **DWT arming caveat**: `tp_keyboard_event` only arms DWT when no pointer
  motion was active (>500ms/>20mm, `tp_pointer_motion_is_active`). If
  suppression ever underperforms, the fallbacks are the per-device
  `device_rule disable_while_typing` or disabling tap-to-click.

## Verification

Timestamped `mmsg watch all-devices` captures while the user reproduced the
tap-slip-while-typing: before the fix, 924 trackpad events over 47s with 298
interleaved key events and zero suppression (the touchpad node was the sole
source). After re-login with the quirk deployed, touchpad events during
typing dropped sharply — user confirmed: "test passed. the quirk is awesome!"

## Shared-memory re-issue (TODO)

Shared memory is disabled on flowerpower: `~/.config/opencode-mnene/hub-client.json`
does not exist — this needs a **fresh enrollment**, not just the
`hub_url`+`proxy_url` migration AGENTS.md describes, and the referenced steps
doc `discoveries/ai-server/mnene-hub-client-bridge.md` is absent from this
repo (never committed). Prereqs that ARE in place: tailscaled runs with its
HTTP/SOCKS5 proxy on `localhost:1055`. Once enrolled, re-issue these two
entries via pi-hermes-memory (scope `memory`, project null/chezmoi):

1. *fix fact* — "Chuwi UBook XPro folio touchpad ghost-click fix (verified
   2026-12-31, commit 0aa2743): root cause — libinput tp_init_dwt() skips DWT
   for external touchpads unless a keyboard+touchpad combo below is detected;
   the folio USB composite 1c4f:0086 is tagged ID_INTEGRATION=external on
   every interface, so DWT was never registered. Fix — libinput quirk
   AttrTPKComboLayout=below on the touchpad node (usr/share/libinput/
   99-chuwi-folio.quirks, deployed by run_onchange_libinput_chuwi.sh.tmpl),
   enabling DWT + edge palm detection; rules.conf additionally silences the
   legacy mouse-mirror node (send_events_mode:1). Verified via mmsg watch
   captures." — full text: this document, Symptom/Root cause/Fix sections.

2. *pitfalls* — "libinput quirks gotchas (Chuwi folio DWT fix, 2026-12-31):
   (1) MatchVendor/MatchProduct need 0x + uppercase [0-9A-F] only — lowercase
   fails parse_hex and rejects the whole file; (2) quirks load once per
   libinput context — re-login required, hotplug insufficient; (3) validate
   quirk files pre-deploy via libinput_udev context + refusing
   open_restricted callback + LIBINPUT_QUIRKS_DIR (no /dev/input needed);
   (4) mangowm DWT only guards the touchpad node and arms only without
   recent pointer motion — fallbacks: device_rule disable_while_typing or
   disable tap-to-click."