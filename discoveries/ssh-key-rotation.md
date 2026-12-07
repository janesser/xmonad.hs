---
title: Guided SSH user-key rotation (`update-ssh-keys.sh`)
status: implemented
created: 2026-12-07
updated: 2026-12-07
---

# Guided SSH key rotation

> **One-line problem:** oneshot `ssh-keygen` keys (RSA, mixed ages) across a
> small fleet; rotating them by hand is error-prone — old keys linger in
> `authorized_keys` and the GitHub account. This script does the rotation
> guided, verifying at each gate before any old key is removed.
>
> **Script:** `~/.local/bin/update-ssh-keys.sh` (chezmoi source
> `dot_local/bin/executable_update-ssh-keys.sh`; spec lives in the same repo at
> `discoveries/ssh-key-rotation.md`). **Cleanup notes:**
> `~/.local/state/ssh-renewal/CLEANUP.md`. See the script header for the
> reciprocal link.

## 1. Triggers

Rotation is due when any of:
- active user key type ≠ one of the recommended types (default `ed25519 p-384`;
  `p-384`/`p384` normalized to `ecdsa`), checked against **any** match in the list
- active user key age > 90 days (limit via `MAX_AGE` constant)

Modes: `--check` (report only, exit 1 if due) · `--fleet` (remote status only, no
TTY here — never rotates remote keys) · `--force` (ignore triggers, still guided)
· interactive default.

## 2. Configuration (per-host, not chezmoi-managed)

- `~/.config/ssh-renewal/type` — space-separated key types; **first** is used for
  generation (e.g. `ed25519 p-384` → generate ed25519), conformance passes on any match.
- `~/.config/ssh-renewal/select` — lines like `host cyberkleiber` / `github yes`.
  Hosts come from the first token `host`; GitHub toggled by `github yes`.

Generated private file: `id_<type>` (ed25519 → `id_ed25519`, ecdsa → `id_ecdsa`
with `-b 384`) — never `id_rsa` for the recommended type.

## 3. Flow (interactive default)

1. Detect active key (fall back to newest usable private key if the expected file is missing).
2. Confirm (guided, defaults No).
3. Generate new key into a temp path with passphrase (`/dev/tty` required — no silent generation).
4. On success only: unload retired key from ssh-agent (`ssh-add -d`, quiet, best-effort),
   archive old pair to `~/.ssh/attic/old_<ts>[.pub]`, move temp → target name.
5. Open new key in ssh-agent (`ssh-add`, one passphrase prompt) + verify it appears in
   `ssh-add -l`; if either fails, abort before propagation/GitHub/decommission.
6. Propagate per selected host: dedupe against remote `authorized_keys` first (no double appends),
   then `ssh-copy-id`, then verify via default identity BatchMode ssh (new key in agent, no TTY needed).
7. GitHub (if selected + authed): fingerprint dedupe → add account key; never remove anything here.
8. Decommission old key by exact fingerprint match only — authorized_keys lines on verified hosts and matching account keys (fingerprint computed locally from the key, since the API returns no `fingerprint` field).
9. Report summary; write one line per completed host to state file
   (`~/.local/state/ssh-renewal/state`).

## 4. Safety rules

- Back up before touching: old pair archived to attic, never deleted automatically.
- Verify new key everywhere before removing anything; removal is fingerprint-matched only.
- Never delete keys automatically — user confirms at every destructive step (guided defaults No).
- Propagation requires a TTY (generation + ssh-add); non-interactive runs must use `--check`/`--fleet` or abort cleanly.
- Per-host selective criteria: hosts come from `select`, not global scans; remote fleet keys are never renewed by a run on another host.
- No passphrase ever written to disk/files/args — only read at generation via `/dev/tty`.

## 5. Non-goals / known gaps

- GitHub deploy keys (per repo) are NOT handled — check repo settings manually.
- Other machines' own user keys need their own interactive run of this script on that host.
- P-384/composite-default OpenSSH behavior changes by stable release; default stays `ed25519` (stable fleet, OpenSSH 10.x). Revisit when stable defaults change.
- Old RSA key on disk is not deleted automatically — archive and leave it.
