# Card 2 (PCIe V100) — three mutually exclusive servers as systemd user units

**Status: active (2026-12-26).** Replaces the Era-1 card2-swap.sh batch flow
(`little-brother-card2-swap.md`). That script, its sudoers `systemd-run`
drop-in, and the old GPU0-evicting `switch-ai-backend.sh` machinery are gone.

Card 2 hosts exactly **one** of three servers at a time, enforced by systemd
`Conflicts=` — starting one stops the others. All three are user units in
`~/.config/systemd/user/` (chezmoi-managed):

| Unit | Server | Port | Boot-enabled |
|---|---|---|---|
| `llama-little-brother.service` | llama.cpp text backend | 8082 | yes (linger) |
| `strata-card2.service` | Strata (Qwen4-35B-A3B-Ultra) | 8084 | no — manual only |
| `sd-card2.service` | sd.cpp image server | 8085 | no — manual only |

The little brother's `Conflicts=` against the other two comes from a drop-in
(`llama-little-brother.service.d/conflicts.conf`); the other two units carry
the full pairwise `Conflicts=` themselves. `strata-card2` is oneshot +
`RemainAfterExit`: `runtime start` spawns a background service, `ExecStop`
calls `runtime stop`.

## Port map for the whole box (cyberkleiber)

| Port | What | Note |
|---|---|---|
| 8081 | llama-cuda (27B text, SXM2 V100, card 0) | main backend; card-2 work never touches it |
| 8082 | llama-little-brother (card 2) | |
| 8083 | mnene-memory-hub (TLS) | occupied — this is why sd-card2 sits on 8085, not 8083 |
| 8084 | strata-card2 (card 2) | `0.0.0.0`, no API key (LAN); opencode provider `strata-ultra` |
| 8085 | sd-card2 (card 2) | |

Before adding another server, check the port is free: `ss -tlnp | grep <port>`.

## Switching

`switch-ai-backend.sh` (chezmoi-managed) is a thin unit switcher — fixed probe
URLs per mode, no input-built URLs:

```sh
switch-ai-backend.sh instruct | strata | image   # start unit; Conflicts= stops the rest; waits for readiness
switch-ai-backend.sh status                      # which unit holds card 2
```

**Preemption is the user's call** — an agent must not switch a running server
unasked. Boot starts only the little brother.

## Strata config chain (what strata-card2.service needs)

`strata runtime start --profile launch-qwen4-ultra-pcie` resolves, in order:

1. `~/.config/strata/settings.json` — data dir `/media/sailor/ai-server/strata-data`
2. `~/.config/strata/launch-presets/qwen4-ultra-pcie.json` — the preset
   (own-files mode: `model_path` points into the HF cache snapshot — no
   re-download; vision off; GPU 1)
3. `~/.config/strata/profiles/launch-qwen4-ultra-pcie.json` — overrides
   (host 0.0.0.0, parallel 3, port 8084) + pointer to the run config
4. `~/.local/state/strata/launch/qwen4-ultra-pcie.json` — the resolved run args

All four are chezmoi-managed. Caveat: (4) is runtime-owned — `strata` rewrites
it on re-launch (that is how the MTP/spec settings once drifted without
anyone editing them). When `chezmoi status` shows it modified and the change
is intentional, `chezmoi re-add` it.

Model files come from `/media/sailor/huggingface/hub/models--strata-engine--Qwen4-35B-A3B-Strata/`
— keep `update-hf-cache.sh` current (it tracks the Ultra.strata, PLE-Q4, MTP,
Vision and Loop files).

## Monitoring

```sh
strata status  --url http://127.0.0.1:8084
strata monitor --url http://127.0.0.1:8084     # TUI
strata logs --follow --url http://127.0.0.1:8084
journalctl --user -fu strata-card2.service
```

Engine log: `~/.local/state/strata/launch/qwen4-ultra-pcie.engine.log`.
`strata` on PATH is a chezmoi symlink to `~/projs/Strata/terminal/bin/strata`;
the serve deps live only in `terminal/.venv` — bashrc pins `STRATA_PYTHON` to
that interpreter so the bare command and the service use the same one.

## sd-server API and frontends

The sd-card2 unit pins its models at startup (`--diffusion-model` MOSS-Image-Base,
`--llm`, `--vae`, `--tokenizer`, `--flash-attn off`) because sd-server's catalog
scan rejects symlinked model files ("path escapes model directory").

API surface:

- native async: `POST /sdcpp/v1/img_gen`, `/sdcpp/v1/vid_gen`; poll
  `/sdcpp/v1/jobs/<id>` until `completed`/`failed`
- OpenAI-compatible: `POST /v1/images/generations`, `/v1/images/edits`,
  `GET /v1/models`
- A1111-compatible: `/sdapi/v1/...`

The current binary has **no embedded web UI**: it was built without pnpm, so
`HAVE_INDEX_HTML` is off and `/` returns a plain text line. Options: install
pnpm and rebuild with `SD_SERVER_BUILD_FRONTEND=ON` (Node is present via mise),
or serve a custom page with `--serve-html-path`. Until then, drive it via the
API — see the `sd-cli` agent skill (`~/.agents/skills/sd-cli/SKILL.md`).

## V100 build note (sm_70)

The Strata checkout at `~/projs/Strata` carries an **uncommitted** fix in
`engine/src/kernels/cuda/dense_i8_tc.cu` required to build for the V100
(sm_70). `build/strata` (0.1.90) is built with it. A clean checkout will not
build for this card until that fix is upstream — keep the patch or re-apply it
before building.

## History

- **Era 1** (2026-10/11): `card2-swap.sh` batch flow + sudoers `systemd-run`
  rule — `little-brother-card2-swap.md`. Retired 2026-12-26; script and sudoers
  drop-in deleted.
- **Era 2** (2026-12-26): the three units above; `switch-ai-backend.sh`
  reworked from a GPU0-evicting batch driver into this switcher; strata joined
  the roster on :8084.