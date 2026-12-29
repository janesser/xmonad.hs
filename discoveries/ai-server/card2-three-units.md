# Card 2 (PCIe V100) — three mutually exclusive servers as systemd user units

**Status: active (2026-12-26).** Replaces the Era-1 card2-swap.sh batch flow
(`little-brother-card2-swap.md`). That script, its sudoers `systemd-run`
drop-in, and the old GPU0-evicting `switch-ai-backend.sh` machinery are gone.

> **Note (2026-12-29):** the boot defaults have been swapped — card 1 now boots
> into `strata-card1-qwen4` (:8093, Qwen4 Ultra on the SXM2) and card 2 into
> `sdcpp-card2` (:8070); `llamacpp-card1` and `strata-card2-qwen4` are
> manual-only. The table below is the Era-2 snapshot; see the Era-6 entry for
> the current roster (unit renames included).

Card 2 hosts exactly **one** of three servers at a time, enforced by systemd
`Conflicts=` — starting one stops the others. All three are user units in
`~/.config/systemd/user/` (chezmoi-managed):

| Unit | Server | Port | Boot-enabled |
|---|---|---|---|
| `llamacpp-card2.service` | llama.cpp text backend | 8082 | yes (linger) |
| `strata-card2.service` | Strata (Qwen4-35B-A3B-Ultra) | 8091 | no — manual only |
| `sd-card2.service` | sd.cpp image server | 8070 | no — manual only |

The little brother's `Conflicts=` against the other two comes from a drop-in
(`llamacpp-card2.service.d/conflicts.conf`); the other two units carry
the full pairwise `Conflicts=` themselves. `strata-card2` is oneshot +
`RemainAfterExit`: `runtime start` spawns a background service, `ExecStop`
calls `runtime stop`.

## Port map for the whole box (cyberkleiber)

| Port | What | Note |
|---|---|---|
| 8070 | sd-card2 (card 2) | sd.cpp image server; `0.0.0.0` (LAN); moved from 8085 on 2026-12-26 |
| 8080 | free | strata-card1 moved to 8090 (was loopback-only on 8080) |
| 8081 | llamacpp-card1 (text backend, SXM2 V100, card 0) | inactive since 2026-12-26 — strata-card1 replaced it on the card |
| 8082 | llamacpp-card2 (card 2) | binds `::` — LAN-reachable when active |
| 8083 | mnene-memory-hub (TLS) | occupied — this is why sd-card2 sits on 8070, not 8083 |
| 8084 | free | strata-card2 moved to 8091 |
| 8090 | strata-card1 (Caveling-2-Mini, SXM2 V100, card 0) | `0.0.0.0` (LAN); chezmoi-managed; `Conflicts=llamacpp-card1`, strata wins at boot |
| 8091 | strata-card2 (card 2) | `0.0.0.0`, no API key (LAN); opencode providers: `strata-card1` → :8090, `strata-card2` → :8091 |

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
   (host 0.0.0.0, parallel 3, port 8091) + pointer to the run config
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
strata status  --url http://127.0.0.1:8091
strata monitor --url http://127.0.0.1:8091     # TUI
strata logs --follow --url http://127.0.0.1:8091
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

## V100 build note (sm_70) — resolved

The sm_70 build fix for `engine/src/kernels/cuda/dense_i8_tc.cu` landed
upstream: PR #10678 fixes issue #10693 (merged 2026-12-22, commit
`5b8c2188c` — drops the `STRATA_DENSE_I8_SM80` guard that caused undefined
references below sm_80). The local uncommitted patch was redundant; it was
restored and the checkout fast-forwarded to v0.2.44 (engine 0.1.96) on
2026-12-26. Nothing needs re-applying.

The serving path no longer uses a source build at all: both Strata units run
**downloaded engine components** (`~/.local/share/strata/components/shapes/` —
`inkling2/0.1.83` for card 1, `q4_lite/0.1.94` for card 2; their BUILD.json
arch lists include sm_70). The old `build/` tree (405M, engine 0.1.90) is
stale and unused — a source build is only needed for engine development.

## History

- **Era 1** (2026-10/11): `card2-swap.sh` batch flow + sudoers `systemd-run`
  rule — `little-brother-card2-swap.md`. Retired 2026-12-26; script and sudoers
  drop-in deleted.
- **Era 2** (2026-12-26): the three units above; `switch-ai-backend.sh`
  reworked from a GPU0-evicting batch driver into this switcher; strata joined
  the roster on :8084.
- **Era 3** (2026-12-26): `strata-card1.service` (Caveling-2-Mini SQ-20 custom
  build, :8080) takes card 0 from llama-cuda via `Conflicts=`; the Strata
  checkout fast-forwards dcdffb052 → 464a7bde8 (v0.2.44, engine 0.1.96) and
  card 1 re-launches on the new terminal — model loads in ~75 s, ~49 tok/s
  decode (unchanged), engine component stays inkling2/0.1.83. card 2
  (:8084) never restarted. The sm_70 patch is obsolete (fix upstream, see
  above).
- **Era 4** (2026-12-26): port standardisation + LAN-wide bind. strata-card1
  moved 8080 → :8090 and strata-card2 8084 → :8091 (both via `strata profile
  set`; the card-1 unit also pins `--port 8090`); sd-card2 moved 8085 → :8070
  and gained `--listen-ip 0.0.0.0` (sd-server defaults to loopback). All
  three now listen on the wildcard address: the strata units were restarted
  and verified (`ss` shows 0.0.0.0:8090/:8091; `curl` via the LAN IP answers
  `/v1/models` on both). opencode.json realigned (`strata-card1` → :8090 with
  `caveling-2-mini`, `strata-card2` → :8091 with `qwen4-ultra`), and the
  opencode.json rebuild logic moved out of `update-hf-cache.sh` into the
  standalone `update-opencode-json.sh`.
- **Era 5** (2026-12-26): unit rename to card-port naming —
  `llama-cuda` → `llamacpp-card1` and `llama-little-brother` →
  `llamacpp-card2` (user-scope unit files + drop-in dir renamed in chezmoi
  and target; old enablement symlinks dropped, new ones enabled). The shared
  launcher `restart-llama-cuda.sh` → `restart-llamacpp.sh`. `Conflicts=`/`After=`
  in strata-card1, strata-card2 and sd-card2 realigned; `switch-ai-backend.sh`,
  `sd-model-setup.sh`, `revise-llama-models-preset.sh` and the run_once deploy
  script updated; opencode.json provider keys `llama-cuda-card1/2` →
  `llamacpp-card1/2`. The historical `etc/systemd/system/llama-*.service`
  system-scope templates were deleted the same day (never applied — `etc` is
  in `.chezmoiignore` — and no longer installed anywhere). The grom metrics
  dashboard was retired in the same sweep (binary, `~/.config/grom/`,
  `llama-metrics-tui.sh`, installer script).
- **Era 6** (2026-12-29): boot-default swap + Qwen4 on card 1. New unit
  `strata-card1-qwen4.service` (:8093 — new port; 8092 was already taken by
  strata-card2-mistral5) runs Qwen4-35B-A3B-Ultra on the SXM2 from profile
  `launch-qwen4-ultra-sxm2`: the card-2 pcie run config with `gpu: 0`,
  `port: 8093`, `Conflicts=` against llamacpp-card1 + strata-card1 (card 1 is
  now a three-way mutex). `sdcpp-card2.service` became the card-2 boot
  default: gained `[Install] WantedBy=default.target` and its stale
  `media-passeport.mount` dependency was fixed to `media-sailor.mount` (the
  fstab entry for passeport is commented out). Enablement flips:
  `llamacpp-card1` + `strata-card2-qwen4` disabled, `strata-card1-qwen4` +
  `sdcpp-card2` enabled — both running servers were left untouched; the new
  card-1 profile is config-validated only until the first reboot (card 1 was
  full at build time). opencode.json: new provider `strata-card1-qwen4`
  (:8093); default model moved `strata-card1/caveling-2-mini` →
  `strata-card1-qwen4/qwen4-ultra`; `update-opencode-json.sh`'s slot map now
  narrows by profile-id substring (`sxm2` vs `pcie`) because both qwen4
  profiles report the same `model_name`.