---
name: sd-cli
description: Run stable-diffusion.cpp (sd-cli) to generate images on the PCIe V100 — flux3 / ernie-image / moss-image with GGUF diffusion models + abliterated text encoders. Use when asked to generate or redesign an image from a prompt, wire up GGUF model paths, check which files are cached, or run a batch of prompts via the sd-card2 server. Triggers on 'sd-cli', 'sd.cpp', 'flux3', 'ernie-image', 'moss-image', 'abliterated text encoder', 'generate an image', 'image gen', 'DGL script'.
license: UNKNOWN
---

# sd-cli — local GGUF image generation workflow

Runs flux3 / ernie / moss via sd.cpp on the PCIe V100 (card 2). Models come
from the HF cache (`/media/sailor/huggingface/hub`), never copied into the
project tree — the local drive is nearly full.

## Card 2: three servers, mutually exclusive

Card 2 (PCIe V100) hosts **one** of these at a time, managed by systemd user
units with `Conflicts=` between them:

| Unit | Server | Port | Boot-enabled |
|---|---|---|---|
| `llamacpp-card2.service` | llama.cpp text backend (the always-up second backend) | 8082 | **yes** |
| `sd-card2.service` | sd.cpp server | 8070 | no — manual only |
| `strata-card2.service` | Strata (Qwen4 Ultra) on card 2 | 8091 | no — manual only |

**Always check state before sending batches:**

```bash
switch-ai-backend.sh status                       # or: systemctl --user status llamacpp-card2 sd-card2 strata-card2 --no-pager
```

Switching (preemption is the user's call, never the agent's):

```bash
switch-ai-backend.sh instruct | strata | image   # stops the other unit(s) via Conflicts= and waits for readiness
switch-ai-backend.sh status                      # who holds card 2 now
```

- `sd-card2` active → submit jobs to the server API (see below).
- Any other unit active → **stop**, report that card 2 is occupied by it, and ask the user which way they want to go (preempting a running strata/llama backend is the user's call, never the agent's). Only start `sd-card2` if the user asks for it:
  ```bash
  systemctl --user start sd-card2
  # Conflicts= stops llamacpp-card2 / strata-card2 automatically; nothing else needed
  ```
- Nothing active → `systemctl --user start sd-card2` is safe.
- After the batch, leave whichever server was running before your work in place (do not tear down a pre-existing llama/strata backend), or report what you changed.

The main text backend (`llamacpp-card1` on SXM2, :8081) is unaffected — do NOT touch it for card-2 work.

## Sending batches: the server API (preferred)

With sd-card2 active, submit jobs to `127.0.0.1:8070` (the unit pins `--listen-ip 0.0.0.0 --listen-port 8070`, so it is also reachable LAN-wide on the box's address):

```bash
curl -sS -X POST http://127.0.0.1:8070/sdcpp/v1/img_gen \
  -H 'Content-Type: application/json' \
  -d '{"prompt": "a fox made of glass, studio lighting, shallow depth of field", "seed": 42, "steps": 40}'
# -> {"id": "job_...", "poll_url": "/sdcpp/v1/jobs/job_..."}
curl -sS http://127.0.0.1:8070/sdcpp/v1/jobs/job_...   # poll until status=completed (or failed)
# result payload: base64 PNG inline; or read the file under --output-dir if written
```

Poll with short sleeps, no busy loop. A job returns `202 Accepted`; completed jobs carry `result` with base64 image data; failures carry `error`. If the unit was restarted/preempted mid-job, treat it as failed and report — do not silently retry against a different backend.

The server loads components **on demand** (default): without a startup model in the unit, pass per-request selection via the `model` field with file IDs from `GET /sdcpp/v1/model-files` (or `recipes` for built-in recipes). Flux3/MOSS GGUF + abliterated encoder setups are not all in the server's built-in catalog — verify against `/sdcpp/v1/capabilities` and `/sdcpp/v1/model-files` before assuming a request shape works; fall back to the CLI path below if a job won't run.

## Plain sd-cli invocation (no server, card 2 held by sd-card2 is NOT required)

```bash
build-cuda/bin/sd-cli -m <diffusion.gguf> --llm <text_encoder.gguf> \
  --vae models/vae/flux2_ae.safetensors --tokenizer <tokenizer.json> -o out.png
# DGL mode: one script per model family
build-cuda/bin/sd-cli -M dgl --script docs/dgl/<family>/<name>.dgl
```

**Only use the CLI path when card 2 is NOT occupied by a server that owns it** — one-shot sd-cli on an unoccupied card is fine; running both at once corrupts the shared VRAM budget. If `sd-card2` is active, prefer the API.

## Rules (unchanged)

1. Never copy GGUF weights onto the local disk. Use **softlinks** in `models/` pointing at cache blobs, or absolute paths. VAE stays safetensors (`models/vae/flux2_ae.safetensors`) — no GGUF exists for it.
2. A missing/partial file is handled with a file-specific `hf download hf://<repo>/<file>`, never a full repo pull. After a successful download, append the same command to the `commands=(...)` list in `~/.local/bin/update-hf-cache.sh` so future runs re-check it. Entries already listed are likely cached — check `hf cache list` first.
3. Never edit a corrupt partial: delete it and re-link or re-download.
4. Keep machine-local absolute paths in the skill / scripts, not in the repo.
5. The conditioner's flash-attention f16 MMA kernel has no device code for this build (sm_70) — ernie and moss crash without `flash-attn off` per call. flux3 is unaffected. Pass it as a **per-call** flag (`"flash-attn": "off"`); the batch runner drops top-level flags, so never set it at the top level.

## Batch file format (CLI path only)

Top-level keys are shared by every call; each call sets its own prompt/params. Each call MUST define `output` (result location) — the batch fails without it. The top-level `model` key is passed as `--diffusion-model` (NOT `--model`) so sd.cpp loads the standalone checkpoint. Unknown flags pass through verbatim.

```json
{
  "model":      "/home/jan/projs/stable-diffusion.cpp/models/diffusion_models/MOSS-Image-SFT-UD-Q4_K_XL.gguf",
  "llm":        "<text encoder blob>",
  "vae":        "/home/jan/projs/stable-diffusion.cpp/models/vae/flux2_ae.safetensors",
  "tokenizer":  "models/tokenizers/tokenizer_qwen3.5.json",
  "steps":      40,
  "width":      512,
  "height":     512,
  "guidance":   4.5,
  "calls": [
    { "prompt": "...", "seed": 42, "flash-attn": "off", "output": "/tmp/out.png" }
  ]
}
```

## Current state (Dec 2026)

| Family | DiT (cache repo -> file) | Text encoder (verified working) | Status |
|---|---|---|---|
| flux3 Klein | `leejet/flux-3-image-klein-base-GGUF` -> Q8_0 | mradermacher Huihui-Qwen3-VL-4B-Instruct abliterated Q4_K_M (2.5GB) | ok — no flash-attn flag needed; ~16–67s @ 512x512 |
| ernie | `unsloth/ERNIE-Image-GGUF` -> UD-Q4_K_M (5.8GB) | Abiray Huihui-Ministral-3B abliterated Q4_K_M (2.1GB) | ok — needs flash-attn off; ~31–98s @ 512x512 |
| moss SFT | `unsloth/MOSS-Image-SFT-GGUF` -> UD-Q4_K_XL (3.4GB) | mradermacher Huihui-Qwen3.5-9B abliterated Q4_K_M (5.6GB) + OpenMOSS tokenizer.json | ok — needs flash-attn off; ~78–330s @ 512x512 |
| Krea-2 | `vantagewithai/Krea-2-Turbo-GGUF` -> krea2_turbo-Q4_K_M.gguf (7GB) | NOT USABLE — CLIP/custom-transformer arch, not abliterated LLM; tensor naming mismatch | broken; public repos are all gated anyway |

Verification: all three working setups render clean 512×512 images (seed 42). Flux3 unaffected by flash-attn; ernie/moss require it off. VAE is shared across all families and stays safetensors. Best MOSS quality settings (Dec 2026): steps =40, guidance=4.5, custom negative prompt, line breaks between concepts — 24 steps was suboptimal; ≥50 steps ideal but ~40 balances speed/quality.

## Verification after a run

1. Output exists, >0 bytes, mtime after the run start, reads as a PNG (`89 50 4e 47`) — for API jobs: `status=completed` and `result.b64_json` nonempty.
2. `nvidia-smi` after the run — card 2 owned by the server you started/left in place.
3. Check the batch JSON results array for `ok=True` per call (CLI path); a failed call stops the batch. For API jobs, check `error` is null.

## Transfer to the lincopta SSH host

`lincopta` is configured in `~/.ssh/config` (user jan, port 22, ForwardAgent) but key auth is not set up — generation/transfer waits on that. Do not push results before it works; check `ssh -T lincopta` first.
