---
name: sd-cli
description: Run stable-diffusion.cpp (sd-cli) to generate images on the shared V100 — flux3 / ernie-image / moss-image with GGUF diffusion models + abliterated text encoders. Use when asked to generate or redesign an image from a prompt, wire up GGUF model paths, check which files are cached, or run a batch of prompts via the image/image-qwen modes. Triggers on 'sd-cli', 'sd.cpp', 'flux3', 'ernie-image', 'moss-image', 'abliterated text encoder', 'generate an image', 'image gen', 'DGL script'.
license: UNKNOWN
---

# sd-cli — local GGUF image generation workflow

Runs flux3 / ernie / moss via `sd-cli` on the shared V100 (32 GB), via
`switch-ai-backend.sh`. Models come from the HF cache
(`/media/sailor/huggingface/hub`), never copied into the project tree — the
local drive is nearly full.

**Core rule:** only **one workload holds the V100 at a time**. The card is either
the llama.cpp text backend (default, `:8081`) or sd.cpp for image generation.
The script swaps it. Run **without a leading sudo** — the script routes unit
calls through the session bus itself.

## Rules

1. Never copy GGUF weights onto the local disk. Use **softlinks** in `models/`
   pointing at cache blobs, or absolute paths in batch specs / DGL scripts' var
   blocks. VAE stays safetensors (`models/vae/flux2_ae.safetensors`) — no GGUF
   exists for it.
2. A missing/partial file is handled with a file-specific
   `hf download hf://<repo>/<file>`, never a full repo pull. After a successful
   download, append the same command to the `commands=(...)` list in
   `~/.local/bin/update-hf-cache.sh` so future runs re-check it. Entries already
   listed are likely cached — check `hf cache list` first.
3. Never edit a corrupt partial: delete it and re-link or re-download.
4. Keep machine-local absolute paths in the skill / scripts, not in the repo.
5. The conditioner's flash-attention f16 MMA kernel has no device code for this
   build (sm_70) — ernie and moss crash without `flash-attn off` per call.
   flux3 is unaffected. Pass it as a **per-call** flag (`"flash-attn": "off"`);
   the batch runner drops top-level flags, so never set it at the top level.

## The command

```bash
# write a JSON batch file first, then run it (stops llama.cpp, runs sd-cli, restores)
/home/jan/.local/bin/switch-ai-backend.sh image --batch /tmp/batch.json --deadline 900
```

Run **without a leading sudo** — the script routes internal unit calls through
the session bus itself; a leading `sudo` fails with "A terminal is required to
authenticate".

- `image` mode: sd.cpp Flux/MOSS pipeline batch. Default text encoder =
  mradermacher Huihui-Qwen3.5-9B abliterated (proven MOSS setup); override with
  `--llm PATH` or `SD_LLM_OVERRIDE=<path>`, or per-call in the batch.
- `image-qwen` mode: sd.cpp batch for models that carry their own text encoder
  (no default — batch must set `llm`).
- `--deadline N` — hard cap for the whole batch (default 300 s); a long call is
  SIGTERM'd at expiry. Use `--deadline 900` for slow jobs. An early-complete
  batch returns immediately.
- `--no-evict` — leave llama-cuda on :8081 running (shared card, e.g. card2).

## Batch file format

Top-level keys are shared by every call; each call sets its own prompt/params.
Each call MUST define `output` (result location) — the batch fails without it.
The top-level `model` key is passed as `--diffusion-model` (NOT `--model`) so
sd.cpp loads the standalone checkpoint. Unknown flags pass through verbatim.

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

Verification: all three working setups render clean 512×512 images (seed 42).
Flux3 unaffected by flash-attn; ernie/moss require it off. VAE is shared across
all families and stays safetensors. Best MOSS quality settings (Dec 2026): steps
=40, guidance=4.5, custom negative prompt, line breaks between concepts —
24 steps was suboptimal; ≥50 steps ideal but ~40 balances speed/quality.

## Plain sd-cli invocation (no batch runner)

```bash
build-cuda/bin/sd-cli -m <diffusion.gguf> --llm <text_encoder.gguf> \
  --vae models/vae/flux2_ae.safetensors --tokenizer <tokenizer.json> -o out.png
# DGL mode: one script per model family
build-cuda/bin/sd-cli -M dgl --script docs/dgl/<family>/<name>.dgl
```

## Verification after a run

1. Output exists, >0 bytes, mtime after the run start, reads as a PNG (`89 50 4e 47`).
2. `nvidia-smi` after the run — card free or back to the llama backend on `:8081`.
3. Check the batch JSON results array for `ok=True` per call; a failed call stops the batch.

## Transfer to the lincopta SSH host

`lincopta` is configured in `~/.ssh/config` (user jan, port 22, ForwardAgent)
but key auth is not set up — generation/transfer waits on that. Do not push
results before it works; check `ssh -T lincopta` first.
