---
name: image-gen
description: Generate images locally with stable-diffusion.cpp on the PCIe V100 (card 2) — MOSS-Image GGUF diffusion + abliterated text encoder via the sdcpp-card2 server API (flux3 / ernie when cached). Covers prompt quality (catching and expanding too-simple prompts), model-cache rules, the CLI batch path, and delivery over the tailnet. Use when asked to generate or redesign an image from a prompt, check which models are cached, or run a batch of prompts. Triggers on 'image-gen', 'generate an image', 'image gen', 'redesign an image', 'sd-cli', 'sd.cpp', 'flux3', 'ernie-image', 'moss-image', 'abliterated text encoder', 'DGL script', 'taildrop'.
license: UNKNOWN
---

# image-gen — local GGUF image generation workflow (sd.cpp, card 2)

Runs MOSS-Image / flux3 / ernie via sd.cpp on the PCIe V100 (card 2). Models
come from the HF cache (`/media/sailor/huggingface/hub`), never copied into
the project tree — the local drive is nearly full.

## Card 2: mutually exclusive backends

Card 2 hosts **one** of these at a time; systemd user units carry `Conflicts=`:

| Unit | Server | Port | Boot |
|---|---|---|---|
| `sdcpp-card2.service` | sd.cpp image server | 8070 | **enabled** (boot default since 2026-12-29) |
| `llamacpp-card2.service` | llama.cpp text backend | 8082 | disabled |
| `strata-card2-qwen4.service` | Strata / Qwen4 Ultra | 8091 | disabled |
| `strata-card2-mistral5.service` | Strata / Mistral 5 Nano | 8092 | disabled |

**Always check state before sending batches:**

```bash
switch-ai-backend.sh status    # or: systemctl --user status sdcpp-card2 --no-pager
```

Switching (preemption is the user's call, never the agent's):

```bash
switch-ai-backend.sh sdcpp | llamacpp | qwen4 | mistral5 | status
```

- `sdcpp-card2` active → submit jobs to the server API (below).
- Any other unit active → **stop**, report that card 2 is occupied, and ask the
  user which way they want to go. Only start `sdcpp-card2` if the user asks:
  `systemctl --user start sdcpp-card2` (Conflicts= stops the others automatically).
- After the batch, leave whichever server was running before your work in place;
  report what you changed.
- GPU mapping: GPU 0 (SXM2) = strata/llama text backends — do NOT touch for
  card-2 work. GPU 1 (PCIe) = card 2. Card-1 units (llamacpp-card1 :8081 etc.)
  are unaffected.

## Server API (preferred)

With `sdcpp-card2` active, POST to `127.0.0.1:8070` (unit pins
`--listen-ip 0.0.0.0`, so it is also reachable LAN-wide):

```bash
curl -sS -X POST http://127.0.0.1:8070/sdcpp/v1/img_gen \
  -H 'Content-Type: application/json' \
  -d '{"prompt": "...", "negative_prompt": "...", "seed": 42, "width": 512, "height": 512,
       "sample_params": {"sample_steps": 40, "guidance": {"txt_cfg": 4.5}}}'
# -> {"id": "job_...", "poll_url": "/sdcpp/v1/jobs/job_..."}
curl -sS http://127.0.0.1:8070/sdcpp/v1/jobs/job_...   # poll with short sleeps, no busy loop
```

**Param shape (verified against `examples/common/common.cpp` `from_json_str`):**
top-level `steps` / `guidance` are **silently ignored**. Sampling params must be
nested under `sample_params`: `{"sample_steps": N, "guidance": {"txt_cfg": X}}`.

**Result shape:** poll until `status` is `completed` (or `failed`); the image is
`result.images[0].b64_json` (decode → PNG). `result.generation_info` echoes the
effective params — check it against what you sent. Failures carry `error`.

**Model selection:** the unit starts with a fixed component set (see below), and
`GET /sdcpp/v1/model-files` only lists `--model-dir` (`models/` — currently just
the two `dirty-moss` experiment files). The running model is therefore **not**
selectable per request. **Use the startup model; do not set `model` per
request.** Check `GET /sdcpp/v1/capabilities` for the loaded mode/defaults.

A job that stalls >10 min (normal: ~2.5 min) is probably CPU fallback — see
Pitfalls. If the unit was restarted/preempted mid-job, treat it as failed and
report — do not silently retry against a different backend.

## Current component set (Dec 31, 2026)

The unit's `ExecStart` pins absolute HF-cache blob paths (source of truth:
`systemctl --user cat sdcpp-card2` — do not "fix" these to `models/`):

- Diffusion: `unsloth/MOSS-Image-Base-GGUF`
- Text encoder: `mradermacher/Huihui-Qwen3.5-9B-abliterated-GGUF`
- VAE: `Comfy-Org/MOSS-Image` (flux2 AE, safetensors)
- Tokenizer: `OpenMOSS-Team/MOSS-Image-Base`
- `--flash-attn off` is baked into the unit

MOSS tuning (verified): steps=40, cfg=4.5, custom negative prompt, line breaks
between concepts. 24 steps was suboptimal; ≥50 ideal but ~40 balances
speed/quality. 512×512 @ 40 steps ≈ **2.5 min/job on GPU**, seed-deterministic.

## Model cache state (Dec 31, 2026)

HF cache currently holds **only the MOSS family** (verified — no flux/ernie/krea
repos present):

| Family | Status |
|---|---|
| MOSS-Image-Base (running) + SFT GGUF, Qwen3.5-9B abliterated encoder, MOSS VAE + tokenizer | cached, working |
| flux3 Klein (`leejet/flux-3-image-klein-base-GGUF` + Qwen3-VL-4B abliterated) | not cached — worked when present; no flash-attn flag needed; ~16–67s @ 512² |
| ernie (`unsloth/ERNIE-Image-GGUF` + Ministral-3B abliterated) | not cached — worked when present; needs flash-attn off; ~31–98s @ 512² |
| Krea-2 | broken — CLIP/custom-transformer arch, tensor-naming mismatch; public repos gated |

Rules:

1. Never copy GGUF weights onto the local disk. Use **softlinks** in `models/`
   pointing at cache blobs, or absolute paths. VAE stays safetensors — no GGUF
   exists for it.
2. A missing/partial file is handled with a file-specific
   `hf download hf://<repo>/<file>`, never a full repo pull. After a successful
   download, append the same command to the `commands=(...)` list in
   `~/.local/bin/update-hf-cache.sh`. Check `hf cache list` first.
3. Never edit a corrupt partial: delete it and re-link or re-download.
4. Keep machine-local absolute paths in the skill / scripts, not in the repo.
5. The conditioner's flash-attention f16 MMA kernel has no device code for this
   build (sm_70) — ernie/moss-style stacks crash without `flash-attn off`. The
   server unit bakes it in; on the CLI path pass it as a **per-call** flag (the
   batch runner drops top-level flags).

## CLI path (only when card 2 is NOT held by a server)

One-shot or batch via the repo binary — running both a server and sd-cli at once
corrupts the shared VRAM budget, so this is only for an unoccupied card:

```bash
build-cuda/bin/sd-cli -m <diffusion.gguf> --llm <text_encoder.gguf> \
  --vae <vae.safetensors> --tokenizer <tokenizer.json> -o out.png
# DGL mode: build-cuda/bin/sd-cli -M dgl --script docs/dgl/<family>/<name>.dgl
```

Batch file format (CLI path only): top-level keys are shared by every call;
each call MUST define `output` (the batch fails without it). Top-level `model`
maps to `--diffusion-model` (not `--model`). Unknown flags pass through
verbatim. Component paths = the same cache blobs as the unit's ExecStart.

```json
{
  "model":     "<MOSS-Image-Base GGUF blob — see sdcpp-card2 ExecStart>",
  "llm":       "<Qwen3.5-9B abliterated blob>",
  "vae":       "<Comfy-Org MOSS VAE blob>",
  "tokenizer": "<OpenMOSS tokenizer blob>",
  "steps": 40, "width": 512, "height": 512, "guidance": 4.5,
  "calls": [
    { "prompt": "...", "seed": 42, "flash-attn": "off", "output": "/home/jan/out.png" }
  ]
}
```

## Pitfalls

- **Silent CPU fallback.** If `ggml_cuda_init` fails at unit start, the server
  keeps running on CPU: jobs stall 10+ min instead of ~2.5 and nothing errors.
  After any start/restart/boot, check
  `journalctl --user -u sdcpp-card2 | grep ggml_cuda_init` — it must say
  `found ... CUDA devices`. If it says `failed to initialize CUDA`:
  `systemctl --user restart sdcpp-card2`, and treat jobs submitted during the
  fallback as failed (resubmit them).
- `/tmp` is wiped on reboot. Deliverables go to `$HOME` (e.g.
  `~/fox-of-glass.png`), never `/tmp/opencode`.
- Top-level `steps`/`guidance` in the img_gen JSON are ignored (use
  `sample_params`) — no error, just wrong sampling.
- The unit's absolute blob paths are deliberate (Dec 30 fix): `models/` holds
  only dirty-moss experiments. Don't repoint ExecStart at `models/`.

## Prompt quality: don't feed one-liners

A short prompt ("a fox made of glass") is a seed idea, not a prompt. The model
fills every gap from its training distribution: generic anatomy, default
materials, flat lighting. At ~2.5 min per job, a thin prompt wastes the GPU run
and hides the real fix behind a plausible-looking image.

**Red flags — any one means expand before submitting:**

- Under ~2 sentences for a structured subject (animals, people, vehicles,
  machines, interiors).
- Names subject + material/style only — no lighting, no camera, no background.
- No negative prompt for anatomy-heavy subjects.
- Relies on vague quality tags ("masterpiece, best quality") instead of
  concrete description — booru-style tags do little in this photoreal stack.
- Reads like a search query rather than a scene.

**Five-layer checklist** — missing layers get expanded (show the user the
expansion) or trigger one targeted question (e.g. style direction). Never
silently submit the one-liner:

1. **Subject + structure** — call out correct anatomy explicitly (for animals:
   body proportions, legs + joints, paws, ears, muzzle, tail; for people/vehicles:
   proportions and part relationships).
2. **Material + optics** — if not the default matte/painted surface, name the
   physics (glass → transparency, refraction, caustics, edge dispersion,
   specular hits; metal → roughness/anisotropy; liquid → surface tension).
3. **Lighting** — key direction, hard/soft quality, what it reveals.
4. **Camera/composition** — focal-length look, depth of field, angle, framing.
5. **Background + quality anchors** — setting, plus realism anchors
   ("product-photography realism", "ultra-detailed raytraced", "85mm").

**Negative-prompt template** (anatomy-heavy subjects — always include):
`extra legs, extra tails, deformed or twisted anatomy, fused paws, melting body,
<things the material must NOT be>, cartoon, illustration, watermark, text,
blurry, low quality`.

**Re-runs and tweaks:** reuse the proven prompt verbatim and change only seed /
params — output is seed-deterministic, so prompt drift between runs makes A/B
comparison meaningless.

**Worked example** (fox-of-glass, MOSS-Base, seed 42, 40 steps, cfg 4.5 — the
pattern to imitate: one paragraph per checklist layer):

```text
prompt:
A photorealistic red fox (Vulpes vulpes) sculpted entirely from optically clear
borosilicate glass, standing in a natural three-quarter profile on a dark
reflective stone surface.
Anatomically correct: elongated body with proportionate chest and tucked waist,
four slender legs with clean joint structure, digitigrade paws, large pointed
triangular ears set high on the skull, elongated tapered muzzle with a black
glass nose, amber glass eyes with crisp catchlights, and one long, full, bushy
tail sweeping backward.
The whole figure is seamless polished glass, no fur, with crisp refractive
edges, thin-wall transparency at the ear rims and tail tip, and a warm
amber-to-rust tint concentrated along the back, ears and tail like a real coat,
fading to clear glass at the chest, belly and muzzle.
Studio key light from the upper left produces sharp specular highlights along
the spine and ear edges, internal reflection streaks inside the body, soft
caustic patterns cast on the surface below, and subtle chromatic dispersion at
the edges.
Dark charcoal gradient background, shallow depth of field, 85mm lens look,
ultra-detailed raytraced glass, product-photography realism.

negative_prompt:
extra legs, extra tails, deformed or twisted anatomy, fused paws, melting body,
fur, hair, matte or plastic surface, opaque, cartoon, illustration, watermark,
text, blurry, low quality
```

## Verification after a run

1. Output exists, >0 bytes, reads as PNG (`89 50 4e 47`). API jobs:
   `status=completed`, `error` null, `result.images[0].b64_json` nonempty;
   `generation_info` echoes the seed/steps/cfg you sent.
2. `nvidia-smi` — card 2 (GPU 1, PCIe) owned by `sdcpp-card2`; GPU 0 untouched.
3. Agents without vision cannot inspect the output — say so and offer a re-roll
   (different seed or tightened prompt) rather than claiming it looks good.

## Delivery over the tailnet

cyberkleiber runs **rootless tailscale** (userspace networking, no TUN; SOCKS5
at `127.0.0.1:1055` for outbound tailnet dials). Rootless nodes (flowerpower,
raspberrypi) accept **no inbound** user services — sshd and friends all fail;
don't burn time on scp/HTTP pushes to them.

Reliable route — **taildrop**, terminated by `tailscaled` itself on the
receiver, so it works even when everything else is blocked:

```bash
~/tailscale/tailscale --socket=/home/jan/tailscale/tailscaled.sock file cp <file> flowerpower:
# lands in the node user's ~/Downloads; use --verbose to confirm "sent"
```

A silent rc=0 run may still have delivered — check for a `(1)` duplicate on the
receiver before retrying. For SSH-capable nodes, dial out through the SOCKS
proxy: `ssh -o ProxyCommand='nc -X 5 -x 127.0.0.1:1055 %h %p' user@100.64.0.x`.