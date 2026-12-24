#!/bin/bash
# run_once_5_aitools_9sdcpp_extra.sh — download + convert one CivitAI model to GGUF (cyberkleiber only).
#
# The actual payload lives in ~/.local/bin/sd-model-setup.sh, tracked by chezmoi
# as an age-encrypted file (dot_local/bin/encrypted_executable_sd-model-setup.sh.age) —
# the .chezmoiscripts directory cannot hold encrypted scripts (no `encrypted_`
# prefix is supported for script targets in chezmoi, so this plaintext launcher
# gates and invokes it). The hostname check here is defense in depth; nothing is
# ignored via .chezmoiignore.
#
# What the payload does: fetch models/diffusion_models/dirty-moss-V3.safetensors
# from CivitAI (token from ~/.env, byte count verified), convert to q4_K via
# sd-cli -M convert (llama stopped first, restored afterwards), verify the output GGUF.
# Idempotent: no-op when models/diffusion_models/dirty-moss-Q4_K.gguf verifies.
#
# Assert function after setup:
#   ls -la ~/projs/stable-diffusion.cpp/models/diffusion_models/dirty-moss-Q4_K.gguf
#   # then render a smoke image via the switch script (llama must be healthy first)
#   ~/.local/bin/switch-ai-backend.sh image --batch <your batch json>

set -o pipefail
[ "$(hostname)" = "cyberkleiber" ] || exit 0

PAYLOAD="$HOME/.local/bin/sd-model-setup.sh"
if [ ! -x "$PAYLOAD" ]; then
    echo "run_once_5_aitools_9sdcpp_extra: payload missing/not executable: $PAYLOAD — check chezmoi apply rendered the encrypted dotfile" >&2
    exit 1
fi
exec "$PAYLOAD"
