#!/bin/bash
# run_once_5_aitools_9sdcpp_models.sh — wire up the MOSS-Image-Base stack.
#
# Gated to cyberkleiber only (hostname check; .chezmoiignore also drops this
# off-host). Pieces: diffusion GGUF, VAE, text encoder, tokenizer — the same
# files update-hf-cache.sh re-checks, so the download list is NOT duplicated
# here: when a piece is missing the script delegates to update-hf-cache.sh.
# Idempotent: softlinks are (re)created only when missing/broken; exits 0
# once all four pieces resolve to real files with non-zero size.
#
# Assert function after setup:
#   ls -la ~/projs/stable-diffusion.cpp/models/{diffusion_models,vae,text_encoders,tokenizers}/ \
#       | grep -E 'MOSS|Huihui|tokenizer'
#   ~/.local/bin/switch-ai-backend.sh image          # default MOSS smoke render (fox of glass)

set -euo pipefail

[ "$(hostname)" = "cyberkleiber" ] || exit 0

log() { echo "$(basename "$0"): $*"; }
fail() { log "ERROR: $*" >&2; exit 1; }

SD_DIR="$HOME/projs/stable-diffusion.cpp"
HF_CACHE="${HUGGINGFACE_HUB_CACHE:-$HOME/.cache/huggingface/hub}"
if [ -f "$HOME/.env" ]; then set -a; source "$HOME/.env"; set +a; fi
HF_CACHE="${HUGGINGFACE_HUB_CACHE:-$HF_CACHE}"

# Pieces: name -> '<dest file>|<hub file to find>|<repo fragment>|<subdir>'.
declare -A PKG=(
    [diffusion]='MOSS-Image-Base-UD-Q4_K_XL.gguf|MOSS-Image-Base-UD-Q4_K_XL.gguf|unsloth--MOSS-Image-Base-GGUF|diffusion_models'
    [vae]='flux2_ae.safetensors|flux2-vae.safetensors|Comfy-Org--MOSS-Image|vae'
    [llm]='Huihui-Qwen3.5-9B-abliterated.Q6_K.gguf|Huihui-Qwen3.5-9B-abliterated.Q6_K.gguf|mradermacher--Huihui-Qwen3.5-9B-abliterated-GGUF|text_encoders'
    [tokenizer]='tokenizer_qwen3.5.json|tokenizer.json|OpenMOSS-Team--MOSS-Image-Base|tokenizers'
)

pieces_missing() {
    local missing=0
    for piece in diffusion vae llm tokenizer; do
        local dest; dest="$SD_DIR/models/$(echo "${PKG[$piece]}" | cut -d'|' -f4)/$(echo "${PKG[$piece]}" | cut -d'|' -f1)"
        [ -s "$dest" ] || missing=1
    done
    return $missing
}

if ! pieces_missing; then
    log "one or more MOSS-Image-Base pieces missing — delegating to update-hf-cache.sh"
    [ -x "$HOME/.local/bin/update-hf-cache.sh" ] || fail "update-hf-cache.sh not found in ~/.local/bin (run chezmoi apply first)"
    "$HOME/.local/bin/update-hf-cache.sh"
fi

pieces_missing || fail "still missing after update-hf-cache.sh — check ~/.env / HF cache manually"

# Wire softlinks into the local models tree (idempotent). Target = resolved hub file.
wire() {
    local piece="$1" dest fname repo src
    fname="$(echo "${PKG[$piece]}" | cut -d'|' -f2)"
    repo="$(echo "${PKG[$piece]}" | cut -d'|' -f3)"
    dest="$SD_DIR/models/$(echo "${PKG[$piece]}" | cut -d'|' -f4)/$(echo "${PKG[$piece]}" | cut -d'|' -f1)"
    [ -L "$dest" ] && return 0   # already linked
    src="$(find "$HF_CACHE" -path "*$repo*/snapshots/*/$fname" -print -quit 2>/dev/null)"
    [ -n "$src" ] && [ -f "$src" ] || fail "cannot resolve $piece ($fname) in hub: $HF_CACHE — run update-hf-cache.sh"
    mkdir -p "$(dirname "$dest")"
    ln -s "$src" "$dest"
    log "wired $piece -> $dest"
}
for piece in diffusion vae llm tokenizer; do wire "$piece"; done

log "MOSS-Image-Base stack wired:"
for dest in \
    "$SD_DIR/models/diffusion_models/MOSS-Image-Base-UD-Q4_K_XL.gguf" \
    "$SD_DIR/models/vae/flux2_ae.safetensors" \
    "$SD_DIR/models/text_encoders/Huihui-Qwen3.5-9B-abliterated.Q6_K.gguf" \
    "$SD_DIR/models/tokenizers/tokenizer_qwen3.5.json"; do
    log "  $(stat -Lc %s "$dest" | awk '{printf "%.1f GB", $1/1073741824}')  $dest"
done
