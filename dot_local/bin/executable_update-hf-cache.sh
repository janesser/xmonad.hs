#!/usr/bin/env bash
set -euo pipefail

# update-hf-cache.sh
# Re-check every file currently present in the HF cache against the Hub, one by one.
#
# Each `hf download hf://<repo>/<file>` line below is a command that was executed
# when this cache was built. The CLI internally skips unchanged files (etag/mtime)
# and downloads only what actually changed on the Hub.
#
# Files removed from the cache are simply absent from this list - they never get
# re-pulled, so no unwanted data gets refilled.
#
# Re-run to refresh checks.

# ---------------------------------------------------------------------------
# Preconditions: must hold before any work starts, otherwise abort immediately.
# A bad environment is never mistaken for a successful re-check.
# ---------------------------------------------------------------------------
fail() { echo "error: $1" >&2; exit 1; }

[ -n "${HF_HOME:-}" ] || fail "HF_HOME is not set (source ~/.env with your shell, or export it)"
[ -d "$HF_HOME" ] || fail "HF_HOME does not exist: '$HF_HOME' (check ~/.env)"
[ -n "${HUGGINGFACE_HUB_CACHE:-}" ] || fail "HUGGINGFACE_HUB_CACHE is not set (check ~/.env)"
case "$HUGGINGFACE_HUB_CACHE" in
  "$HF_HOME"|"$HF_HOME"/*) ;; # cache root and library cache agree
  *) fail "HUGGINGFACE_HUB_CACHE ('$HUGGINGFACE_HUB_CACHE') is not inside HF_HOME ('$HF_HOME')" ;;
esac
[ -n "${HF_TOKEN:-}" ] || fail "HF_TOKEN is not set (check ~/.env)"
command -v hf >/dev/null 2>&1 || fail "hf binary not found in PATH (run from a shell with direnv + fish configured)"

start_time=$(date +%s)

pushd ~
source ~/.env

echo $HF_HOME
ls $HF_HOME || exit 1

echo "=== HF cache per-file re-check started $(date) ==="
echo "Re-checking the per-file list below, one `hf download` at a time."

commands=(
  "hf download hf://User954738/open_steuerllm-Q4_K_M-GGUF/open_steuerllm-q4_k_m.gguf"
  "hf download hf://InternScience/Sage-A1.5-Q4_K_M-GGUF/Sage-A1.5-Q4_K_M.gguf"
  "hf download hf://InternScience/Sage-A1.5-Q4_K_M-GGUF/Sage-A1.5-mmproj.gguf"
  "hf download hf://Qwen/Qwen3-VL-4B-Instruct-GGUF/Qwen3VL-4B-Instruct-Q4_K_M.gguf"
  "hf download hf://Qwen/Qwen3-VL-4B-Instruct-GGUF/mmproj-Qwen3VL-4B-Instruct-F16.gguf"
  "hf download hf://huihui-ai/Huihui-Qwythos-9B-Claude-Mythos-5-1M-abliterated-GGUF/Huihui-Qwythos-9B-Claude-Mythos-5-1M-abliterated-Q8_0.gguf"
  "hf download hf://huihui-ai/Huihui-Qwythos-9B-Claude-Mythos-5-1M-abliterated-GGUF/mmproj-model-bf16.gguf"
  "hf download hf://leejet/flux-3-image-klein-base-GGUF/flux3-image-klein-base-Q8_0.gguf"
  "hf download hf://nesilabs/Nesi2/Nesi2-Q6_K-mtp.gguf"
  "hf download hf://ornith-ai/Ornith-1.5-35B-A3B-GGUF/Ornith-1.5-35B-Q4_K_M.gguf"
  "hf download hf://ornith-ai/Ornith-1.5-35B-A3B-GGUF/mmproj-Ornith-1.5-35B-BF16.gguf"
  "hf download hf://unsloth/Qwen3.8-27B-GGUF/Qwen3.8-27B-UD-Q4_K_M.gguf"
  "hf download hf://unsloth/Qwen3.8-27B-GGUF/mmproj-BF16.gguf"
  "hf download hf://unsloth/gemma-4-26B-A4B-it-GGUF/gemma-4-26B-A4B-it-UD-Q4_K_M.gguf"
  "hf download hf://unsloth/gemma-4-26B-A4B-it-GGUF/mmproj-BF16.gguf"
  "hf download hf://unsloth/gemma-4-E2B-it-GGUF/gemma-4-E2B-it-Q4_K_M.gguf"
  "hf download hf://unsloth/gemma-4-E2B-it-GGUF/mmproj-BF16.gguf"
  "hf download hf://unsloth/gemma-4-E4B-it-GGUF/gemma-4-E4B-it-UD-Q4_K_XL.gguf"
  "hf download hf://caveman-so/caveling-2-mini-GGUF/Caveling-2-Mini-Q4_K_M.gguf"
  "hf download hf://huihui-ai/Huihui-NeoHorse-1-4B-abliterated-GGUF/Huihui-NeoHorse-1-4B-abliterated-q8_0.gguf"
)

count=0
for line in "${commands[@]}"; do
  count=$((count + 1))
  if bash -c "$line" 2>&1; then
    echo "[$count/${#commands[@]}] ok"
  else
    echo "[$count/${#commands[@]}] FAILED: $line"
  fi
done

echo "=== HF cache per-file re-check finished ($count files, $(( $(date +%s) - start_time ))s) $(date) ==="

popd
