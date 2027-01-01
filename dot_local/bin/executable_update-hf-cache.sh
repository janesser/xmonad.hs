#!/usr/bin/env bash
set -euo pipefail

# update-hf-cache.sh
# Re-check every file in the re-download list below against the Hub, one by one.
#
# Each `hf download hf://<repo>/<file>` line is a command that was executed when
# this cache was built. The CLI internally skips unchanged files (etag/mtime)
# and downloads only what actually changed on the Hub.
#
# Files removed from the list are simply absent from it - they never get
# re-pulled, so no unwanted data gets refilled.
#
# After re-checking, the script audits the cache against this list: repos on
# disk that are not listed (stale orphans) and listed repos missing from disk
# are reported and never deleted silently: when stdin is a TTY the script asks
# [y/N] before deleting them; pass --prune/--yes for non-interactive pruning.
#
# Usage: update-hf-cache.sh [--prune] [--yes]
# Exit codes: 0 = all files re-checked and audit clean; 1 = bad environment or
# audit failure; 2 = some downloads failed (audit still ran).
#
# Re-run to refresh checks.

# ---------------------------------------------------------------------------
# Preconditions: must hold before any work starts, otherwise abort immediately.
# A bad environment is never mistaken for a successful re-check.
# ---------------------------------------------------------------------------
fail() { echo "error: $1" >&2; exit 1; }

prune=0
assume_yes=0
for arg in "$@"; do
  case "$arg" in
    --prune) prune=1 ;;
    --yes|-y) assume_yes=1 ;;
    -h|--help) echo "usage: $(basename "$0") [--prune] [--yes]"; exit 0 ;;
    *) fail "unknown argument: $arg (usage: $(basename "$0") [--prune] [--yes])" ;;
  esac
done

# Load .env first so the checks below see it, then export what the script and
# the `hf` subprocesses need (.env sets bare assignments; a plain source does
# not propagate them to child processes).
if [ -f "$HOME/.env" ]; then
  # shellcheck disable=SC1091
  source "$HOME/.env"
fi
export HF_HOME HUGGINGFACE_HUB_CACHE HF_TOKEN 2>/dev/null || true

[ -n "${HF_HOME:-}" ] || fail "HF_HOME is not set (check ~/.env)"
[ -d "$HF_HOME" ] || fail "HF_HOME does not exist: '$HF_HOME' (check ~/.env)"
[ -n "${HUGGINGFACE_HUB_CACHE:-}" ] || fail "HUGGINGFACE_HUB_CACHE is not set (check ~/.env)"
[ -d "$HUGGINGFACE_HUB_CACHE" ] || fail "HUGGINGFACE_HUB_CACHE does not exist: '$HUGGINGFACE_HUB_CACHE' (check ~/.env)"
case "$HUGGINGFACE_HUB_CACHE" in
  "$HF_HOME"|"$HF_HOME"/*) ;; # cache root and library cache agree
  *) fail "HUGGINGFACE_HUB_CACHE ('$HUGGINGFACE_HUB_CACHE') is not inside HF_HOME ('$HF_HOME')" ;;
esac
[ -n "${HF_TOKEN:-}" ] || fail "HF_TOKEN is not set (check ~/.env)"
command -v hf >/dev/null 2>&1 || fail "hf binary not found in PATH (run from a shell with direnv + fish configured)"
command -v python3 >/dev/null 2>&1 || fail "python3 not found in PATH"

start_time=$(date +%s)

commands=(
  "hf download hf://caveman-so/caveling-2-mini-GGUF/Caveling-2-Mini-Q4_K_M.gguf"
  "hf download hf://InternScience/Sage-A1.5-Q4_K_M-GGUF/Sage-A1.5-Q4_K_M.gguf"
  "hf download hf://User954738/open_steuerllm-Q4_K_M-GGUF/open_steuerllm-q4_k_m.gguf"
  # fallbacks
  "hf download hf://unsloth/Qwen3.8-27B-GGUF/Qwen3.8-27B-UD-Q4_K_M.gguf"
  # image-gen MOSS-Image-Base
  "hf download hf://unsloth/MOSS-Image-Base-GGUF/MOSS-Image-Base-UD-Q4_K_XL.gguf"
  "hf download hf://Comfy-Org/MOSS-Image/vae/flux2-vae.safetensors"
  "hf download hf://OpenMOSS-Team/MOSS-Image-Base/tokenizer/tokenizer.json"
  "hf download hf://mradermacher/Huihui-Qwen3.5-9B-abliterated-GGUF/Huihui-Qwen3.5-9B-abliterated.Q6_K.gguf"
  # abliterated
  "hf download hf://huihui-ai/Huihui-Inkling-2-Mini-abliterated-GGUF/unsloth/Inkling-2-Mini-UD-Q4_K_M.gguf"
  # strata qwen4-35b-a3b ultra
  "hf download strata-engine/Qwen4-35B-A3B-Strata Qwen4-35B-A3B-Ultra.strata" # 32GB GPU
  "hf download strata-engine/Qwen4-35B-A3B-Strata Qwen4-35B-A3B-PLE-Q4.gguf "
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/tokenizer/tokenizer.json"
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/tokenizer/tokenizer_config.json"
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/tokenizer/chat_template.jinja"
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/tokenizer/generation_config.json"
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/Qwen4-35B-A3B-MTP.strata"
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/Qwen4-35B-A3B-Vision.strata"
  "hf download hf://strata-engine/Qwen4-35B-A3B-Strata/Qwen4-35B-A3B-Loop.safetensors"
  # strata: NemoChonk-Nano-95B-A7B
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/NemoChonk-Nano-95B-A7B-Ultra.strata" # 50.7G, 32GB GPU
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/NemoChonk-Nano-95B-A7B-DMTP5.strata" # drafter, used with --mtp on
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/NemoChonk-Nano-95B-A7B-Vision.strata" # image input
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/tekken.json"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/tokenizer.json"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/chat_template.jinja"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/tokenizer_config.json"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/generation_config.json"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/config.json"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/params.json"
  "hf download hf://strata-engine/NemoChonk-Nano-95B-A7B-Preview-Strata/tokenizer/preprocessor_config.json"
  # strata deepseek41 (DeepSeek-V4.1-Flash-1214 GSQ-RCO IQ1_S — card-1 swap concept)
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/DeepSeek-V4.1-Flash-1214-GSQ-RCO-IQ1_S-00001-of-00005.gguf"  # 5,779,749 B
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/DeepSeek-V4.1-Flash-1214-GSQ-RCO-IQ1_S-00002-of-00005.gguf"  # 20,674,880,256 B ≈ 19.3 GiB
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/DeepSeek-V4.1-Flash-1214-GSQ-RCO-IQ1_S-00003-of-00005.gguf"  # 19,119,145,088 B ≈ 17.8 GiB
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/DeepSeek-V4.1-Flash-1214-GSQ-RCO-IQ1_S-00004-of-00005.gguf"  # 39,443,632,000 B ≈ 36.7 GiB
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/DeepSeek-V4.1-Flash-1214-GSQ-RCO-IQ1_S-00005-of-00005.gguf"  # 24,596,993,728 B ≈ 22.9 GiB
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/DeepSeek-V4.1-Flash-1214-Engram-IQ4_NL.gguf"                  # 110,595,290,720 B = 103.00 GiB
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/dspark-DeepSeek-V4.1-Flash-1214-MXFP4.gguf"                   # 8,506,280,032 B = 7.92 GiB
  "hf download hf://ISTA-DASLab/DeepSeek-V4.1-Flash-1214-GSQ-RCO-GGUF/mmproj-DeepSeek-V4.1-Flash-1214-Q8_0.gguf"                    # 518,043,616 B = 0.48 GiB
  # strata inkling-2-mini (Caveling-2-Mini custom GGUF): DFlash 2 drafter + picture reader
  "hf download hf://strata-engine/Inkling-2-Mini-DFlash2/Inkling-2-Mini-DFlash2-mix.safetensors"  # 551,600,700 B — Strata's pre-quantized drafter mix
  "hf download hf://incoai/Inkling-2-Mini-DFlash2/model.safetensors"                              # 989,975,616 B — original BF16 fallback (optional)
  "hf download hf://strata-engine/Inkling-2-Mini-Strata/Inkling-2-Mini-Vision-v2.strata"          # 636,551,168 B — Vision shard for the inkling engine
  # experiments
  "hf download hf://Aleph-Alpha/Bienenelfe-Mini-GGUF/Bienenelfe-Mini-Q6_K.gguf"
  "hf download hf://mistralai/Ministral-3-14B-Instruct-2512-GGUF/Ministral-3-14B-Instruct-2512-Q8_0.gguf"
  "hf download hf://OBLITERATUS/Muse-Glimmer-1.5-30B-OBLITERATED/Muse-Glimmer-1.5-30B-OBLITERATED-Q4_K_M.gguf"
)

echo "=== HF cache per-file re-check started $(date) ==="
echo "Re-checking the per-file list below, one \`hf download\` at a time."

count=0
failures=0
for line in "${commands[@]}"; do
  count=$((count + 1))
  if bash -c "$line" 2>&1; then
    echo "[$count/${#commands[@]}] ok"
  else
    echo "[$count/${#commands[@]}] FAILED: $line"
    failures=$((failures + 1))
  fi
done

# Expected repo IDs derived from the list (the re-download list is the source of truth).
expected_repos=$(for line in "${commands[@]}"; do grep -oP 'hf://\K[^/]+/[^/]+' <<<"$line"; done | LC_ALL=C sort -u)

# Repos currently on disk. If the listing fails, that is a hard error - the audit
# would otherwise silently report everything as missing/stale.
if ! actual_repos=$(hf cache ls --json | python3 -c 'import json,sys; [print(r["repo_id"]) for r in json.load(sys.stdin)]' | LC_ALL=C sort -u); then
  fail "could not list the cache (hf cache ls failed); skipping audit"
fi

echo "=== audit: re-download list vs cache $(date) ==="
mapfile -t expected < <(grep -v '^$' <<<"$expected_repos")
mapfile -t actual < <(grep -v '^$' <<<"$actual_repos")
orphans=()
missing=()
for r in "${actual[@]}"; do grep -qxF "$r" <<<"$expected_repos" || orphans+=("$r"); done
for r in "${expected[@]}"; do grep -qxF "$r" <<<"$actual_repos" || missing+=("$r"); done

if [ "${#orphans[@]}" -gt 0 ]; then
  echo "not in re-download list (stale, will NOT be re-checked or will be offered for deletion:"
  printf '  %s\n' "${orphans[@]}"
else
  echo "no stale repos on disk."
fi
if [ "${#missing[@]}" -gt 0 ]; then
  echo "in re-download list but NOT on disk (will be downloaded by the next run):"
  printf '  %s\n' "${missing[@]}"
else
  echo "every listed repo is on disk."
fi

prune_failures=0
maybe_prune() {
  if [ "${#orphans[@]}" -eq 0 ]; then
    echo "nothing to prune."
    return 0
  fi

  # Non-interactive run without --yes: report only (never delete), unless the
  # caller explicitly asked for pruning (--prune) - that is a hard error.
  if [ "$assume_yes" -eq 0 ] && [ ! -t 0 ]; then
    if [ "$prune" -eq 1 ]; then
      fail "no interactive TTY available for confirmation; re-run with --yes to prune non-interactively"
    fi
    echo "stale repos left as-is (non-interactive; re-run in a TTY or with --yes to prune)." >&2
    return 0
  fi

  echo "=== prune preview (dry-run) ==="
  for repo in "${orphans[@]}"; do
    if ! hf cache rm "model/$repo" --dry-run; then
      echo "warning: dry-run failed for model/$repo" >&2
      prune_failures=$((prune_failures + 1))
    fi
  done

  if [ "$assume_yes" -eq 0 ]; then
    read -r -p "Delete the stale repos above? [y/N] " answer
    case "$answer" in
      y|Y|yes) ;;
      *) echo "aborted; nothing deleted."; return 0 ;;
    esac
  fi

  for repo in "${orphans[@]}"; do
    echo "pruning: hf cache rm model/$repo"
    if ! hf cache rm "model/$repo" -y; then
      echo "error: failed to prune model/$repo" >&2
      prune_failures=$((prune_failures + 1))
    fi
  done

  if [ "$prune_failures" -gt 0 ]; then
    echo "prune finished.with $prune_failures failure(s)." >&2
  else
    echo "prune finished."
  fi
}
maybe_prune

echo "=== HF cache per-file re-check finished ($count files, $((count - failures)) ok / $failures failed, $(( $(date +%s) - start_time ))s) $(date) ==="

if [ "$failures" -gt 0 ] || [ "$prune_failures" -gt 0 ]; then
  exit 2
fi
