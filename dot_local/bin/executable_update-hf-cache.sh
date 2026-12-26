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

# ------------------------------------------------------------------------------
# Post-hook: sync the opencode.json models section with llama's cache list.
# Stale entries (modelID no longer in llama's seen cache) are reported and, on
# interactive confirmation, removed; hand-tuned capabilities/limits elsewhere are
# left untouched. Cached-but-unlisted models are also offered: on confirmation
# (or with --yes) they are added under the provider that holds the most models,
# as clearly-marked generated entries (key prefix "auto-", minimal capabilities,
# no limit block - hand-tune afterwards). If stdin is not a TTY and --yes was
# not given, both operations are skipped with a notice.
# ------------------------------------------------------------------------------
chezmoi_readd() {
  local cfg="$1"
  if command -v chezmoi >/dev/null 2>&1; then
    if chezmoi re-add "$cfg"; then
      echo "opencode.json: chezmoi re-added (source dir now tracks the change)"
    else
      echo "warning: chezmoi re-add failed - run 'chezmoi diff' to review before committing" >&2
    fi
  else
    echo "warning: chezmoi not found - run 'chezmoi re-add $cfg' to keep the file tracked" >&2
  fi
}

sync_opencode_json() {
  local cfg="$HOME/.config/opencode/opencode.json"
  [ -f "$cfg" ] || return 0

  if ! cache_ids=$(llama serve --cache-list 2>/dev/null | python3 -c 'import sys,re; [print(m.group(1)) for line in sys.stdin if (m:=re.match(r"^\s*\d+\.\s*(\S+)",line))]'); then
    echo "warning: llama cache list unavailable; skipping opencode.json sync" >&2
    return 0
  fi

  local report
  if ! report=$(LLAMA_CACHE_IDS="$cache_ids" python3 - "$cfg" <<'PY'
import json, os, sys
with open(sys.argv[1]) as f: cfg = json.load(f)
seen = set(x for x in os.environ.get("LLAMA_CACHE_IDS","").splitlines() if x)
stale = []
for provider, pcfg in cfg.get("providers", {}).items():
    for key, m in pcfg.get("models", {}).items():
        mid = m.get("modelID")
        if mid not in seen: stale.append(f"{provider} / {key} ({mid})")
listed = {m.get("modelID") for pcfg in cfg.get("providers", {}).values() for m in pcfg.get("models", {}).values()}
unlisted = sorted(seen - listed)
for s in stale: print(f"STALE|{s}")
for u in unlisted: print(f"UNLISTED|{u}")
PY
); then
    echo "warning: could not read opencode.json; skipping sync" >&2
    return 0
  fi

  local stale_lines unlisted_lines
  stale_lines=$(sed -n 's/^STALE|//p' <<<"$report")
  unlisted_lines=$(sed -n 's/^UNLISTED|//p' <<<"$report")

  if [ -n "$stale_lines" ]; then
    echo "opencode.json: stale model entries (modelID not in llama cache list):"
    sed 's/^/  /' <<<"$stale_lines"
  else
    echo "opencode.json: every listed model is in llama's cache."
  fi
  if [ -n "$unlisted_lines" ]; then
    echo "opencode.json: cached but not listed (offered for add):"
    sed 's/^/  /' <<<"$unlisted_lines"
  fi

  # Provider holding the most models is the default target for generated entries
  # (the cache list does not say which card serves each model).
  local add_provider
  add_provider=$(python3 - "$cfg" <<'PY'
import json, sys
with open(sys.argv[1]) as f: cfg = json.load(f)
provs = list(cfg.get("providers", {}).items())
if not provs: sys.exit(0)
best = max(provs, key=lambda kv: len(kv[1].get("models", {})))
print(best[0])
PY
)

  # --- stale removal (existing behaviour) -----------------------------------
  if [ -n "$stale_lines" ]; then
    if [ ! -t 0 ] && [ "$assume_yes" -eq 0 ]; then
      echo "opencode.json: rebuild skipped (non-interactive; re-run in a TTY or with --yes to confirm)" >&2
    else
      if [ "$assume_yes" -eq 0 ]; then
        read -r -p "Rebuild opencode.json models section (remove stale entries)? [y/N] " answer
        case "$answer" in
          y|Y|yes) ;;
          *) echo "opencode.json: rebuild aborted; nothing changed."; return 0 ;;
        esac
      fi

      local removed
      if ! removed=$(LLAMA_CACHE_IDS="$cache_ids" python3 - "$cfg" <<'PY'
import json, os, sys
path = sys.argv[1]
with open(path) as f: cfg = json.load(f)
seen = set(x for x in os.environ.get("LLAMA_CACHE_IDS","").splitlines() if x)
removed = []
for provider, pcfg in cfg.get("providers", {}).items():
    models = pcfg.get("models", {})
    for key in [k for k, m in list(models.items()) if m.get("modelID") not in seen]:
        removed.append(f"{provider} / {key} ({models[key].get('modelID')})")
        del models[key]
if not removed: sys.exit(0)
with open(path, "w") as f:
    json.dump(cfg, f, indent=2)
    f.write("\n")
print("; ".join(removed))
PY
); then
        echo "error: failed to write opencode.json; aborting" >&2
        return 1
      fi
      if [ -n "$removed" ]; then
        echo "opencode.json: models section rebuilt (removed: $removed)"
        chezmoi_readd "$cfg"
      fi
    fi
  fi

  # --- add-missing ----------------------------------------------------------
  if [ -z "$unlisted_lines" ]; then
    return 0
  fi
  if [ -z "$add_provider" ]; then
    echo "opencode.json: no providers in config; add skipped" >&2
    return 0
  fi
  if [ ! -t 0 ] && [ "$assume_yes" -eq 0 ]; then
    echo "opencode.json: add skipped (non-interactive; re-run in a TTY or with --yes to add cached-but-unlisted models)" >&2
    return 0
  fi
  if [ "$assume_yes" -eq 0 ]; then
    local n_unlisted=$(wc -l <<<"$unlisted_lines" | tr -d ' ')
    read -r -p "Add $n_unlisted cached-but-unlisted model(s) under '$add_provider'? [y/N] " answer
    case "$answer" in
      y|Y|yes) ;;
      *) echo "opencode.json: add aborted; nothing changed."; return 0 ;;
    esac
  fi

  local added
  if ! added=$(LLAMA_CACHE_IDS="$cache_ids" ADD_PROVIDER="$add_provider" python3 - "$cfg" <<'PY'
import json, os, re, sys
path = sys.argv[1]
provider = os.environ.get("ADD_PROVIDER", "")
with open(path) as f: cfg = json.load(f)
seen = set(x for x in os.environ.get("LLAMA_CACHE_IDS","").splitlines() if x)
listed = {m.get("modelID") for pcfg in cfg.get("providers", {}).values() for m in pcfg.get("models", {}).values()}
unlisted = sorted(seen - listed)
pcfg = cfg.get("providers", {}).get(provider)
if pcfg is None: sys.exit(0)
models = pcfg.setdefault("models", {})
added = []
for mid in unlisted:
    repo = mid.split(":", 1)[0]
    slug = re.sub(r"[^a-z0-9]+", "-", repo.split("/")[-1].lower()).strip("-")
    key = f"auto-{slug}"; i = 2
    while key in models and models[key].get("modelID") != mid:
        key = f"auto-{slug}-{i}"; i += 1
    if models.get(key, {}).get("modelID") == mid: continue
    models[key] = {
        "modelID": mid,
        "capabilities": {"tools": False, "input": ["text"], "output": ["text"]},
    }
    added.append(f"{provider} / {key} ({mid})")
if not added: sys.exit(0)
with open(path, "w") as f:
    json.dump(cfg, f, indent=2)
    f.write("\n")
print("; ".join(added))
PY
); then
    echo "error: failed to write opencode.json; aborting" >&2
    return 1
  fi
  if [ -z "$added" ]; then
    return 0
  fi
  echo "opencode.json: models section extended (added: $added)"
  echo "note: generated entries are minimal placeholders - hand-tune capabilities/limits in opencode.json" >&2
  chezmoi_readd "$cfg"
}
sync_opencode_json

echo "=== HF cache per-file re-check finished ($count files, $((count - failures)) ok / $failures failed, $(( $(date +%s) - start_time ))s) $(date) ==="

if [ "$failures" -gt 0 ] || [ "$prune_failures" -gt 0 ]; then
  exit 2
fi
