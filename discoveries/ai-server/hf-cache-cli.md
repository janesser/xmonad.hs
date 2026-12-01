# HF cache CLI maintenance (discovered 2026-12-01)

## Cache state on cyberkleiber

* Cache directory: `/media/sailor/huggingface/hub`
* `hf cache list --format json` reports **23 cached model repos**, ~272 GB on disk.
* All 23 repos fail `hf cache verify <repo> --fail-on-missing-files` (missing files from previous incomplete downloads or deletes).

## The script

Handy one-stop tool, chezmoi-managed:

```bash
# target (runnable):
~/.local/bin/update-hf-cache.sh

# source (chezmoi managed):
~/.local/share/chezmoi/dot_local/bin/executable_update-hf-cache.sh
```

Behaviour (current):

* Lists repos from `hf cache list`, sorts them with `sort -V` (natural order, reproducible).
* For each repo runs one `hf download <repo> --type model --format human`:
  * unchanged files are skipped by the CLI internally (etag/mtime check),
  * updated or **missing** files get re-downloaded (this is what refills the ~7 GB gap left by the deletions below),
* Verbose live terminal output, no log files, ends with a summary.

## What was done

1. Verified every repo's missing-file count with `hf cache verify --fail-on-missing-files`.
2. Deleted **3 redundant big files** (total ~18.1 GB):
   * `hf://models/Qwen/Qwen3-VL-4B-Instruct-GGUF/Qwen3VL-4B-Instruct-F16.gguf` 8.1 GB
   * `hf://models/LiquidAI/LFM3-1.7B-GGUF/LFM3-1.7B-BF16.gguf` 3.5 GB
   * `hf://models/LiquidAI/LFM3-1.7B-GGUF/LFM3-1.7B-F16.gguf` 3.5 GB
   (kept the Q4/K/M/Q5/Q6/Q8 quants and mmproj files, which are actually used.)
3. Deleted **24 small files** (total ~48 MB): images/docs in `AI-Porn/anime-desire-illustrious`, `InternScience/Sage-A1.5-Q4_K_M-GGUF`, `Wan-AI/Wan2.1-T2V-1.3B-Diffusers`, `black-forest-labs/flux-3-image-klein-{base,comfy}`.
4. Verified all remaining blobs are still referenced (no orphans from today).

## Performance findings (important)

* **`hf cache verify` is the bottleneck** — ~18 s per repo on this box (it lists all remote files and checks every local blob's etag against the Hub). Do not call it in a loop unless you want 20+ s overhead per repo.
* Per-file `hf download --include <file>` = one CLI process per blob (each spawns Python + imports `huggingface_hub` ≈ 30–60 ms) → **~3 min for the first repo alone**, unacceptably slow.
* One `hf download` per repo = **1–2 s per repo** on this box, because the CLI skips unchanged files internally and only pays import cost once.
* The current script is already at option 1 (one call per repo). If it re-downloads content you deleted deliberately, see below.

## Current open issue

The `update-hf-cache.sh` script **re-downloads missing files** (from the deletions above). For `LiquidAI/LFM3-1.7B-GGUF` this means ~7 GB of redundant gguf quants will be pulled back from the Hub while re-checking. If that is not wanted, option 2 must be implemented: skip repos/files absent from the cache and only refresh present ones, via per-file etag checks (Python `huggingface_hub` API in one process) instead of CLI subprocesses.

## Useful commands

```bash
# list cached repos + missing file counts
hf cache list --show-warnings
for r in $(hf cache list --format json | python3 -c "import sys,json; print('\n'.join(d['repo_id'] for d in json.load(sys.stdin)))"); do
  echo "$r : $(hf cache verify $r 2>&1 | grep -oP 'Warning: \K[0-9]+' || echo 0) missing"
done

# check a single repo (slow, ~18 s on this box)
hf cache verify <repo> --format json

# refresh one repo (fast, skips unchanged)
hf download <repo> --type model --format human

# remove a cached repo or file safely (never raw `rm` on blobs — snapshot symlinks go dangling)
hf cache rm hf://models/<repo>/<file> --yes
```
