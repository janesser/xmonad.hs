#!/bin/bash
#
# update-pcmanfm-config.sh
#
# Fold the live pcmanfm config into the chezmoi-managed template, keeping the
# runtime win_width=/win_height= drift out of the repo (same scheme as
# update-evolution-sources.sh).
#
#   1. strip win_*geometry from the live conf (before hook)
#   2. re-add only the confs whose content actually changed
#      (win_*geometry-stripped) — pcmanfm rewrites the geometry on every
#      exit, so blindly re-adding would leave git noise
#   3. restore win_*geometry from the sidecars (after hook)
#
# Only pcmanfm.conf files are touched; the hook scripts and *.wingeometry
# sidecars are never re-added.

set -uo pipefail

CONFIG_DIR="$HOME/.config/pcmanfm"

# --- locate the chezmoi repo so we can find the hook scripts ----------------
find_repo_root() {
    # 1) ask chezmoi where its source tree lives
    if command -v chezmoi >/dev/null 2>&1; then
        local r
        r=$(chezmoi data 2>/dev/null | sed -n 's/.*"sourceDir"[[:space:]]*:[[:space:]]*"\(.*\)".*/\1/p' | head -n1)
        if [[ -n "$r" && -d "$r/.git" ]]; then
            printf '%s' "$r"; return 0
        fi
    fi
    # 2) walk up from the current directory to a git work tree
    local d=$PWD
    while [[ "$d" != "/" ]]; do
        if [[ -d "$d/.git" ]]; then printf '%s' "$d"; return 0; fi
        d=$(dirname "$d")
    done
    # 3) well-known default
    if [[ -d "$HOME/.local/share/chezmoi/.git" ]]; then
        printf '%s' "$HOME/.local/share/chezmoi"; return 0
    fi
    return 1
}

if ! repo_root=$(find_repo_root); then
    echo "update-pcmanfm-config: could not locate the chezmoi repo (run me from the repo, or install it under ~/.local/share/chezmoi)" >&2
    exit 1
fi

hook_dir="$repo_root/dot_config/private_pcmanfm/private_default"
before_hook="$hook_dir/run_before_any_pcmanfm_file_applies.sh"
after_hook="$hook_dir/run_after_z_last_file_was_applied.sh"

# --- both hooks must be present before we touch anything -------------------
for hook in "$before_hook" "$after_hook"; do
    if [[ ! -r "$hook" ]]; then
        echo "update-pcmanfm-config: required hook missing or unreadable: $hook" >&2
        exit 1
    fi
done

if [[ ! -d "$CONFIG_DIR" ]]; then
    echo "update-pcmanfm-config: config dir not found: $CONFIG_DIR" >&2
    exit 1
fi

echo "update-pcmanfm-config: repo=$repo_root"

# --- 1. strip the runtime win_*geometry= lines ------------------------------
echo "update-pcmanfm-config: [1/3] stripping win_*geometry (before hook)"
bash "$before_hook"

# --- 2. re-add only the confs whose content genuinely changed ---------------
echo "update-pcmanfm-config: [2/3] re-adding changed confs"
readded=0
skipped_match=0
while IFS= read -r -d '' f; do
    [[ "$f" == *pcmanfm.conf ]] || continue
    if grep -qE '^win_(width|height)=' "$f" 2>/dev/null; then
        echo "  skip (still has win_*geometry): $f"
        continue
    fi
    # Compare the committed template against the live file, both with the
    # runtime win_*geometry= lines removed. Only re-add on a real diff.
    tmpl=$(mktemp)
    live=$(mktemp)
    chezmoi cat "$f" >"$tmpl" 2>/dev/null
    sed -E '/^win_(width|height)=/d' "$f" >"$live" 2>/dev/null
    if ! diff -q "$tmpl" "$live" >/dev/null 2>&1; then
        if command -v chezmoi >/dev/null 2>&1; then
            if chezmoi re-add "$f"; then
                echo "  re-added (changed): $f"
                readded=$((readded + 1))
            elif chezmoi add "$f"; then
                echo " added (new): $f"
            else
                echo "  warn: chezmoi re-add failed for $f" >&2
            fi
        else
            echo "  warn: chezmoi not found on PATH; skipping $f" >&2
        fi
    else
        skipped_match=$((skipped_match + 1))
    fi
    rm -f "$tmpl" "$live"
done < <(find "$CONFIG_DIR" -type f -name 'pcmanfm.conf' -print0)
echo "  re-added: $readded, unchanged-skipped: $skipped_match"

# --- 3. restore win_*geometry from the sidecars ------------------------------
echo "update-pcmanfm-config: [3/3] restoring win_*geometry (after hook)"
bash "$after_hook"

echo "update-pcmanfm-config: done"
