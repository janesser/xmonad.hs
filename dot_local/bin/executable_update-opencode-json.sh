#!/usr/bin/env bash
set -euo pipefail

# update-opencode-json.sh
# Keeps ~/.config/opencode/opencode.json in sync with what is actually served.
#
# 1. Strata providers (declarative, applied without confirmation): lists every
#    declared Strata variant — whether or not its server is currently up — as
#    one provider per slot ("strata-card1", "strata-card1-qwen4",
#    "strata-card2-qwen4", "strata-card2-mistral5"). Endpoints come from the
#    saved Strata profiles
#    (`strata profile list`/`show`: overrides win over the run config); nothing
#    is probed. The fixed slot map is identity + fallback only. Hand-tuned
#    model entries are left untouched; the legacy single "strata-card2"
#    provider is removed once it holds only generated entries.
#
# 2. llama.cpp models (confirmation required): syncs the models section with
#    llama's cache list. Stale entries (modelID no longer in llama's seen
#    cache) are reported and, on interactive confirmation, removed; cached-but-
#    unlisted models are also offered: on confirmation (or with --yes) they are
#    added under the provider that holds the most models, as clearly-marked
#    generated entries (key prefix "auto-", minimal capabilities, no limit
#    block - hand-tune afterwards). Providers whose key starts with "strata-"
#    are served by Strata, not llama.cpp, so they are exempt from the stale
#    check and never receive generated entries.
#
# If stdin is not a TTY and --yes was not given, the confirmation-gated llama
# operations are skipped with a notice; the strata providers are still ensured.
#
# Usage: update-opencode-json.sh [--yes]
# Exit codes: 0 = ok (changes applied, or nothing to do); 1 = bad environment
# or a write failed.

fail() { echo "error: $1" >&2; exit 1; }

assume_yes=0
for arg in "$@"; do
  case "$arg" in
    --yes|-y) assume_yes=1 ;;
    -h|--help) echo "usage: $(basename "$0") [--yes]"; exit 0 ;;
    *) fail "unknown argument: $arg (usage: $(basename "$0") [--yes])" ;;
  esac
done

command -v python3 >/dev/null 2>&1 || fail "python3 not found in PATH"

cfg="$HOME/.config/opencode/opencode.json"
[ -f "$cfg" ] || fail "config not found: $cfg"

# Host-aware Strata endpoint: OPENCODE_STRATA_HOST wins; otherwise a local
# strata CLI means this host serves strata itself (bare/LAN name, e.g.
# cyberkleiber), while mesh clients get the tailnet FQDN. Rootless mesh
# clients reach the FQDN through tailscaled's local proxy (see hint below).
if [ -n "${OPENCODE_STRATA_HOST:-}" ]; then
  strata_host="$OPENCODE_STRATA_HOST"
elif command -v strata >/dev/null 2>&1; then
  strata_host="cyberkleiber"
else
  strata_host="cyberkleiber.spore.tailnet"
fi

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
# 1. Strata providers (declarative, applied without confirmation): lists every
#    declared Strata variant, live or not — endpoints come from the saved
#    profiles, nothing is probed. Slot identity (id/label/model key) is fixed
#    below; hand-tuned model entries survive; the legacy single "strata-card2"
#    is removed once it holds only generated entries.
# ------------------------------------------------------------------------------
ensure_strata_providers() {
  local report
  if ! report=$(CFG_PATH="$cfg" STRATA_HOST="$strata_host" python3 - <<'PY'
import json, os, subprocess, sys

path = os.environ["CFG_PATH"]
with open(path) as f: cfg = json.load(f)
providers = cfg.setdefault("providers", {})

HOST = os.environ.get("STRATA_HOST") or "cyberkleiber"
CTX, OUT_TOK = 131072, 8192
PACKAGE = "@opencode/ai/providers/openai-compatible"
GENERATED_KEYS = {"caveling-2-mini", "qwen4-ultra", "mistral5-ultra"}

# Fixed slot map — identity is never built from input. Every slot lists its
# declared Strata variant whether or not its server is up (no probing: purely
# declarative from the saved profiles). Fixed port/modelID are fallbacks only,
# for when no profile matches the slot or the strata CLI is unavailable.
# Profile-id substrings further narrow the match when several profiles serve
# the same model (the two qwen4 profiles share model_name qwen4-35b-a3b-ultra;
# "sxm2" vs "pcie" tells the cards apart). Empty tuple = no narrowing.
SLOTS = [
    # (provider id, label, model-identity substrings, profile-id substrings, fallback port, model key, fallback modelID)
    ("strata-card1",          "Card 1 (V100 SXM2 CUDA0)",           ("caveling",),  (),       8090, "caveling-2-mini", "inkling-2-mini-custom-caveling-2-mini"),
    ("strata-card1-qwen4",    "Card 1 (qwen4, V100 SXM2 CUDA0)",    ("qwen4",),     ("sxm2",), 8093, "qwen4-ultra",    "qwen4-35b-a3b-ultra"),
    ("strata-card2-qwen4",    "Card 2 (qwen4, V100 PCIe CUDA1)",    ("qwen4",),     ("pcie",), 8091, "qwen4-ultra",    "qwen4-35b-a3b-ultra"),
    ("strata-card2-mistral5", "Card 2 (mistral5, V100 PCIe CUDA1)", ("nemochonk",), (),       8092, "mistral5-ultra",  "nemochonk-ultra"),
]

def profile_decls():
    """[(model_name, port, host, profile_id)] declared by the saved Strata
    profiles (effective endpoint — profile overrides win over the run config).
    Returns [] when the strata CLI is missing or errors (caller falls back)."""
    decls = []
    try:
        r = subprocess.run(["strata", "profile", "list", "--json"],
                           capture_output=True, text=True, timeout=10)
        if r.returncode != 0:
            return decls
        ids = [p["id"] for p in json.loads(r.stdout).get("profiles", [])]
    except Exception:
        return decls
    for prof_id in ids:
        try:
            r = subprocess.run(["strata", "profile", "show", prof_id, "--json", "--effective"],
                               capture_output=True, text=True, timeout=10)
            if r.returncode != 0: continue
            plan = json.loads(r.stdout).get("plan", {})
            eff = plan.get("effective") or {}
            model, port = plan.get("model_name"), eff.get("port")
            if not model or not port: continue
            decls.append((model, int(port), eff.get("host") or "", prof_id))
        except Exception:
            continue
    return decls

decls = profile_decls()

def pick(needles, pid_needles):
    """Declared endpoint for a slot, matched by model-identity substring and
    (when given) profile-id substring. LAN-wide bindings are preferred over
    loopback-only ones; None if no profile matches."""
    hits = [(m, p, h, i) for m, p, h, i in decls
            if any(n in m for n in needles)
            and (not pid_needles or any(n in i for n in pid_needles))]
    if not hits:
        return None
    return min(hits, key=lambda t: t[2] == "127.0.0.1")

def ensure_slot(pid, label, needles, pid_needles, fport, mkey, fid):
    hit = pick(needles, pid_needles)
    if hit:
        model, port, host = hit[0], hit[1], hit[2]
        note = "" if host != "127.0.0.1" else " — WARNING: profile binds 127.0.0.1 only (not LAN-reachable)"
    else:
        model, port, note = fid, fport, " — no matching profile, fixed fallback"
    baseURL = f"http://{HOST}:{port}/v1"
    want_name = f"{label} (:{port}, Strata)"
    entry = {"modelID": model,
             "capabilities": {"tools": True, "input": ["text"], "output": ["text"]},
             "limit": {"context": CTX, "output": OUT_TOK}}
    have = providers.get(pid)
    if have is None:
        providers[pid] = {"name": want_name, "package": PACKAGE,
                          "settings": {"baseURL": baseURL},
                          "models": {mkey: dict(entry)}}
        return True, f"listed ({model} @ :{port}){note}"
    changed = []
    have.setdefault("package", PACKAGE)
    if have.get("settings", {}).get("baseURL") != baseURL:
        have.setdefault("settings", {})["baseURL"] = baseURL
        changed.append(f"baseURL -> {baseURL}")
    if have.get("name") != want_name:
        have["name"] = want_name
        changed.append("name updated")
    models_dict = have.setdefault("models", {})
    cur = models_dict.get(mkey)
    if cur is not None and cur.get("modelID") == model:
        pass  # already correct (incl. any hand-tuning) — leave untouched
    elif not models_dict or (len(models_dict) == 1 and list(models_dict)[0] in GENERATED_KEYS):
        models_dict.clear()
        models_dict[mkey] = dict(entry)
        changed.append(f"model entry -> {model}")
    else:
        # Hand-tuned extras: leave them alone, but keep this slot's own entry in sync.
        models_dict[mkey] = dict(entry)
        changed.append(f"model entry -> {model}")
    return bool(changed), ("; ".join(changed) if changed else "unchanged") + note

# The legacy single "strata-card2" provider is superseded by the per-variant
# providers above; drop it once it holds only generated entries.
out = []
legacy = providers.pop("strata-card2", None)
all_changed = False
if legacy is not None:
    keys = set(legacy.get("models", {}))
    if keys and keys <= GENERATED_KEYS:
        all_changed = True
        out.append("strata-card2: removed (superseded by strata-card2-qwen4 / strata-card2-mistral5)")
    else:
        providers["strata-card2"] = legacy
        out.append("strata-card2: kept (has hand-tuned model entries) — remove manually if unwanted")

for pid, label, needles, pid_needles, fport, mkey, fid in SLOTS:
    ch, note = ensure_slot(pid, label, needles, pid_needles, fport, mkey, fid)
    all_changed = all_changed or ch
    out.append(f"{pid}: {note}")

if not all_changed:
    print("UNCHANGED")
    print("; ".join(out))
    sys.exit(0)
with open(path, "w") as f:
    json.dump(cfg, f, indent=2)
    f.write("\n")
print("CHANGED")
print("; ".join(out))
PY
  ); then
    echo "error: failed to ensure strata providers; aborting" >&2
    return 1
  fi
  local marker note
  marker=$(head -n1 <<<"$report")
  note=$(tail -n +2 <<<"$report")
  [ -z "$note" ] && note="no strata slots listed"
  echo "opencode.json: $note"
  if [ "$marker" = CHANGED ]; then
    # baseURLs are host-dependent (bare cyberkleiber where a strata CLI
    # exists, FQDN elsewhere) and the source is fleet-shared: re-adding here
    # would make the committed source oscillate last-writer-wins between the
    # two forms — and the FQDN form is unresolvable on cyberkleiber itself
    # (rootless/no-TUN). Host-dependent content must be re-added deliberately
    # after reviewing which host's form the shared source should hold. The
    # local ~/.config/opencode/opencode.json is already updated either way.
    if grep -q 'baseURL ->' <<<"$note"; then
      echo "warning: strata baseURL(s) changed — NOT chezmoi re-adding the fleet-shared source (host-dependent baseURLs; see script comment)." >&2
      echo "warning: review which host's baseURL form belongs in the source, then run 'chezmoi re-add $cfg' deliberately." >&2
    else
      chezmoi_readd "$cfg"
    fi
  fi
  if [ "$strata_host" = "cyberkleiber.spore.tailnet" ]; then
    echo "note: mesh FQDN base URLs — rootless clients must export HTTP_PROXY=http://localhost:1055 NO_PROXY=localhost,127.0.0.1 so tailscaled resolves+dials cyberkleiber.spore.tailnet"
  fi
}

# ------------------------------------------------------------------------------
# Sync the opencode.json models section with llama's cache list (moved here
# from update-hf-cache.sh). Stale entries (modelID no longer in llama's seen
# cache) are reported and, on interactive confirmation, removed; hand-tuned
# capabilities/limits elsewhere are left untouched. Cached-but-unlisted models
# are also offered: on confirmation (or with --yes) they are added under the
# provider that holds the most models, as clearly-marked generated entries
# (key prefix "auto-", minimal capabilities, no limit block - hand-tune
# afterwards). If stdin is not a TTY and --yes was not given, both operations
# are skipped with a notice.
# ------------------------------------------------------------------------------
sync_opencode_json() {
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
    if provider.startswith("strata-"): continue  # Strata-served, not in llama's cache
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
  # (the cache list does not say which card serves each model). Strata providers
  # are llama-cache-agnostic and never receive generated entries.
  local add_provider
  add_provider=$(python3 - "$cfg" <<'PY'
import json, sys
with open(sys.argv[1]) as f: cfg = json.load(f)
provs = [(k, v) for k, v in cfg.get("providers", {}).items() if not k.startswith("strata-")]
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
    if provider.startswith("strata-"): continue  # Strata-served, not in llama's cache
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
    echo "opencode.json: no non-strata providers in config; add skipped" >&2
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

ensure_strata_providers
sync_opencode_json