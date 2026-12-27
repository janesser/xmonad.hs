#!/usr/bin/env bash
set -euo pipefail

# update-opencode-json.sh
# Keeps ~/.config/opencode/opencode.json in sync with what is actually served.
#
# 1. Strata providers (declarative, applied without confirmation): learns which
#    Strata variants are serving right now and keeps "strata-card1" /
#    "strata-card2" pointed at what answers. Slot identity (provider id, label,
#    model key, engine arch) is fixed below; each slot's port/host is declared in
#    the saved Strata profiles (`strata profile list`/`show`: overrides win over
#    the run config), so moving a server to a new port needs no script edit —
#    the fixed ports are only the fallback when no profile matches or the strata
#    CLI is unavailable. Only the single generated model entry is ever replaced
#    (baseURL/name are declarative too); hand-tuned extra models are left
#    untouched, and dead slots leave their provider alone with a notice.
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
# 1. Strata providers (learned, applied without confirmation): probe each slot's
#    declared ports and keep "strata-card1" / "strata-card2" pointed at what
#    answers. Slot identity (id/label/model key/arch) is fixed below; ports come
#    from the saved Strata profiles (overrides win over the run config), with the
#    fixed ports as fallback. Hand-tuned extra models survive; the single
#    generated entry is replaced whenever the serving variant changed.
# ------------------------------------------------------------------------------
ensure_strata_providers() {
  local report
  if ! report=$(CFG_PATH="$cfg" python3 - <<'PY'
import json, os, subprocess, sys

path = os.environ["CFG_PATH"]
with open(path) as f: cfg = json.load(f)
providers = cfg.setdefault("providers", {})

HOST = "cyberkleiber"
# Slot identity is fixed (never built from input); the port/host a slot listens
# on is read from the saved Strata profiles at runtime. The fixed ports are
# only a fallback for when no profile matches or the strata CLI is unavailable.
# Card 1 has exactly one variant; card 2 serves one of two (llamacpp/sdcpp are
# not Strata and stay out of this list).
SLOTS = [("strata-card1", "Card 1 (V100 SXM2 CUDA0)", ("caveling",), 8090, "caveling-2-mini")]
CARD2_SLOTS = [("qwen4", ("qwen4",), 8091, "qwen4-ultra"),
               ("mistral5", ("nemochonk",), 8092, "mistral5-ultra")]
PACKAGE = "@opencode/ai/providers/openai-compatible"
GENERATED_KEYS = {"caveling-2-mini", "qwen4-ultra", "mistral5-ultra"}

def profile_ports():
    """model_name -> [(port, host)] declared by saved Strata profiles.

    Uses `strata profile list --json` + `profile show <id> --json --effective`
    (the plan's effective host/port win over the run config). Profiles that
    bind loopback-only are excluded: opencode clients need a LAN-wide URL.
    Returns {} when the strata CLI is missing or errors (caller falls back).
    """
    decls = {}
    try:
        out = subprocess.run(["strata", "profile", "list", "--json"],
                             capture_output=True, text=True, timeout=10)
        if out.returncode != 0:
            return decls
        ids = [p["id"] for p in json.loads(out.stdout).get("profiles", [])]
    except Exception:
        return decls
    for pid in ids:
        try:
            out = subprocess.run(["strata", "profile", "show", pid, "--json", "--effective"],
                                 capture_output=True, text=True, timeout=10)
            if out.returncode != 0: continue
            plan = json.loads(out.stdout).get("plan", {})
            eff = plan.get("effective") or {}
            port, model, host = eff.get("port"), plan.get("model_name"), eff.get("host")
            if not port or not model or host == "127.0.0.1": continue
            decls.setdefault(model, []).append((int(port), host))
        except Exception:
            continue
    return decls

def slot_candidates(decls, needles):
    """Declared (port, model_name) candidates for a slot, matched by model
    identity substrings (stable), plus the model name for served-ID checks."""
    out = []
    for model, ports in decls.items():
        if any(n in model for n in needles):
            out.extend((p, model) for p, _ in ports)
    return out

def probe(port):
    try:
        out = subprocess.run(["curl", "-fsS", "--max-time", "3",
                              f"http://127.0.0.1:{port}/v1/models"],
                             capture_output=True, text=True)
        if out.returncode != 0: return None
        data = json.loads(out.stdout)
        models = [m for m in data.get("data", []) if isinstance(m, dict)]
        return models or None
    except Exception:
        return None

def learned_entry(models, default_key):
    first = models[0] if models else {}
    arch = first.get("architecture") or {}
    context = first.get("max_context_length") or first.get("context_length") or 131072
    return {
        "key": default_key,
        "modelID": first.get("id") or "unknown-model",
        "capabilities": {"tools": True,
                         "input": arch.get("input_modalities") or ["text"],
                         "output": arch.get("output_modalities") or ["text"]},
        "limit": {"context": context, "output": 8192},
    }

def ensure_provider(pid, label, candidates, fallback_port, default_key):
    # candidates: [(port, model_name)] declared by profiles; empty -> fallback.
    # Every probe fails soft: a dead port (or dead server) is just skipped, the
    # slot keeps its previous config and the script carries on with the next one.
    tried = candidates or [(fallback_port, None)]
    seen = set()
    tried = [(p, m) for p, m in tried if not (p in seen or seen.add(p))]
    models = port = None
    for p, expect in tried:
        m = probe(p)
        if not m:
            continue  # port closed / server down — try the next candidate
        served = (m[0] or {}).get("id")
        if expect and served and served != expect:
            continue  # something else answers here — not this slot's server
        models, port = m, p
        break
    if not models:
        ports = ", ".join(f":{p}" for p, _ in tried)
        return pid, False, f"not serving on {ports} — left unchanged"
    learned = learned_entry(models, default_key)
    baseURL = f"http://{HOST}:{port}/v1"
    want_name = f"{label} (:{port}, Strata)"
    have = providers.get(pid)
    changed = []
    if have is None:
        providers[pid] = {
            "name": want_name,
            "package": PACKAGE,
            "settings": {"baseURL": baseURL},
            "models": {learned["key"]: {k: v for k, v in learned.items() if k != "key"}},
        }
        return pid, True, f"created ({learned['modelID']} @ :{port})"
    have.setdefault("package", PACKAGE)
    if have.get("settings", {}).get("baseURL") != baseURL:
        have.setdefault("settings", {})["baseURL"] = baseURL
        changed.append(f"baseURL -> {baseURL}")
    if have.get("name") != want_name:
        have["name"] = want_name
        changed.append(f"name -> {want_name}")
    models_dict = have.setdefault("models", {})
    if any(m.get("modelID") == learned["modelID"] for m in models_dict.values()):
        return pid, bool(changed), ("; ".join(changed) if changed else "unchanged")
    if not models_dict:
        models_dict[learned["key"]] = {k: v for k, v in learned.items() if k != "key"}
        changed.append(f"added model {learned['key']}")
        return pid, True, "; ".join(changed)
    if len(models_dict) == 1 and list(models_dict)[0] in GENERATED_KEYS:
        models_dict.clear()
        models_dict[learned["key"]] = {k: v for k, v in learned.items() if k != "key"}
        changed.append(f"model entry -> {learned['modelID']}")
        return pid, True, "; ".join(changed)
    # Hand-tuned extra entries: leave untouched, but flag the drift.
    return pid, bool(changed), f"serving ({learned['modelID']} @ :{port}) — model block left hand-tuned; update manually if it drifted"

decls = profile_ports()  # {} when strata CLI is unavailable -> fixed-port fallback

out = []
all_changed = False
for pid, label, needles, fallback_port, default_key in SLOTS:
    _, ch, note = ensure_provider(pid, label, slot_candidates(decls, needles),
                                  fallback_port, default_key)
    all_changed = all_changed or bool(ch)
    out.append(f"{pid}: {note}")

card2_tried = []
for variant, needles, fallback_port, default_key in CARD2_SLOTS:
    candidates = slot_candidates(decls, needles) or [(fallback_port, None)]
    card2_tried.extend(p for p, _ in candidates)
    _, ch, note = ensure_provider("strata-card2", f"Card 2 ({variant}, V100 PCIe CUDA1)",
                                  candidates, fallback_port, default_key)
    # A variant that isn't serving just lets the loop try the next one; only a
    # live variant updates the provider.
    if "not serving" not in note:
        all_changed = all_changed or bool(ch)
        out.append(f"strata-card2: {note} ({variant})")
        break
else:
    ports = ", ".join(f":{p}" for p in sorted(set(card2_tried))) or ":8091, :8092"
    out.append(f"strata-card2: not serving on {ports} — left unchanged")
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
  [ -z "$note" ] && note="nothing to learn (no strata slot serving)"
  echo "opencode.json: $note"
  if [ "$marker" = CHANGED ]; then
    chezmoi_readd "$cfg"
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