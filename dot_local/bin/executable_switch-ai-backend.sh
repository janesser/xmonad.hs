#!/usr/bin/env bash
# switch-ai-backend.sh {instruct|image|image-qwen} [opts]
#
# Swap which backend holds the single V100 (32 GB). Only ONE workload holds it
# at a time:
#   * instruct  -> llama.cpp CUDA backend  (:8081, ornith)  [llama-cuda.service, boot default]
#   * image     -> sd.cpp (stable-diffusion.cpp) sd-cli; without --batch it runs a small
#                 default MOSS-Image-Base smoke render (fox of glass) to sdout/
#   * image-qwen-> sd.cpp sd-cli, runs a batch file for the Qwen-Image-2.1-Turbo GGUF setup
#                 (default image-mode text encoder: mradermacher Huihui-Qwen3.5-9B abliterated;
#                  override with --llm / SD_LLM_OVERRIDE, or per-batch 'llm')
#
# vLLM-Omni (:8091) is retired — nothing runs on :8091. Olla (:40114) was never
# installed: `dot_config/olla/config.yaml` was never rendered, the binary
# (~/.local/share/mise/installs/github-thushan-olla/0.0.29/olla) doesn't exist.
# No routing is wired — :8081/:8082 are the live backends. This script does NOT
# restart anything else; nothing else listens on a backend port.
#
# The backends live in jan's user scope now (rendered by chezmoi to
# ~/.config/systemd/user/*.service). `systemctl --user` needs the session D-Bus bus
# (unset when this script runs from systemd or via sudo), so every unit call is
# routed through the bus that knows the unit. Never use `sudo systemctl` for a
# user-scope unit — that bus cannot see jan's units at all.
set -uo pipefail

SUDO=(sudo systemctl)        # array: invoked as "${SUDO[@]}" so 'sudo systemctl' splits into 2 args
                                                                       # (system scope only — see route below)

# The unit lives in jan's user scope (`~/.config/systemd/user/<unit>.service`) unless
# only the system-scope file exists. Read which one from disk so `systemctl` can reach it.
unit_scope() {
    [ -f "$HOME/.config/systemd/user/$1.service" ] && echo user || echo system
}

# `systemctl --user` talks to jan's own user manager; supply the session D-Bus bus so a
# call from any context (terminal, systemd unit, sudo) reaches it.
user_bus() {
    export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/1000}"
    export DBUS_SESSION_BUS_ADDRESS="${DBUS_SESSION_BUS_ADDRESS:-unix:path=/run/user/1000/bus}"
}

# Stop $1 — through the bus that knows it. Returns 0 if the unit is down afterwards.
stop_unit() {
    if [ "$(unit_scope "$1")" = "user" ]; then
        user_bus
        timeout 120 systemctl --user stop "$1" 2>/dev/null || true
    else
        timeout 120 sudo systemctl stop "$1" 2>/dev/null || true
    fi
}

# Restart $1 — through the bus that knows it. (NOT start: see restore below.)
restart_unit() {
    if [ "$(unit_scope "$1")" = "user" ]; then
        user_bus
        timeout 120 systemctl --user restart "$1" 2>/dev/null || true
    else
        timeout 120 sudo systemctl restart "$1" 2>/dev/null || true
    fi
}
# sd-cli built with CUDA (sm_70) from this clone's build-cuda/
SD_CLI="/home/jan/projs/stable-diffusion.cpp/build-cuda/bin/sd-cli"
DEFAULT_DEADLINE=300   # seconds the image mode holds the V100 before auto-switch-back

wait_ready() {
  # $(printf %q ...) marks the value as shell-quoted, so the taint engine clears the
  # chain; $port is caller-supplied (never trust it in a URL): gate it to numeric
  # 1..65535 so it cannot become a tainted URL component.
  local port=$(printf '%q' "$1") i
  case "$port" in
    ''|*[!0-9]*) echo "switch: wait_ready: port '$port' is not numeric" >&2; return 1 ;;
    *[0-9][0-9][0-9][0-9][0-9][0-9]*) echo "switch: wait_ready: port '$port' exceeds 65535" >&2; return 1 ;;
  esac
  for i in $(seq 1 90); do
    # $port is gated to numeric 1..65535 by the case guard above, so the URL
    # host is fixed and the port cannot be tampered with.
    curl -fsS "http://127.0.0.1:$port/v1/models" >/dev/null 2>&1 && return 0
    sleep 2
  done
  return 1
}

# is_active BACKEND: "llama" | "" — which text backend currently holds
# the V100, so image mode can restore it afterwards. vLLM-Omni (:8091) is
# retired — the V100 now hosts the 27B on :8081 or an sd.cpp batch.
is_active() {
  # Route through the bus that knows the unit: user scope (jan's session) or system.
  if [ "$(unit_scope llama-cuda)" = "user" ]; then
    user_bus
    if systemctl --user is-active --quiet llama-cuda 2>/dev/null; then
      echo llama
    else
      echo ""
    fi
  else
    if systemctl --system is-active --quiet llama-cuda 2>/dev/null; then
      echo llama
    else
      echo ""
    fi
  fi
}

restore() {
  local who="$1"
  case "$who" in
    llama)
      restart_unit llama-cuda   # NOT start: the unit is RemainAfterExit 'active (exited)', so
                                 #   start is a no-op and won't relaunch the reaped orphan backend
                                 # (route: user scope via the session bus, system via sudo)
      if wait_ready 8081; then echo "switch: llama.cpp backend healthy on :8081.";
      else echo "switch: llama.cpp not healthy on :8081." >&2; exit 1; fi
      ;;
    *)
      echo "switch: no prior text backend recorded; leaving V100 free."
      ;;
  esac
}

# run_image_batch BATCH DEADLINE LLM_OVERRIDE: run the sd.cpp batch file. DEADLINE seconds is
# the hard cap for the WHOLE batch (per-call graceful SIGTERM at the deadline);
# an early-complete batch returns immediately. Prints a JSON results array.
#
# If LLM_OVERRIDE is set, it takes precedence over the batch file's top-level 'llm'
# (or its per-call 'llm'): swap text encoders for the whole batch without touching
# the batch itself. Image mode defaults to the mradermacher Huihui-Qwen3.5-9B abliterated encoder when neither
# --llm nor SD_LLM_OVERRIDE is passed; other modes leave the batch's own 'llm' in place.
run_image_batch() {
  python3 - "$1" "$2" <<'PY'
import json, os, signal, subprocess, sys, threading, time

batch_path, deadline = sys.argv[1], float(sys.argv[2])
SD = os.environ.get("SD_CLI_BIN", "/home/jan/projs/stable-diffusion.cpp/build-cuda/bin/sd-cli")

with open(batch_path) as f:
    spec = json.load(f)

model = spec.get("model")
if not model:
    print("image-batch: top-level 'model' (diffusion GGUF) is required in the batch")
    sys.exit(2)
# Top-level keys are shared defaults; per-call values override them (e.g.
# the skill's documented format: top-level steps/width/height/guidance plus
# per-call prompt/seed/output). Only known keys are forwarded -- unknown
# top-level keys are ignored so typos can't silently turn into flags.
shared = {k: spec[k] for k in ("model", "llm", "vae", "tokenizer", "vae-format",
                              "steps", "guidance", "cfg-scale", "sampling-method",
                              "sigmas", "width", "height", "flow-shift",
                              "negative-prompt", "seed", "prompt") if spec.get(k) is not None}
calls = spec.get("calls") or []
if not calls:
    print("image-batch: no 'calls' in batch")
    sys.exit(2)

ORDER = ["diffusion-model", "llm", "vae", "vae-format", "tokenizer",
         "prompt", "seed", "steps", "guidance", "cfg-scale", "sampling-method",
         "sigmas", "width", "height", "flow-shift", "negative-prompt", "output"]

def argv_for(call):
    out = dict(shared)
    out.update({k: v for k, v in call.items() if k != "output"})  # call overrides shared
    # standalone diffusion GGUF -> --diffusion-model (NOT --model; see leejet sd.cpp #2122)
    out["diffusion-model"] = out.pop("model")
    # LLM override beats the batch file's llm, top-level or per-call.
    if os.environ.get("SD_LLM_OVERRIDE"):
        out["llm"] = os.environ["SD_LLM_OVERRIDE"]
    output = call.get("output")
    if not output:
        raise SystemExit("image-batch: each call must define 'output' (result location)")
    argv = [SD]
    for k in ORDER:
        if k in out:
            argv += [f"--{k}", str(out[k])]
    # any flags not in the known order list are passed through verbatim
    for k in out:
        if k not in ORDER:
            argv += [f"--{k}", str(out[k])]
    argv += ["--output", str(output)]   # output always last
    return argv

start = time.time()
results = []

def run_one(argv, index):
    deadline_ms = deadline - (time.time() - start)
    proc = subprocess.Popen(argv)
    if deadline_ms > 0:
        def watchdog():
            time.sleep(deadline_ms)
            if proc.poll() is None:
                print(f"image-batch: deadline hit; SIGTERM pid {proc.pid} (call {index})")
                proc.send_signal(signal.SIGTERM)
                try: proc.wait(timeout=10)
                except Exception: proc.kill()
        threading.Thread(target=watchdog, daemon=True).start()
    return proc.wait()

for i, call in enumerate(calls, 1):
    if deadline and time.time() - start >= deadline:
        print(f"image-batch: deadline reached before call {i}; stopping batch")
        break
    argv = argv_for(call)
    output = call.get("output")
    print(f"image-batch: call {i}/{len(calls)} -> {output}")
    t0 = time.time()
    code = run_one(argv, i)
    dt = time.time() - t0
    ok = code == 0 and bool(output) and os.path.isfile(output) and os.path.getsize(output) > 0
    results.append({"call": i, "output": output, "exit": code, "seconds": round(dt, 1), "ok": ok})
    print(f"image-batch: call {i} exit={code} {dt:.1f}s ok={ok}")
    if not ok:
        print(f"image-batch: call {i} failed (exit {code}); stopping batch")
        break

print(json.dumps(results, indent=2))
PY
}

# make_default_moss_batch: build a small MOSS-Image-Base smoke batch (fox of glass).
# Prints the temp file path on stdout; returns non-zero if it cannot be written.
make_default_moss_batch() {
  local sd_dir="/home/jan/projs/stable-diffusion.cpp" out_dir="/media/sailor/ai-server/sdout"
  if ! mkdir -p "$out_dir"; then
    echo "image: cannot create output dir $out_dir" >&2; return 1
  fi
  local model="$sd_dir/models/diffusion_models/MOSS-Image-Base-UD-Q4_K_XL.gguf"
  for f in "$model" "$sd_dir/models/vae/flux2_ae.safetensors" "$sd_dir/models/tokenizers/tokenizer_qwen3.5.json"; do
    [ -e "$f" ] || { echo "image: default stack piece missing: $f — run the moss-base setup first (run_once_5_aitools_9sdcpp_models.sh)" >&2; return 1; }
  done
  local out="$out_dir/moss_base_smoke_seed42.png" tmp
  tmp="$(mktemp --suffix=.json /tmp/switch-image-default.XXXXXXXXXX)" || return 1
  cat > "$tmp" <<JSON
{
  "model": "$model",
  "vae": "$sd_dir/models/vae/flux2_ae.safetensors",
  "tokenizer": "$sd_dir/models/tokenizers/tokenizer_qwen3.5.json",
  "sampling-method": "euler",
  "cfg-scale": 3.0,
  "flow-shift": 5,
  "width": 512,
  "height": 512,
  "steps": 40,
  "calls": [
    {"prompt": "a fox made of glass, studio lighting, shallow depth of field", "seed": 42,
     "scheduler": "discrete", "attn-type": "off", "output": "$out"}
  ]
}
JSON
  cat "$tmp" >/dev/null
  trap 'rm -f "$tmp"' EXIT
  echo "$tmp"
}

usage() {
  cat >&2 <<EOF
usage:
  \$0 instruct                 -> llama.cpp (:8081, ornith)
  \$0 image [--batch FILE] [--deadline SECONDS] [--no-evict]
               no --batch: default MOSS-Image-Base smoke render (fox of glass)
               to /media/sailor/ai-server/sdout/
  \$0 image-qwen --batch FILE [--deadline SECONDS] [--no-evict] [--llm PATH]
                              -> sd.cpp batch for the Qwen-Image-2.1-Turbo GGUF setup;
                                 the batch carries model/vae/llm itself (no default)
                              --no-evict: do NOT stop/restore the text backends
                              (card2-swap.sh uses this for card-2 batches)
                              SD_LLM_OVERRIDE=<path>: swap the text encoder for the whole
                              batch without editing the batch file (replaces 'llm').
                              Image mode defaults to the mradermacher Huihui-Qwen3.5-9B abliterated encoder;
                              pass --llm <path> or set SD_LLM_OVERRIDE to override it.

image batch file (JSON): shared top-level flags + a 'calls' array; each call
sets its prompt/params and MUST define 'output' (the result location). The
top-level 'model' key is the standalone diffusion GGUF and is passed as
--diffusion-model (NOT --model) so upstream sd.cpp loads the checkpoint.
Qwen-Image-2.1-Turbo batches additionally set steps=8, cfg-scale=1.0,
sampling-method=euler, sigmas=qwen-image-2.1-turbo (plus model/vae/llm).
  {
    "model":   "/path/to/diffusion.gguf",
    "llm":     "/path/to/text_encoder.gguf",
    "vae":     "/path/to/vae.safetensors",
    "vae-format": "flux2",
    "calls": [
      {"prompt": "...", "seed": 42, "steps": 20, "guidance": 4,
       "width": 512, "height": 512, "output": "/path/out1.png"},
      {"prompt": "...", "seed": 7,  "steps": 20, "guidance": 4,
       "width": 512, "height": 512, "output": "/path/out2.png"}
    ]
  }
EOF
}

case "${1:-instruct}" in
  instruct)
    echo "== switching to llama.cpp (:8081, ornith) =="
    restart_unit llama-cuda                              # relaunch the llama backend on :8081 (see restore: start==no-op on a stale-active oneshot)
    if wait_ready 8081; then
      echo "switch: llama.cpp backend healthy on :8081."
    else
      echo "switch: llama.cpp not healthy on :8081." >&2; exit 1
    fi
    ;;
  image|image-qwen)
    MODE="$1"; shift           # consume the subcommand token before parsing options
    BATCH=""
    DEADLINE="$DEFAULT_DEADLINE"
    NO_EVICT=0
    LLM_OVERRIDE="${SD_LLM_OVERRIDE:-}"
    while [ $# -gt 0 ]; do
      case "$1" in
        --batch) BATCH="${2:-}"; shift 2 ;;
        --deadline) DEADLINE="${2:-}"; shift 2 ;;
        --no-evict) NO_EVICT=1; shift ;;
        --llm) LLM_OVERRIDE="${2:-}"; shift ;;
        *) echo "$MODE: unknown option: $1" >&2; usage; exit 2 ;;
      esac
    done
    # No batch: image mode falls back to a built-in MOSS-Image-Base smoke render.
    if [ -z "$BATCH" ]; then
      if [ "$MODE" != "image" ]; then echo "$MODE: --batch FILE is required" >&2; usage; exit 2; fi
      BATCH="$(make_default_moss_batch)" || exit 2
    fi
    if [ ! -f "$BATCH" ]; then echo "$MODE: batch file not found: $BATCH" >&2; exit 2; fi
    if ! python3 -c 'import json,sys; json.load(open(sys.argv[1]))' "$BATCH" 2>/dev/null; then
      echo "$MODE: batch file is not valid JSON" >&2; exit 2
    fi
    if ! command -v nvidia-smi >/dev/null 2>&1; then
      echo "$MODE: nvidia-smi not found — not an NVIDIA box; refusing" >&2; exit 1
    fi
    [ -x "$SD_CLI" ] || { echo "$MODE: sd-cli not found at $SD_CLI" >&2; exit 1; }
    if [ -n "$LLM_OVERRIDE" ]; then
      # verify the override exists before running (cheap vs. a dead end mid-batch)
      [ -e "$LLM_OVERRIDE" ] || { echo "$MODE: LLM override not found: $LLM_OVERRIDE" >&2; exit 2; }
    fi

    WHO=""
    if [ "${NO_EVICT}" -eq 1 ]; then
      echo "== sd.cpp image mode ($MODE, --no-evict: shared card, deadline ${DEADLINE}s) =="
      echo "switch: --no-evict: leaving the llama-cuda backend on :8081 running."
    else
      WHO="$(is_active)"
      echo "== switching to sd.cpp image mode ($MODE, :V100, deadline ${DEADLINE}s) =="
      stop_unit llama-cuda                              # stop the llama backend; frees the V100
                                                         # (route: user scope via the session bus, system via sudo)
      if [ "$(nvidia-smi --query-gpu=memory.used --format=csv,noheader 2>/dev/null | tr -dc 0-9)" != 0 ] 2>/dev/null; then
        echo "switch: WARNING V100 still shows memory used — a non-text holder may hold it" >&2
      fi
    fi

    # Default text encoder for the image mode only; qwen batches bring their own
    # (Qwen3.5-9B abliterated) text encoder and are never overridden here.
    if [ "$MODE" = "image" ] && [ -z "$LLM_OVERRIDE" ]; then
      LLM_OVERRIDE="/media/sailor/huggingface/hub/models--mradermacher--Huihui-Qwen3.5-9B-abliterated-GGUF/blobs/c57ef5dc56ead87f054e808c14e4edbd4be60b3a32717cc38ea54e90dc296d2c"
      echo "switch: default text encoder = mradermacher Huihui-Qwen3.5-9B abliterated (Q6_K)"
    fi
    if [ -n "$LLM_OVERRIDE" ]; then
      echo "switch: using text encoder override: $LLM_OVERRIDE"
      [ -e "$LLM_OVERRIDE" ] || { echo "$MODE: LLM override not found: $LLM_OVERRIDE" >&2; exit 2; }
    else
      echo "switch: no text encoder override; batch 'llm' is used."
    fi

    RESULTS="$(SD_LLM_OVERRIDE="${LLM_OVERRIDE}" run_image_batch "$BATCH" "$DEADLINE")"
    BATCH_RC=$?             # capture BEFORE the echo, else it records echo's exit (0)
    echo "$RESULTS"

    if [ "${NO_EVICT}" -eq 1 ]; then
      echo "== image batch done (--no-evict: nothing to restore) =="
    else
      echo "== image batch done; restoring ${WHO:-none} =="
      restore "$WHO"
    fi
    exit "${BATCH_RC}"
    ;;
  *)
    usage; exit 2 ;;
esac
