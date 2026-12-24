#!/bin/bash
# run_once_5_aitools_9sdcpp.sh — make sure sd.cpp is compiled (build-cuda).
#
# Gated to hasnvidia hardware only (commons/gpu-detect.sh: has_nvidia()). Not
# gated on hostname — any box with an NVIDIA GPU may need this.
# Idempotent: exits 0 immediately when build-cuda/bin/sd-cli exists and is
# executable; otherwise (re)configures and builds via cmake + ccache.
#
# Assert function after setup:
#   ~/projs/stable-diffusion.cpp/build-cuda/bin/sd-cli --help >/dev/null && echo "sd-cli OK"
#   ~/.local/bin/switch-ai-backend.sh instruct        # llama healthy (default backend back up)

set -o pipefail
source "${CHEZMOI_SOURCE_DIR:-$HOME/.local/share/chezmoi}/commons/gpu-detect.sh"

log() { echo "$(basename "$0"): $*"; }

if ! has_nvidia; then
    log "no NVIDIA GPU present — nothing to do (sd-cli not needed on this box)"
    exit 0
fi

SD_DIR="$HOME/projs/stable-diffusion.cpp"
BUILD="$SD_DIR/build-cuda"
SD_CLI="$BUILD/bin/sd-cli"
NCPUS="$(grep -c '^processor' /proc/cpuinfo 2>/dev/null || echo 4)"

if [ -x "$SD_CLI" ]; then
    log "sd-cli already built: $SD_CLI — nothing to do"
    exit 0
fi

log "sd.cpp not built — cloning/building (this can take a while)"
if [ ! -d "$SD_DIR/.git" ]; then
    rm -rf "$SD_DIR"
    git clone https://github.com/leejet/stable-diffusion.cpp.git "$SD_DIR"
fi
cmake -B "$BUILD" "$SD_DIR" -DGGML_CUDA=ON -DCMAKE_BUILD_TYPE=Release -DGGML_CCACHE=ON
cmake --build "$BUILD" --config Release -j "$NCPUS"

if [ ! -x "$SD_CLI" ]; then
    log "ERROR: build finished but $SD_CLI is missing/not executable"
    exit 1
fi
log "sd-cli built and ready: $SD_CLI"
