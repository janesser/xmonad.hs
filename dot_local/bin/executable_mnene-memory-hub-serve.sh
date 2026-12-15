#!/usr/bin/env bash
# mnene-memory-hub-serve.sh — launcher for the mnene-memory-hub systemd unit.
#
# Resolves node (mise shims first, then the system path) and execs the canonical
# checkout's local tsx against the hub server entry. The unit is Type=exec, so
# this exec'd node process IS the unit's main process (the same pattern as the
# llama launchers).
set -euo pipefail

HUB_SRC="${HOME}/projs/mnene-memory-hub"

# --- resolve node --------------------------------------------------------------
NODE=""
for cand in \
    "${HOME}/.local/share/mise/shims/node" \
    /usr/bin/node; do
    if [ -x "${cand}" ] && "${cand}" --version >/dev/null 2>&1; then
        NODE="${cand}"
        break
    fi
done
if [ -z "${NODE}" ]; then
    echo "mnene-memory-hub: no usable node found (checked mise shims and /usr/bin)" >&2
    exit 1
fi

# --- sanity: checkout + tsx present -------------------------------------------
if [ ! -f "${HUB_SRC}/src/hub/server.ts" ]; then
    echo "mnene-memory-hub: checkout missing at ${HUB_SRC} — recreate the canonical mnene-memory-hub checkout" >&2
    exit 1
fi
if [ ! -x "${HUB_SRC}/node_modules/.bin/tsx" ]; then
    echo "mnene-memory-hub: tsx missing in ${HUB_SRC} — run 'npm ci' there first" >&2
    exit 1
fi

# cd into the checkout: server.ts uses a cwd-relative isMain check
# (argv[1] must stay relative for it to match import.meta.url), and tsx
# resolves node_modules relative to the invocation directory.
cd "${HUB_SRC}" && exec "${NODE}" node_modules/.bin/tsx src/hub/server.ts
