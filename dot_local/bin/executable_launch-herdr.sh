#!/bin/bash

TERM_EMULATOR=""
if command -v x-terminal-emulator 2>/dev/null; then
    TERM_EMULATOR="x-terminal-emulator"
elif command -v alacritty 2>/dev/null; then
    TERM_EMULATOR="alacritty"
elif command -v foot 2>/dev/null; then
    TERM_EMULATOR="foot"
else
    echo "launch-herdr: Could not determine terminal-emulator, aborting." >&2
    exit 1
fi

# 1. Assert: ssh-agent.service is active.
if ! systemctl --user is-active ssh-agent >/dev/null 2>&1; then
    echo "launch-herdr: ssh-agent.service is not active" >&2
    exit 1
fi

export SSH_AUTH_SOCK=/run/user/1000/ssh-agent.socket

# 2. Assert: keys loaded — `ssh-add` in a terminal if the agent has none.
if ! ssh-add -l >/dev/null 2>&1; then
    echo "launch-herdr: no SSH keys loaded, loading one with ssh-add" >&2
    "$TERM_EMULATOR" -e ssh-add >/dev/null 2>&1 || true
fi

# Re-check after the prompt window closes.
if ! ssh-add -l >/dev/null 2>&1; then
    echo "launch-herdr: no SSH keys loaded, cannot manage remote hosts" >&2
    exit 1
fi

# 3. Keys are present; start herdr, letting it take over SSH auth.
#    Use -e so the terminal emulator treats 'herdr' as a command instead of a
#    shell: zutty otherwise validates the argument against /etc/shells, fails
#    for herdr, and unsets SHELL — which is why new panes fell back to /bin/sh.
exec "$TERM_EMULATOR" -e herdr
