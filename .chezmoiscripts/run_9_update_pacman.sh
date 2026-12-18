#!/bin/bash

# SAFEGUARD: `omarchy` only exists on pacman/yay boxes — skip silently on apt/nala/snap
# boxes instead of failing the whole `cz apply`.

if command -v omarchy >/dev/null; then
    echo "Updating Omarchy now, next sudo legitimation will be requested."
    omarchy update -y # FIXME bad sudo usage for now
fi

if command -v pacman >/dev/null; then
    echo "pacman upgrade (sudo)"
    sudo pacman -Syu
fi

if command -v yay >/dev/null; then
    yay -Syu
fi
