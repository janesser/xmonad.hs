#!/bin/bash

if command -v pacman >/dev/null; then
    sudo pacman -Syu --no-confirm
fi

if command -v yay >/dev/null; then
    yay -Syu --no-confirm
fi
