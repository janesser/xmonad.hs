#!/bin/bash

if command -v pacman >/dev/null; then
    echo "pacman upgrade (sudo)"
    sudo pacman -Syu
fi

if command -v yay >/dev/null; then
    yay -Syu
fi
