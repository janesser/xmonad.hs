#!/bin/bash

if command -v pacman >/dev/null; then
    sudo pacman -Syu --noconfirm
fi

if command -v yay >/dev/null; then
    yay -Syu --noconfirm
fi
