#!/bin/bash

command -v pacman && sudo pacman -S --noconfirm --needed vscodium || echo not pacman to install vscodium

command -v apt >/dev/null || exit 0

sudo extrepo enable vscodium
sudo apt update
sudo apt install -y codium
