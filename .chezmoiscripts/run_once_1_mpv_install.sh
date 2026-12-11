#!/bin/bash

if [ "$(hostname)" != "lincopta" ]; then
    echo "⏭️  $(hostname) is not lincopta — mpv flatpak install is lincopta-only."
    exit 0
fi

if command -v mpv; then
    echo you have a mpv, reinstalling to potentially have the same/newer version.
fi

if command -v yay; then
    yay -S --noconfirm mpv
elif command -v apt; then
    sudo apt install -y flatpak
    flatpak remote-add -u --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
    flatpak install -u -y flathub io.mpv.Mpv
fi
