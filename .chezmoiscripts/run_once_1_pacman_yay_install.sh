#!/bin/bash

if command -v pacman >/dev/null; then
    sudo pacman -Syy
    sudo pacman -S --noconfirm --needed \
        signal-desktop \
        nextcloud-client \
        keepassxc \
        helix \
        rustdesk \
        wakeonlan \
        lazygit \
        librewolf

    if ! grep -E '^\[repo\]' /etc/pacman.conf; then
        echo installing lan-repo
        DISTRO="$(lsb_release -i|awk '{print $3;}')"
        sudo install "$CHEZMOI_SOURCE_DIR/etc/pacman.conf.$DISTRO" /etc/pacman.conf
    else
        echo lan repo already configured.
    fi

    sudo pacman -Syy
    sudo pacman -S --noconfirm --needed \
        hylki-bin \
        rencal-bin \
        signal-tauri-bin \
        zapfast-bin \
        texstudio miktex-bin
else
    echo not installing with pacman here.
fi

if command -v yay >/dev/null; then
    yay -Syy
    yay -S --noconfirm --needed \
        cnrdrvcups-lb-bin \
        rptui-bin
else
    echo not building with yay here.
fi

if command -v omarchy >/dev/null; then
    omarchy plugin add https://github.com/jesusarchive/omarchy-dynamic-menu.git --enable --yes
    omarchy plugin add https://github.com/TheMogli/ToDoma.git --enable --yes
else
    echo not installing omarchy plugins here.
fi

exit 0
