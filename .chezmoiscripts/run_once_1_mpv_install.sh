#!/bin/bash

if command -v mpv; then
    echo you have a mpv, reinstalling to potentially have the same/newer version.
fi

if command -v pacman; then
    # minimum setup for music.sh to work
    sudo pacman -S --noconfirm --needed mpv yt-dlp
fi