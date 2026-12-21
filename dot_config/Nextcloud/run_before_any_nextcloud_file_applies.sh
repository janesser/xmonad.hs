#!/bin/bash

# Strip the app-mutated client*Version= keys from nextcloud.cfg before apply;
# stash them in a sidecar so the after hook can restore them.

for f in $(find ~/.config/Nextcloud -maxdepth 1 -name '*.cfg'); do
    if [[ -f $f ]] && [[ -n $(grep -E '^client(Previous|Version)=' $f) ]]; then
        grep -E '^client(Previous|Version)=' $f > $f.clientversion # keep order
        echo written to $f.clientversion
        sed -i -E '/^client(Previous|Version)=/d' $f
        echo removed client*Version from $f
    fi
done
