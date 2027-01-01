#!/bin/bash

# Strip the app-mutated win_width=/win_height= keys from pcmanfm.conf before
# apply; stash them in a sidecar so the after hook can restore them.

for f in $(find ~/.config/pcmanfm -type f -name 'pcmanfm.conf'); do
    if [[ -f $f ]] && [[ -n $(grep -E '^win_(width|height)=' $f) ]]; then
        grep -E '^win_(width|height)=' $f > $f.wingeometry # keep order
        echo written to $f.wingeometry
        sed -i -E '/^win_(width|height)=/d' $f
        echo removed win_*geometry from $f
    fi
done
