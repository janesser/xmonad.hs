#!/bin/bash

# Restore the stashed win_width=/win_height= keys from the sidecar, inserting
# them right under [ui] (appending at EOF would land them inside the last
# section instead).

for f in $(find ~/.config/pcmanfm -type f -name 'pcmanfm.conf'); do
    if [[ -f $f ]] && [[ -f $f.wingeometry ]]; then
        sidecar=$f.wingeometry
        if grep -qE '^win_(width|height)=' $f; then
            echo win_*geometry already patched
        else
            sed -i "/^\[ui\]/r $sidecar" $f
            echo writing win_*geometry back to $f
        fi
        rm -f $sidecar
    fi
done
