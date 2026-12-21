#!/bin/bash

# Restore the stashed client*Version= keys from the sidecar, inserting them
# right under [General] (appending at EOF would land them inside the last
# section instead).

for f in $(find ~/.config/Nextcloud -maxdepth 1 -name '*.cfg'); do
    if [[ -f $f ]] && [[ -f $f.clientversion ]]; then
        sidecar=$f.clientversion
        if grep -qE '^client(Previous|Version)=' $f; then
            echo client*Version already patched
        else
            sed -i "/^\[General\]/r $sidecar" $f
            echo writing client*Version back to $f
        fi
        rm -f $sidecar
    fi
done
