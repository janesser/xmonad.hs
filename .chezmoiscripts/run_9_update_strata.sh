#!/bin/bash

# SAFEGUARD: nala-only script. `nala` is an apt-flavoured package manager — on a
# pacman/yay box it does not exist, so skip silently instead of failing the whole
# `cz apply`.
command -v strata >/dev/null || exit 0

strata components update --yes