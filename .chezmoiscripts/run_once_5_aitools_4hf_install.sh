#!/bin/bash

source "$CHEZMOI_SOURCE_DIR/commons/mise_assert-uv.sh"

uv tool install --force hf
uv tool update-shell

hf skills add -g --force
