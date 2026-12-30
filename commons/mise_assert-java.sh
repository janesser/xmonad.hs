#!/bin/bash

mise use -g java

eval "$(mise activate bash)" # new shims available

echo java activated.
java --version