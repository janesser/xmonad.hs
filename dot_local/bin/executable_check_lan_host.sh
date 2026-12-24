#!/bin/bash

QUERY_HOST="$1"
echo "Checking for $QUERY_HOST in LAN DNS reach"

QUERY_RES="$(dig +short \"$QUERY_HOST\")"

if [[ "$QUERY_RES" ]]; then
  exit 0
else
  exit 1
fi
