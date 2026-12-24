#!/bin/bash

QUERY_HOST="$1"
echo "Checking for $QUERY_HOST in LAN DNS reach"

QUERY_RES="$(dig +short \"$QUERY_HOST\")"

if [[ "$QUERY_RES" ]]; then
  exit 1
else
  exit 0 # should trigger match rule
fi
