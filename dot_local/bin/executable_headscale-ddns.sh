#!/bin/bash
# Update the existing hosting.de DDNS host using its standard dyndns API.
# Required environment (from ~/.config/headscale/ddns.env, mode 0600):
#   DDNS_USER, DDNS_PASSWORD, DDNS_HOSTNAME=spore.esserjan.de
set -euo pipefail

# The systemd unit uses an optional EnvironmentFile so the timer can be
# enabled before credentials exist. A partial configuration is still an error.
DDNS_ENV_FILE="/home/jan/.config/headscale/ddns.env"
if [[ ! -f "${DDNS_ENV_FILE}" && -z "${DDNS_USER:-}" && -z "${DDNS_PASSWORD:-}" && -z "${DDNS_HOSTNAME:-}" ]]; then
    echo "DDNS credentials are not configured; skipping update." >&2
    exit 0
fi

: "${DDNS_USER:?DDNS_USER is required}"
: "${DDNS_PASSWORD:?DDNS_PASSWORD is required}"
: "${DDNS_HOSTNAME:?DDNS_HOSTNAME is required}"

# Let the DDNS server use the request's source address if the public-IP
# lookup is unavailable. Do not log credentials or the response headers.
update_url="https://ddns.hosting.de/nic/update?hostname=${DDNS_HOSTNAME}"
public_ip="$(curl -q -fsS --max-time 15 https://api.ipify.org 2>/dev/null || true)"
if [[ "${public_ip}" =~ ^([0-9]{1,3}\.){3}[0-9]{1,3}$ ]]; then
    update_url+="&myip=${public_ip}"
fi

# Pass credentials through curl's stdin configuration, not its argument list.
# Escape backslashes and quotes for curl's config parser.
curl_user="${DDNS_USER//\\/\\\\}"
curl_user="${curl_user//\"/\\\"}"
curl_password="${DDNS_PASSWORD//\\/\\\\}"
curl_password="${curl_password//\"/\\\"}"
if ! response="$(printf 'user = "%s:%s"\n' "${curl_user}" "${curl_password}" |
    curl -q -fsS --max-time 20 --config - "${update_url}")"; then
    echo "hosting.de DDNS request failed" >&2
    exit 1
fi
response="${response//$'\r'/}"
case "${response}" in
    good*|nochg*)
        ;;
    *)
        printf 'hosting.de DDNS update rejected: %s\n' "${response}" >&2
        exit 1
        ;;
esac
