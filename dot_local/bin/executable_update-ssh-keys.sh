#!/bin/bash
# update-ssh-keys.sh — guided SSH key renewal (user keys only, never /etc/ssh).
# Spec: chezmoi repo discoveries/ssh-key-rotation.md (mutual reference).
# Triggered when the active user key fails type conformance or age > 90 days.
# Usage: --check | --fleet | interactive (default)
set -euo pipefail
SSH_DIR="$HOME/.ssh"; CONF="$HOME/.config/ssh-renewal"
STATE="$HOME/.local/state/ssh-renewal/state"; ATTIC="$SSH_DIR/attic"
MAX_AGE=90; DEFAULT_TYPE=ed25519
log(){ printf '%s\n' "$*"; }; warn(){ printf 'warning: %s\n' "$*" >&2; }
die(){ printf 'error: %s\n' "$*" >&2; exit 1; }
confirm(){ local p="$1" d="${2:-N}" a; read -rp "$p [$d] " a || return 1; a=${a:-$d}; [[ "$a" =~ ^[Yy] ]]; }
fp_of(){ ssh-keygen -lf "$1" 2>/dev/null | awk '{print $2}'; }
type_of(){ ssh-keygen -lf "$1" 2>/dev/null | grep -oE '\([A-Z0-9-]+\)' | tr -d '()' | tr 'A-Z' 'a-z'; }
days_old(){ local f="$1" now m; now=$(date +%s); m=$(stat -c %Y "$f" 2>/dev/null || echo 0); echo $(((now-m)/86400)); }
normalize(){ case "$1" in p-384|p384|ec384) echo ecdsa;; *) echo "$1";; esac; }
recommended(){ [ -f "$CONF/type" ] && tr -s '[:space:]' ' ' < "$CONF/type" | sed 's/^ //; s/ $//' || echo "$DEFAULT_TYPE"; }
key_name(){ case "$1" in ecdsa) echo id_ecdsa;; ed25519) echo id_ed25519;; rsa) echo id_rsa;; *) echo "id_$1";; esac; }
first_type(){ local t; t=$(recommended | awk '{print $1}'); normalize "$t"; }
default_key(){ echo "$SSH_DIR/$(key_name "$(first_type)")"; }
hosts(){ [ -f "$CONF/select" ] && grep -E '^\s*host\s+' "$CONF/select" | awk '{print $2}'; true; }
github_sel(){ [ -f "$CONF/select" ] && grep -qE '^\s*github\s+yes\s*$' "$CONF/select"; }
status_only=false; fleet_mode=false; force=false
case "${1:-}" in --check) status_only=true ;; --fleet) fleet_mode=true ;; --force) force=true ;; esac
rec=$(recommended)
find_active(){
  local f m best=0
  for f in "$SSH_DIR"/*; do
    [ -f "$f" ] || continue
    case "$f" in *.pub|*.old|*.backup*|*/attic/*) continue ;; esac
    [ -f "${f}.pub" ] || continue
    ssh-keygen -lf "${f}.pub" >/dev/null 2>&1 || continue
    m=$(stat -c %Y "$f"); [ "$m" -gt "$best" ] && best=$m && active="$f"
  done
}
active="$(default_key)"
if [ ! -f "$active" ]; then find_active; fi
pub="${active}.pub"
if [ ! -f "$pub" ]; then log "no usable user key in $SSH_DIR (expected $(key_name $rec))"; exit 1; fi
tnow=$(type_of "$pub"); age=$(days_old "$active")
reasons=()
_ok=0; for t in $rec; do t=$(normalize "$t"); [ "$tnow" = "$t" ] && _ok=1 && break; done
[ "$_ok" = 0 ] && reasons+=("type $tnow (recommended: $rec)")
[ "$age" -gt "$MAX_AGE" ] && reasons+=("age ${age}d (limit ${MAX_AGE}d)")
log "active user key: $active (type $tnow, ${age}d old, fp $(fp_of "$pub"))"
if $fleet_mode; then
  HOSTS=(); while IFS= read -r h; do [ -n "$h" ] && HOSTS+=("$h"); done < <(hosts)
  for h in "${HOSTS[@]:-}"; do
    [ -n "$h" ] || continue
    log "--- $h (remote check only, no TTY here) ---"
    timeout 20 ssh -o BatchMode=yes jan@"$h" "MAX_AGE=$MAX_AGE H=$h bash -s" <<'REMOTE'
      key="$([ -f ~/.config/ssh-renewal/type ] && awk '{print $1}' ~/.config/ssh-renewal/type || echo ed25519)"
      case "$key" in p-384|p384|ec384) key=ecdsa ;; esac
      case "$key" in ecdsa) rec_key="~/.ssh/id_ecdsa" ;; *) rec_key="~/.ssh/id_$key" ;; esac; f="$rec_key"
      [ -f "$f" ] || f=$(ls -t ~/.ssh/id_* 2>/dev/null | grep -v '\.pub$' | head -1)
      if [ -z "$f" ]; then echo "no usable user key"; exit 0; fi
      fp=$(ssh-keygen -lf "$f.pub" 2>/dev/null | awk "{print \$2}"); t=$(ssh-keygen -lf "$f.pub" 2>/dev/null | grep -oE "\([A-Z0-9-]+\)" | tr -d "()" | tr "A-Z" "a-z")
      age=$(( ( $(date +%s) - $(stat -c %Y "$f") ) / 86400 ))
      echo "key $f type $t age ${age}d fp $fp"
      _ok=0; for kk in $(cat ~/.config/ssh-renewal/type 2>/dev/null); do case "$kk" in p-384|p384|ec384) kk=ecdsa ;; esac; [ "$t" = "$kk" ] && _ok=1 && break; done
      if [ "$_ok" = 0 ] || [ "$age" -gt "${MAX_AGE:-90}" ]; then echo "DUE - run update-ssh-keys.sh interactively on $H"; fi
REMOTE
  done
  log "fleet check done (remote renewals need an interactive session)"
  exit 0
fi
if [ -z "${reasons[*]}" ] && ! $force; then log "ok: conforms and fresh"; exit 0; fi
if $force && [ -z "${reasons[*]}" ]; then warn "--force: no criteria matched, rotating anyway"; fi
for r in "${reasons[@]}"; do warn "renewal due: $r"; done
if $status_only; then exit 1; fi
HOSTS=(); while IFS= read -r h; do [ -n "$h" ] && HOSTS+=("$h"); done < <(hosts)
gh_sel=0; github_sel && gh_sel=1
log "targets: ${HOSTS[*]:-none}$(github_sel && echo ' + github')"
confirm "Proceed with guided renewal?" || { log "aborted"; exit 0; }
stamp=$(date +%Y%m%d%H%M%S)
attic_ts=$stamp
rec="$(first_type)"
newpriv="$(default_key)"
tmppriv="${SSH_DIR}/.renewal-tmp-${stamp}"
mkdir -p "$ATTIC"
log "generating $rec key (passphrase required) — target: $newpriv"
case "$rec" in ecdsa) ssh-keygen -t ecdsa -b 384 -a 64 -C "renewal@$(hostname) $(date +%F)" -f "$tmppriv" -q </dev/tty ;; *) ssh-keygen -t "$rec" -a 64 -C "renewal@$(hostname) $(date +%F)" -f "$tmppriv" -q </dev/tty ;; esac || { rm -f "$tmppriv" "${tmppriv}.pub"; die "generation failed (no TTY? run interactively)"; }
if ssh-keygen -y -P '' -f "$tmppriv" >/dev/null 2>&1; then
  warn "new key has NO passphrase"
  confirm "Continue anyway?" || die "aborted by user"
fi
chmod 600 "$tmppriv"; chmod 644 "${tmppriv}.pub"
# generation succeeded — only now archive the old key and install the new one
if [ -f "$active" ]; then
  # unload the retired key from ssh-agent (no prompt) before archiving it away
  ssh-add -d "$active" >/dev/null 2>&1 || true
  mv "$active" "$ATTIC/old_${attic_ts}" 2>/dev/null || true
  [ -f "$pub" ] && mv "$pub" "$ATTIC/old_${attic_ts}.pub" 2>/dev/null || true
fi
mv "$tmppriv" "$newpriv"; mv "${tmppriv}.pub" "${newpriv}.pub"
new_fp=$(fp_of "${newpriv}.pub")
mkdir -p "${STATE%/*}"
old_fp="$([ -f "$ATTIC/old_${attic_ts}.pub" ] && fp_of "$ATTIC/old_${attic_ts}.pub")"
# open the new key in ssh-agent so propagation needs no per-command TTY passphrase prompts
if ! ssh-add "$newpriv" >/dev/null 2>&1; then
  warn "could not add new key to ssh-agent (passphrase required) - run: ssh-add $newpriv, then re-run or finish propagation manually"
  log "skipping propagation + GitHub + decommission for safety"
  exit 1
fi
if ! ssh-add -l 2>/dev/null | grep -qF "$new_fp"; then
  warn "ssh-agent does not list the new key - propagation skipped for safety"
  log "skipping propagation + GitHub + decommission"
  exit 1
fi
log "new key fp: $new_fp (old archived in attic, fp $old_fp)"
ok_hosts=(); fail_hosts=()
for h in "${HOSTS[@]:-}"; do
  [ -n "$h" ] || continue
  confirm "  propagate to $h? (append pub + test)" || { fail_hosts+=("$h"); continue; }
  pub_line="$(cat "${newpriv}.pub")"
  if remote_auth=$(timeout 20 ssh -o BatchMode=yes "$h" 'cat ~/.ssh/authorized_keys 2>/dev/null'); then
    printf '%s\n' "$remote_auth" | grep -qF -- "$pub_line" || timeout 20 ssh-copy-id -i "${newpriv}.pub" -o BatchMode=yes "$h" >/dev/null
  fi
  if timeout 30 ssh -o BatchMode=yes "$h" 'hostname' >/dev/null 2>&1; then
    ok_hosts+=("$h"); echo "host $h fp=$new_fp date=$stamp" >> "$STATE"; log "  + $h propagated + verified"
  else warn "  x $h failed - old key kept here"; fail_hosts+=("$h"); fi
done
gh_ok=0
if github_sel; then
  if gh auth status >/dev/null 2>&1; then
    existing=$(gh api user/keys --jq '.[].key' 2>/dev/null | while read -r k; do ssh-keygen -lf <(echo "$k") 2>/dev/null | awk '{print $2}'; done | grep -cF "$new_fp" || true)
    if [ "${existing:-0}" != 0 ]; then gh_ok=1; log "  github already has this key (fp $new_fp)"; else
      confirm "  add new key to GitHub account?" && {
        gh api user/keys --method POST -f title="ssh-renewal@$(hostname) $(date +%F)" -f key="$(cat "${newpriv}.pub")" >/dev/null 2>&1 \
          && { echo "github fp=$new_fp date=$stamp" >> "$STATE"; gh_ok=1; log "  + GitHub account key added"; } \
          || warn "  x GitHub add failed (needs admin:public_key scope)";
      }
    fi
  else log "  github skipped - 'gh' not authenticated here; add new pub manually"; fi
fi
if [ -z "$old_fp" ]; then
  warn "no old fingerprint recorded (attic move failed?) - skipping decommission"
else
log ""; log "decommission old key $old_fp (fingerprint match)..."
for h in "${ok_hosts[@]:-}"; do
  [ -n "$h" ] || continue
  confirm "  remove old key from authorized_keys on $h?" || { log "  skipped $h"; continue; }
  tmpf=$(mktemp); cat > "$tmpf" <<DECOMMISSION
fp='$old_fp'
mkdir -p ~/.ssh && chmod 700 ~/.ssh
tmp=~/.ssh/authorized_keys.renewal.$$
: > "\$tmp"
while IFS= read -r line; do
  [ -z "\$line" ] && { echo "\$line" >> "\$tmp"; continue; }
  fpl=\$(printf '%s\n' "\$line" | ssh-keygen -lf - 2>/dev/null | awk '{print \$2}')
  [ "\$fpl" = "\$fp" ] || echo "\$line" >> "\$tmp"
done < ~/.ssh/authorized_keys
chmod 600 "\$tmp" && mv "\$tmp" ~/.ssh/authorized_keys
DECOMMISSION
  ssh -o BatchMode=yes "$h" bash -s < "$tmpf" && log "  + $h: old key removed" \
    || warn "  x $h: removal failed - old key still authorized"
  rm -f "$tmpf"
done
if [ "$gh_ok" = 1 ] && [ -n "$old_fp" ]; then
  for id in $(gh api user/keys --jq '.[].id' 2>/dev/null); do
    key_fp=$(gh api user/keys/$id --jq '.key' 2>/dev/null | ssh-keygen -lf - 2>/dev/null | awk '{print $2}')
    [ "$key_fp" = "$old_fp" ] || continue
    confirm "  delete GitHub account key #$id (old, fp $old_fp)?" || continue
    gh api user/keys/$id --method DELETE >/dev/null && log "  + GitHub key #$id deleted" \
      || warn "  x GitHub key #$id delete failed"
  done
fi
fi
log ""; log "summary: new=$newpriv"
[ -n "${ok_hosts[*]}" ] && log "propagated+verified: ${ok_hosts[*]}"
[ -n "${fail_hosts[*]}" ] && warn "not done (old key kept): ${fail_hosts[*]}"
log "state: $STATE"
log "old private archived in $ATTIC (do not delete until verified everywhere)"
log "GitHub deploy keys are per-repo, NOT handled here - check repo settings manually."
log "fleet machines each need their own interactive renewal (run this on each host)."
