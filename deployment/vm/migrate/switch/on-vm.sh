#!/usr/bin/env bash
# usage: migrate/switch/on-vm.sh <script>   run a local script on the VM as root, with SRC (Cloud SQL) set.
# SRC is built on the VM from its own env/secrets.env (the Cloud SQL app user, exported from GKE);
# no password passes through here. The script is copied over as a file, not piped: commands in it
# that read stdin (docker run -i, psql) would otherwise swallow the rest of the script.
set -euo pipefail
VM=${VM:-classic}; ZONE=${ZONE:-us-west1-a}; PROJECT=${PROJECT:-balmy-ground-195100}
tmp=$(mktemp); trap 'rm -f "$tmp"' EXIT
{ cat <<'PRE'
set -a; . <(grep -E '^DARK_CONFIG_DB_(USER|PASSWORD)=' /mnt/classic/vm/env/secrets.env); set +a
SRC="postgresql://$DARK_CONFIG_DB_USER:$DARK_CONFIG_DB_PASSWORD@sqlproxy:5432/postgres"
PRE
cat "$1"; } > "$tmp"
name=on-vm-$(basename "$1")
gcloud compute scp "$tmp" "$VM:/tmp/$name" --project "$PROJECT" --zone "$ZONE" --tunnel-through-iap --quiet > /dev/null 2>&1
gcloud compute ssh "$VM" --project "$PROJECT" --zone "$ZONE" --tunnel-through-iap --quiet --command "sudo bash /tmp/$name < /dev/null; rc=\$?; rm -f /tmp/$name; exit \$rc" 2>&1 \
  | grep -v -e NumPy -e "please see" -e setlocale -e "^$" -e WARNING -e Future -e warnings.warn
