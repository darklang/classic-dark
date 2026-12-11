#!/usr/bin/env bash
# usage: migrate/switch/on-vm.sh <script>   run a local script on the VM as root, with SRC (Cloud SQL) set
# The remote script gets SRC built on the VM from its own env/secrets.env (the Cloud SQL app user,
# exported from GKE); no password passes through here.
set -euo pipefail
{ cat <<'PRE'
set -a; . <(grep -E '^DARK_CONFIG_DB_(USER|PASSWORD)=' /mnt/classic/vm/env/secrets.env); set +a
SRC="postgresql://$DARK_CONFIG_DB_USER:$DARK_CONFIG_DB_PASSWORD@sqlproxy:5432/postgres"
PRE
cat "$1"; } \
  | gcloud compute ssh classic --project balmy-ground-195100 --zone us-west1-a --tunnel-through-iap --quiet --command "sudo bash -s" 2>&1 \
  | grep -v -e NumPy -e "please see" -e setlocale -e "^$" -e WARNING -e Future -e warnings.warn
