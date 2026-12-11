#!/usr/bin/env bash
# dns.sh vm|gke [--dry-run]: point the six switched A records at the VM, or back at GKE. TTL 60.
set -euo pipefail
P=balmy-ground-195100; VM_IP=8.229.67.4
recs=("darklang-com darklang.com. 34.120.49.71" "darklang-com www.darklang.com. 34.120.49.71"
      "builtwithdark builtwithdark.com. 34.120.181.153" "builtwithdark *.builtwithdark.com. 34.120.181.153"
      "darkcustomdomain darkcustomdomain.com. 35.227.153.217" "darkcustomdomain *.darkcustomdomain.com. 35.227.153.217")
to=${1:?vm|gke}; dry=${2:-}
for r in "${recs[@]}"; do
  read -r zone name gke <<< "$r"
  ip=$([ "$to" = vm ] && echo $VM_IP || echo "$gke")
  cur=$(gcloud dns record-sets describe "$name" --type A --zone "$zone" --project $P --format="value(rrdatas.list())" 2>/dev/null)
  if [ -n "$dry" ]; then echo "would set $name: $cur -> $ip"; continue; fi
  [ "$cur" = "$ip" ] || gcloud dns record-sets update "$name" --type A --ttl 60 --rrdatas "$ip" --zone "$zone" --project $P > /dev/null 2>&1
  echo "$name -> $(gcloud dns record-sets describe "$name" --type A --zone "$zone" --project $P --format="value(rrdatas.list(),ttl)" 2>/dev/null)"
done
