#!/usr/bin/env bash
# Create the Dark Classic VM. NOT run yet; read before running.
# Idempotent-ish: each step skips if the thing exists.
set -euo pipefail

PROJECT=balmy-ground-195100
REGION=us-west1
ZONE=us-west1-a            # same zone as Cloud SQL dark-west, for the dump/restore
VM=${VM:-classic}          # VM=classic-staging STAGING=1 for the staging copy (its own secrets)
STAGING=${STAGING:-}       # 1: no web access, no Caddy, no snapshots or backups (fewer copies of the data)
MACHINE=${MACHINE:-e2-standard-2}  # 2 vCPU / 8 GB. MACHINE=e2-standard-8 for the cutover's initial copy (resize back after). e2-medium (4 GB) is too tight with Postgres + 4 .NET apps.
DATA_DISK=${DATA_DISK:-$VM-data2}  # was $VM-data (400 GB) until the move to a smaller disk (host/move-disk)
DATA_GB=${DATA_GB:-100}    # ~35 GB used after the cleanup; growing later is online (OPERATIONS.md)
IP_NAME="$VM-ip"
SA="$VM-vm"                # per-VM service account: logs, metrics, images, its own secrets and backups
BACKUP_BUCKET="dark-$VM-db-backups"
ARCHIVE_BUCKET="dark-$VM-account-archives"

g() { gcloud --project "$PROJECT" "$@"; }

# Static external IP (regional, ~$3/mo while attached)
g compute addresses describe "$IP_NAME" --region "$REGION" >/dev/null 2>&1 ||
  g compute addresses create "$IP_NAME" --region "$REGION"

# Service account with minimal roles
g iam service-accounts describe "$SA@$PROJECT.iam.gserviceaccount.com" >/dev/null 2>&1 ||
  g iam service-accounts create "$SA" --display-name "Dark Classic VM"
for role in roles/logging.logWriter roles/monitoring.metricWriter roles/artifactregistry.reader; do
  g projects add-iam-policy-binding "$PROJECT" --member "serviceAccount:$SA@$PROJECT.iam.gserviceaccount.com" --role "$role" --condition=None >/dev/null
done

# Backup bucket (nightly pg_dump), 30-day retention
[ -n "$STAGING" ] || { gcloud storage buckets describe "gs://$BACKUP_BUCKET" >/dev/null 2>&1 || {
  gcloud storage buckets create "gs://$BACKUP_BUCKET" --project "$PROJECT" --location "$REGION" --uniform-bucket-level-access
  # a real file: gcloud storage can't read a process substitution (<(...))
  lc=$(mktemp); echo '{"rule":[{"action":{"type":"Delete"},"condition":{"age":14}}]}' > "$lc"
  gcloud storage buckets update "gs://$BACKUP_BUCKET" --lifecycle-file="$lc"; rm -f "$lc"
}
# The VM may add backups and read them (to restore), not delete or overwrite them: someone who took
# over the VM couldn't wipe the backups too. Only the 14-day lifecycle rule deletes them.
for role in roles/storage.objectCreator roles/storage.objectViewer; do
  gcloud storage buckets add-iam-policy-binding "gs://$BACKUP_BUCKET" --member "serviceAccount:$SA@$PROJECT.iam.gserviceaccount.com" --role "$role" >/dev/null
done
}

# Account archives (data/accounts): inactive accounts moved out of the database. Kept indefinitely;
# they hold password hashes, emails and secrets, so: private, and the VM can add and read, not delete.
[ -n "$STAGING" ] || { gcloud storage buckets describe "gs://$ARCHIVE_BUCKET" >/dev/null 2>&1 ||
  gcloud storage buckets create "gs://$ARCHIVE_BUCKET" --project "$PROJECT" --location "$REGION" \
    --uniform-bucket-level-access --public-access-prevention
for role in roles/storage.objectCreator roles/storage.objectViewer; do
  gcloud storage buckets add-iam-policy-binding "gs://$ARCHIVE_BUCKET" --member "serviceAccount:$SA@$PROJECT.iam.gserviceaccount.com" --role "$role" >/dev/null
done
}

# Staging loads its data from production's latest backup (host/staging-load-backup), so it may read
# production's backups. That's no more than it holds anyway; deleting staging's service account
# (host/teardown-staging) ends it.
[ -z "$STAGING" ] || gcloud storage buckets add-iam-policy-binding gs://dark-classic-db-backups \
  --member "serviceAccount:$SA@$PROJECT.iam.gserviceaccount.com" --role roles/storage.objectViewer >/dev/null

# Secrets (Secret Manager), named after the VM so staging can't read production's. The VM
# fetches them at every boot (startup.sh). Created once from local files:
#   env/secrets.env, env/soketi.env, secrets/clouddns-dns01.json, flags/flags.json
DIR="$(cd "$(dirname "$0")/.." && pwd)"
for pair in secrets-env:env/secrets.env soketi-env:env/soketi.env clouddns-dns01:secrets/clouddns-dns01.json flags-json:flags/flags.json; do
  name="$VM-${pair%%:*}"; file="$DIR/${pair#*:}"
  g secrets describe "$name" >/dev/null 2>&1 || g secrets create "$name" --replication-policy automatic --data-file "$file"
  g secrets add-iam-policy-binding "$name" --member "serviceAccount:$SA@$PROJECT.iam.gserviceaccount.com" \
    --role roles/secretmanager.secretAccessor >/dev/null
done

# Data disk for Postgres + docker volumes, with daily snapshots (7 days)
g compute resource-policies describe classic-daily-snapshots --region "$REGION" >/dev/null 2>&1 ||
  g compute resource-policies create snapshot-schedule classic-daily-snapshots --region "$REGION" \
    --daily-schedule --start-time 09:00 --max-retention-days 7 --on-source-disk-delete keep-auto-snapshots
snap=(--resource-policies classic-daily-snapshots); [ -z "$STAGING" ] || snap=()
g compute disks describe "$DATA_DISK" --zone "$ZONE" >/dev/null 2>&1 ||
  g compute disks create "$DATA_DISK" --zone "$ZONE" --size "${DATA_GB}GB" --type pd-balanced "${snap[@]}"

# The VM: Debian 12, docker installed by startup script
g compute instances describe "$VM" --zone "$ZONE" >/dev/null 2>&1 ||
  g compute instances create "$VM" --zone "$ZONE" --machine-type "$MACHINE" \
    --image-family debian-12 --image-project debian-cloud --boot-disk-size 30GB --boot-disk-type pd-balanced \
    --disk "name=$DATA_DISK,device-name=classic-data,mode=rw,auto-delete=no" \
    --address "$IP_NAME" \
    --service-account "$SA@$PROJECT.iam.gserviceaccount.com" --scopes cloud-platform \
    --shielded-secure-boot --shielded-vtpm --shielded-integrity-monitoring \
    --deletion-protection \
    --tags "$VM" \
    --metadata enable-oslogin=TRUE${STAGING:+,classic-staging=true} \
    --metadata-from-file startup-script="$(dirname "$0")/boot.sh"

# Firewall, per VM (tagged with its name): 80/443 from anywhere (not staging); SSH via IAP only;
# everything else denied. The deny matters: the project's default-allow-ssh/-rdp rules open 22 and
# 3389 to the internet on every VM, and this overrides them for ours.
fw() { g compute firewall-rules describe "$1" >/dev/null 2>&1 || g compute firewall-rules create "$@" --target-tags "$VM" >/dev/null; }
[ -n "$STAGING" ] || fw "$VM-web" --allow tcp:80,tcp:443,udp:443 --source-ranges 0.0.0.0/0 --priority 900
fw "$VM-ssh-iap" --allow tcp:22 --source-ranges 35.235.240.0/20 --priority 900
fw "$VM-deny-rest" --action DENY --rules all --source-ranges 0.0.0.0/0 --priority 950

# CI deploys (production only): CircleCI may run host/deploy, nothing else
[ -n "$STAGING" ] || VM=$VM PROJECT=$PROJECT ZONE=$ZONE "$(dirname "$0")/ci-access.sh"

echo "VM $VM created. Static IP: $(g compute addresses describe "$IP_NAME" --region "$REGION" --format='value(address)')"
echo "It sets itself up on first boot (startup.sh): checkout, secrets, units. Watch: gcloud compute ssh $VM --zone $ZONE --tunnel-through-iap -- journalctl -t classic-startup -f"
