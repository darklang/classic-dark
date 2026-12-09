#!/usr/bin/env bash
# Nightly logical backup: pg_dump (custom format) streamed to GCS. Disk snapshots run separately (daily).
# Then, if the data disk is under 80% full, ping the BetterUptime heartbeat (instance metadata
# classic-heartbeat-url). A missing ping alerts: no backup, disk filling up, or the VM is down.
set -euo pipefail
cd /mnt/classic/vm
meta() { curl -fsS -H Metadata-Flavor:Google "http://metadata.google.internal/computeMetadata/v1/instance/$1"; }
BUCKET="gs://dark-$(meta name)-db-backups"
NAME="dark-classic-$(date -u +%Y%m%dT%H%M%SZ).dump"
docker compose -p classic --env-file images.env exec -T postgres \
  sh -c 'pg_dump -U "$POSTGRES_USER" -d "$POSTGRES_DB" -Fc -Z6' \
  | gcloud storage cp - "$BUCKET/$NAME"
echo "backup ok: $BUCKET/$NAME"

used=$(df --output=pcent /mnt/classic | tail -1 | tr -dc 0-9)
if ((used >= 80)); then echo "data disk ${used}% full: not sending the heartbeat"; exit 1; fi
HEARTBEAT=$(meta attributes/classic-heartbeat-url 2> /dev/null || true)
if [[ -n "$HEARTBEAT" ]]; then curl -fsS --retry 3 -o /dev/null "$HEARTBEAT"; fi
