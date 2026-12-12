#!/usr/bin/env bash
# GCE startup script (runs as root on every boot). Idempotent.
set -euo pipefail
exec > >(logger -t classic-startup) 2>&1

# 1. Data disk at /mnt/classic (format only if blank)
DEV=/dev/disk/by-id/google-classic-data
mkdir -p /mnt/classic
if ! blkid "$DEV" >/dev/null 2>&1; then mkfs.ext4 -m 0 -E lazy_itable_init=0,lazy_journal_init=0 "$DEV"; fi
grep -q classic-data /etc/fstab || echo "$DEV /mnt/classic ext4 discard,defaults,nofail 0 2" >> /etc/fstab
mountpoint -q /mnt/classic || mount /mnt/classic

# 2. Docker, with its data (images, volumes incl. pgdata) on the data disk
if ! command -v docker >/dev/null; then
  apt-get update && apt-get install -y ca-certificates curl gnupg unattended-upgrades
  install -m 0755 -d /etc/apt/keyrings
  curl -fsSL https://download.docker.com/linux/debian/gpg -o /etc/apt/keyrings/docker.asc
  echo "deb [signed-by=/etc/apt/keyrings/docker.asc] https://download.docker.com/linux/debian bookworm stable" > /etc/apt/sources.list.d/docker.list
  apt-get update && apt-get install -y docker-ce docker-ce-cli containerd.io docker-compose-plugin
  mkdir -p /etc/docker
  echo '{"data-root":"/mnt/classic/docker","log-driver":"json-file","log-opts":{"max-size":"50m","max-file":"5"}}' > /etc/docker/daemon.json
  systemctl restart docker
  # pull from gcr.io / Artifact Registry with the VM's service account
  gcloud auth configure-docker gcr.io --quiet || true
  dpkg-reconfigure -f noninteractive unattended-upgrades
fi

# 3. The repo, checked out on the data disk; /mnt/classic/vm is its deployment/vm.
#    host/deploy moves it to the commit being deployed. Instance metadata `classic-repo`
#    overrides the URL.
meta() { curl -fsS -H Metadata-Flavor:Google "http://metadata.google.internal/computeMetadata/v1/instance/attributes/$1" 2>/dev/null || true; }
REPO_URL=$(meta classic-repo); REPO_URL=${REPO_URL:-https://github.com/darklang/classic-dark.git}
if [ ! -d /mnt/classic/repo/.git ]; then
  apt-get install -y git
  git clone --filter=blob:none --sparse "$REPO_URL" /mnt/classic/repo
  git -C /mnt/classic/repo sparse-checkout set deployment
  # A new VM starts in standby with the maintenance page on: nothing runs user code until
  # `scripts/standby off` (see host/up).
  touch /mnt/classic/repo/deployment/vm/state/standby /mnt/classic/repo/deployment/vm/state/maintenance
  # Staging (provision.sh STAGING=1): no Caddy, so it never touches production's certificates.
  if [ "$(meta classic-staging)" = true ]; then touch /mnt/classic/repo/deployment/vm/state/no-edge; fi
fi
ln -sfn /mnt/classic/repo/deployment/vm /mnt/classic/vm
cd /mnt/classic/vm

# 4. Secrets from Secret Manager (the source of truth; to change one, update the secret and
#    reboot or re-run this script). The VM's service account can read only these.
fetch() { gcloud secrets versions access latest --secret "$1" > "$2.tmp" && chmod 600 "$2.tmp" && mv "$2.tmp" "$2"; }
mkdir -p secrets
VM=$(curl -fsS -H Metadata-Flavor:Google http://metadata.google.internal/computeMetadata/v1/instance/name)
fetch "$VM-secrets-env" env/secrets.env
fetch "$VM-soketi-env" env/soketi.env
fetch "$VM-clouddns-dns01" secrets/clouddns-dns01.json
fetch "$VM-flags-json" flags/flags.json   # not secret, but names customers' canvases
[ -f images.env ] || cp images.env.example images.env   # host/deploy sets VERSION
# Staging runs production's config (env/app.env) against its own copy of the data: make sure
# it can't touch production's queue, error tracker, traces, trace bucket or analytics. The queue and
# trace bucket go to emulators (compose.staging.yml); Rollbar, telemetry and Heap are off. (Its secrets hold
# no credentials for any of them anyway; this doesn't rely on that.) The `none`s fill settings
# that are required at startup but deliberately absent from staging's secrets.
if [ "$(meta classic-staging)" = true ]; then
  cat >> env/secrets.env <<'EOF'
DARK_CONFIG_QUEUE_PUBSUB_PROJECT_ID=classic-staging
DARK_CONFIG_QUEUE_PUBSUB_TOPIC_NAME=queueworker-topic
DARK_CONFIG_QUEUE_PUBSUB_SUBSCRIPTION_NAME=queueworker-subscription
DARK_CONFIG_QUEUE_PUBSUB_CREATE_TOPIC=y
DARK_CONFIG_QUEUE_PUBSUB_CREDENTIALS=none
PUBSUB_EMULATOR_HOST=pubsub:8085
DARK_CONFIG_TRACE_STORAGE_BUCKET_NAME=traces
DARK_CONFIG_TRACE_STORAGE_CREATE_BUCKET=y
DARK_CONFIG_TRACE_STORAGE_CREDENTIALS=none
DARK_CONFIG_TRACE_STORAGE_BASE_URI=http://fakegcs:4443/storage/v1/
DARK_CONFIG_ROLLBAR_ENABLED=n
DARK_CONFIG_ROLLBAR_ENVIRONMENT=staging
DARK_CONFIG_ROLLBAR_POST_SERVER_ITEM=none
DARK_CONFIG_TELEMETRY_EXPORTER=none
DARK_CONFIG_HONEYCOMB_API_KEY=none
DARK_CONFIG_LAUNCHDARKLY_SDK_API_KEY=none
DARK_CONFIG_HEAPIO_ID=none
EOF
  grep -q '^COMPOSE_FILE=' images.env || echo 'COMPOSE_FILE=compose.yml:compose.staging.yml' >> images.env
fi

# 5. CI deploys (instance metadata classic-deployer = CI's OS Login user, set by provision.sh):
#    it may run host/deploy as root and nothing else. It logs in through IAP with plain
#    roles/compute.osLogin, so without this rule it has no root and no docker.
DEPLOYER=$(meta classic-deployer)
if [[ $DEPLOYER =~ ^sa_[0-9]+$ ]]; then
  echo "$DEPLOYER ALL=(root) NOPASSWD: /mnt/classic/vm/host/deploy --if-newer *" > /etc/sudoers.d/classic-deployer.tmp
  chmod 440 /etc/sudoers.d/classic-deployer.tmp
  visudo -cf /etc/sudoers.d/classic-deployer.tmp && mv /etc/sudoers.d/classic-deployer.tmp /etc/sudoers.d/classic-deployer
fi

# 6. Units (from the checkout), then start everything.
cp host/*.service host/*.timer /etc/systemd/system/
systemctl daemon-reload
systemctl enable classic-firewall.service classic.service classic-backup.timer
systemctl start classic-backup.timer
# restart, not just start: re-running this script (to pick up changed secrets) must reach the apps.
# On a new VM this fails until the first host/deploy sets VERSION; host/deploy starts them then.
systemctl restart classic-firewall.service
systemctl restart classic.service || echo "classic.service didn't start (normal on a new VM before the first host/deploy)"
