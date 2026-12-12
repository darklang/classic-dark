#!/usr/bin/env bash
# Let CI (CircleCI's service account) deploy to the VM, and nothing more. Idempotent; run by
# provision.sh for production VMs, or by hand: VM=classic host/ci-access.sh
#
# CI logs in through IAP as a plain OS Login user (no sudo, not in the docker group).
# host/configure adds one sudo rule for that user: `host/deploy --if-newer <commit>`. So a leaked CI
# credential can deploy a commit from the repo, but can't get a root shell.
set -euo pipefail
PROJECT=${PROJECT:-balmy-ground-195100}
ZONE=${ZONE:-us-west1-a}
VM=${VM:-classic}
CI_SA=${CI_SA:-circleci-deployer@$PROJECT.iam.gserviceaccount.com}
member="serviceAccount:$CI_SA"
g() { gcloud --project "$PROJECT" "$@"; }

# OS Login, on this VM only (osLogin, not osAdminLogin: no sudo)
g compute instances add-iam-policy-binding "$VM" --zone "$ZONE" --member "$member" --role roles/compute.osLogin > /dev/null
# OS Login to a VM that runs as a service account needs actAs on it
g iam service-accounts add-iam-policy-binding "$VM-vm@$PROJECT.iam.gserviceaccount.com" --member "$member" --role roles/iam.serviceAccountUser > /dev/null
# IAP tunnels can't be granted per VM; limit them to SSH. Only VMs whose firewall admits IAP's
# range on 22 (ours: *-ssh-iap rules) accept them.
g projects add-iam-policy-binding "$PROJECT" --member "$member" --role roles/iap.tunnelResourceAccessor \
  --condition 'expression=destination.port == 22,title=ssh-only,description=CI deploys over IAP SSH' > /dev/null
# gcloud compute ssh looks up the VM and project (read-only)
g iam roles update CircleCIDeploy --project "$PROJECT" --add-permissions compute.instances.get,compute.projects.get > /dev/null
# The VM's sudo rule names CI's OS Login user (sa_<numeric id>); host/configure reads it (at boot and on every deploy).
uid=$(g iam service-accounts describe "$CI_SA" --format 'value(uniqueId)')
g compute instances add-metadata "$VM" --zone "$ZONE" --metadata "classic-deployer=sa_$uid" > /dev/null
echo "CI ($CI_SA) may deploy to $VM as sa_$uid; the next deploy applies the sudo rule (or, on the VM: sudo /mnt/classic/vm/host/configure)"
