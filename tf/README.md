# Terraform config

The Google Cloud resources around Dark Classic's VM: the Pub/Sub topics and subscriptions that
wake the queueworker, the CircleCI workload identity pool CI deploys through, the static-asset
and other buckets, and a few service accounts. Applied by hand from the `darklang-classic`
workspace in Terraform Cloud.

Not here: the VM itself, its disks, firewall rules, snapshot schedule and service accounts
(`deployment/vm/host/provision.sh`), CI's access to the VM (`deployment/vm/host/ci-access.sh`),
the backup, account-archive and final-export buckets, and secrets (Secret Manager, see
`deployment/vm/CONFIG.md`).

Not everything in the project was ever imported. Terraform only manages what's in its state,
so it won't touch resources that aren't. When a resource here is deleted by hand, remove it
here too, so an apply doesn't recreate it.
