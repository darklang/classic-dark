#!/usr/bin/env bash
# The VM's boot script: GCE runs this, from instance metadata `startup-script` (set by
# provision.sh), at every boot. It only runs host/startup.sh from the VM's own checkout, i.e. as of
# the last deploy, so changes to startup.sh reach the VM without touching metadata. (Metadata
# held all of startup.sh before, and silently kept the version from the day the VM was created.)
# A new VM has no checkout yet: it runs startup.sh from main, which then clones the repo.
set -euo pipefail
s=/mnt/classic/repo/deployment/vm/host/startup.sh
if [[ -f $s ]]; then exec bash "$s"; fi
curl -fsSL --retry 5 https://raw.githubusercontent.com/darklang/classic-dark/main/deployment/vm/host/startup.sh -o /run/classic-startup.sh
exec bash /run/classic-startup.sh
