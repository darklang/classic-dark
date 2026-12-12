#!/usr/bin/env bash
# gke.sh down|up [--dry-run]: the seven running GKE deployments to 0, or back to 1 (each ran 1 replica; no autoscalers;
# editor and garbagecollector were already at 0).
set -euo pipefail
deps=(darklang/apiserver-deployment darklang/bwdserver-deployment darklang/darkcustomdomain-nginx-ingress-controller
      darklang/exechost-deployment darklang/queueworker-deployment darklang/tunnel2-deployment default/cronchecker-deployment)
n=$([ "${1:?down|up}" = down ] && echo 0 || echo 1)
for d in "${deps[@]}"; do
  if [ -n "${2:-}" ]; then echo "would scale ${d#*/} (${d%/*}) $(kubectl get deploy -n ${d%/*} ${d#*/} -o jsonpath='{.spec.replicas}') -> $n"; continue; fi
  kubectl scale deploy -n "${d%/*}" "${d#*/}" --replicas=$n > /dev/null
done
[ -n "${2:-}" ] || { sleep 5; kubectl get deploy -A --no-headers -o custom-columns=NS:.metadata.namespace,NAME:.metadata.name,WANT:.spec.replicas,READY:.status.readyReplicas | grep -E "^(darklang|default) " | grep -v -E "editor|garbagecollector"; }
