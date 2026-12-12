#!/usr/bin/env bash
# Build deployment/vm/env/secrets.env and deployment/vm/secrets/*.json from today's Kubernetes secrets.
# Run inside the classic-dark container with kubectl authorized. Output files are chmod 600 and gitignored.
# NOT run yet.
set -euo pipefail
cd "$(dirname "$0")/.." || exit 1
umask 077
s() { kubectl -n darklang get secret "$1" -o jsonpath="{.data.$2}" | base64 -d; }
oneline() { python3 -c 'import json,sys; print(json.dumps(json.load(sys.stdin)))'; }

DBUSER="$(s cloudsql-db-credentials username)"
DBPASS="$(s cloudsql-db-credentials password)"
{
  echo "DARK_CONFIG_ROLLBAR_POST_SERVER_ITEM=$(s rollbar-account-credentials post_token)"
  echo "DARK_CONFIG_LAUNCHDARKLY_SDK_API_KEY=$(s launchdarkly-account-credentials key)"
  echo "DARK_CONFIG_PUSHER_KEY=$(s credentials-pusher key)"
  echo "DARK_CONFIG_PUSHER_SECRET=$(s credentials-pusher secret)"
  echo "DARK_CONFIG_HONEYCOMB_API_KEY=$(s honeycomb-account-credentials api-key)"
  echo "DARK_CONFIG_QUEUE_PUBSUB_CREDENTIALS=$(s credentials-queue-pubsub 'key\.json' | oneline)"
  echo "DARK_CONFIG_TRACE_STORAGE_CREDENTIALS=$(s credentials-traces-cloud-storage 'key\.json' | oneline)"
  echo "DARK_CONFIG_DB_USER=$DBUSER"
  echo "DARK_CONFIG_DB_PASSWORD=$DBPASS"
  echo "POSTGRES_USER=$DBUSER"
  echo "POSTGRES_PASSWORD=$DBPASS"
  echo "POSTGRES_DB=postgres"
  echo "PGUSER=$DBUSER"
  echo "PGPASSWORD=$DBPASS"
} > env/secrets.env
mkdir -p secrets
kubectl -n darklang get secret clouddns-dns01-solver-svc-acct -o jsonpath='{.data.key\.json}' | base64 -d > secrets/clouddns-dns01.json
# Keep a record of custom domains + their current certs (fallback if on-demand issuance hits LE rate limits)
kubectl -n darklang get ingress darkcustomdomain-tls-ingress -o json > secrets/darkcustomdomain-ingress.json
echo "wrote env/secrets.env and secrets/*.json ($(grep -c = env/secrets.env) vars)"
