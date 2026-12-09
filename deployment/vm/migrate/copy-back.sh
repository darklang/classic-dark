#!/usr/bin/env bash
# Rollback after cutover: replay every change made on the VM since the restore (recorded by
# copy-back-install.sql) onto the old database, in one transaction.
#
#   migrate/copy-back.sh 'postgresql://USER:PASS@HOST:PORT/DB'
#
# Run on the VM with the apps stopped on BOTH sides (scripts/maintenance on; GKE at 0).
# The target is normally Cloud SQL through the proxy (migrate/replicate.sh proxy; TARGET_NETWORK=classic_backend,
# host sqlproxy).
# COMPOSE overrides the compose command (the laptop uses standalone/compose); TARGET_NETWORK the
# docker network used to reach the target (default: host).
set -euo pipefail
cd "$(dirname "$0")/.." || exit 1
TARGET=${1:?usage: $0 <target postgres URL>}
COMPOSE=${COMPOSE:-docker compose -p classic --env-file images.env}
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

echo "exporting the change log from the VM's database"
# shellcheck disable=SC2016 # expanded inside the postgres container
$COMPOSE exec -T postgres sh -c 'psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" -v ON_ERROR_STOP=1 -c "\copy (SELECT * FROM copyback_log ORDER BY id) TO STDOUT WITH CSV"' > "$WORK/log.csv"
echo "  $(wc -l < "$WORK/log.csv") changes"

cp migrate/copy-back-apply.sql "$WORK/apply.sql"
target_psql() { docker run --rm -i --network "${TARGET_NETWORK:-host}" -v "$WORK:/w" postgres:16 psql "$TARGET" -v ON_ERROR_STOP=1 "$@"; }
if ! target_psql -qtAc "SET session_replication_role = replica" > /dev/null 2>&1; then
  echo "  (no rights for replica mode: applying with FK checks on)"
  sed -i '/session_replication_role/d' "$WORK/apply.sql"
fi

echo "applying to the target in one transaction"
target_psql -1 <<'SQL'
CREATE TEMP TABLE copyback_log (id bigint, tbl text, op text, old jsonb, new jsonb, at timestamptz);
\copy copyback_log FROM '/w/log.csv' WITH CSV
\i /w/apply.sql
SQL
echo "done"
