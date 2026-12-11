#!/usr/bin/env bash
# Rollback after cutover: replay every change made on the VM since the restore (recorded by
# copy-back-install.sql) onto the old database, in one transaction.
#
#   migrate/copy-back.sh 'postgresql://USER:PASS@HOST:PORT/DB'
#
# Run on the VM with the apps stopped on BOTH sides (scripts/maintenance on; GKE at 0).
# The target is normally Cloud SQL through the proxy (migrate/replicate.sh proxy; TARGET_NETWORK=classic_backend,
# host sqlproxy).
# COMPOSE overrides the compose command (e.g. for a local test); TARGET_NETWORK the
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
  # Cloud SQL refuses replica mode (checked Dec 11). Its app user owns the tables, so it may switch
  # off their own triggers instead, inside the transaction: replayed rows keep their recorded
  # values (the set_*_timestamp triggers would overwrite updated_at with the replay time).
  # Foreign keys stay checked; replaying in the original order satisfies them (no cascades).
  tables=$(target_psql -qtAc "SELECT string_agg(DISTINCT format('%I', c.relname), ' ') FROM pg_trigger t JOIN pg_class c ON c.oid = t.tgrelid JOIN pg_namespace n ON n.oid = c.relnamespace WHERE n.nspname = 'public' AND NOT t.tgisinternal")
  off=""; on=""
  for t in $tables; do off+="ALTER TABLE $t DISABLE TRIGGER USER; "; on+="ALTER TABLE $t ENABLE TRIGGER USER; "; done
  echo "  (no rights for replica mode: user triggers off during the replay on: ${tables:-none}; FK checks on)"
  sed -i "s/^SET session_replication_role = replica;$/$off/; s/^RESET session_replication_role;$/$on/" "$WORK/apply.sql"
fi

echo "applying to the target in one transaction"
target_psql -1 <<'SQL'
CREATE TEMP TABLE copyback_log (id bigint, tbl text, op text, old jsonb, new jsonb, at timestamptz);
\copy copyback_log FROM '/w/log.csv' WITH CSV
\i /w/apply.sql
SQL
echo "done"
