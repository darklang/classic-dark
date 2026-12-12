#!/usr/bin/env bash
# Switch steps 3-6 (migrate/cutover.md), on the VM: migrate/switch/on-vm.sh migrate/switch/finish.sh Stops at the first problem.
set -euo pipefail
cd /mnt/classic/vm
src() { docker run --rm -i --network classic_backend postgres:16 psql "$SRC" -v ON_ERROR_STOP=1 -qtA "$@"; }
dst() { docker compose -p classic --env-file images.env exec -T postgres sh -c 'psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" -v ON_ERROR_STOP=1 -qtA' ; }
echo "== 3. client connections on Cloud SQL, any user but Cloud SQL's own agent (must be 0)"
for _ in $(seq 1 24); do
  n=$(src -c "select count(*) from pg_stat_activity where backend_type = 'client backend' and pid <> pg_backend_pid() and usename is distinct from 'cloudsqladmin'")
  echo "   $n"; [ "$n" = 0 ] && break; sleep 5
done
[ "$n" = 0 ] || { echo "STOP: Cloud SQL still has $n app connections"; exit 1; }
echo "== 4. finish replication"
time migrate/replicate.sh finish "$SRC"
echo "== 5. counts, Cloud SQL vs VM"
a=$(src < migrate/verify-counts.sql); b=$(dst < migrate/verify-counts.sql)
paste -d' ' <(echo "$a") <(echo "$b") | awk -F'[| ]' '{printf "   %-22s cloudsql %-10s vm %-10s %s\n", $1, $2, $4, ($2==$4?"ok":"DIFFERENT")}'
[ "$a" = "$b" ] || { echo "STOP: counts differ"; exit 1; }
echo "== 6. record changes for rollback"
dst < migrate/copy-back-install.sql > /dev/null
echo "   copyback triggers: $(echo "select count(*) from pg_trigger where tgname = 'copyback'" | dst)"
echo "READY for standby off"
