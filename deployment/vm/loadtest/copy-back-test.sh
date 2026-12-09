#!/usr/bin/env bash
# Local test of the cutover rollback path (migrate/copy-back*): snapshot the DB as the "old"
# side, record changes while builders work, replay them onto the snapshot, compare every table.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
S=${OUT:-/tmp/classic-copyback}; mkdir -p $S
export OVERLAYS=itest; C=standalone/compose
q() { $C exec -T postgres psql -U dark -d "${2:-classic}" -v ON_ERROR_STOP=1 -tAc "$1"; }
k6run() { docker run --rm --network host --user "$(id -u)" -v "$PWD/loadtest:/scripts:ro" -v "$S:/out" -e VUS="$1" -e DURATION="$2" -e APP_RPS=2 -e CANVAS_SUFFIX="$3" -e SUMMARY=/out/k6.json grafana/k6:0.54.0 run --quiet /scripts/builders.js > "$S/k6-$3.log" 2>&1; }
echo "$(date +%T) seed users + 60 s of 20 builders (realistic starting data)"
loadtest/seed-users.sh 40 >/dev/null; k6run 20 60s cb1
echo "$(date +%T) stop apps; snapshot classic -> rollback_target (the 'Cloud SQL' side)"
$C stop apiserver bwdserver queueworker cronchecker exechost domaincheck >/dev/null 2>&1
q "DROP DATABASE IF EXISTS rollback_target" postgres >/dev/null; q "CREATE DATABASE rollback_target TEMPLATE classic" postgres >/dev/null
echo "$(date +%T) install copy-back recording on classic (the 'VM' side); start apps"
$C exec -T postgres psql -U dark -d classic -v ON_ERROR_STOP=1 -q < migrate/copy-back-install.sql
$C start apiserver bwdserver queueworker cronchecker exechost domaincheck >/dev/null 2>&1
until [ "$($C ps --format '{{.Health}}' | grep -c '^healthy')" -ge 6 ]; do sleep 3; done
echo "$(date +%T) 'after cutover': 90 s of 20 builders on existing canvases + 10 on new ones"
k6run 20 90s cb1 & k6run 10 90s cb2 & wait
q "DELETE FROM user_data WHERE id IN (SELECT id FROM user_data ORDER BY random() LIMIT 25)" >/dev/null
q "UPDATE accounts SET name = name || ' (renamed)' WHERE username IN ('lt001','lt002')" >/dev/null
echo "$(date +%T) stop apps; changes recorded: $(q "SELECT op || '=' || count(*) FROM copyback_log GROUP BY op ORDER BY 1" | tr '\n' ' ')"
$C stop apiserver bwdserver queueworker cronchecker exechost domaincheck >/dev/null 2>&1
echo "$(date +%T) copy back"
COMPOSE=standalone/compose TARGET_NETWORK=classic_backend migrate/copy-back.sh "postgresql://dark:$(sed -n s/^POSTGRES_PASSWORD=//p standalone/secrets.env)@postgres:5432/rollback_target" 2>&1 | sed 's/^/  /'
echo "$(date +%T) compare every table, classic vs rollback_target"
tables=$(q "SELECT relname FROM pg_class c JOIN pg_namespace n ON n.oid=c.relnamespace WHERE n.nspname='public' AND relkind='r' AND relname <> 'copyback_log' ORDER BY 1")
same=0; diff=0
for t in $tables; do
  h() { q "SELECT count(*) || ':' || coalesce(md5(string_agg(x, '|' ORDER BY x)), '-') FROM (SELECT t::text AS x FROM \"$t\" t) s" "$1"; }
  a=$(h classic); b=$(h rollback_target)
  if [ "$a" = "$b" ]; then same=$((same+1)); else diff=$((diff+1)); echo "  DIFF $t: vm=${a%%:*} rows, target=${b%%:*} rows"; fi
done
echo "tables identical: $same, different: $diff"
q "SELECT 'sequence check: ' || (SELECT last_value FROM pg_sequences WHERE sequencename='scheduling_rules_id_seq')" rollback_target 2>/dev/null
$C start apiserver bwdserver queueworker cronchecker exechost domaincheck >/dev/null 2>&1
echo DONE
