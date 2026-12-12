#!/usr/bin/env bash
# STAGING ONLY. After staging's copy has caught up (replicate.sh status: all tables streaming):
#   1. end replication, timed (this is the same step the real switch does), so staging's database
#      becomes a standalone copy;
#   2. make it safe to run: delete every cron handler and every queued event, so no customer's
#      crons or workers can run a second time from staging;
#   3. check both are gone.
# After this, `scripts/standby off` starts the servers.
#   migrate/staging-prepare.sh '<source URL (app user, owns the tables)>'
set -euo pipefail
cd "$(dirname "$0")/.." || exit 1
SRC=${1:?usage: $0 '<source URL>'}
if [[ ! -e state/no-edge ]]; then
  echo "refusing: this doesn't look like a staging VM (state/no-edge is missing)" >&2; exit 1
fi
C=(docker compose -p classic --env-file images.env)
# shellcheck disable=SC2016  # expands inside the container
q() { "${C[@]}" exec -T postgres sh -c 'psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" -v ON_ERROR_STOP=1 -qtA' ; }

echo "== 1. ending replication (timed)"
start=$(date +%s)
migrate/replicate.sh finish "$SRC"
echo "finish took $(( $(date +%s) - start ))s"

echo "== 2. removing crons and queued events from staging's copy"
q <<'SQL'
BEGIN;
DELETE FROM toplevel_oplists WHERE module = 'CRON';
DELETE FROM events_v2;
COMMIT;
SQL

echo "== 3. check"
left=$(echo "SELECT (SELECT count(*) FROM toplevel_oplists WHERE module = 'CRON') + (SELECT count(*) FROM events_v2);" | q)
if [[ "$left" != 0 ]]; then echo "NOT SAFE: $left crons/events left" >&2; exit 1; fi
echo "safe: 0 crons, 0 queued events. Next: scripts/standby off, then migrate/vm-smoke.sh"
