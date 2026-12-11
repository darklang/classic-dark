#!/usr/bin/env bash
# Move the database with almost no downtime: the VM's Postgres subscribes to Cloud SQL (logical
# replication), copies everything while production keeps running, then stays in sync. At the
# cutover, once writes have stopped, `finish` waits for the last change, copies sequence values
# and ends the subscription: seconds to minutes.
#
#   migrate/replicate.sh proxy                   on the VM: Cloud SQL proxy container "sqlproxy" (below)
#   migrate/replicate.sh start  '<source URL>' '<replication URL>'   schema + subscription; the copy runs in the background
#   migrate/replicate.sh status '<source URL>'   tables still copying, and how far behind it is
#   migrate/replicate.sh indexes                 once every table is copied: build the deferred indexes (below)
#   migrate/replicate.sh finish '<source URL>'   at cutover, with nothing writing to the source
#   migrate/replicate.sh proxy-stop              afterwards (copy-back.sh uses the proxy too)
#
# On the VM the source URL is postgresql://<app user>:<password>@sqlproxy:5432/postgres (it owns the
# tables, so it can publish them), and the replication URL the same with the replication user
# classic_move, which the subscription uses: Cloud SQL refuses replication connections for its
# built-in postgres user even with REPLICATION (found Dec 10).
# The source URL must work from inside the VM's Postgres container too (it's the subscription's
# connection), hence the proxy as a container on the backend network. It gets its credentials from
# the metadata server, which host/firewall.sh blocks for containers: `proxy` opens that for this one
# container until `proxy-stop` (or a reboot, which re-runs the firewall).
# Needs on Cloud SQL: the flag cloudsql.logical_decoding=on, and the replication user (cutover.md:
# CREATE USER classic_move WITH REPLICATION ... IN ROLE cloudsqlsuperuser; GRANT SELECT ...). Don't run migrations while replicating: schema
# changes aren't replicated.
# Secondary indexes and unique constraints are dropped before the copy and rebuilt by `indexes`
# afterwards (saved in state/deferred-indexes.sql): inserting 62M rows into user_data with its ~10 GB
# of indexes on an 8 GB VM slowed to ~1M rows/hour once they outgrew memory (staging, Dec 11);
# without them it copies at millions of rows a minute and the indexes build in one sorted pass.
# Primary keys stay (replication applies updates by them), as do indexes on tables without one.
# COMPOSE overrides the compose command (e.g. for a local test); TARGET_DB the database.
set -euo pipefail
cd "$(dirname "$0")/.." || exit 1
USAGE="usage: $0 proxy|start|status|indexes|finish|proxy-stop [<source URL>] [<replication URL> (start)]"
CMD=${1:?$USAGE}
INSTANCE=${INSTANCE:-balmy-ground-195100:us-west1:dark-west}

case "$CMD" in
  proxy)
    # Its own network for internet access (works in standby, shares nothing with the servers),
    # plus the backend network so Postgres can reach it.
    docker network inspect classic-sqlproxy >/dev/null 2>&1 || docker network create classic-sqlproxy >/dev/null
    docker run -d --name sqlproxy --restart unless-stopped --network classic-sqlproxy \
      gcr.io/cloud-sql-connectors/cloud-sql-proxy:2.14.1 --address 0.0.0.0 --port 5432 "$INSTANCE" > /dev/null
    docker network connect classic_backend sqlproxy
    ip=$(docker inspect -f '{{(index .NetworkSettings.Networks "classic-sqlproxy").IPAddress}}' sqlproxy)
    iptables -I DOCKER-USER 1 -s "$ip" -d 169.254.169.254 -j RETURN
    echo "sqlproxy running ($ip may reach the metadata server until proxy-stop)"
    exit 0
    ;;
  proxy-stop)
    ip=$(docker inspect -f '{{(index .NetworkSettings.Networks "classic-sqlproxy").IPAddress}}' sqlproxy)
    iptables -D DOCKER-USER -s "$ip" -d 169.254.169.254 -j RETURN || true
    docker rm -f sqlproxy > /dev/null
    docker network rm classic-sqlproxy > /dev/null 2>&1 || true
    echo "sqlproxy stopped"
    exit 0
    ;;
esac
SRC=${2:-}
[[ -n "$SRC" || "$CMD" == indexes ]] || { echo "$USAGE" >&2; exit 2; }
COMPOSE=${COMPOSE:-docker compose -p classic --env-file images.env}
NET=${NET:-classic_backend}

src() { docker run --rm -i --network "$NET" postgres:16 psql "$SRC" -v ON_ERROR_STOP=1 -qtA "$@"; }
dst() {
  # shellcheck disable=SC2016 # expanded inside the postgres container
  $COMPOSE exec -T -e TDB="${TARGET_DB:-}" postgres sh -c 'psql -U "$POSTGRES_USER" -d "${TDB:-$POSTGRES_DB}" -v ON_ERROR_STOP=1 -qtA "$@"' psql "$@"
}

case "$CMD" in
  start)
    echo "source: replica identity for tables without a primary key; publication of every table"
    src << 'SQL'
SET lock_timeout = '5s';  -- a brief lock per table; give up rather than queue the site's writes
DO $$
DECLARE t text; tables text;
BEGIN
  FOR t IN SELECT c.relname FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
           WHERE n.nspname = 'public' AND c.relkind = 'r'
             AND NOT EXISTS (SELECT 1 FROM pg_index i WHERE i.indrelid = c.oid AND i.indisprimary) LOOP
    EXECUTE format('ALTER TABLE %I REPLICA IDENTITY FULL', t);
  END LOOP;
  -- FOR ALL TABLES needs superuser, which Cloud SQL doesn't give: list them instead.
  SELECT string_agg(format('%I', tablename), ', ') INTO tables FROM pg_tables WHERE schemaname = 'public';
  EXECUTE 'DROP PUBLICATION IF EXISTS classic_move';
  EXECUTE 'CREATE PUBLICATION classic_move FOR TABLE ' || tables;
END $$;
SQL
    echo "target: schema"
    docker run --rm --network "$NET" postgres:16 pg_dump "$SRC" --schema-only --no-owner --no-privileges --no-publications --no-subscriptions | dst > /dev/null
    mkdir -p state
    echo "target: defer secondary indexes and unique constraints until after the copy"
    dst < migrate/deferred-indexes.sql | sed -n 's/^build|//p' > state/deferred-indexes.sql
    dst < migrate/deferred-indexes.sql | sed -n 's/^drop|//p' | dst > /dev/null
    echo "  $(wc -l < state/deferred-indexes.sql) to build later with: $0 indexes"
    echo "target: subscription (the copy starts now, in the background)"
    SUB=${3:?$USAGE}
    dst -c "CREATE SUBSCRIPTION classic_move CONNECTION '$SUB' PUBLICATION classic_move"
    echo "follow it with: $0 status '<source URL>'"
    ;;

  indexes)
    not_ready=$(dst -c "SELECT count(*) FROM pg_subscription_rel WHERE srsubstate <> 'r'")
    if [[ "$not_ready" != 0 ]]; then echo "$not_ready tables are still in their initial copy; wait (status)" >&2; exit 1; fi
    [[ -s state/deferred-indexes.sql ]] || { echo "no deferred indexes to build" >&2; exit 0; }
    echo "building $(wc -l < state/deferred-indexes.sql) indexes (replication catches up afterwards)"
    { echo "SET maintenance_work_mem = '1GB'; SET max_parallel_maintenance_workers = 2;"; cat state/deferred-indexes.sql; } | dst
    rm state/deferred-indexes.sql
    echo "indexes built"
    ;;

  status)
    [[ -s state/deferred-indexes.sql ]] && echo "indexes not built yet: run '$0 indexes' once every table is copied"
    dst -c "SELECT count(*) FILTER (WHERE srsubstate = 'r') || ' of ' || count(*) || ' tables copied and streaming' FROM pg_subscription_rel"
    behind=$(src -c "SELECT pg_size_pretty(pg_wal_lsn_diff(pg_current_wal_lsn(), confirmed_flush_lsn)) FROM pg_replication_slots WHERE slot_name = 'classic_move'")
    echo "behind the source by: $behind"
    ;;

  finish)
    not_ready=$(dst -c "SELECT count(*) FROM pg_subscription_rel WHERE srsubstate <> 'r'")
    if [[ "$not_ready" != 0 ]]; then
      echo "$not_ready tables are still in their initial copy; wait (status)" >&2
      exit 1
    fi
    if [[ -s state/deferred-indexes.sql ]]; then echo "indexes not built yet: run $0 indexes first" >&2; exit 1; fi
    target_lsn=$(src -c "SELECT pg_current_wal_lsn()")
    echo "waiting for the target to reach the source's position $target_lsn"
    until [[ "$(src -c "SELECT confirmed_flush_lsn >= '$target_lsn' FROM pg_replication_slots WHERE slot_name = 'classic_move'")" == t ]]; do sleep 1; done
    echo "copying sequence values"
    src -c "SELECT format('SELECT setval(%L, %s, %s);', format('%I', sequencename), last_value, 'true')
            FROM pg_sequences WHERE schemaname = 'public' AND last_value IS NOT NULL" | dst > /dev/null
    echo "ending the subscription"
    dst -c "DROP SUBSCRIPTION classic_move"
    src -c "DROP PUBLICATION IF EXISTS classic_move"
    echo "done: compare row counts with migrate/verify-counts.sql on both sides"
    ;;

  *) echo "$USAGE" >&2; exit 2 ;;
esac
