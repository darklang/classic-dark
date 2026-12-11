#!/usr/bin/env bash
# Test of the rollback path (copy-back.sh) against Cloud SQL's real schema and permissions, in a
# throwaway Postgres. The "VM" database records changes (copy-back-install.sql); the "Cloud SQL"
# database is owned by a non-superuser, like Cloud SQL's app user, so replica mode is refused and
# copy-back.sh takes its fallback. Checks every table ends identical, updated_at included, and the
# target's triggers are back on.
#   migrate/copy-back-test.sh <schema.sql>     schema: pg_dump --schema-only --no-owner --no-privileges
set -euo pipefail
cd "$(dirname "$0")/.." || exit 1
SCHEMA=$(realpath "${1:?usage: $0 <schema.sql>}")
name=copyback-test-$$; net=$name
docker network create "$net" > /dev/null
docker run -d --rm --name "$name" --network "$net" -e POSTGRES_PASSWORD=x postgres:16 > /dev/null
trap 'docker rm -f "$name" > /dev/null; docker network rm "$net" > /dev/null' EXIT
su_() { docker exec -i "$name" psql -U postgres -v ON_ERROR_STOP=1 -qtA "$@"; }
app() { local db=$1; shift; docker exec -i -e PGPASSWORD=app "$name" psql -h 127.0.0.1 -U app -d "$db" -v ON_ERROR_STOP=1 -qtA "$@"; }
# the image starts Postgres, initialises, then restarts it: wait for the restart
until grep -q 'PostgreSQL init process complete' <<< "$(docker logs "$name" 2>&1)"; do sleep 0.5; done
until su_ -c 'select 1' > /dev/null 2>&1; do sleep 0.5; done

su_ -c "CREATE ROLE app LOGIN PASSWORD 'app' NOSUPERUSER" -c "CREATE DATABASE vm OWNER app"
su_ -d vm -c "GRANT ALL ON SCHEMA public TO app" -c "CREATE EXTENSION IF NOT EXISTS pgcrypto SCHEMA public"   # Cloud SQL has it in public
grep -v -E "^(CREATE SCHEMA public;|COMMENT ON SCHEMA public)" "$SCHEMA" | app vm > /dev/null

echo "-- seed (synthetic rows), then copy vm -> cloudsql: identical starting point"
app vm > /dev/null <<'SQL'
INSERT INTO accounts (id, username, name, email, password)
SELECT ('00000000-0000-0000-0000-00000000000' || i)::uuid, 'user' || i, 'User ' || i, 'u' || i || '@example.com', 'x'
FROM generate_series(1, 3) i;
INSERT INTO canvases (id, account_id, name)
SELECT ('10000000-0000-0000-0000-00000000000' || i)::uuid, ('00000000-0000-0000-0000-00000000000' || (1 + i % 3))::uuid, 'user' || (1 + i % 3) || '-c' || i
FROM generate_series(1, 4) i;
INSERT INTO toplevel_oplists (canvas_id, account_id, tlid, digest, tipe, data)
SELECT c.id, c.account_id, t, repeat('a', 32), 'handler', '\x00'::bytea FROM canvases c, generate_series(1, 3) t;
INSERT INTO user_data (id, account_id, canvas_id, table_tlid, user_version, dark_version, data, key)
SELECT gen_random_uuid(), c.account_id, c.id, 7, 0, 0, jsonb_build_object('n', k), 'k' || k FROM canvases c, generate_series(1, 5) k;
UPDATE accounts SET created_at = created_at - interval '1 day', updated_at = updated_at - interval '1 day';
SQL
su_ -c "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = 'vm'" > /dev/null
su_ -c "CREATE DATABASE cloudsql TEMPLATE vm OWNER app"

echo "-- record changes on the vm, then change things across tables (FK order, triggers firing)"
app vm < migrate/copy-back-install.sql > /dev/null
app vm > /dev/null <<'SQL'
INSERT INTO accounts (id, username, name, email, password) VALUES ('00000000-0000-0000-0000-000000000009', 'newuser', 'New', 'n@example.com', 'x');
INSERT INTO canvases (id, account_id, name) VALUES ('10000000-0000-0000-0000-000000000009', '00000000-0000-0000-0000-000000000009', 'newuser-c');
INSERT INTO toplevel_oplists (canvas_id, account_id, tlid, digest, tipe, data)
VALUES ('10000000-0000-0000-0000-000000000009', '00000000-0000-0000-0000-000000000009', 1, repeat('b', 32), 'db', '\x01');
INSERT INTO user_data (id, account_id, canvas_id, table_tlid, user_version, dark_version, data, key)
SELECT gen_random_uuid(), '00000000-0000-0000-0000-000000000009', '10000000-0000-0000-0000-000000000009', 1, 0, 0, '{"new": true}', 'n' || k FROM generate_series(1, 4) k;
INSERT INTO stored_events_v2 (canvas_id, module, path, modifier, timestamp, value, trace_id)
VALUES ('10000000-0000-0000-0000-000000000009', 'HTTP', '/x', 'GET', now(), 'v', gen_random_uuid());
SELECT pg_sleep(1.1);
UPDATE user_data SET data = data || '{"edited": true}' WHERE key IN ('k1', 'k2');   -- trigger stamps updated_at
UPDATE canvases SET name = name || '-renamed' WHERE name LIKE '%-c1';
UPDATE accounts SET name = 'Renamed' WHERE username = 'user2';
UPDATE toplevel_oplists SET data = '\x02' WHERE tlid = 2;
DELETE FROM user_data WHERE key = 'k5';
DELETE FROM user_data WHERE canvas_id = '10000000-0000-0000-0000-000000000002';      -- then the canvas itself
DELETE FROM toplevel_oplists WHERE canvas_id = '10000000-0000-0000-0000-000000000002';
DELETE FROM canvases WHERE id = '10000000-0000-0000-0000-000000000002';
SQL
echo "   recorded: $(app vm -c "SELECT string_agg(op || '=' || n, ' ') FROM (SELECT op, count(*) n FROM copyback_log GROUP BY op ORDER BY op) x")"
sleep 2   # so a replay that re-stamped updated_at would show

echo "-- copy back as the non-superuser owner"
fake=$(mktemp); trap 'docker rm -f "$name" > /dev/null; docker network rm "$net" > /dev/null; rm -f "$fake"' EXIT
cat > "$fake" <<EOF
#!/usr/bin/env bash
# stands in for "docker compose ... exec -T postgres <cmd>": the VM side is database vm, user app
shift 3; exec docker exec -i -e POSTGRES_USER=app -e POSTGRES_DB=vm -e PGPASSWORD=app -e PGHOST=127.0.0.1 "$name" "\$@"
EOF
chmod +x "$fake"
COMPOSE=$fake TARGET_NETWORK=$net migrate/copy-back.sh "postgresql://app:app@$name:5432/cloudsql" | sed 's/^/   /'

echo "-- compare"
fail=0
for t in $(app vm -c "SELECT relname FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace WHERE n.nspname = 'public' AND relkind = 'r' AND relname <> 'copyback_log' ORDER BY 1"); do
  q="SELECT count(*) || ':' || coalesce(md5(string_agg(x, '|' ORDER BY x)), '-') FROM (SELECT t::text AS x FROM \"$t\" t) s"
  a=$(app vm -c "$q"); b=$(app cloudsql -c "$q")
  if [[ $a != "$b" ]]; then fail=1; echo "   DIFF $t: vm ${a%%:*} rows, cloudsql ${b%%:*} rows"; fi
done
off=$(app cloudsql -c "SELECT count(*) FROM pg_trigger t JOIN pg_class c ON c.oid = t.tgrelid JOIN pg_namespace n ON n.oid = c.relnamespace WHERE n.nspname = 'public' AND NOT t.tgisinternal AND t.tgenabled = 'D'")
[[ $off == 0 ]] || { fail=1; echo "   FAIL: $off triggers left disabled on the target"; }
if ((fail)); then echo "FAIL"; exit 1; fi
echo "   every table identical (updated_at included); triggers back on"
echo "PASS"
