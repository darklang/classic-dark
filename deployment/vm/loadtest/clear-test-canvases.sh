#!/usr/bin/env bash
# Local equivalent of integration-tests/clear-db.sh for the one-VM stack: delete test-* canvases
# and seed the test package the Playwright tests expect (same row as clear-db.sh).
set -euo pipefail
cd "$(dirname "$0")/.." || exit 1
standalone/compose exec -T postgres psql -U dark -d classic -q -v ON_ERROR_STOP=1 <<'SQL'
CREATE TEMP TABLE t AS SELECT id FROM canvases WHERE substring(name, 0, 6) = 'test-';
DELETE FROM scheduling_rules WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM events_v2 WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM function_results_v3 WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM traces_v0 WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM stored_events_v2 WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM user_data WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM cron_records WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM toplevel_oplists WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM function_arguments WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM static_asset_deploys WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM secrets WHERE canvas_id IN (SELECT id FROM t);
DELETE FROM canvases WHERE id IN (SELECT id FROM t);
SELECT count(*) AS remaining_test_canvases FROM canvases WHERE name LIKE 'test-%';
DELETE FROM packages_v0 WHERE author_id IN (SELECT id FROM accounts WHERE username = 'test_admin');
INSERT INTO packages_v0 (tlid, user_id, package, module, fnname, version, description, body, body2,
  return_type, parameters, author_id, deprecated, updated_at, created_at)
VALUES ('4186046771064433369', (SELECT id FROM accounts WHERE username = 'test_admin'), 'stdlib',
  'Test', 'one', 1, '', ''::bytea, decode('kgCSzjq57RkA', 'base64')::bytea, 'Any', '[]'::jsonb,
  (SELECT id FROM accounts WHERE username = 'test_admin'), False, now(), now());
SQL
