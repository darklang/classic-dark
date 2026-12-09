#!/usr/bin/env bash
# Create N fake users lt001..ltNNN on the LOCAL one-VM stack (password "what", same hash as the
# dev admin "dark"). Never point this at production.
set -euo pipefail
N=${1:-50}
cd "$(dirname "$0")/.." || exit 1
standalone/compose exec -T postgres \
  psql -U dark -d classic -v ON_ERROR_STOP=1 -q -c "
INSERT INTO accounts (id, username, name, email, admin, password, keep_active)
SELECT gen_random_uuid(), 'lt' || lpad(i::text, 3, '0'), 'Load test user ' || i,
       'lt' || lpad(i::text, 3, '0') || '@example.test', false,
       (SELECT password FROM accounts WHERE username = 'dark'), true
FROM generate_series(1, $N) AS i
ON CONFLICT (username) DO NOTHING;
SELECT count(*) AS loadtest_users FROM accounts WHERE username LIKE 'lt%';"
