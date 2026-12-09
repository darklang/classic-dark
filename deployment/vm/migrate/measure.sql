-- Read-only sizing for the data diet. Safe on prod.
SET statement_timeout = '60s';
SELECT relname, pg_size_pretty(pg_total_relation_size(oid)) AS total, reltuples::bigint AS est_rows
FROM pg_class WHERE relkind = 'r' AND relnamespace = 'public'::regnamespace
ORDER BY pg_total_relation_size(oid) DESC LIMIT 25;
SELECT pg_size_pretty(pg_database_size('postgres')) AS db_size;
