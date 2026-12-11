-- replicate.sh start: secondary indexes and unique constraints to drop before the initial copy
-- and build after it. Output rows: drop|<sql> and build|<sql>. Primary keys, constraints an FK
-- depends on, and indexes on tables without a primary key are left alone.
WITH pk AS (SELECT conrelid FROM pg_constraint WHERE contype = 'p'),
cons AS (
  SELECT c.oid, c.conname, c.conrelid, c.conindid FROM pg_constraint c
  JOIN pg_namespace n ON n.oid = c.connamespace AND n.nspname = 'public'
  WHERE c.contype IN ('u', 'x') AND c.conrelid IN (SELECT conrelid FROM pk)
    AND NOT EXISTS (SELECT 1 FROM pg_constraint f WHERE f.contype = 'f' AND f.conindid = c.conindid)),
idx AS (
  SELECT i.indexrelid FROM pg_index i
  JOIN pg_class t ON t.oid = i.indrelid JOIN pg_namespace n ON n.oid = t.relnamespace AND n.nspname = 'public'
  WHERE NOT i.indisprimary AND i.indrelid IN (SELECT conrelid FROM pk)
    AND NOT EXISTS (SELECT 1 FROM pg_constraint c WHERE c.conindid = i.indexrelid))
SELECT 'drop', format('ALTER TABLE %s DROP CONSTRAINT %I;', conrelid::regclass, conname) FROM cons
UNION ALL SELECT 'drop', format('DROP INDEX %s;', indexrelid::regclass) FROM idx
UNION ALL SELECT 'build', format('ALTER TABLE %s ADD CONSTRAINT %I %s;', conrelid::regclass, conname, pg_get_constraintdef(oid)) FROM cons
UNION ALL SELECT 'build', pg_get_indexdef(indexrelid) || ';' FROM idx;
