-- Replays copyback_log onto the database we're rolling back to (Cloud SQL). copy-back.sh
-- loads the VM's log into a table of the same name first. The apps on BOTH sides must be
-- stopped. Rows are matched by primary key, else by a unique index, else by full content
-- (narrowed by canvas_id where the table has one: the trace tables).

-- Apply as a replica: no FK checks or cascades, no user triggers. Cascaded deletes on the
-- VM were recorded row by row, so they're replayed explicitly. Needs superuser rights; if
-- the role lacks them this errors, and the script retries without it.
SET session_replication_role = replica;

CREATE TEMP TABLE copyback_keys AS
SELECT c.relname AS tbl,
       (SELECT array_agg(a.attname ORDER BY k.ord)
          FROM unnest(i.indkey) WITH ORDINALITY k(attnum, ord)
          JOIN pg_attribute a ON a.attrelid = c.oid AND a.attnum = k.attnum) AS cols
FROM pg_class c
JOIN pg_namespace n ON n.oid = c.relnamespace AND n.nspname = 'public'
JOIN LATERAL (
  SELECT ix.indkey FROM pg_index ix
  WHERE ix.indrelid = c.oid AND ix.indisunique AND ix.indpred IS NULL AND ix.indexprs IS NULL
  ORDER BY ix.indisprimary DESC, array_length(ix.indkey, 1)
  LIMIT 1
) i ON true
WHERE c.relkind = 'r';

DO $$
DECLARE
  r record;
  keycols text[];
  allcols text;
  cond text;
  n_applied int := 0;
  n_missing int := 0;
  cnt int;
BEGIN
  FOR r IN SELECT * FROM copyback_log ORDER BY id LOOP
    SELECT cols INTO keycols FROM copyback_keys WHERE tbl = r.tbl;
    SELECT string_agg(format('%I', column_name), ', ' ORDER BY ordinal_position) INTO allcols
      FROM information_schema.columns WHERE table_schema = 'public' AND table_name = r.tbl;

    IF r.op IN ('UPDATE', 'DELETE') THEN
      IF keycols IS NOT NULL THEN
        SELECT string_agg(format('t.%1$I IS NOT DISTINCT FROM o.%1$I', k), ' AND ') INTO cond
          FROM unnest(keycols) k;
      ELSE
        cond := 'to_jsonb(t) = to_jsonb(o)';
        IF EXISTS (SELECT 1 FROM information_schema.columns
                   WHERE table_schema = 'public' AND table_name = r.tbl AND column_name = 'canvas_id') THEN
          cond := 't.canvas_id = o.canvas_id AND ' || cond;
        END IF;
      END IF;
    END IF;

    IF r.op = 'INSERT' THEN
      EXECUTE format('INSERT INTO %1$I (%2$s) SELECT %2$s FROM jsonb_populate_record(null::%1$I, $1)',
                     r.tbl, allcols) USING r.new;
      cnt := 1;
    ELSIF r.op = 'UPDATE' THEN
      EXECUTE format('UPDATE %1$I t SET (%2$s) = (SELECT %2$s FROM jsonb_populate_record(null::%1$I, $2)) '
                     'FROM jsonb_populate_record(null::%1$I, $1) o WHERE %3$s',
                     r.tbl, allcols, cond) USING r.old, r.new;
      GET DIAGNOSTICS cnt = ROW_COUNT;
    ELSE
      EXECUTE format('DELETE FROM %1$I t USING jsonb_populate_record(null::%1$I, $1) o WHERE %2$s',
                     r.tbl, cond) USING r.old;
      GET DIAGNOSTICS cnt = ROW_COUNT;
    END IF;

    IF cnt = 0 THEN n_missing := n_missing + 1; ELSE n_applied := n_applied + 1; END IF;
  END LOOP;
  RAISE NOTICE 'copy-back: % changes applied, % matched no row (already gone or never there)',
    n_applied, n_missing;
END $$;

-- Sequences: rows inserted on the VM used ids from the VM's sequences.
DO $$
DECLARE s record; m bigint;
BEGIN
  FOR s IN
    SELECT seq.relname AS seq, tab.relname AS tbl, a.attname AS col
    FROM pg_class seq
    JOIN pg_depend d ON d.objid = seq.oid AND d.deptype IN ('a', 'i')
    JOIN pg_class tab ON tab.oid = d.refobjid
    JOIN pg_attribute a ON a.attrelid = tab.oid AND a.attnum = d.refobjsubid
    WHERE seq.relkind = 'S' AND tab.relname <> 'copyback_log'
  LOOP
    EXECUTE format('SELECT max(%I) FROM %I', s.col, s.tbl) INTO m;
    IF m IS NOT NULL THEN
      PERFORM setval(format('%I', s.seq), greatest(m, (SELECT last_value FROM pg_sequences WHERE sequencename = s.seq)));
    END IF;
  END LOOP;
END $$;

RESET session_replication_role;
