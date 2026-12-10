-- Rollback safety net for the cutover. Run on the VM's database right after the restore,
-- BEFORE the apps start: from then on every insert, update and delete in every table is
-- recorded in copyback_log, so copy-back.sh can replay them onto Cloud SQL if we roll back.
-- Remove it once we've committed to the VM (copy-back-uninstall.sql).
-- TRUNCATE isn't recorded; nothing in Classic truncates tables.

CREATE TABLE copyback_log (
  id bigserial PRIMARY KEY,
  tbl text NOT NULL,
  op text NOT NULL,     -- INSERT / UPDATE / DELETE
  old jsonb,            -- the row before (UPDATE, DELETE)
  new jsonb,            -- the row after (INSERT, UPDATE)
  at timestamptz NOT NULL DEFAULT clock_timestamp()
);

CREATE FUNCTION copyback_capture() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  INSERT INTO copyback_log (tbl, op, old, new)
  VALUES (TG_TABLE_NAME, TG_OP,
          CASE WHEN TG_OP <> 'INSERT' THEN to_jsonb(OLD) END,
          CASE WHEN TG_OP <> 'DELETE' THEN to_jsonb(NEW) END);
  RETURN NULL;
END $$;

DO $$
DECLARE t text;
BEGIN
  FOR t IN
    SELECT c.relname FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
    WHERE n.nspname = 'public' AND c.relkind = 'r' AND c.relname <> 'copyback_log'
  LOOP
    EXECUTE format('CREATE TRIGGER copyback AFTER INSERT OR UPDATE OR DELETE ON %I '
                   'FOR EACH ROW EXECUTE FUNCTION copyback_capture()', t);
  END LOOP;
END $$;
