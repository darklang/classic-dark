-- Once we've committed to the VM: stop recording changes for copy-back and drop the log.
DO $$
DECLARE t text;
BEGIN
  FOR t IN SELECT event_object_table FROM information_schema.triggers
           WHERE trigger_name = 'copyback' GROUP BY 1 LOOP
    EXECUTE format('DROP TRIGGER copyback ON %I', t);
  END LOOP;
END $$;
DROP FUNCTION IF EXISTS copyback_capture();
DROP TABLE IF EXISTS copyback_log;
