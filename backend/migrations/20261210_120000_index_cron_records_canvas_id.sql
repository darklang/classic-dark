--#[no_tx]

-- Deleting a canvas checks cron_records' foreign key to canvases, which without
-- this index is a sequential scan of the whole table. CONCURRENTLY, so the table
-- stays writable while it builds (it can't run in a transaction, hence no_tx).
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_cron_records_canvas_id
ON cron_records (canvas_id)
