--#[no_tx]

-- Lookups and deletes of a canvas's rows by canvas_id alone (e.g. deleting a
-- canvas) otherwise scan the whole table: the existing indexes start with other
-- columns. CONCURRENTLY, so the table stays writable while it builds.
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_user_data_canvas_id
ON user_data (canvas_id)
