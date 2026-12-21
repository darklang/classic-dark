-- The queue's wake-up notifications when DARK_CONFIG_QUEUE_BACKEND=postgres (installs without
-- Google Cloud); production uses Pub/Sub and leaves this table empty. Like a Pub/Sub message,
-- a row is delivered, then hidden until deliver_after (its ack deadline); acknowledging it
-- deletes it.
CREATE TABLE IF NOT EXISTS queue_notifications (
  id BIGSERIAL PRIMARY KEY,
  event_id UUID NOT NULL,
  canvas_id UUID NOT NULL,
  delivery_attempt INTEGER NOT NULL DEFAULT 0,
  enqueued_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
  deliver_after TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP
);

CREATE INDEX IF NOT EXISTS idx_queue_notifications_deliver_after
ON queue_notifications (deliver_after);

CREATE INDEX IF NOT EXISTS idx_queue_notifications_event_id
ON queue_notifications (event_id)
