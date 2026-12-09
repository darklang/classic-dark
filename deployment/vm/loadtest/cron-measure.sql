-- Measure cron regularity and queue lag for the cron stress canvases (lt%-cron), over the last
-- :mins minutes (psql -v mins=5). LOCAL one-VM stack only.

-- 1. Did every cron fire every minute? Gaps between consecutive scheduled runs, per cron.
WITH c AS (SELECT id FROM canvases WHERE name LIKE 'lt%-cron'),
runs AS (
  SELECT cr.canvas_id, cr.tlid, cr.ran_at,
         cr.ran_at - lag(cr.ran_at) OVER (PARTITION BY cr.canvas_id, cr.tlid ORDER BY cr.ran_at) AS gap
  FROM cron_records cr JOIN c ON c.id = cr.canvas_id
  WHERE cr.ran_at > now() - make_interval(mins => :mins)
)
SELECT count(DISTINCT (canvas_id, tlid)) AS crons_seen,
       count(*) AS runs,
       round(extract(epoch FROM avg(gap))::numeric, 1) AS avg_gap_s,
       round(extract(epoch FROM max(gap))::numeric, 1) AS max_gap_s,
       count(*) FILTER (WHERE gap > interval '75 seconds') AS late_runs_over_75s
FROM runs;

-- 2. Lag from "cron scheduled" to "cron handler actually ran" (row the cron writes, field e = its own run time)
--    and from "worker event sent" to "worker ran" (worker row created_at vs event's sent time).
WITH c AS (SELECT id FROM canvases WHERE name LIKE 'lt%-cron'),
rows AS (
  SELECT ud.data->>'name' AS kind,
         extract(epoch FROM (ud.created_at AT TIME ZONE 'UTC') - (ud.data->>'e')::timestamptz) * 1000 AS lag_ms
  FROM user_data ud JOIN c ON c.id = ud.canvas_id
  WHERE ud.created_at > (now() AT TIME ZONE 'UTC') - make_interval(mins => :mins)
)
SELECT CASE WHEN kind = 'worker' THEN 'worker event: sent -> ran' ELSE 'cron: ran -> row written' END AS what,
       count(*) AS n,
       round(percentile_cont(0.5) WITHIN GROUP (ORDER BY lag_ms)::numeric) AS p50_ms,
       round(percentile_cont(0.95) WITHIN GROUP (ORDER BY lag_ms)::numeric) AS p95_ms,
       round(max(lag_ms)::numeric) AS max_ms
FROM rows GROUP BY 1 ORDER BY 1;

-- 3. Queue backlog right now (events not yet done)
SELECT count(*) AS queued_events_now FROM events_v2;
