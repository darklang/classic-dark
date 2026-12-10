-- Run on Cloud SQL (before) and on the VM (after); the outputs should match.
SELECT 'accounts' t, count(*) FROM accounts UNION ALL
SELECT 'canvases', count(*) FROM canvases UNION ALL
SELECT 'toplevel_oplists', count(*) FROM toplevel_oplists UNION ALL
SELECT 'user_data', count(*) FROM user_data UNION ALL
SELECT 'secrets', count(*) FROM secrets UNION ALL
SELECT 'custom_domains', count(*) FROM custom_domains UNION ALL
SELECT 'static_asset_deploys', count(*) FROM static_asset_deploys UNION ALL
SELECT 'events_v2', count(*) FROM events_v2 UNION ALL
SELECT 'scheduling_rules', count(*) FROM scheduling_rules
ORDER BY 1;
