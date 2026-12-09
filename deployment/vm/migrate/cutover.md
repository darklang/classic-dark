# Cutover runbook: GKE + Cloud SQL → one VM

**Status: draft, not run.** Commands run on the VM in `/mnt/classic/vm`; `dc` is the alias in OPERATIONS.md.

**Expected downtime: about 5–10 minutes**, behind a maintenance page. The database isn't copied
during the window: the VM's Postgres subscribes to Cloud SQL (logical replication) days ahead,
copies everything while production runs, and stays in sync. At the switch it only has to catch
the last few seconds of writes (`migrate/replicate.sh`; tested locally Dec 9 with builders
writing throughout: `finish` took 2 s, and every table matched afterwards).

Plus **one Cloud SQL restart of about 1.5 min**, days ahead at a quiet hour, to turn on logical decoding.

## Ship the code first (≥ 1 week ahead)

- [ ] **Merge to main and let CI deploy it to GKE as usual:** the perf fixes, the queue re-notify fix, and the Soketi/flags-file support (which stays off on GKE). Then cutover day changes infrastructure only; any code problem shows up on GKE, where rollback is a normal redeploy.
- [ ] Watch a few days: errors in Rollbar, editor saves, the queue, crons.

## Prepare Cloud SQL (days ahead, at a quiet hour)

- [ ] **Turn on logical decoding** (restarts Cloud SQL, ~1.5 min). `--database-flags` *replaces* every flag, so list the current ones first and repeat them:
  ```
  gcloud sql instances describe dark-west --format='value(settings.databaseFlags)'
  gcloud sql instances patch dark-west --database-flags=hot_standby_feedback=on,max_connections=300,cloudsql.logical_decoding=on
  ```
- [ ] Let the app's database user replicate: `ALTER USER <app user> WITH REPLICATION;` (as `postgres`). It must own the tables (check with `\dt`), since `replicate.sh start` changes their replica identity and publishes them.
- [ ] `measure.sql`: real table sizes, for disk sizing (no data is dropped).

## Rehearse on a staging VM (T-7 days)

- [ ] Provision **staging**: `VM=classic-staging host/provision.sh` (its own disk, secrets, service account).
- [ ] **Replicate production into it**, exactly as for the real thing (`replicate.sh proxy`, `start`, watch `status` until every table is streaming, then `finish`). Note how long the initial copy takes and how much WAL Cloud SQL keeps meanwhile (`status` shows how far behind; watch Cloud SQL's disk). `finish` and the publication cleanup make way for the production run.
- [ ] Point a throwaway hostname at staging and test:
  - the editor (login, open a canvas, edit, see traces);
  - users' apps (`*.builtwithdark.com`), a cron firing, a worker running;
  - a custom domain (insert a test row and curl with `--resolve`);
  - static assets (static.darklang.com, darksa.com);
  - user code calling an outside URL through tunnel2;
  - **user code CANNOT reach** 169.254.169.254, `postgres:5432`, `apiserver:9001`, the VM's port 22.
- [ ] **Restore drill from the VM's own backups:** last night's `backup.sh` dump into a scratch database, and a copy of the data disk from a snapshot. A backup that's never been restored isn't proven.
- [ ] **Copy-back into a Cloud SQL clone:** install `copy-back-install.sql` on staging, write through the editor and apps, then `migrate/copy-back.sh` into a clone of Cloud SQL. (Tested locally: 7,189 changes, all 21 tables identical; this checks Cloud SQL's permissions, which may refuse replica mode.)
- [ ] Measure trace growth (rows and GB per week) and check the 400 GB disk lasts.
- [ ] Delete staging afterwards.

## T-2 days: start the real replication

- [ ] Production VM provisioned (`host/provision.sh`; it sets itself up at boot), then `host/deploy <commit>` to pull and start the images. **Before any data:** `scripts/maintenance on` and `dc stop apiserver bwdserver queueworker cronchecker`, so only Caddy and Postgres run. DNS doesn't point at it yet.
- [ ] `migrate/replicate.sh proxy`, then `migrate/replicate.sh start 'postgresql://<user>:<password>@sqlproxy:5432/postgres'`. The initial copy runs for hours in the background; production is unaffected. Check `status` now and then.
- [ ] **No migrations from now until the cutover:** schema changes don't replicate.

## T-1 day

- [ ] `status`: every table streaming, and only a few kB behind.
- [ ] Lower the DNS TTL to 60 s for: darklang.com, www, builtwithdark.com, *.builtwithdark.com, darkcustomdomain.com, *.darkcustomdomain.com, static.darklang.com, darksa.com, *.darksa.com, darkstaticassets.com, *.darkstaticassets.com.
- [ ] Secrets: `migrate/export-k8s-secrets.sh` (`host/provision.sh` loads them into Secret Manager). Also keep copies of the custom-domain ingress and `deployment/gke/production/kubectl-backup-cert-manager` output.
- [ ] Production flags into `flags/flags.json`: the export kept with the team's private ops notes, refreshed from LaunchDarkly if anything changed. **Not** committed: it names customers' canvases.
- [ ] **Certificates first:** Caddy gets the DNS-01 certificates (`*.builtwithdark.com`, `darklang.com` and the other wildcards) through Cloud DNS while idle, so there's no certificate gap at the switch. Custom domains get theirs on first visit.
- [ ] **Alerts live** (OPERATIONS.md → Alerts). Pause the `ops-pinger` monitor for the window.
- [ ] **CI: switch off automatic GKE deploys** (the `deploy` job on main). Hold merges until the VM deploy job exists.
- [ ] Announce a short maintenance window.

## T-0: the switch (about 5–10 minutes)

1. **Stop writes to Cloud SQL and send traffic to the VM**, at the same moment:
   - scale GKE to 0: `kubectl scale deploy --all --replicas=0 -n darklang; kubectl scale deploy cronchecker-deployment --replicas=0 -n default`;
   - flip DNS to the VM's IP. Visitors see the VM's maintenance page as DNS updates (TTL 60 s).
2. **Check nothing still writes to Cloud SQL:** no app connections left (`select count(*) from pg_stat_activity where usename = '<app user>' and backend_type = 'client backend'` is 0, apart from your own session).
3. **`migrate/replicate.sh finish '<source URL>'`**: waits for the last change (seconds), copies sequence values, ends the subscription.
4. **Spot-check counts** on the core tables (`verify-counts.sql`, both sides). The big trace tables can be compared after reopening; nothing writes to Cloud SQL any more.
5. **Record changes for rollback:** `copy-back-install.sql` on the VM's database.
6. **Start the servers:** `dc up -d`. `migrations list` must show nothing pending.
7. **Smoke test** from the VM itself, still behind the maintenance page (requests from the VM bypass it): `curl --resolve darklang.com:443:127.0.0.1 https://darklang.com/login` etc. Then `scripts/maintenance off`.
8. The queue keeps using the same Pub/Sub topic and subscription; check the queueworker is consuming. Raise the DNS TTLs back to 900.
9. `migrate/replicate.sh proxy-stop` (start it again if a rollback needs copy-back).

## Rollback (any time in the first week)

GKE and Cloud SQL stay intact, scaled to 0, for a week. To roll back:
1. `scripts/maintenance on`, and stop the VM's servers.
2. Replay the VM's writes into Cloud SQL: `replicate.sh proxy`, then `migrate/copy-back.sh '<Cloud SQL URL>'` with `TARGET_NETWORK=classic_backend` and host `sqlproxy` (one transaction; seconds for a day's changes).
3. Scale GKE back up and point DNS back.

Deciding quickly keeps this small: watch for 1–2 h, then commit. Once committed, run `copy-back-uninstall.sql`.

## T+7 days: teardown (the actual savings)

Delete the GKE cluster, the old static IPs, the forwarding rules and load balancers, GKE Backup, the Cloud SQL instance (keep a final export in GCS), Config Connector bits, and the `pool-1` leftovers. Remove `roles/cloudsql.client` from the VM's service account.

## Data: copy everything (decided Dec 8, 2026)

**No data is dropped, traces included** (~240 GB used of the 470 GB Cloud SQL disk). Whether anything cleans old traces today is **unverified** (an earlier note says the old GC was turned off in Mar 2026); the rehearsal measures growth.

- Data disk: start at **400 GB pd-balanced** (~$40/mo). Growing it later is online.
- While replication runs, Cloud SQL keeps the WAL the VM hasn't confirmed yet. That's small once streaming, but grows during the initial copy: keep an eye on Cloud SQL's disk.
- `purge-traces.sql` is **not** used. It's kept only as a reference.

## Not yet built

- [ ] The CircleCI side of VM deploys (build with `deployment/images/build --push`, then `host/deploy` over IAP SSH), switched on after the cutover.
- [ ] Honeycomb request logs like the old nginx ones (optional: Caddy JSON logs → honeytail).
