# Cutover runbook: GKE + Cloud SQL → one VM

**Status: draft, not run.** Commands run on the VM in `/mnt/classic/vm`; `dc` is the alias in OPERATIONS.md.

This folder (`migrate/`) lives only on the `cutover` branch: it's used once, so it never goes into
main. To put it on a VM (it stays there, untracked, through `host/deploy`):
```
curl -sL https://github.com/StachuDotNet/classic-dark/archive/refs/heads/cutover.tar.gz \
  | tar -xz --strip-components=3 -C /mnt/classic/vm classic-dark-cutover/deployment/vm/migrate
```

**Expected downtime: about 5–10 minutes**, behind a maintenance page. The database isn't copied
during the window: the VM's Postgres subscribes to Cloud SQL (logical replication) days ahead,
copies everything while production runs, and stays in sync. At the switch it only has to catch
the last few seconds of writes (`migrate/replicate.sh`; tested locally Dec 9 with builders
writing throughout: `finish` took 2 s, and every table matched afterwards).

Plus **one Cloud SQL restart of about 1.5 min**, days ahead at a quiet hour, to turn on logical decoding.

## Ship the code first (done Dec 9: #66, #67, #68)

- [x] **Merge to main and let CI deploy it to GKE as usual:** the perf fixes, the queue re-notify fix, and the Soketi/flags-file support (which stays off on GKE). Then cutover day changes infrastructure only; any code problem shows up on GKE, where rollback is a normal redeploy.
- [ ] Watch a day or two: errors in Rollbar, editor saves, the queue, crons.
- [ ] Merge the one-VM setup (#69). It's inert: CI keeps deploying to GKE.
- [ ] **Images for the VM:** reuse exactly what GKE runs. CI tags images by content hash, and `host/deploy <commit>` wants them tagged with the commit, so add that tag to each deployed image (additive; nothing else changes):
  ```
  C=<12-char main commit>
  for d in darklang/apiserver-deployment darklang/bwdserver-deployment darklang/queueworker-deployment darklang/exechost-deployment darklang/tunnel2-deployment default/cronchecker-deployment; do
    img=$(kubectl get deploy -n ${d%/*} ${d#*/} -o jsonpath='{.spec.template.spec.containers[0].image}')
    gcloud container images add-tag -q "$img" "${img%:*}:$C"
  done
  ```

## Prepare Cloud SQL (days ahead, at a quiet hour)

- [ ] **Turn on logical decoding** (restarts Cloud SQL, ~1.5 min). `--database-flags` *replaces* every flag, so list the current ones first and repeat them:
  ```
  gcloud sql instances describe dark-west --format='value(settings.databaseFlags)'
  gcloud sql instances patch dark-west --database-flags=hot_standby_feedback=on,max_connections=300,cloudsql.logical_decoding=on
  ```
- [ ] A replication user (done Dec 10). Cloud SQL refuses replication connections for its built-in `postgres` user even with REPLICATION, so the subscription uses its own user; `postgres` (the app user, which owns the tables) still sets up and removes the publication. As `postgres`:
  ```
  CREATE USER classic_move WITH REPLICATION LOGIN PASSWORD '<random>' IN ROLE cloudsqlsuperuser;
  GRANT USAGE ON SCHEMA public TO classic_move;
  GRANT SELECT ON ALL TABLES IN SCHEMA public TO classic_move;
  ```
- [ ] `measure.sql`: real table sizes, for disk sizing (no data is dropped).

## Rehearse on a staging VM (T-7 days)

- [ ] Provision **staging**: `VM=classic-staging STAGING=1 host/provision.sh` (its own disk, secrets, service account; no web access, no Caddy, no snapshots or backups). Its secrets: only a fresh database password and Soketi key, no Pub/Sub, bucket, Rollbar, Honeycomb or DNS credentials. Like every new VM it boots in **standby** (`host/up`): only Caddy, Postgres and domaincheck run, so nothing can execute user code, even across reboots and deploys.
- [ ] **Replicate production into it**, exactly as for the real thing (`replicate.sh proxy`, `start`, watch `status` until every table is streaming, `indexes`, then `finish`). Note how long the initial copy takes and how much WAL Cloud SQL keeps meanwhile (`status` shows how far behind; watch Cloud SQL's disk). `finish` and the publication cleanup make way for the production run.
- [ ] Custom domains: checked Dec 10. Of the 38 custom domains, the 26 still pointing at us all use a CNAME to a `darkcustomdomain.com` name (the other 12 point elsewhere or have no DNS; only our own placeholder uses the IP), so they follow the DNS flip; the old IP doesn't need to move.
- [ ] **Staging holds a live copy of production. Before any server starts on it:**
  - GCE firewall: staging's 80/443 open only to the tester's IP, never the internet; no DNS name for it (use `curl --resolve` / `/etc/hosts`).
  - `migrate/staging-prepare.sh '<source URL>'`: ends replication (timed: the same step as the real switch), then deletes every cron handler and queued event from staging's copy and checks none are left, so customers' crons and workers can't run twice. It refuses to run on a VM without `state/no-edge`.
  - Its own Pub/Sub subscription (or the queueworker not started), so it never takes production's wake-ups.
  - Rollbar/Honeycomb environment set to `staging`, so its errors don't mix with production's.
- [ ] Only then `scripts/standby off`, and `migrate/vm-smoke.sh <username>`: servers healthy, darklang.com's own pages and the editor (as a real user) served from the copied data, user code reaching the internet through tunnel2 but not the metadata server, Postgres, the servers or SSH, background servers' logs clean. Then by hand:
  - the editor (login, open a canvas, edit, see traces);
  - users' apps (`*.builtwithdark.com`), a cron firing, a worker running;
  - a custom domain (insert a test row and curl with `--resolve`);
  - user code calling an outside URL through tunnel2;
  - **user code CANNOT reach** 169.254.169.254, `postgres:5432`, `apiserver:9001`, the VM's port 22.
- [ ] **Restore drill from the VM's own backups:** last night's `backup.sh` dump into a scratch database, and a copy of the data disk from a snapshot. A backup that's never been restored isn't proven.
- [x] **Copy-back against Cloud SQL's permissions:** Cloud SQL refuses replica mode (`SET session_replication_role`, probed Dec 11 in a rolled-back transaction). `copy-back.sh` then switches off the tables' own triggers for the replay (the app user owns the tables), so `updated_at` keeps the VM's values; foreign keys stay checked and hold in the original order (none cascade). `migrate/copy-back-test.sh <schema.sql>` runs it as a non-superuser against Cloud SQL's real schema (`pg_dump --schema-only --no-owner --no-privileges --schema=public`): every table identical. (Earlier, as superuser: 7,189 changes from load-test traffic, all 21 tables identical.)
- [ ] Measure trace growth (rows and GB per week) and check the 400 GB disk lasts.
- [ ] **Delete staging and every copy it made:** the VM, its data disk and snapshots, its backup bucket, its secrets and service account, and the Cloud SQL clone. Check with `gcloud compute disks list`, `snapshots list`, `storage ls`.

## T-2 days: start the real replication

- [ ] Production VM provisioned (`host/provision.sh`; it sets itself up at boot), then `host/deploy <commit>` to pull and start the images. It boots in **standby** (maintenance page on; only Caddy, Postgres and domaincheck run), and **stays in standby until step 6 of the switch**, so its replicated copy can never run crons or workers alongside GKE, even if it reboots. Check with `scripts/standby status` and `dc ps`. DNS doesn't point at it yet.
- [ ] `migrate/replicate.sh proxy`, then `migrate/replicate.sh start 'postgresql://postgres:<password>@sqlproxy:5432/postgres' 'postgresql://classic_move:<password>@sqlproxy:5432/postgres'`. The initial copy runs for hours in the background; production is unaffected. Check `status` now and then. Once every table is copied, `migrate/replicate.sh indexes` builds the secondary indexes that `start` deferred (tens of minutes; replication catches up afterwards).
- [ ] **No migrations from now until the cutover:** schema changes don't replicate.
- [ ] **Faster copy** (Dec 11: 239 GB in ~1 h 45 min, then 43 min of index builds): provision with
  `MACHINE=e2-standard-8` and on the VM `ALTER SYSTEM SET max_wal_size = '16GB'`. Afterwards `ALTER SYSTEM
  RESET max_wal_size`, then stop the VM, `gcloud compute instances set-machine-type classic --machine-type
  e2-standard-2`, start it. The boot re-applies the firewall, which drops the proxy's metadata exception:
  `replicate.sh proxy-stop; replicate.sh proxy`. Replication resumes by itself.

## T-1 day

- [ ] `status`: every table streaming, and only a few kB behind.
- [ ] Lower the DNS TTL to 60 s for: darklang.com, www, builtwithdark.com, *.builtwithdark.com, darkcustomdomain.com, *.darkcustomdomain.com, static.darklang.com, darksa.com, *.darksa.com, darkstaticassets.com, *.darkstaticassets.com.
- [ ] Secrets: `migrate/export-k8s-secrets.sh` (`host/provision.sh` loads them into Secret Manager). Also keep copies of the custom-domain ingress and `scripts/production/kubectl-backup-cert-manager` output.
- [ ] Production flags into `flags/flags.json`: the export kept with the team's private ops notes, refreshed from LaunchDarkly if anything changed. **Not** committed: it names customers' canvases.
- [ ] **Certificates first:** Caddy gets the DNS-01 certificates (`*.builtwithdark.com`, `darklang.com` and the other wildcards) through Cloud DNS while idle, so there's no certificate gap at the switch. Custom domains get theirs on first visit.
- [ ] **Alerts live** (OPERATIONS.md → Alerts). Pause the `ops-pinger` monitor for the window.
- [ ] **CI: switch off automatic GKE deploys** (the `deploy` job on main). Hold merges until the VM deploy job exists.
- [ ] Announce a short maintenance window.

## T-0: the switch (about 5–10 minutes)

Scripted in `migrate/switch/` (each checks its result and stops at the first problem; `--dry-run` where it changes GCP):
`gke.sh down` and `dns.sh vm` (from a machine with kubectl and gcloud), then on the VM via `on-vm.sh`:
`finish.sh` (steps 2–5) and `open.sh` (steps 6–7). To undo: `dns.sh gke`, `gke.sh up`.

1. **Stop writes to Cloud SQL and send traffic to the VM**, at the same moment:
   - scale GKE to 0: `kubectl scale deploy --all --replicas=0 -n darklang; kubectl scale deploy cronchecker-deployment --replicas=0 -n default`;
   - flip DNS to the VM's IP. Visitors see the VM's maintenance page as DNS updates (TTL 60 s).
2. **Check nothing still writes to Cloud SQL:** no app connections left (`select count(*) from pg_stat_activity where usename = '<app user>' and backend_type = 'client backend'` is 0, apart from your own session).
3. **`migrate/replicate.sh finish '<source URL>'`**: waits for the last change (seconds), copies sequence values, ends the subscription.
4. **Spot-check counts** on the core tables (`verify-counts.sql`, both sides). The big trace tables can be compared after reopening; nothing writes to Cloud SQL any more.
5. **Record changes for rollback:** `copy-back-install.sql` on the VM's database.
6. **Start the servers:** `scripts/standby off` (GKE is at 0 by now, so this is the only copy running). `migrations list` must show nothing pending.
7. **Smoke test** from the VM itself, still behind the maintenance page (requests from the VM bypass it): `curl --resolve darklang.com:443:127.0.0.1 https://darklang.com/login` etc. Then `scripts/maintenance off`.
8. The queue keeps using the same Pub/Sub topic and subscription; check the queueworker is consuming. Raise the DNS TTLs back to 900.
9. `migrate/replicate.sh proxy-stop` (start it again if a rollback needs copy-back).
10. For the before/after report: `host/sampler.sh` as `systemd-run --unit classic-sampler` (CPU, memory, disk, per-container use every minute, in `/mnt/classic/sampler/`).

## Rollback (any time in the first week)

GKE and Cloud SQL stay intact, scaled to 0, for a week. To roll back:
1. `scripts/standby on` (maintenance page on, the VM's servers stop) **before** scaling GKE up, so the two never run together.
2. Replay the VM's writes into Cloud SQL: `replicate.sh proxy`, then `migrate/copy-back.sh '<Cloud SQL URL>'` with `TARGET_NETWORK=classic_backend` and host `sqlproxy` (one transaction; seconds for a day's changes).
3. Scale GKE back up and point DNS back.

Deciding quickly keeps this small: watch for 1–2 h, then commit. Once committed, run `copy-back-uninstall.sql`.

## T+7 days: teardown (the actual savings)

Two of the five Google load balancers aren't GKE: they serve the static-asset buckets (`static.darklang.com`; `darksa.com`/`darkstaticassets.com`). The VM's Caddy proxies the same buckets (both allow public reads, checked Dec 10), so they can go too, but only after `dig` shows those names pointing at the VM and the load balancers' request counts have dropped to ~0 (Cloud Monitoring, `loadbalancing.googleapis.com/https/request_count`).

Then: before deleting, take a final `collect-data`-style inventory (buckets, IPs, forwarding rules, certs) so nothing is missed. Keep the LaunchDarkly subscription until the VM's `flags.json` is confirmed live: it carries `telemetry-sample-percentage` (20, 5 for the queue worker and cron checker); without it sampling falls back to 100% and Honeycomb's free 20M events/month could overflow.

Delete the GKE cluster, the old static IPs, the forwarding rules and load balancers, GKE Backup, the Cloud SQL instance (keep a final export in GCS), Config Connector bits, and the `pool-1` leftovers. Remove `roles/cloudsql.client` from the VM's service account. (Cloud SQL's deletion also removes the `classic_move` user; if Cloud SQL is kept longer, `DROP USER classic_move`.)

## Data: copy everything (decided Dec 8, 2026)

**No data is dropped, traces included** (~240 GB used of the 470 GB Cloud SQL disk). Whether anything cleans old traces today is **unverified** (an earlier note says the old GC was turned off in Mar 2026); the rehearsal measures growth.

- Data disk: start at **400 GB pd-balanced** (~$40/mo). Growing it later is online.
- While replication runs, Cloud SQL keeps the WAL the VM hasn't confirmed yet. That's small once streaming, but grows during the initial copy: keep an eye on Cloud SQL's disk.
- `purge-traces.sql` is **not** used. It's kept only as a reference.

## Not yet built

- [ ] The CircleCI side of VM deploys (build with `containers/build --push`, then `host/deploy` over IAP SSH), switched on after the cutover.
- [ ] Honeycomb request logs like the old nginx ones (optional: Caddy JSON logs → honeytail).
