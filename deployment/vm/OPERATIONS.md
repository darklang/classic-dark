# Operating production

Production is one GCE VM, `classic` (project `balmy-ground-195100`, zone `us-west1-a`).

## Getting on the machine

```
gcloud compute ssh classic --zone us-west1-a --tunnel-through-iap
sudo -i
cd /mnt/classic/vm
alias dc='docker compose -p classic --env-file images.env'
```

`/mnt/classic/vm` is `deployment/vm` from a checkout of the repo (`/mnt/classic/repo`) at the
deployed commit. Don't edit files there by hand; the next deploy resets them. Change the repo.

## Deploying

CI deploys every commit to main once it has passed the checks (CircleCI job `deploy-vm`,
`scripts/deployment/vm-deploy`): it tags the images it just pushed with the commit, then runs
`sudo host/deploy --if-newer <commit>` on the VM over IAP SSH. Deploys run one at a time (a
CircleCI serial group, and a lock in `host/deploy`), and `--if-newer` skips a commit older than
the one already live, so jobs finishing out of order can't go backwards. CI's service account
can do exactly this and no more (`host/ci-access.sh`): it logs in as a plain OS Login user whose
only sudo rule is that command, and it can't forward ports or open a terminal. Only commits on
main deploy. `host/deploy` checks out that commit's `deployment/` files, applies the VM's own
settings from them (`host/configure`: systemd units, CI's access, automatic updates), points
`images.env` at the new images and pulls them. **No
downtime:** apiserver and bwdserver are replaced one at a time by `host/roll`, which starts the
new container next to the old one and only stops the old one once the new one is healthy (Caddy
retries anything refused meanwhile). If a new one never gets healthy, the deploy stops and
everything stays on the previous version. Then the background servers (queueworker,
cronchecker, exechost) restart, which nobody sees. Tested under load: 0 failed requests, where a
plain restart failed about 4%.

- **By hand / roll back:** `gcloud compute ssh classic --zone us-west1-a --tunnel-through-iap -- sudo /mnt/classic/vm/host/deploy <commit>`.
  Any commit of main CI has built works, including older ones (without `--if-newer`). A rollback
  stays until the next merge to main deploys again; hold merges meanwhile. A commit that isn't on
  main is refused; in an emergency, add `--unmerged` (by hand only: CI's sudo rule can't).
- **The VM's settings apply on deploy:** a change to `host/configure` or a unit in `host/` reaches
  the VM with the next deploy, without restarting anything. `host/startup.sh` (boot) runs it too.
  Boot runs `host/startup.sh` from the checkout, so it's always the deployed version: the VM's
  metadata holds only the stub `host/boot.sh`. To put that stub on an older VM:
  `gcloud compute instances add-metadata <vm> --zone us-west1-a --metadata-from-file startup-script=deployment/vm/host/boot.sh`.
- **Caddyfile changes apply on deploy:** `host/deploy` runs `caddy reload` when the commit changed
  `caddy/Caddyfile` (no downtime; an invalid file is refused and the old config stays). By hand:
  `dc exec caddy caddy reload --config /etc/caddy/Caddyfile --adapter caddyfile`.
- **`postgresql.conf` changes don't apply on deploy** (a single-file mount, kept so a deploy never
  restarts the database). After deploying one: `dc up -d --force-recreate postgres` at a quiet
  moment; the servers reconnect within seconds.
- **Database migrations run at the start of each deploy** (`host/deploy`, skipped in standby),
  before any server is replaced, so they must work with the version still running. If they
  fail, the deploy stops on the previous version. By hand: `dc exec exechost ./app/ExecHost
  migrations list`, then `… migrations run`. Migrations starting with `--#[no_tx]` build indexes with `CREATE INDEX CONCURRENTLY`: safe
  to run while serving (on big tables they take minutes). If one is interrupted, Postgres
  keeps a half-built index that `IF NOT EXISTS` would then skip, so check in psql
  `SELECT indexrelid::regclass FROM pg_index WHERE NOT indisvalid;`, `DROP INDEX CONCURRENTLY`
  anything listed, delete that migration's row from `system_migrations` if present, and run again.

## Common tasks

| Task | How |
|---|---|
| See what's running | `dc ps` (every server should say `healthy`) |
| Logs | `dc logs -f --since 10m bwdserver` (errors also go to Rollbar, traces to Honeycomb) |
| psql | `dc exec postgres sh -c 'psql -U "$POSTGRES_USER" "$POSTGRES_DB"'` |
| Restart one server | `dc restart queueworker` |
| **Add a custom domain** | the customer points a CNAME (or A record) at the VM first; then in psql: `INSERT INTO custom_domains (host, canvas) VALUES ('api.example.com', 'user-canvas');`. The certificate is issued on the first HTTPS visit, within seconds |
| Remove a custom domain | `DELETE FROM custom_domains WHERE host = 'api.example.com';` |
| Feature flags | edit the file, `gcloud secrets versions add classic-flags-json --data-file=flags.json`, then on the VM `google_metadata_script_runner startup`. Or, for a quick change, edit `/mnt/classic/vm/flags/flags.json` directly (the servers re-read it within seconds), and update the secret after so a reboot keeps it |
| Maintenance page on/off | `scripts/maintenance on` / `off` (instant; requests from the VM itself still get through, for testing) |
| Standby on/off | `scripts/standby on` / `off`. In standby only Caddy, Postgres and domaincheck run, also across reboots and deploys: no crons, workers or apps. A new VM starts in standby; `off` when it becomes the live copy |
| Log someone in without a password | `dc exec exechost ./app/ExecHost emergency-login <user>` (prints a cookie) |
| Password users (for /login when the login.darklang.com flag is off) | `dc exec exechost ./app/ExecHost add-user <user> <email> [--admin]`, `… set-password <user>`, `… set-admin <user> y\|n`, `… set-active <user> y\|n` (the account and all its canvases), `… list-users`. Passwords are never arguments: prompted without echo, or one line on stdin with `--password-stdin` (use `dc exec -T` when piping), or `--generate-password` (printed once). Minimum 8 characters |
| Change a secret | `gcloud secrets versions add classic-secrets-env --data-file=<file>` (from your machine), then on the VM `google_metadata_script_runner startup` (re-fetches secrets and restarts) |
| Grow the data disk | `gcloud compute disks resize classic-data2 --size <GB> --zone us-west1-a`, then on the VM `resize2fs /dev/disk/by-id/google-classic-data`. Online, no downtime |
| Move to a different (e.g. smaller) disk | `host/move-disk` (below). A few minutes down |

## Backups and restore

- **Disk snapshots**: daily, kept 7 days (`classic-daily-snapshots` policy on the data disk, `classic-data2`).
- **`pg_dump`**: nightly at 07:00 UTC (`classic-backup.timer` → `host/backup.sh`) to
  `gs://dark-classic-db-backups`, kept 14 days. After each one the VM pings the heartbeat (below).
  The VM can add and read backups but not delete or overwrite them; only the 30-day rule deletes
  them (and deleted ones stay recoverable for 7 days, the bucket's soft delete).

**Restore from a `pg_dump`** (loses everything since that night):
```
scripts/maintenance on
dc stop apiserver bwdserver queueworker cronchecker
gcloud storage cp gs://dark-classic-db-backups/<file>.dump /mnt/classic/restore.dump
dc cp /mnt/classic/restore.dump postgres:/tmp/restore.dump
dc exec postgres sh -c 'pg_restore -U "$POSTGRES_USER" -d "$POSTGRES_DB" --clean --if-exists -j 4 /tmp/restore.dump'
host/db-roles   # the servers' grants (dark_app, domaincheck), in case the dump didn't carry them
host/up && scripts/maintenance off
```

**Restore from a snapshot** (also how to recover from a broken VM): create a disk from the
snapshot, stop the VM, detach `classic-data2`, attach the new disk with device name
`classic-data`, start the VM. It mounts and starts everything at boot.

**If the VM is gone entirely:** `host/provision.sh` recreates it, the IP, firewall rules and
service account; it reuses the existing `classic-data2` disk if it's still there (it's never
auto-deleted), else create `classic-data2` from the latest snapshot first.

Test a restore now and then: a backup that's never been restored isn't proven. The easy way is
a staging VM: `host/staging-load-backup` loads the latest backup into it (below).

## Keeping the database small

Traces and cron history were most of the database (Dec 2026: 196 of 228 GB), and ~85% of user
data belonged to accounts that are no longer kept. Two tools keep it small:

- **`data/gc`**: trims traces to what the editor can show (each handler's newest 10, the 404 list's
  last 7 days, each function's newest 10) and cron history to each cron's latest run plus 30 days.
  Small batches with pauses; stop and re-run any time. `--dry-run` reports what it would remove;
  `--canvas <name>` limits it to one canvas. Runs nightly at 05:00 UTC (`classic-gc.timer`, before
  the backup) once `state/gc` exists: `touch state/gc` turns it on, `rm state/gc` off.
- **`data/accounts`**: archives an inactive account (and everything it owns, except traces) to
  `/mnt/classic/archive/<user>.sql.gz`, verifies the file loads with identical row counts, uploads
  it to `gs://dark-classic-account-archives` and reads it back, and only then deletes the account
  from production. `data/accounts restore <user>` brings it back in one transaction (from the
  bucket if the file isn't on the VM). `data/accounts batch <N> [--delete]` does the least recently
  used N. The bucket is private and kept indefinitely; the VM can add and read files, not delete
  them (archives hold password hashes, emails and customers' secrets). The same file is what
  someone self-hosting loads (`psql -1 -f`).

Deleting rows doesn't shrink files: Postgres reuses the space, but the disk stays as full. After a
big deletion, **`data/compact-table <table>`** copies a trace table's remaining rows into a fresh
table and swaps it in (a lock of well under a second; writes made during the copy are captured by
a trigger; any update or delete during the copy cancels it and changes nothing). The old table is
kept as `<table>_old` until you drop it. Used Dec 2026 on the three trace tables (135 GB → 0.6 GB).

**Moving to a smaller disk** (`host/move-disk`, from your machine): `prep` creates the new disk,
attaches it beside the old one and copies everything while the site runs; `switch-live` copies again,
stops the stack and Docker, copies what changed (recopying in full anything changed since the
previous pass), checks that no file differs, then swaps the disks on the running VM and starts
everything. The old disk is left detached and untouched as the way back. Dec 2026, 400 → 100 GB:
~50 s down on staging, ~4 min on production.

## Alerts

- **BetterUptime HTTP monitors** on `https://darklang.com/login` and a builtwithdark canvas:
  the site is down or the VM is.
- **BetterUptime heartbeat**, pinged after each nightly backup if the data disk is under 80%
  full. A missed ping means the backup failed, the disk is filling up, or the VM is down. The
  URL lives in instance metadata:
  `gcloud compute instances add-metadata classic --zone us-west1-a --metadata classic-heartbeat-url=<url>`.
- **Rollbar** for server errors, as before.

## When something's wrong

1. `dc ps`: a server that isn't `healthy`, or keeps restarting → `dc logs --tail 200 <server>`.
2. Database: `dc logs --tail 100 postgres`; disk space: `df -h /mnt/classic`.
3. Certificates: `dc logs caddy | grep -i error`. Custom domain not working → is its row in
   `custom_domains`, and does its DNS point at the VM?
4. Queue not draining: `dc logs queueworker`. Events are in Postgres (`events_v2`), so
   `dc restart queueworker` is safe; on start it re-sends wake-ups for every waiting event.
5. Memory: `docker stats --no-stream`. The VM has 8 GB; the apps peaked at 1.6 GB in load tests, and Postgres uses the rest as cache.
6. The VM itself: GCE restarts it after a crash, and everything comes back by itself at boot
   (`journalctl -t classic-startup` shows the boot setup, `journalctl -u classic` the start).
7. A slow or stuck query: in psql, `SELECT pid, now() - query_start AS running, left(query, 100)
   FROM pg_stat_activity WHERE state <> 'idle' ORDER BY 2 DESC;`, then
   `SELECT pg_cancel_backend(<pid>);` (or `pg_terminate_backend` if cancelling doesn't work).
8. One canvas overloading things:
   - A queue worker: block it with `INSERT INTO scheduling_rules (rule_type, canvas_id,
     handler_name, event_space) VALUES ('block', (SELECT id FROM canvases WHERE name =
     'user-canvas'), '<worker name>', 'WORKER');`. Its events wait until the row is deleted.
     Unlike 'pause', the user can't undo a block from the editor.
   - A cron or HTTP handler (scheduling rules don't cover these): open the canvas in the editor
     and wrap the handler's code in `if false`, with a comment saying who changed it and why.
   - Either way, email the user.
9. Some of darklang.com's own services are canvases on Classic, reached through custom domains:
   sign-up (`accounts.darklang.com`, canvas `ops-adduser`), login (`login.darklang.com`) and the
   editor's presence (`editor.darklang.com`, canvas `dark-editor`). If one of those breaks, check
   its canvas like any other.

## Downtime

| Event | Downtime |
|---|---|
| Deploy | none (`host/roll`); Caddy ~1–2 s only if a deploy changes its mounts (rare) |
| Caddyfile change | none (`caddy reload`) |
| Google's host maintenance | none: the VM live-migrates (`onHostMaintenance=MIGRATE`) |
| Reboot | 2–3 min. Security updates install daily (unattended-upgrades); when one needs a reboot, the VM reboots at 4am EST (09:00 UTC, `host/configure`). By hand: `sudo systemctl reboot` |
| `postgresql.conf` change | ~5–10 s (`dc up -d --force-recreate postgres`) |
| Postgres update | ~5–10 s, on the next deploy (see below) |

**Postgres updates.** `compose.yml` pins the Postgres image by digest, so deploys never restart
the database on their own. To take a newer 16.x build, get its digest
(`docker buildx imagetools inspect postgres:16`), put it in `compose.yml`, and merge: the deploy
recreates Postgres (~5–10 s). A major version (17) needs a dump and restore instead.

After a reboot, check `dc ps` and `migrate/vm-smoke.sh <user>`. The VM is protected against
deletion (`--deletion-protection`; turn it off first to delete it on purpose).

`/mnt/classic/sampler/` keeps a CSV per month of CPU, memory, disk and per-container use, every
minute, for 13 months (`host/sampler.sh`, `classic-sampler.service`).

## A staging copy

`VM=classic-staging STAGING=1 host/provision.sh` creates a separate VM with its own disk,
secrets and service account: nothing it does can touch production's. A staging VM is
deliberately closed off, because it holds a copy of real data:
- no web access (SSH through IAP only; open 80/443 to your own IP with a firewall rule if needed);
- no Caddy, so it never requests production's certificates;
- no snapshots or backups, so there are fewer copies to delete;
- standby (only Postgres) until `scripts/standby off`. Its own secrets have no Pub/Sub, bucket,
  Rollbar or Honeycomb credentials (queue and trace storage go to emulators), so nothing reaches
  production's services.

Bring one up:
1. `VM=classic-staging STAGING=1 host/provision.sh` (secrets from local files the first time; see
   the script). It sets itself up at first boot and stays in standby.
2. On it: `systemd-run --unit staging-load --collect host/staging-load-backup` (minutes for today's
   ~35 GB database; it was hours before the Dec 2026 cleanup).
   It loads production's latest nightly backup, then disables every cron and empties the queue,
   so customers' crons and queued events never run twice. `TEST_CANVAS=<name>` exempts one
   canvas of our own.
3. `scripts/standby off` once you've looked.

Delete it with `host/teardown-staging`: the VM, its disks, IP, service account (and with it, its
read access to the backups and its secrets) and firewall rules. Its secrets stay in Secret Manager
so the next `provision.sh` needs no local files. It refuses anything not named and marked as
staging.
