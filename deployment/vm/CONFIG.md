# Configuration

Everything that configures the stack, and where each value comes from. Paths are relative
to `deployment/vm/`. Files marked *gitignored* exist only on the machine.

## Which images run: `images.env` (gitignored)

| Setting | Value |
|---|---|
| `REGISTRY` | `gcr.io/balmy-ground-195100` |
| `VERSION` | the commit CI built (`containers/build` prints it); `host/deploy` sets it |

All six server images share one `VERSION`. `images.env.example` is the template.

## Server settings: `env/app.env` (in git)

The F# servers read only `DARK_CONFIG_*` environment variables (`backend/src/LibService/Config.fs`
and `backend/src/LibBackend/Config.fs` list them all). Production's non-secret values are in
`env/app.env`; the main ones:

| Setting | What |
|---|---|
| `DARK_CONFIG_APISERVER_HOST`, `_BWDSERVER_HOST`, `_COOKIE_DOMAIN`, `_APISERVER_STATIC_HOST` | the public hostnames |
| `DARK_CONFIG_DB_*` | database name, pool size (user and password are secrets) |
| `DARK_CONFIG_QUEUE_PUBSUB_*` | the Pub/Sub topic and subscription that wake the queueworker |
| `DARK_CONFIG_PUSHER_SERVER_HOST`, `_PUSHER_BROWSER_URL`, `_PUSHER_APP_ID` | where live updates go (Soketi) |
| `DARK_CONFIG_LAUNCHDARKLY_FLAGS_FILE` | the flags file (below) |
| `DARK_CONFIG_HTTPCLIENT_TUNNEL_PROXY_URL` | tunnel2, the proxy for user code's HTTP calls |
| `DARK_CONFIG_ROLLBAR_*`, `_HONEYCOMB_*`, `_TELEMETRY_EXPORTER` | error reporting and traces |
| `DARK_CONFIG_USE_LOGIN_DARKLANG_COM_FOR_LOGIN` | log in through login.darklang.com |

Optional, unset in production (self-hosted installs set them, `../selfhost`):
`DARK_CONFIG_QUEUE_BACKEND` (`pubsub` if unset, or `postgres`) and
`DARK_CONFIG_STATIC_ASSETS_HOST` (customers' static asset URLs; darksa.com if unset).

`compose.yml` adds the database host and the .NET memory settings (workstation GC, a fixed
gen0 budget, no tiered PGO; the comments there say why).

## Secrets

In Google Secret Manager, fetched into files at every boot by `host/startup.sh`.
Each VM has its own (`<vm>-…`), readable only by that VM's service account.

| Secret | Becomes | Holds |
|---|---|---|
| `classic-secrets-env` | `env/secrets.env` | Rollbar, Honeycomb and Pub/Sub credentials, Soketi's key and secret (as `DARK_CONFIG_PUSHER_*`), the database superuser and its password (Postgres, migrations, ops scripts). Template: `env/secrets.env.example` |
| `classic-soketi-env` | `env/soketi.env` | Soketi's app id, key and secret (must match the `DARK_CONFIG_PUSHER_*` values). Template: `env/soketi.env.example` |
| `classic-clouddns-dns01` | `secrets/clouddns-dns01.json` | the Cloud DNS service-account key Caddy uses for wildcard certificates (it can edit records in builtwithdark.com, darkcustomdomain.com, darksa.com and darkstaticassets.com only; not darklang.com) |
| `classic-flags-json` | `flags/flags.json` | feature flags (below) |

To change one: `gcloud secrets versions add <name> --data-file=<file>`, then on the VM
`google_metadata_script_runner startup`. Docker compose recreates any container whose environment
changed at the next `up` or deploy. Postgres gets only `POSTGRES_USER`, `POSTGRES_PASSWORD` and
`POSTGRES_DB` (`host/postgres-env` copies them to `env/postgres.env`), so changing any other secret
restarts the servers (without downtime on a deploy) but not the database. Postgres reads its
password only when its data is first created; to change the database password later, change it in Postgres too (`ALTER USER`).

The servers and domaincheck don't use that superuser: they use their own roles, `dark_app` and
`domaincheck`, which `host/db-roles` creates, with passwords it generates into `env/db-app.env`
and `env/db-domaincheck.env` (on the VM only; not in Secret Manager). host/up and host/deploy run
it every time. To change those passwords, delete the two files and run `host/db-roles && host/up`.

## Feature flags: `flags/flags.json`

Replaces LaunchDarkly (no account any more), in LaunchDarkly's own file format, read by the
LaunchDarkly SDK offline. Without a file every flag has its default. Production's file names customers' canvases (per-canvas overrides), so it isn't in
this public repo: it's the Secret Manager secret `classic-flags-json`, fetched at boot like the
others. `flags/flags.example.json` shows the format and defaults. The servers watch the file and pick up changes within seconds.

## Caddy: `caddy/Caddyfile`

Hostnames, routing, certificates, the maintenance page. Caddy's environment (in `compose.yml`):

| Setting | What |
|---|---|
| `GCP_PROJECT`, `GOOGLE_APPLICATION_CREDENTIALS` | Cloud DNS, for wildcard certificates |
| `ACME_EMAIL` | the Let's Encrypt account contact (`ops@darklang.com`) |
| `MAINTENANCE_BYPASS_IP` | an extra address that skips the maintenance page (e.g. your own, while testing a cutover); requests from private addresses always do |

Certificates and Caddy's state are in the `caddy-data` volume; deleting it means new
certificates are requested (fine, but Let's Encrypt has rate limits).

## Postgres: `postgres/postgresql.conf`

Sized for the 8 GB VM (`shared_buffers = 2GB`, etc.). Data lives in the `pgdata` volume,
which in production is on the data disk (`classic-data2`).

## The VM: `host/`

| File | Sets |
|---|---|
| `provision.sh` | machine type, disk size, region, snapshot schedule, backup retention, firewall rules, service account roles; `VM=` picks the name (`classic`, `classic-staging`) |
| `startup.sh` | what happens at boot: data disk, docker, the repo checkout, secrets, systemd units |
| `firewall.sh` | the host firewall (ARCHITECTURE.md); `PUBLIC_IP=` off GCE |
| `classic*.service`, `classic-backup.timer` | start order, the backup time (07:00 UTC) |
| instance metadata `classic-repo` | repo URL to check out (default: github.com/darklang/classic-dark) |
| instance metadata `classic-heartbeat-url` | BetterUptime heartbeat pinged after each backup |
