# Dark Classic on one machine

All of Dark Classic, the editor (darklang.com), users' apps (`*.builtwithdark.com`), custom
domains, the queue and crons, runs on **one machine with docker compose**: Caddy in front,
the five F# servers, Postgres, and Soketi for the editor's live updates.

There are two ways to run it, from the same `compose.yml`:

| | **Production** (`host/`) | **Standalone** (`standalone/`) |
|---|---|---|
| Where | one GCE VM, `classic` | your laptop, or your own server |
| Hostnames | darklang.com, builtwithdark.com, … | whatever you set in `standalone/site.env` (laptop: `*.localhost`) |
| Certificates | Let's Encrypt wildcards via Cloud DNS, per-host for custom domains | Let's Encrypt per host, or Caddy's own CA |
| Queue, trace storage | Google Pub/Sub, Cloud Storage | emulators in containers |
| Secrets | Google Secret Manager, fetched at boot | generated on first run |
| Errors, telemetry | Rollbar, Honeycomb | off |

More docs here:
- [ARCHITECTURE.md](ARCHITECTURE.md): what runs, how requests flow, the network and security model, what it replaced.
- [OPERATIONS.md](OPERATIONS.md): day-to-day production tasks: deploy, migrations, custom domains, flags, backups and restore, alerts, maintenance page, troubleshooting.
- [CONFIG.md](CONFIG.md): every setting and file, and where its value comes from.
- [migrate/cutover.md](migrate/cutover.md): the one-time move from GKE (deleted after the move).

## Run it yourself (standalone)

You need a Linux machine with docker (compose v2.24 or later) and 4 GB of RAM or more.
Allow about 20 minutes the first time, mostly compiling.

1. **Compile** (in the repo's builder container: `scripts/builder`, then inside it):
   ```
   ./scripts/build/_dotnet-wrapper publish -c Release fsbinaries.sln /p:DebugType=None /p:DebugSymbols=false
   scripts/build/compile-project client
   ./scripts/build/_dotnet-wrapper publish -c Release src/Wasm/Wasm.fsproj
   cp -f backend/src/Wasm/static/BlazorWorker.js backend/static/
   rsync -a backend/Build/out/Wasm/Release/net6.0/publish/wwwroot/_framework/ backend/static/blazor/
   ./scripts/build/_generate-etags
   ```
   The first command builds the servers; the rest build the editor's frontend into `backend/static`, which Caddy serves.
2. **Build the images** (on the host, from the repo root):
   ```
   REGISTRY=classic-local deployment/images/build      # prints VERSION=<commit>
   ```
3. **Configure**, in `deployment/vm`: `cp standalone/site.env.example standalone/site.env` and set
   `VERSION` from step 2. On a laptop, set only `REGISTRY`, `VERSION` and `TLS=internal`, and
   the defaults (`darklang.localhost`, ports 18080/18443) do the rest. On a server, set your
   hostnames and point their DNS (`EDITOR_HOST`, `STATIC_HOST` and `*.APPS_HOST`) at it.
4. **Start, then create the database tables** (the servers restart until the tables exist; that's expected):
   ```
   standalone/compose up -d
   standalone/compose exec exechost ./app/ExecHost migrations run
   ```
5. **Create your login**, then open `https://EDITOR_HOST/login`:
   ```
   echo 'a-long-password' | standalone/compose exec -T exechost ./app/ExecHost add-user yourname you@example.com
   ```
   Usernames are lowercase letters and digits. Your canvases are `yourname`, `yourname-anything`,
   served at `https://yourname-anything.APPS_HOST`.
6. **On a server, also run the host firewall.** It keeps user code from reaching your
   network, the database and the host: `sudo PUBLIC_IP=<server's public IP> host/firewall.sh`,
   after every reboot and docker restart. See ARCHITECTURE.md for what it blocks.

On a laptop, `OVERLAYS=itest standalone/compose up -d` also creates the dev accounts (`dark`
/ `what`; **never on a real server**) and lets the repo's tests run: `scripts/smoke-test.sh`,
`loadtest/itest-each.sh` (the Playwright editor tests).

Stop with `standalone/compose down`; data stays in docker volumes (`down -v` deletes it).

## Run production

See OPERATIONS.md. In short: `host/provision.sh` creates the VM, which sets itself up at
boot (`host/startup.sh`), and CI deploys each commit of main with `host/deploy <commit>`.

## Folder map

```
compose.yml           the whole stack (production values)
images.env.example    which images to run (REGISTRY, VERSION)
env/                  server settings (app.env) and the secrets templates
caddy/                production Caddyfile and Caddy image (with the Cloud DNS plugin)
domaincheck/          tells Caddy which hostnames may get a certificate
postgres/             postgresql.conf
flags/                feature flags (flags.json, replaces LaunchDarkly)
state/                runtime switches (the maintenance page)
host/                 production VM: provision, boot setup, deploy, firewall, backups, systemd units
standalone/           no-Google-Cloud setup: compose overlay, Caddyfile, settings, test overlays
scripts/              maintenance (page on/off), smoke-test.sh
migrate/              the one-time move from GKE (cutover runbook, copy, rollback); deleted after
loadtest/             load, failure and rollback tests used to size and check this setup
```
