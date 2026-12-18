# Dark Classic on one machine

All of Dark Classic, the editor (darklang.com), users' apps (`*.builtwithdark.com`), custom
domains, the queue and crons, runs on **one machine with docker compose**: Caddy in front,
the five F# servers, Postgres, and Soketi for the editor's live updates.

It replaces the GKE cluster, Cloud SQL, the Google load balancers, Pusher and LaunchDarkly.
To run it yourself without Google Cloud, on a laptop or your own server, see
[../selfhost/README.md](../selfhost/README.md): the same stack with a few overrides.

```
                 internet
                    │
                 Caddy ── domaincheck
                    │
     ┌──────────────┼──────────────┐
 apiserver      bwdserver        Soketi (real-time: replaces Pusher)
     │              │
     │   queueworker, cronchecker, exechost
     │              │
     └───── Postgres (on its own disk)

 tunnel2: user code's only way out to the internet
```

Each box is a container on the one machine. ARCHITECTURE.md has the detailed version.

More docs here:
- [ARCHITECTURE.md](ARCHITECTURE.md): what runs, how requests flow, the network and security model, what it replaced.
- [OPERATIONS.md](OPERATIONS.md): day-to-day production tasks: deploy, migrations, custom domains, flags, backups and restore, alerts, maintenance page, troubleshooting.
- [CONFIG.md](CONFIG.md): every setting and file, and where its value comes from.

## Run production

See OPERATIONS.md. In short: `host/provision.sh` creates the VM, which sets itself up at
boot (`host/startup.sh`), and CI deploys each commit of main with `host/deploy <commit>`.

## Folder map

```
compose.yml           the whole stack
images.env.example    which images to run (REGISTRY, VERSION)
env/                  server settings (app.env) and the secrets templates
caddy/                production Caddyfile and Caddy image (with the Cloud DNS plugin)
domaincheck/          tells Caddy which hostnames may get a certificate
postgres/             postgresql.conf
flags/                feature flags (flags.json, replaces LaunchDarkly)
state/                runtime switches (the maintenance page)
host/                 production VM: provision, boot setup, deploy, firewall, backups, disk moves, systemd units
data/                 database upkeep: trace/cron cleanup (gc), account archives, table compaction
scripts/              maintenance (page on/off)
```
