# Architecture

## What runs

```
                  internet
                     │ 80/443
                 ┌───▼───┐  asks domaincheck before issuing a cert for an unknown hostname
                 │ Caddy │──────────────► domaincheck ──► Postgres (custom_domains, canvases)
                 └───┬───┘
   darklang.com      │   *.builtwithdark.com, custom domains
   ┌─────────────────┼──────────────────────┐
   │ /a/ /api/       │ everything else       │ /pusher/
   ▼ /login …        ▼                       ▼
 apiserver        bwdserver               Soketi  ◄── apiserver, queueworker publish
 (the editor)     (users' apps)           (real-time: replaces Pusher)
   │                 │
   └──────┬──────────┴─────── queueworker (runs queued events), cronchecker (enqueues crons)
          ▼
       Postgres  ◄─ exechost (ops shell: migrations)

 User code's HTTP calls ─► tunnel2 (SOCKS proxy) ─► internet only
```

| Service | Does | Image |
|---|---|---|
| caddy | TLS and routing for every hostname; maintenance page | `caddy/Dockerfile` (Caddy + Cloud DNS plugin) |
| domaincheck | answers Caddy's "may I get a certificate for this host?" | `domaincheck/` (30 lines of Python) |
| apiserver | the editor: login, its API, the editor page | `containers/gcp-fsharp-apiserver` |
| bwdserver | users' apps, including darklang.com's own pages (canvas `ops-corpsite`) | `…/gcp-fsharp-bwdserver` |
| queueworker | runs worker events | `…/gcp-fsharp-queueworker` |
| cronchecker | enqueues due crons (exactly one must run) | `…/gcp-fsharp-cronchecker` |
| exechost | idle; `docker compose exec` into it for ops commands | `…/gcp-exechost` |
| tunnel2 | the only network path user code has: a SOCKS5 proxy (microsocks), unprivileged | `…/tunnel2` |
| soketi | real-time updates in the editor (replaces Pusher): a Pusher-compatible websocket server | `quay.io/soketi/soketi` |
| postgres | all data: canvases, code, traces, queue, crons, accounts | `postgres:16`, pinned by digest |

Outside the machine: Google Pub/Sub, used only to wake the queueworker (the
events themselves are in Postgres, and a restarted worker re-sends wake-ups for anything
waiting), Rollbar, Honeycomb, Cloud DNS
(only for Caddy's wildcard certificates), Artifact Registry (images), Secret Manager, and the
`darklang-static-assets` bucket behind static.darklang.com.

## Requests

- **darklang.com**: `/a/`, `/api/`, `/login`, `/logout` go to apiserver; `/pusher/` to Soketi;
  everything else to bwdserver as the `ops-corpsite` canvas (the marketing pages).
- **`<canvas>.builtwithdark.com`**: bwdserver, which picks the canvas from the hostname.
- **Custom domains** (a row in `custom_domains`: host → canvas): Caddy gets a certificate on
  the first visit, after domaincheck confirms the row exists; then bwdserver.
- **static.darklang.com, darksa.com, darkstaticassets.com**: proxied from public buckets.

## Network and security model

User code (HTTP calls from Dark programs) can only leave through **tunnel2**. As in GKE, the
goal is that user code reaches the public internet and our own public sites, and nothing internal.

| Docker network | Members | Internet? |
|---|---|---|
| `edge` | caddy, apiserver, bwdserver, domaincheck, soketi | no (internal) |
| `backend` | postgres, all servers, domaincheck, soketi | no (internal) |
| `tunnel` | apiserver, bwdserver, queueworker, cronchecker → tunnel2 | no (internal) |
| `egress-tunnel` | tunnel2 only | yes, filtered by `host/firewall.sh` |
| `egress-apps` | the servers (Rollbar, Honeycomb, Pub/Sub, Cloud Storage) | yes |
| `egress-edge` | caddy (Let's Encrypt, Cloud DNS, the static buckets) | yes |

`host/firewall.sh` (host iptables, run at boot and after docker starts):
- no container can reach the cloud metadata server (169.254.169.254), which holds the VM's credentials;
- tunnel2 can't reach private addresses (containers, Postgres, the VPC, your LAN), and reaches
  the machine's own public IP only on 80/443 (so user code can call our own sites);
- containers can't open connections to the host (sshd etc.).

Only Caddy publishes ports. Production SSH is through Google's IAP only; the VM's service
account can read only its own secrets and write only its own backup bucket.

The servers and tunnel2 run read-only, with no Linux capabilities (cronchecker excepted: its
entrypoint needs sudo), and each container's logs are capped at 250 MB. tunnel2 runs as an
unprivileged user and logs each connection it makes (client and destination).

None of the servers uses the Postgres superuser (`host/db-roles`): they connect as `dark_app`,
which can read and write rows but not change tables, roles or settings, run programs or read the
server's files. domaincheck connects as `domaincheck`, which can only read `custom_domains` and
`canvases`. The superuser is left to migrations (exechost) and the ops scripts.

## Data and durability (production)

- Postgres's data is on a separate persistent disk (`classic-data2`, attached as device `classic-data` and mounted at `/mnt/classic`),
  which survives the VM being deleted or recreated.
- **Daily disk snapshots**, kept 7 days, and a **nightly `pg_dump`** to `gs://dark-classic-db-backups`,
  kept 14 days (`host/backup.sh`).
- One machine means a VM failure is downtime until it restarts (GCE restarts it automatically,
  usually within minutes). That's the trade made for the cost; see OPERATIONS.md for recovery.

## What this replaced (Dec 2026)

| Before (GKE + managed services) | Now |
|---|---|
| GKE regional cluster | one `e2-standard-2` VM (2 vCPU, 8 GB) |
| 5 Google load balancers, static IPs, managed certificates | Caddy, one static IP |
| cert-manager + the custom-domain nginx ingress | Caddy on-demand certificates + domaincheck |
| apiserver's nginx sidecar | Caddy routes (same rules) |
| Cloud SQL + proxy sidecars | Postgres container on the data disk |
| GKE Backup, Cloud SQL backups | disk snapshots + nightly `pg_dump` |
| NetworkPolicies | docker networks + `host/firewall.sh` |
| pusher.com | Soketi |
| LaunchDarkly | `flags/flags.json` |
| `shipit` + Kubernetes manifests | `containers/build` + `compose.yml` |

Cost: about $115–120/month (about $100 with a 1-year commitment), against about $620 before
(GCP plus Pusher and LaunchDarkly).
