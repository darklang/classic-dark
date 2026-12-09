# deployment/

Everything about building, deploying and running Dark Classic lives here. The rest of
the repo is the product and its developer tooling (`scripts/build`, `scripts/run-*`,
`.devcontainer`).

| Folder | What | Status |
|---|---|---|
| [`vm/`](vm/) | Classic on one VM with docker compose: Caddy, the servers, Postgres, Soketi. Also how to run it yourself. | **the future production setup**; runs locally today |
| [`gke/`](gke/) | The current production setup: Kubernetes manifests (`services/`), `shipit`, `gke-deploy`, cluster and Cloud SQL scripts, custom-domain scripts, its docs | **live until the move**, then deleted |
| [`images/`](images/) | Dockerfiles for the server images (apiserver, bwdserver, queueworker, cronchecker, exechost, tunnel2). Both setups run these images | shared |
| [`ci/`](ci/) | Scripts CircleCI calls that aren't specific to either setup: deploy locks, pushing editor assets to the CDN bucket, Rollbar/Honeycomb deploy notices | shared |
| [`gcp/`](gcp/) | Google resources that outlive GKE: Terraform for buckets, Pub/Sub, IAM and CI's login (`tf/`); the image-registry cleanup policy | shared |

`.circleci/config.yml` has to stay at the repo root (CircleCI requires it); every
deployment step in it calls into this folder.

## The move from `gke/` to `vm/`

1. **Reorganize (this change):** files moved here; nothing deploys differently.
   CI still builds images with `gke/shipit` and deploys to GKE with `gke/gke-deploy`.
2. **Cutover (by hand):** `vm/migrate/cutover.md`. Production moves to the VM; GKE is
   scaled to 0 but kept for a week as the way back. CI's automatic GKE deploy is switched
   off first.
3. **Clean up:** after the watch week, delete `gke/` (the last commit that has it is
   tagged `gke-final`), switch CI to build images without `shipit` and deploy to the VM,
   and delete `vm/migrate/`.
