#!/usr/bin/env bash
# Capacity matrix for the LOCAL one-VM stack: for each "VM size" (stack pinned to N CPU threads),
# step up concurrent builders until it stops meeting the bar. Results: $OUT/<spec>-<vus>.{json,stats}
#
# GCP vCPU = one hyperthread, so: 1 thread ~ e2-medium sustained (2 vCPU at 50%),
# 2 threads on one core ~ e2-standard-2, 4 threads on two cores ~ e2-standard-4.
# k6 runs on the remaining core (3,7) so it doesn't steal from the stack.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
OUT=${OUT:-/tmp/classic-loadtest}
DURATION=${DURATION:-3m}
APP_RPS=${APP_RPS:-2}
SPECS=${SPECS:-"1thread:0 2threads:0,4 4threads:0,1,4,5"}
LEVELS=${LEVELS:-"5 10 20 40 60 80 120 160 200"}
mkdir -p "$OUT"
export OVERLAYS="${OVERLAYS-itest}"
C=standalone/compose
STACK=$($C ps -q apiserver bwdserver queueworker cronchecker postgres caddy domaincheck tunnel2 exechost pubsub fakegcs soketi)

ok() { # summary.json -> exit 0 if this level meets the bar
  python3 - "$1" <<'EOF'
import json, sys
m = json.load(open(sys.argv[1]))["metrics"]
g = lambda k, s: m.get(k, {}).get("values", {}).get(s, 0)
fails, reqs = g("http_req_failed", "passes"), g("http_reqs", "count")
bad = []
if reqs and fails / reqs > 0.01: bad.append(f"errors {fails}/{reqs}")
if g("editor_api_ms", "p(95)") > 500: bad.append(f"editor p95 {g('editor_api_ms','p(95)'):.0f}ms")
if g("app_ms", "p(95)") > 500: bad.append(f"app p95 {g('app_ms','p(95)'):.0f}ms")
if g("editor_open_ms", "p(95)") > 3000: bad.append(f"open p95 {g('editor_open_ms','p(95)'):.0f}ms")
print("PASS" if not bad else "FAIL " + ", ".join(bad))
sys.exit(1 if bad else 0)
EOF
}

for spec in $SPECS; do
  name=${spec%%:*}; cpus=${spec#*:}
  docker update --cpuset-cpus "$cpus" $STACK >/dev/null
  echo "=== $name (cpus $cpus)"
  for vus in $LEVELS; do
    tag="$name-$vus"
    # sample stack CPU% and memory every 5 s during the run
    ( while true; do docker stats --no-stream --format '{{.Name}} {{.CPUPerc}} {{.MemUsage}}' $STACK | sed "s/^/$(date +%s) /"; sleep 3; done ) > "$OUT/$tag.stats" 2>/dev/null &
    sampler=$!
    docker run --rm --network host --cpuset-cpus 3,7 --user "$(id -u)" \
      -v "$PWD/loadtest:/scripts:ro" -v "$OUT:/out" \
      -e VUS="$vus" -e DURATION="$DURATION" -e APP_RPS="$APP_RPS" -e CANVAS_SUFFIX="${CANVAS_SUFFIX:-app}" -e SUMMARY="/out/$tag.json" \
      grafana/k6:0.54.0 run --quiet /scripts/builders.js > "$OUT/$tag.log" 2>&1
    kill $sampler 2>/dev/null; wait $sampler 2>/dev/null
    verdict=$(ok "$OUT/$tag.json"); status=$?
    echo "$tag: $verdict"
    sleep 20 # let queues and crons drain between levels
    [ $status -ne 0 ] && break
  done
done
docker update --cpuset-cpus 0-7 $STACK >/dev/null
echo "done"
