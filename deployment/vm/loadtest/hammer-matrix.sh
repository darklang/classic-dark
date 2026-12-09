#!/usr/bin/env bash
# One user's app hammered at a fixed rate, per "VM size", with 20 editor users building alongside
# (noisy-neighbour check). Stops a size at the first rate that misses the bar.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
OUT=${OUT:-/tmp/classic-hammer}; mkdir -p "$OUT"
SPECS=${SPECS:-"2threads:0,4 1thread:0 4threads:0,1,4,5"}
RATES=${RATES:-"50 100 200 400 800 1600"}
export OVERLAYS="${OVERLAYS-itest profile}"
C=standalone/compose
STACK=$($C ps -q)
k6() { docker run --rm --network host --cpuset-cpus 3,7 --user "$(id -u)" -v "$PWD/loadtest:/scripts:ro" -v "$OUT:/out" "$@"; }
for spec in $SPECS; do
  name=${spec%%:*}; cpus=${spec#*:}
  docker update --cpuset-cpus "$cpus" $STACK >/dev/null
  echo "=== $name"
  for rps in $RATES; do
    tag="$name-$rps"
    ( while true; do docker stats --no-stream --format '{{.Name}} {{.CPUPerc}} {{.MemUsage}}' $STACK | sed "s/^/$(date +%s) /"; sleep 3; done ) > "$OUT/$tag.stats" 2>/dev/null & sampler=$!
    k6 -e VUS=20 -e DURATION=80s -e APP_RPS=1 -e OUTBOUND=n -e CANVAS_SUFFIX="${EDITOR_SUFFIX:-h1}" -e SUMMARY="/out/$tag-editors.json" grafana/k6:0.54.0 run --quiet /scripts/builders.js > "$OUT/$tag-editors.log" 2>&1 & ed=$!
    sleep 15
    k6 -e RPS="$rps" -e DURATION=60s -e SUMMARY="/out/$tag.json" grafana/k6:0.54.0 run --quiet --address 127.0.0.1:6566 /scripts/bwd-hammer.js > "$OUT/$tag.log" 2>&1
    wait $ed; kill $sampler 2>/dev/null; wait $sampler 2>/dev/null
    verdict=$(python3 - "$OUT/$tag.json" "$OUT/$tag-editors.json" "$rps" <<'PY'
import json, sys
h = json.load(open(sys.argv[1]))["metrics"]; e = json.load(open(sys.argv[2]))["metrics"]; rps = int(sys.argv[3])
g = lambda m, k, s: m.get(k, {}).get("values", {}).get(s, 0)
done = g(h, "http_reqs", "count"); dropped = g(h, "dropped_iterations", "count"); fails = g(h, "http_req_failed", "passes")
p95 = g(h, "hammer_ms", "p(95)"); ed95 = g(e, "editor_api_ms", "p(95)")
bad = []
if p95 > 500: bad.append("app p95")
if done and fails / done > 0.01: bad.append("errors")
if dropped > 0.01 * rps * 60: bad.append("couldn't keep up")
print(f"{'PASS' if not bad else 'FAIL ' + ','.join(bad)}: served {done/60:.0f}/s of {rps}/s, app p50 {g(h,'hammer_ms','med'):.0f}ms p95 {p95:.0f}ms, errors {fails:.0f}, dropped {dropped:.0f}; editors' p95 meanwhile {ed95:.0f}ms")
sys.exit(1 if bad else 0)
PY
); status=$?
    echo "$tag: $verdict"
    sleep 15
    [ $status -ne 0 ] && break
  done
done
docker update --cpuset-cpus 0-7 $STACK >/dev/null
echo "done"
