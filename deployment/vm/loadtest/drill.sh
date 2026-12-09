#!/usr/bin/env bash
# Failure drills on the LOCAL one-VM stack, under light load (10 builders + app traffic):
#   1. whole stack stopped and started (like a VM reboot): time until everything answers again
#   2. Postgres killed hard mid-load: errors while it's down, and whether everything reconnects
#   3. bwdserver killed hard: does Docker bring it back by itself (restart policy)?
# Prints a timeline. Leaves the stack running.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
export OVERLAYS="${OVERLAYS-itest profile}"
C=standalone/compose
OUT=${OUT:-/tmp/classic-drill}; mkdir -p "$OUT"
t0=$(date +%s.%N); ts() { printf '%6.1fs' "$(echo "$(date +%s.%N) - $t0" | bc)"; }
app() { curl -s -o /dev/null -w '%{http_code}' --max-time 3 -H "Host: lt001-app.builtwithdark.localhost" http://127.0.0.1:18080/items; }
editor() { curl -sk -o /dev/null -w '%{http_code}' --max-time 3 --resolve darklang.localhost:18443:127.0.0.1 https://darklang.localhost:18443/login; }
wait_ok() { # $1 label
  local s
  s=$(date +%s.%N)
  until [ "$(app)" = 200 ] && [ "$(editor)" = 200 ]; do sleep 0.5; done
  printf '%s  %s: app and editor answering after %.1fs\n' "$(ts)" "$1" "$(echo "$(date +%s.%N) - $s" | bc)"
}
load() { docker run --rm --network host --cpuset-cpus 3,7 --user "$(id -u)" -v "$PWD/loadtest:/scripts:ro" -v "$OUT:/out" \
  -e VUS=10 -e DURATION="$1" -e APP_RPS=5 -e OUTBOUND=n -e CANVAS_SUFFIX=h1 -e SUMMARY="/out/$2.json" grafana/k6:0.54.0 run --quiet /scripts/builders.js > "$OUT/$2.log" 2>&1; }
errs() { python3 -c "import json,sys; m=json.load(open(sys.argv[1]))['metrics']; v=m['http_req_failed']['values']; print(f\"{v['passes']} failed of {v['passes']+v['fails']} requests\")" "$OUT/$1.json"; }

echo "== 1. whole stack stop + start (simulated reboot)"
$C stop -t 35 >/dev/null 2>&1; echo "$(ts)  stopped"
s=$(date +%s.%N); $C start >/dev/null 2>&1; echo "$(ts)  started"
wait_ok "after restart"
until [ "$($C ps --format '{{.Health}}' | grep -c starting)" = 0 ]; do sleep 1; done; echo "$(ts)  all health checks passing"
sleep 75; echo "$(ts)  crons run in the 75s after restart: $(docker exec classic-postgres-1 psql -U dark -d classic -tAc "select count(*) from cron_records where ran_at > (now() at time zone 'UTC') - interval '75 seconds'")"

echo "== 2. Postgres killed under load"
load 120s pgkill & L=$!
sleep 30; docker kill classic-postgres-1 >/dev/null; echo "$(ts)  postgres killed (docker kill)"
sleep 10; if [ "$(docker inspect -f '{{.State.Running}}' classic-postgres-1)" = true ]; then echo "$(ts)  postgres restarted by docker"; else docker start classic-postgres-1 >/dev/null; echo "$(ts)  postgres NOT restarted by docker; started by hand"; fi
wait_ok "after postgres restart"
wait $L; echo "$(ts)  load during drill: $(errs pgkill)"
echo "$(ts)  restarts by docker since: $($C ps -q | xargs docker inspect -f '{{.Name}}={{.RestartCount}}' | tr '\n' ' ')"

echo "== 3. bwdserver killed under load (no manual restart)"
load 60s bwdkill & L=$!
# kill -9 the process from the host = a crash; docker kill would count as a manual stop
sleep 20; kill -9 "$(docker inspect -f '{{.State.Pid}}' classic-bwdserver-1)"; echo "$(ts)  bwdserver crashed (kill -9)"
wait_ok "after bwdserver kill"
wait $L; echo "$(ts)  load during drill: $(errs bwdkill)"
echo "$(ts)  bwdserver status: $(docker inspect -f '{{.State.Status}} restarts={{.RestartCount}}' classic-bwdserver-1)"
echo DRILL_DONE
