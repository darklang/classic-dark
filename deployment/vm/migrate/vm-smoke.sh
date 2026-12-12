#!/usr/bin/env bash
# Smoke test a VM (staging, or production before the switch), run on the VM itself.
# Talks to the servers directly on the docker networks, so it works without Caddy (staging) and
# before DNS points at the VM. Prints PASS/FAIL per check.
#   migrate/vm-smoke.sh <an existing username, for the editor check>
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
USERNAME=${1:?usage: $0 <username>}
read -ra C <<< "${COMPOSE:-docker compose -p classic --env-file images.env}"   # COMPOSE: for a local test
pass=0; fail=0
check() { local name=$1; shift
  if out=$("$@" 2>&1); then echo "PASS  $name"; pass=$((pass+1)); else echo "FAIL  $name"; echo "      ${out:0:300}"; fail=$((fail+1)); fi; }
in_() { local s=$1; shift; "${C[@]}" exec -T "$s" "$@"; }

echo "== servers"
for s in apiserver bwdserver queueworker cronchecker; do
  check "$s healthy" bash -c "test \"\$(${C[*]} ps $s --format '{{.Health}}')\" = healthy"
done
check "apiserver answers" bash -c "docker run --rm --network classic_edge curlimages/curl:8.11.1 -s --max-time 20 http://apiserver:9001/check-apiserver | grep -q 'this is apiserver'"
check "darklang.com's own pages (canvas ops-corpsite) from the copied data" bash -c "test \"\$(docker run --rm --network classic_edge curlimages/curl:8.11.1 -s -o /dev/null -w '%{http_code}' -H 'Host: ops-corpsite.builtwithdark.com' -H 'X-Forwarded-Proto: https' http://bwdserver:11001/)\" = 200"

echo "== the editor, as a real user (a session made with ExecHost emergency-login)"
key=$(in_ exechost ./app/ExecHost emergency-login "$USERNAME" 2>/dev/null | sed -n 's/^ *Value = //p')
check "emergency-login made a session" test -n "$key"
check "editor page for $USERNAME loads (session + canvas list from the database)" bash -c "docker run --rm --network classic_edge curlimages/curl:8.11.1 -s --max-time 30 -H 'Host: darklang.com' -H 'X-Forwarded-Proto: https' -b '__session=$key' http://apiserver:9001/a/$USERNAME | grep -qi '<html'"

echo "== user code's network (host/firewall.sh)"
check "apps reach the internet through tunnel2" in_ apiserver curl -fsS -o /dev/null --max-time 15 --proxy socks5h://tunnel2:1080 https://example.com
check "tunnel2 cannot reach the metadata server" bash -c "! ${C[*]} exec -T tunnel2 curl -s --max-time 5 -H 'Metadata-Flavor: Google' http://169.254.169.254/computeMetadata/v1/"
check "tunnel2 cannot reach postgres"            bash -c "! ${C[*]} exec -T tunnel2 curl -s --max-time 5 telnet://postgres:5432 </dev/null"
check "tunnel2 cannot reach apiserver directly"  bash -c "! ${C[*]} exec -T tunnel2 curl -s --max-time 5 http://apiserver:9001/check-apiserver"
check "tunnel2 cannot reach the host's SSH"      bash -c "! ${C[*]} exec -T tunnel2 curl -s --max-time 5 telnet://\$(ip -4 -o addr show docker0 | awk '{print \$4}' | cut -d/ -f1):22 </dev/null"

echo "== background servers: no errors in the last 2 minutes"
for s in queueworker cronchecker; do
  check "$s log clean" bash -c "! ${C[*]} logs --since 2m $s 2>&1 | grep -iE 'exception|fatal'"
done

echo; echo "passed $pass, failed $fail"
[ "$fail" -eq 0 ]
