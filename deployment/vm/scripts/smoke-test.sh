#!/usr/bin/env bash
# Smoke test for the laptop install (OVERLAYS=itest standalone/compose up -d). Prints PASS/FAIL per check.
set -uo pipefail
cd "$(dirname "$0")/.." || exit 1
C="standalone/compose"
P=18443
pass=0; fail=0
check() { # name, command...
  local name="$1"; shift
  if out="$("$@" 2>&1)"; then echo "PASS  $name"; pass=$((pass+1)); else echo "FAIL  $name"; echo "      ${out:0:300}"; fail=$((fail+1)); fi
}
get() { # host path -> body, headers to /tmp
  curl -sk --max-time 20 --resolve "$1:$P:127.0.0.1" -D /tmp/classic-h "https://$1:$P$2"
}
psql_() { $C exec -T postgres psql -U dark -d classic -tAc "$1"; }

# a canvas to route to (app subdomains only get a certificate for existing canvases)
psql_ "INSERT INTO canvases (id, account_id, name) SELECT gen_random_uuid(), id, 'dark-smoketest' FROM accounts WHERE username = 'dark' AND NOT EXISTS (SELECT 1 FROM canvases WHERE name = 'dark-smoketest')" >/dev/null

echo "== routing / TLS"
check "apiserver /check-apiserver"      bash -c "curl -sk --resolve darklang.localhost:$P:127.0.0.1 https://darklang.localhost:$P/check-apiserver | grep -q 'this is apiserver'"
check "apiserver /login page"           bash -c "curl -sk -o /dev/null -w '%{http_code}' --resolve darklang.localhost:$P:127.0.0.1 https://darklang.localhost:$P/login | grep -q -E '^(200|302)$'"
check "darklang.com / -> corpsite (bwdserver)" bash -c "curl -sk -D - -o /dev/null --resolve darklang.localhost:$P:127.0.0.1 https://darklang.localhost:$P/ | grep -qi '^server: darklang'"
check "*.builtwithdark -> bwdserver"   bash -c "curl -sk -D - -o /dev/null --resolve dark-smoketest.builtwithdark.localhost:$P:127.0.0.1 https://dark-smoketest.builtwithdark.localhost:$P/ | grep -qi '^server: darklang'"
check "no https redirect loop (X-Forwarded-Proto)" bash -c "test \"\$(curl -sk -o /dev/null -w '%{http_code}' --resolve dark-smoketest.builtwithdark.localhost:$P:127.0.0.1 https://dark-smoketest.builtwithdark.localhost:$P/)\" != 301"

echo "== custom domains (on-demand TLS gated by custom_domains)"
psql_ "INSERT INTO custom_domains (host, canvas) VALUES ('shop.example.test','sample-gettingstarted') ON CONFLICT DO NOTHING" >/dev/null
check "listed domain gets a cert + reaches bwdserver" bash -c "curl -sk -D - -o /dev/null --resolve shop.example.test:$P:127.0.0.1 https://shop.example.test:$P/ | grep -qi '^server: darklang'"
check "unknown canvas subdomain is refused (no cert)" bash -c "! curl -sk -o /dev/null --max-time 10 --resolve nope.builtwithdark.localhost:$P:127.0.0.1 https://nope.builtwithdark.localhost:$P/"
check "unlisted domain is refused (no cert)" bash -c "! curl -sk -o /dev/null --max-time 10 --resolve evil.example.test:$P:127.0.0.1 https://evil.example.test:$P/"

echo "== user-code egress via tunnel2"
check "apps reach internet through tunnel2 (SOCKS)" $C exec -T apiserver curl -fsS -o /dev/null --max-time 15 --proxy socks5h://tunnel2:1080 https://example.com
check "tunnel2 cannot resolve/reach postgres"       bash -c "! $C exec -T tunnel2 curl -s --max-time 5 telnet://postgres:5432"
check "tunnel2 cannot reach domaincheck/edge"       bash -c "! $C exec -T tunnel2 curl -s --max-time 5 http://domaincheck:8080/healthz"
echo "      (tunnel2 -> apiserver:9001 on the tunnel net, metadata server and host ports are blocked by host/firewall.sh on the VM only)"

echo "== background services"
check "queueworker subscribed (no crash loop)" bash -c "test \"\$($C ps queueworker --format '{{.Health}}')\" = healthy"
check "cronchecker running"                     bash -c "test \"\$($C ps cronchecker --format '{{.Health}}')\" = healthy"
check "postgres has schema (custom_domains)"    bash -c "test -n \"\$($C exec -T postgres psql -U dark -d classic -tAc 'select 1 from custom_domains limit 1')\""

echo; echo "passed $pass, failed $fail"
[ "$fail" -eq 0 ]
