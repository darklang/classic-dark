#!/usr/bin/env bash
# Switch steps 7-8 (servers on, smoke test), still behind the maintenance page: on-vm.sh open.sh
set -uo pipefail
cd /mnt/classic/vm || exit 1
C="docker compose -p classic --env-file images.env"
echo "== 7. standby off"; scripts/standby off 2>&1 | tail -2
for _ in $(seq 1 36); do bad=$($C ps --format '{{.Service}} {{.Health}}' | awk '$2 != "" && $2 != "healthy"'); [ -z "$bad" ] && break; sleep 5; done
$C ps --format '{{.Service}} {{.Status}}' | sort
echo "   migrations pending: $($C exec -T exechost ./app/ExecHost migrations list 2>&1 | grep -c "^ - ")"
echo "== 8. smoke"
migrate/vm-smoke.sh stachu 2>&1 | grep -E "PASS|FAIL|passed|failed" 
for u in https://darklang.com/login https://darklang.com/ https://ops-corpsite.builtwithdark.com/ https://cdpinger.darklang.com/ping; do
  h=${u#https://}; h=${h%%/*}
  curl -s -o /dev/null --max-time 20 --resolve "$h:443:127.0.0.1" -w "   %{http_code} %{time_total}s $u (through Caddy, real cert)\n" "$u"
done
