#!/usr/bin/env bash
# VM resource sampler (classic-sampler.service). Every 60 s, to monthly files in /mnt/classic/sampler,
# kept 13 months (~25 MB a month):
#   host-YYYY-MM.csv:       utc,cpu_pct,iowait_pct,load1,mem_used_mb,mem_avail_mb,swap_used_mb,disk_used_gb,disk_avail_gb,pg_conns
#   containers-YYYY-MM.csv: utc,name,cpu_pct,mem_mb
mkdir -p /mnt/classic/sampler && cd /mnt/classic/sampler || exit 1
read -r _ u n s i w q sq st _ < /proc/stat
while :; do
  sleep 60
  read -r _ u2 n2 s2 i2 w2 q2 sq2 st2 _ < /proc/stat
  busy=$(( (u2-u)+(n2-n)+(s2-s)+(q2-q)+(sq2-sq)+(st2-st) )); idle=$(( (i2-i)+(w2-w) )); tot=$(( busy+idle ))
  cpu=$(awk -v b=$busy -v t=$tot 'BEGIN{printf "%.1f", 100*b/t}'); iow=$(awk -v x=$((w2-w)) -v t=$tot 'BEGIN{printf "%.1f", 100*x/t}')
  u=$u2 n=$n2 s=$s2 i=$i2 w=$w2 q=$q2 sq=$sq2 st=$st2
  read -r load1 _ < /proc/loadavg
  read -r mused mavail < <(free -m | awk '/^Mem:/{print $3, $7}')
  sused=$(free -m | awk '/^Swap:/{print $3}')
  read -r dused davail < <(df -BG --output=used,avail /mnt/classic | tail -1 | tr -d G)
  pgc=$(docker exec classic-postgres-1 sh -c 'psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" -qtAc "select count(*) from pg_stat_activity where backend_type = '\''client backend'\''"' 2>/dev/null)
  now=$(date -u +%FT%TZ); month=${now:0:7}
  host=host-$month.csv; containers=containers-$month.csv
  if [ ! -f "$host" ]; then
    echo "utc,cpu_pct,iowait_pct,load1,mem_used_mb,mem_avail_mb,swap_used_mb,disk_used_gb,disk_avail_gb,pg_conns" > "$host"
    echo "utc,name,cpu_pct,mem_mb" > "$containers"
    find . -maxdepth 1 -name '*-20[0-9][0-9]-[0-9][0-9].csv' -mtime +400 -delete
  fi
  echo "$now,$cpu,$iow,$load1,$mused,$mavail,$sused,$dused,$davail,$pgc" >> "$host"
  docker stats --no-stream --format '{{.Name}},{{.CPUPerc}},{{.MemUsage}}' | sed -E "s/^classic-([a-z0-9]+)-[0-9]+/\1/; s/%//; s#,([0-9.]+)([KMG]i?B) / .*#,\1 \2#" \
    | awk -F, -v now="$now" '{split($3,a," "); v=a[1]; u=a[2]; if (u ~ /^G/) v*=1024; else if (u ~ /^K/) v/=1024; printf "%s,%s,%s,%.0f\n", now, $1, $2, v}' >> "$containers"
done
