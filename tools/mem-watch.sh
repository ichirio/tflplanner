#!/bin/bash
# s1/check-memory only: every 20 s the memory, the disk, the largest processes and the test file running
# usage: mem-watch.sh <tmp folder> <file log> [user's process filter]
tmp=$1; log=$2; n=0
while :; do
  printf '=== %s mem %s disk %s tmp %s files %s now: %s\n' "$(date +%H:%M:%S)" \
    "$(awk '/MemAvailable|SwapFree/{printf "%s%d ", $1, $2/1024}' /proc/meminfo)" \
    "$(df -m --output=avail / "$tmp" | tail -n +2 | tr -s ' \n' ' ')" \
    "$( [ $((n % 3)) = 0 ] && du -sm "$tmp" 2>/dev/null | cut -f1)" \
    "$(grep -c ' start ' "$log" 2>/dev/null)" "$(tail -n 1 "$log" 2>/dev/null)"
  ps -eo pid,ppid,etimes,rss,args --sort=-rss | sed 1d | head -8 | awk '{$4=int($4/1024)"MB"; print}' | cut -c1-200
  echo "R processes: $(pgrep -xc R), orphans: $(ps -eo ppid,comm | awk '$1==1 && $2=="R"' | wc -l)"
  n=$((n + 1)); sleep 20
done
