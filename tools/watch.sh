#!/usr/bin/env bash
# Watcher for a job started by tools/launch.sh. Reports OK / SLOW / STALLED / FINISHED / ENDED.
# Args: job_pid heartbeat_file job_log exit_file stall_min slow_min interval_s
JOB="$1"; HB="$2"; LOG="$3"; EXITF="$4"; STALL_MIN="$5"; SLOW_MIN="$6"; INTERVAL="$7"
CPU_IDLE=2.0   # % CPU of the whole process tree below which the job counts as idle
GRACE=60       # seconds between SIGTERM and SIGKILL when stopping a stalled job

ts() { date "+%Y-%m-%dT%H:%M:%S"; }
mtime() { stat -f %m "$1" 2>/dev/null || echo 0; }
tree() { local p=$1; echo "$p"; for c in $(pgrep -P "$p"); do tree "$c"; done; }
tree_cpu() { local pids; pids=$(tree "$JOB" | paste -sd, -); [[ -n "$pids" ]] || { echo 0; return; }
             ps -o %cpu= -p "$pids" 2>/dev/null | awk '{s+=$1} END {printf "%.1f", s+0}'; }
hb_source() { [[ -s "$HB" ]] && echo "$HB" || echo "$LOG"; }

echo "$(ts) WATCH start job=$JOB stall=${STALL_MIN}m slow=${SLOW_MIN}m"
last_active=$(date +%s)
while kill -0 "$JOB" 2>/dev/null; do
    now=$(date +%s); cpu=$(tree_cpu)
    awk -v c="$cpu" -v t="$CPU_IDLE" 'BEGIN{exit !(c>t)}' && last_active=$now
    src=$(hb_source); hb_age=$(( now - $(mtime "$src") ))
    status="$( [[ -s "$HB" ]] && tr '\n' ' ' < "$HB" || echo "log=$(wc -l < "$LOG" | tr -d ' ') lines")"

    # SLOW: one item in progress too long
    since=$(sed -n 's/.*since=\([^ ]*\).*/\1/p' "$HB" 2>/dev/null | head -1)
    item=$(sed -n 's/.*in_progress=\([^ ]*\).*/\1/p' "$HB" 2>/dev/null | head -1)
    if [[ -n "$since" ]]; then
        s_epoch=$(date -j -f "%Y-%m-%dT%H:%M:%S" "$since" +%s 2>/dev/null || echo "$now")
        (( now - s_epoch > SLOW_MIN * 60 )) && echo "$(ts) SLOW item '$item' in progress for $(( (now - s_epoch) / 60 ))m (cpu=${cpu}%)"
    fi

    # STALLED: no progress AND idle CPU for stall_min
    if (( hb_age > STALL_MIN * 60 && now - last_active > STALL_MIN * 60 )); then
        echo "$(ts) STALLED no heartbeat for $(( hb_age / 60 ))m and cpu<=${CPU_IDLE}% (item='$item'); last log lines:"
        tail -n 15 "$LOG" | sed 's/^/    /'
        pids=$(tree "$JOB"); echo "$(ts) sending SIGTERM to $pids"
        kill -TERM $pids 2>/dev/null; sleep "$GRACE"
        kill -0 "$JOB" 2>/dev/null && { echo "$(ts) still alive, SIGKILL"; kill -KILL $(tree "$JOB") 2>/dev/null; }
        break
    fi
    echo "$(ts) OK cpu=${cpu}% heartbeat_age=${hb_age}s $status"
    sleep "$INTERVAL"
done
code=$(cat "$EXITF" 2>/dev/null || echo "?")
if [[ "$code" == "0" ]]; then echo "$(ts) FINISHED exit=0"; else echo "$(ts) ENDED exit=$code"; fi
