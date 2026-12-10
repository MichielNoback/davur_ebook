#!/usr/bin/env bash
# Launch a long-running job fully detached (survives session end), plus a detached watcher.
#
# Usage: tools/launch.sh [--stall-min N] [--slow-min N] [--interval S] <name> <command> [args...]
#
#   <name>      short job name; files go to logs/<name>.{log,heartbeat,exit,watch.log}
#   --stall-min minutes without progress AND near-zero CPU before the job is stopped (default 10)
#   --slow-min  minutes one item may be in progress before a SLOW warning (default 5)
#   --interval  watcher poll interval in seconds (default 60)
#
# The job may write a heartbeat file (path in env var HEARTBEAT_FILE) with lines like
#   done=12 total=40 last_done=2026-12-10T10:00:00 in_progress=chunk-label since=2026-12-10T10:00:05
# If it does not, the watcher uses the modification time of the job log as heartbeat.
set -euo pipefail

STALL_MIN=10; SLOW_MIN=5; INTERVAL=60
while [[ $# -gt 0 && "$1" == --* ]]; do
    case "$1" in
        --stall-min) STALL_MIN="$2"; shift 2 ;;
        --slow-min)  SLOW_MIN="$2";  shift 2 ;;
        --interval)  INTERVAL="$2";  shift 2 ;;
        *) echo "unknown option $1" >&2; exit 2 ;;
    esac
done
[[ $# -ge 2 ]] || { sed -n '2,15p' "$0"; exit 2; }

NAME="$1"; shift
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
LOGDIR="$ROOT/logs"; mkdir -p "$LOGDIR"
LOG="$LOGDIR/$NAME.log"; HB="$LOGDIR/$NAME.heartbeat"; EXITF="$LOGDIR/$NAME.exit"; WLOG="$LOGDIR/$NAME.watch.log"
rm -f "$HB" "$EXITF"

# Job: detached in its own session; the wrapper records the exit code.
cd "$ROOT"
HEARTBEAT_FILE="$HB" nohup perl -MPOSIX -e 'POSIX::setsid(); exec @ARGV' \
    bash -c '"$@"; echo $? > "'"$EXITF"'"' _ "$@" > "$LOG" 2>&1 < /dev/null &
JOB_PID=$!

# Watcher: also detached, follows the job by PID.
nohup perl -MPOSIX -e 'POSIX::setsid(); exec @ARGV' \
    bash "$ROOT/tools/watch.sh" "$JOB_PID" "$HB" "$LOG" "$EXITF" "$STALL_MIN" "$SLOW_MIN" "$INTERVAL" \
    > "$WLOG" 2>&1 < /dev/null &
WATCH_PID=$!

echo "job '$NAME' pid=$JOB_PID  log=$LOG"
echo "watcher pid=$WATCH_PID  log=$WLOG  (stall=${STALL_MIN}m slow=${SLOW_MIN}m interval=${INTERVAL}s)"
