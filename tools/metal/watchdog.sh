#!/bin/sh
#
# Usage: watchdog.sh SECONDS COMMAND...
#
# Run the command.  If it has not finished after the given number of
# seconds, then show what it and its descendants are doing, kill them,
# and fail.  This is for the Metal tests in CI, where a hung GPU
# program would otherwise run until the job times out, without leaving
# any trace of which program it was.

set -u

limit=$1
shift

"$@" &
cmd=$!

descendants() {
    for child in $(pgrep -P "$1"); do
        echo "$child"
        descendants "$child"
    done
}

(
    sleep "$limit" || exit 0
    echo "watchdog: still running after $limit seconds." >&2
    procs="$cmd $(descendants "$cmd")"
    ps -o pid,ppid,etime,stat,command -p "$(echo $procs | tr ' ' ',')" >&2
    for proc in $procs; do
        echo "watchdog: sampling process $proc:" >&2
        sample "$proc" 2 2>&1 | head -n 300 >&2
    done
    kill -9 $procs
) &
watchdog=$!

wait "$cmd"
status=$?
# Also kills the sleep, such that we do not wait for it.
pkill -P "$watchdog"
kill "$watchdog" 2>/dev/null
exit $status
