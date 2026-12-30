#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# workkill.sh CTIL INPUT... - ctil is killed (SIGTERM) while its 3 workers search 12 items of 30 seconds each
# (tests/core/workkill.lisp, the last INPUT; ctil --workers 3). ctil must end within 2 s, as a C program does
# (built ahead of time too, tools/cbcaot: no grace for a stop it never asks). Linux and FreeBSD end each worker
# with ctil (tools/ctil/c/worker.c, end_with_ctil): every one must be gone within 5 s, in the middle of its
# item, none left under init. Elsewhere (macOS) a worker stops at the item under way and says so. Either way the items
# that are left are not searched.
ctil=$1
shift
dir=$(mktemp -d) || exit 2
trap 'rm -rf "$dir"' EXIT
mkdir "$dir/marks"
echo "(in-package :core) (defparameter *marks* \"$dir/marks\")" > "$dir/marks.lisp"
# the workers hold the fifo's other end: cat ends when the last of them has ended
mkfifo "$dir/err"
cat "$dir/err" > "$dir/err.txt" &
reader=$!
n=$#
i=1
for f; do
    # the directory's file before the test's own file, the last input
    [ $i -eq $n ] && set -- "$@" "$dir/marks.lisp"
    set -- "$@" "$f"
    i=$((i + 1))
done
shift $n
"$ctil" --workers 3 --eval "$@" > /dev/null 2> "$dir/err" &
pid=$!
# until an item began: a worker runs
i=0
while [ -z "$(ls "$dir/marks")" ]; do
    i=$((i + 1))
    if [ $i -gt 600 ] || ! kill -0 $pid 2> /dev/null; then
        echo "workkill: no item began: $(cat "$dir/err.txt")"
        exit 1
    fi
    sleep 0.1
done
if ! kill $pid 2> /dev/null; then
    echo "workkill: ctil ended before the kill"
    exit 1
fi
i=0
while kill -0 $pid 2> /dev/null; do
    i=$((i + 1))
    if [ $i -gt 20 ]; then
        echo "workkill: ctil still runs 2 s after SIGTERM"
        kill -9 $pid
        pkill -f "$dir/marks.lisp"
        exit 1
    fi
    sleep 0.1
done
wait $pid 2> /dev/null
case $(uname -s) in
Linux|FreeBSD)
    # the fifo's reader ends when the last worker has: within 5 s, far inside an item of 30
    i=0
    while kill -0 $reader 2> /dev/null; do
        i=$((i + 1))
        if [ $i -gt 50 ]; then
            echo "workkill: workers still run 5 s after ctil ended:"
            ps -o pid,ppid,etime,args -p "$(pgrep -d, -f "$dir/marks.lisp")"
            pkill -f "$dir/marks.lisp"
            exit 1
        fi
        sleep 0.1
    done
    wait $reader
    began=$(ls "$dir/marks" | wc -l)
    echo "items begun: $began of 12; every worker ended with ctil within $((i / 10)).$((i % 10)) s"
    [ "$began" -lt 12 ] || { echo "workkill: every item began"; exit 1; }
    ;;
*)
    wait $reader
    began=$(ls "$dir/marks" | wc -l)
    said=$(grep -c 'a worker stops with items left' "$dir/err.txt")
    echo "items begun: $began of 12; workers that said that they stop: $said"
    if [ "$said" -lt 1 ] || [ "$began" -ge 12 ]; then
        echo "workkill: the workers went on after ctil ended"
        cat "$dir/err.txt"
        exit 1
    fi
    ;;
esac
