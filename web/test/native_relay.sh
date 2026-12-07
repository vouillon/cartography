#!/bin/sh
# native_relay.sh DIR CCH: runs the native router for the node test drivers
# (route.mjs, offline.mjs), which must not start it themselves: the shell script
# starts this relay (in its own memory-capped scope), the driver writes DIR/N.args
# (the arguments of `cch route`, one per line) and waits for DIR/N.out (its output;
# DIR/N.err and an empty N.out on failure). Stops when DIR/stop appears or DIR goes.
dir=$1 cch=$2
while [ -d "$dir" ] && [ ! -e "$dir/stop" ]; do
  found=
  for a in "$dir"/*.args; do
    [ -e "$a" ] || continue
    found=1
    n=${a%.args}
    # shellcheck disable=SC2046
    set -- $(cat "$a")
    rm -f "$a"
    if "$cch" route "$@" > "$n.tmp" 2> "$n.err"; then mv "$n.tmp" "$n.out"; else : > "$n.out"; fi
  done
  [ -n "$found" ] || sleep 0.05
done
