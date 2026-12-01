#!/bin/sh
# Compares pbf_stats with the independent Python oracle (oracle.py) and with
# osmium (osmium_check.py), on each of the given files that is present.
# Missing files, python3 or osmium are reported as SKIP, not failures.
#
# Usage: run_oracles.sh PBF_STATS ORACLE_PY OSMIUM_CHECK_PY FILE...

set -u
stats=$1
oracle=$2
osmium_check=$3
shift 3
status=0
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

have_python=yes
command -v python3 >/dev/null 2>&1 || have_python=no
osmium=$(command -v osmium 2>/dev/null || true)

for file in "$@"; do
  name=$(basename "$file" .osm.pbf)
  if [ ! -f "$file" ]; then
    echo "SKIP: $file not found"
    continue
  fi
  for d in 1 4; do
    "$stats" -domains $d "$file" > "$tmp/stats$d.full" || { echo "FAIL: pbf_stats -domains $d $name"; status=1; continue; }
    grep -v '^time\.' "$tmp/stats$d.full" > "$tmp/stats$d"
    if ! grep -q '^nodes.count: ' "$tmp/stats$d"; then
      echo "FAIL: pbf_stats -domains $d $name: no statistics in output"; status=1
    fi
    grep '^time\.' "$tmp/stats$d.full" | tr '\n' ' '; echo "($name)"
  done
  if cmp -s "$tmp/stats1" "$tmp/stats4"; then
    echo "ok: $name: pbf_stats identical with 1 and 4 domains"
  else
    echo "FAIL: $name: pbf_stats differs between 1 and 4 domains"; status=1
  fi
  if [ $have_python = no ]; then
    echo "SKIP: python3 not found (oracle and osmium comparisons on $name)"
    continue
  fi
  if python3 -I "$oracle" "$file" > "$tmp/oracle" && [ -s "$tmp/oracle" ] && diff "$tmp/stats1" "$tmp/oracle"; then
    echo "ok: $name: pbf_stats = Python oracle ($(wc -l < "$tmp/oracle") lines)"
  else
    echo "FAIL: $name: pbf_stats differs from the Python oracle"; status=1
  fi
  if [ -z "$osmium" ]; then
    echo "SKIP: osmium not found (osmium comparison on $name)"
    continue
  fi
  if python3 -I "$osmium_check" "$osmium" "$file" > "$tmp/osmium" && [ -s "$tmp/osmium" ]; then
    if grep -vxFf "$tmp/stats1" "$tmp/osmium" > "$tmp/missing"; then
      echo "FAIL: $name: lines from osmium not in pbf_stats output:"; cat "$tmp/missing"; status=1
    else
      echo "ok: $name: all $(wc -l < "$tmp/osmium") osmium-derived lines found in pbf_stats output"
    fi
  else
    echo "FAIL: $name: osmium_check.py failed"; status=1
  fi
done
exit $status
