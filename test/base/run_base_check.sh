#!/bin/sh
# M2 exit check: loads each given PBF file into a temporary database and
# compares statistics computed by engine queries over the base tables
# (base_stats) with those derived from osmium (osmium_check.py, shared with
# the PBF reader tests, and osmium_keys.py). Missing files, python3 or osmium
# are reported as SKIP, not failures.
#
# Usage: run_base_check.sh BASE_STATS OSMIUM_CHECK_PY OSMIUM_KEYS_PY FILE...

set -u
stats=$1
osmium_check=$2
osmium_keys=$3
shift 3
status=0
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

osmium=$(command -v osmium 2>/dev/null || true)
have_python=yes
command -v python3 >/dev/null 2>&1 || have_python=no

for file in "$@"; do
  name=$(basename "$file" .osm.pbf)
  if [ ! -f "$file" ]; then
    echo "SKIP: $file not found (M2 exit check)"
    continue
  fi
  if ! "$stats" "$file" > "$tmp/engine.full"; then
    echo "FAIL: $name: base_stats failed"; status=1; continue
  fi
  grep '^time\.' "$tmp/engine.full" | tr '\n' ' '; echo "($name)"
  grep -v '^time\.' "$tmp/engine.full" > "$tmp/engine"
  if [ -z "$osmium" ] || [ $have_python = no ]; then
    echo "SKIP: osmium or python3 not found (M2 exit check on $name)"
    continue
  fi
  if ! python3 -I "$osmium_check" "$osmium" "$file" > "$tmp/osmium" \
     || ! python3 -I "$osmium_keys" "$osmium" "$file" >> "$tmp/osmium"; then
    echo "FAIL: $name: osmium scripts failed"; status=1; continue
  fi
  if grep -vxFf "$tmp/engine" "$tmp/osmium" > "$tmp/missing"; then
    echo "FAIL: $name: lines from osmium not matched by the engine queries:"
    cat "$tmp/missing"
    echo "(engine output:)"; cat "$tmp/engine"
    status=1
  else
    echo "ok: $name: all $(sort -u "$tmp/osmium" | wc -l) osmium-derived lines match the base tables" \
      "($(grep -c key_count "$tmp/osmium") top-key counts)"
  fi
done
exit $status
