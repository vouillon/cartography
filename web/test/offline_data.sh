#!/bin/sh
# The data of web/test/offline.sh, built with this tree's osmq and cch from the databases
# of OFFLINE_DBS (a directory of NAME.db: monaco, luxembourg, and idf for Paris), into
# OFFLINE_DATA (default _build-offline/data at the root, ignored by git):
#   maps/luxembourg.{map,mapidx,chunks}, maps/idf/paris.{map,mapidx,chunks}
#       osmq render-chunks DB --format-v3 (points of interest, dashes: manifest 11);
#   packs/NAME.routing, packs/NAME.{rcells,rchunks} (NAME: luxembourg, idf, monaco)
#       osmq routing-pack DB --map MAP (the map's frame), then cch cells (format 6);
#   regen/v{1,2,4}/regen.{map,mapidx,chunks,rcells,rchunks}
#       Monaco three times: --chunk-kb 16, 8 and 9, manifests cut into pages of 16 chunks
#       (osmq map-index --page-chunks 16), cells of 64, 32 and 40 kB (v3 is v1 again, made
#       by offline.sh). The three must differ: two of them alike is an error.
# Only what is missing or not of the current formats is built (OFFLINE_REBUILD=1:
# everything asked). The databases are read only: routing-pack writes the routing graph
# into its database, so it runs on a copy (deleted after), and needs the base tables
# (base/way_tags: a database trimmed to its render tables has no routing pack). Île-de-France
# needs about 6 GB.
#
#   OFFLINE_DBS=DIR web/test/offline_data.sh [luxembourg] [paris] [regen]   (default: all three)
#   web/test/offline_data.sh --check [luxembourg] [paris] [regen]
#       prints what is missing or outdated, one line each; exit 1 if anything is
#
# OSM_NG_BUILD_DIR (default _build-web) for osmq; CARGO_TARGET_DIR for cch.
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}
cd "$(dirname "$0")/../.."
ROOT=$(pwd)
DATA=${OFFLINE_DATA:-$ROOT/_build-offline/data}
PACKS=${PACKS:-$DATA/packs}
CCH=${CARGO_TARGET_DIR:-$ROOT/routing-rs/target}/release/cch
OSMQ=$ROOT/$BUILD/default/tools/osmq.exe
CHECK=
if [ "${1:-}" = --check ]; then CHECK=1; shift; fi
WHAT=${*:-luxembourg paris regen}

# The current versions, from the sources: routing packs (pack.rs VERSION) and cell pack
# manifests (cells.rs MANIFEST_VERSION). Map manifests: the version of a map as
# render-chunks writes it; Map_manifest.version (16) is only that of maps with their icons
# in a file, 15 that of split ones (osmq map-split), which these are not.
MAP_V=14
ROUTING_V=$(sed -n 's/^pub const VERSION: u32 = \([0-9]*\);$/\1/p' routing-rs/cch/src/pack.rs)
CELLS_V=$(sed -n 's/^pub const VERSION: u32 = \([0-9]*\);$/\1/p' routing-rs/cch/src/cells.rs)
# version FILE MAGIC: the version of a container file (u32 after its 8-byte magic), or
# nothing when the file is missing or of another magic.
version() {
  [ -f "$1" ] || return 0
  [ "$(head -c 8 "$1" | tr '\0' '_')" = "$2" ] || return 0
  od -An -tu4 -j8 -N4 "$1" | tr -d ' '
}
problems=
# need FILE MAGIC VERSION WHAT: FILE of the current version, else noted (and 1).
need() {
  found=$(version "$1" "$2")
  if [ -z "$found" ]; then problems="$problems
missing: $1 ($4)"; return 1; fi
  if [ "$found" != "$3" ]; then problems="$problems
outdated: $1 (version $found, current $3; $4)"; return 1; fi
  return 0
}
# exists FILE WHAT: FILE there, else noted (and 1).
exists() {
  [ -f "$1" ] && return 0
  problems="$problems
missing: $1 ($2)"
  return 1
}
need_map() {
  ok=0
  need "$1.map" OSMMAP__ "$MAP_V" "$2" || ok=1
  exists "$1.chunks" "$2" || ok=1
  return $ok
}
need_pack() {
  ok=0
  need "$1.routing" OSMROUTE "$ROUTING_V" "$2" || ok=1
  need "$1.rcells" OSMRCMAN "$CELLS_V" "$2" || ok=1
  exists "$1.rchunks" "$2" || ok=1
  return $ok
}
# The region's files are all there and current.
present() {
  case $1 in
    luxembourg) need_map "$DATA/maps/luxembourg" luxembourg; a=$?; need_pack "$PACKS/luxembourg" luxembourg || a=1; return $a ;;
    paris) need_map "$DATA/maps/idf/paris" paris; a=$?; need_pack "$PACKS/idf" paris || a=1; return $a ;;
    regen)
      a=0  # not ok, which need_map and need_pack set
      for v in 1 2 4; do
        need_map "$DATA/regen/v$v/regen" regen || a=1
        need "$DATA/regen/v$v/regen.rcells" OSMRCMAN "$CELLS_V" regen || a=1
        exists "$DATA/regen/v$v/regen.rchunks" regen || a=1
      done
      need_pack "$PACKS/monaco" regen || a=1
      return $a ;;
    *) echo "offline_data.sh: unknown data set $1 (luxembourg, paris, regen)" >&2; exit 2 ;;
  esac
}

if [ -n "$CHECK" ]; then
  for w in $WHAT; do present "$w" || true; done
  [ -z "$problems" ] && exit 0
  echo "$problems" | sed '/^$/d'
  exit 1
fi

[ -n "${OFFLINE_DBS:-}" ] || { echo "offline_data.sh: OFFLINE_DBS (a directory of NAME.db) is not set" >&2; exit 2; }
dune build --root . --build-dir "$BUILD" ./tools/osmq.exe
(cd routing-rs && cargo build --offline --release --quiet -p cch-build 2> /dev/null || cargo build --offline --release -p cch-build)
mkdir -p "$DATA/maps/idf" "$DATA/regen/v1" "$DATA/regen/v2" "$DATA/regen/v4" "$PACKS"
TMP=$(mktemp -d "$DATA/tmp.XXXXXX")  # this run's own: the only directory it deletes
trap 'rm -rf "$TMP"' EXIT INT TERM
db() {
  [ -d "$OFFLINE_DBS/$1.db" ] || { echo "offline_data.sh: no $OFFLINE_DBS/$1.db" >&2; exit 2; }
  echo "$OFFLINE_DBS/$1.db"
}
# map DB OUT NAME [OPTIONS]: a format 3 map (tier tables in a scratch database).
map() {
  d=$1 out=$2 name=$3; shift 3
  echo "offline_data.sh: map $out/$name from $d"
  "$OSMQ" render-chunks "$d" --out "$out" --name "$name" --work "$TMP/work.db" --format-v3 "$@" > "$TMP/$name.log"
  rm -rf "$TMP/work.db"
}
# routing DB MAP PACK [CELL OPTIONS]: PACK.routing (on a copy of DB, framed as MAP), PACK.{rcells,rchunks}.
routing() {
  d=$1 m=$2 p=$3; shift 3
  echo "offline_data.sh: routing pack $p from $d"
  rm -rf "$TMP/copy.db"
  cp -RL "$d" "$TMP/copy.db"  # -L: never write through a link to the source
  "$OSMQ" routing-pack "$TMP/copy.db" --cch "$CCH" --map "$m" --out "$p.routing" > "$TMP/routing.log"
  rm -rf "$TMP/copy.db"
  "$CCH" cells "$p.routing" "$p" "$@" > /dev/null
}
for w in $WHAT; do
  problems=
  if [ -z "${OFFLINE_REBUILD:-}" ] && present "$w"; then echo "offline_data.sh: $w current"; continue; fi
  # The set's database (the assignment ends the script when it is missing).
  case $w in luxembourg) src=$(db luxembourg) ;; paris) src=$(db idf) ;; regen) src=$(db monaco) ;; esac
  case $w in
    luxembourg)
      map "$src" "$DATA/maps" luxembourg
      routing "$src" "$DATA/maps/luxembourg.map" "$PACKS/luxembourg" ;;
    paris)
      map "$src" "$DATA/maps/idf" paris
      routing "$src" "$DATA/maps/idf/paris.map" "$PACKS/idf" ;;
    regen)
      for v in 1 2 4; do
        case $v in 1) kb=16 cell=65536 ;; 2) kb=8 cell=32768 ;; 4) kb=9 cell=40960 ;; esac
        map "$src" "$TMP" regen --chunk-kb $kb
        "$OSMQ" map-index "$TMP/regen.map" --out "$DATA/regen/v$v" --page-chunks 16 > /dev/null
        mv "$TMP/regen.chunks" "$DATA/regen/v$v/regen.chunks"
        rm -f "$TMP/regen.map" "$TMP/regen.mapidx"
        [ $v = 1 ] && routing "$src" "$DATA/regen/v1/regen.map" "$PACKS/monaco" --max-bytes 65536 --cells 0
        "$CCH" cells "$PACKS/monaco.routing" "$DATA/regen/v$v/regen" --max-bytes $cell --cells 0 > /dev/null
      done
      # An update between two versions with the same files would test nothing.
      for f in regen.map regen.chunks regen.rcells regen.rchunks; do
        for v in "1 2" "1 4" "2 4"; do
          if cmp -s "$DATA/regen/v${v% *}/$f" "$DATA/regen/v${v#* }/$f"; then
            echo "offline_data.sh: $f is the same in regen v${v% *} and v${v#* }: change the sizes of chunks or cells" >&2
            exit 1
          fi
        done
      done ;;
  esac
  problems=
  present "$w" || { echo "offline_data.sh: $w still incomplete after the build:$problems" >&2; exit 1; }
done
