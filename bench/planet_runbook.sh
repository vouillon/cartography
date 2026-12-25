#!/usr/bin/env bash
# Turnkey Phase 5 Cloud Validation Runbook for osm-ng (France / Europe / Planet).
#
# Usage:
#   bench/planet_runbook.sh [OPTIONS] <INPUT.osm.pbf> <WORK_ROOT>
#
# Examples:
#   # Europe (32 GB PBF) on 32c / 128 GB NVMe box:
#   bench/planet_runbook.sh --preset europe /nvme/europe-latest.osm.pbf /nvme/run-eu
#
#   # Full Planet (90 GB PBF) with DEM slopes on 32c / 128 GB / 1.5 TB NVMe box:
#   bench/planet_runbook.sh --preset planet --dem /nvme/world.dempack \
#       /nvme/planet-latest.osm.pbf /nvme/run-planet
#
#   # Full Planet on 16c / 64 GB NVMe box (tight memory budget):
#   bench/planet_runbook.sh --preset planet --domains 16 --memory 44G \
#       /nvme/planet-latest.osm.pbf /nvme/run-planet

set -euo pipefail

PRESET="auto"
DOMAINS=""
MEMORY=""
OVERLAP="auto"
RENDER_DOMAINS=""
ROUTING_DOMAINS=""
PART_SIZE="2G"
SEA_CELL=""
BBOX=""
CELLS=""
ROUTING_GROUPS=""
NO_ROUTING=0
SKIP_BUILD=0
KEEP_WORK=0
DEM_PACKS=()

usage() {
  sed -n '2,17p' "$0" | sed 's/^# \{0,1\}//'
  cat <<'EOF'

Options:
  --preset NAME         auto | idf | france | europe | planet (default: auto)
  --domains N           Total worker domains (default: nproc)
  --memory SIZE         Total memory budget, e.g. 4G, 44G, 96G (default: ~70% RAM)
  --overlap             Overlap render-chunks and routing-pack after assemble
  --no-overlap          Run render-chunks and routing-pack sequentially
  --render-domains N    Domains for render-chunks during overlap
  --routing-domains N   Domains for routing-pack during overlap
  --part-size SIZE      Inline .chunks part size (default: 2G)
  --bbox L,B,R,T        Sea bounding box (planet preset sets -180,-85.0511,180,85.0511)
  --sea-cell UNITS      Sea grid step in 1e-7 deg (planet preset sets 5000000)
  --cells KIB           Routing cell target size in KiB (default: tool default)
  --groups SPEC         Routing profile groups (default: tool default)
  --dem FILE.dempack    Terrain pack for slopes (repeatable)
  --no-routing          Map-only run (skip routing-pack)
  --skip-build          Reuse already-built release binaries
  --keep-work           Keep intermediate work directories
  -h, --help            Show this help
EOF
}

POS=()
while [[ $# -gt 0 ]]; do
  case "$1" in
    --preset) PRESET="$2"; shift 2 ;;
    --domains) DOMAINS="$2"; shift 2 ;;
    --memory) MEMORY="$2"; shift 2 ;;
    --overlap) OVERLAP="yes"; shift ;;
    --no-overlap) OVERLAP="no"; shift ;;
    --render-domains) RENDER_DOMAINS="$2"; shift 2 ;;
    --routing-domains) ROUTING_DOMAINS="$2"; shift 2 ;;
    --part-size) PART_SIZE="$2"; shift 2 ;;
    --bbox) BBOX="$2"; shift 2 ;;
    --sea-cell) SEA_CELL="$2"; shift 2 ;;
    --cells) CELLS="$2"; shift 2 ;;
    --groups) ROUTING_GROUPS="$2"; shift 2 ;;
    --dem) DEM_PACKS+=("$2"); shift 2 ;;
    --no-routing) NO_ROUTING=1; shift ;;
    --skip-build) SKIP_BUILD=1; shift ;;
    --keep-work) KEEP_WORK=1; shift ;;
    -h|--help) usage; exit 0 ;;
    -*) echo "Unknown option: $1" >&2; usage >&2; exit 2 ;;
    *) POS+=("$1"); shift ;;
  esac
done

if [[ ${#POS[@]} -ne 2 ]]; then
  usage >&2
  exit 2
fi

PBF="${POS[0]}"
WORK_ROOT="${POS[1]}"
REPO_ROOT="$(cd "$(dirname "$0")/.." && pwd)"

if [[ ! -f "$PBF" ]]; then
  echo "ERROR: PBF not found: $PBF" >&2
  exit 1
fi

# Detect hardware defaults.
NCPU="$(nproc)"
RAM_KB="$(awk '/^MemTotal:/ {print $2}' /proc/meminfo)"
RAM_GB="$(( RAM_KB / 1024 / 1024 ))"

if [[ -z "$DOMAINS" ]]; then
  DOMAINS="$NCPU"
fi
if [[ -z "$MEMORY" ]]; then
  # ~70% of physical RAM, leaving headroom for OS page cache & Rust subprocesses.
  MEM_GB="$(( RAM_GB * 70 / 100 ))"
  if (( MEM_GB < 2 )); then MEM_GB=2; fi
  MEMORY="${MEM_GB}G"
fi

# Preset defaults.
NAME="$(basename "$PBF" .osm.pbf)"
if [[ "$PRESET" == "auto" ]]; then
  PBF_GB="$(( $(stat -c%s "$PBF") / 1024 / 1024 / 1024 ))"
  if (( PBF_GB >= 60 )); then
    PRESET="planet"
  elif (( PBF_GB >= 15 )); then
    PRESET="europe"
  elif (( PBF_GB >= 2 )); then
    PRESET="france"
  else
    PRESET="idf"
  fi
fi

if [[ "$PRESET" == "planet" ]]; then
  : "${BBOX:=-180,-85.0511,180,85.0511}"
  : "${SEA_CELL:=5000000}"
fi

mkdir -p "$WORK_ROOT"
DB_DIR="$WORK_ROOT/db"
OUT_DIR="$WORK_ROOT/out"
LOG_DIR="$WORK_ROOT/logs"
TMP_DIR="$WORK_ROOT/tmp"
mkdir -p "$OUT_DIR" "$LOG_DIR" "$TMP_DIR"
export TMPDIR="$TMP_DIR"

FREE_GB="$(( $(df -BG --output=avail "$WORK_ROOT" | tail -n1 | tr -dc '0-9') ))"
MIN_FREE_GB=10
case "$PRESET" in
  planet) MIN_FREE_GB=750 ;;
  europe) MIN_FREE_GB=250 ;;
  france) MIN_FREE_GB=30 ;;
esac

echo "=== osm-ng Phase 5 Runbook ==="
echo "Repo:       $REPO_ROOT ($(git -C "$REPO_ROOT" rev-parse --short HEAD))"
echo "Preset:     $PRESET (name=$NAME)"
echo "Input PBF:  $PBF ($(du -h "$PBF" | cut -f1))"
echo "Work root:  $WORK_ROOT (${FREE_GB} GB free)"
echo "Hardware:   ${NCPU} CPUs, ${RAM_GB} GB RAM"
echo "Config:     domains=${DOMAINS}, memory=${MEMORY}, overlap=${OVERLAP}, part-size=${PART_SIZE}"
if [[ -n "$BBOX" ]]; then echo "Sea:        bbox=${BBOX}, sea-cell=${SEA_CELL}"; fi
if (( ${#DEM_PACKS[@]} > 0 )); then echo "DEM packs:  ${DEM_PACKS[*]}"; fi

if (( FREE_GB < MIN_FREE_GB )); then
  echo "WARNING: Only ${FREE_GB} GB free on $WORK_ROOT (recommended >= ${MIN_FREE_GB} GB for $PRESET)" >&2
fi

# Step 1: Build release binaries.
if (( SKIP_BUILD == 0 )); then
  echo ""
  echo "==> Building release binaries..."
  (
    cd "$REPO_ROOT"
    cargo build --manifest-path routing-rs/Cargo.toml --release --bin cch
    if (( ${#DEM_PACKS[@]} > 0 )); then
      cargo build --manifest-path dem-rs/Cargo.toml --release --bin dem
    fi
    dune build --profile=release tools/osmq.exe
  ) 2>&1 | tee "$LOG_DIR/build.log"
fi

OSMQ="$REPO_ROOT/_build/default/tools/osmq.exe"
CCH_BIN="$REPO_ROOT/routing-rs/target/release/cch"
DEM_BIN="$REPO_ROOT/dem-rs/target/release/dem"

if [[ ! -x "$OSMQ" ]]; then
  echo "ERROR: osmq binary not found at $OSMQ" >&2
  exit 1
fi
if (( NO_ROUTING == 0 )) && [[ ! -x "$CCH_BIN" ]]; then
  echo "ERROR: cch binary not found at $CCH_BIN" >&2
  exit 1
fi

# Assemble osmq build-all arguments.
ARGS=(
  build-all "$PBF" "$DB_DIR"
  --out "$OUT_DIR"
  --name "$NAME"
  --domains "$DOMAINS"
  --memory "$MEMORY"
  --part-size "$PART_SIZE"
)
case "$OVERLAP" in
  yes) ARGS+=(--overlap) ;;
  no)  ARGS+=(--no-overlap) ;;
esac
if [[ -n "$RENDER_DOMAINS" ]]; then ARGS+=(--render-domains "$RENDER_DOMAINS"); fi
if [[ -n "$ROUTING_DOMAINS" ]]; then ARGS+=(--routing-domains "$ROUTING_DOMAINS"); fi
if [[ -n "$BBOX" ]]; then ARGS+=(--bbox "$BBOX"); fi
if [[ -n "$SEA_CELL" ]]; then ARGS+=(--sea-cell "$SEA_CELL"); fi
if [[ -n "$CELLS" ]]; then ARGS+=(--cells "$CELLS"); fi
if [[ -n "$ROUTING_GROUPS" ]]; then ARGS+=(--groups "$ROUTING_GROUPS"); fi
if (( NO_ROUTING == 1 )); then
  ARGS+=(--no-routing)
else
  ARGS+=(--cch "$CCH_BIN")
fi
if (( KEEP_WORK == 1 )); then ARGS+=(--keep-work); fi
if (( ${#DEM_PACKS[@]} > 0 )); then
  for d in "${DEM_PACKS[@]}"; do
    ARGS+=(--dem "$d")
  done
  if [[ -x "$DEM_BIN" ]]; then
    ARGS+=(--dem-tool "$DEM_BIN")
  fi
fi

# Step 2: Background disk + RSS telemetry sampler (every 5s).
TELEM="$LOG_DIR/telemetry.csv"
echo "elapsed_s,work_used_mb,total_rss_mb,load_1m" > "$TELEM"
START_TS="$(date +%s)"
(
  while true; do
    NOW="$(date +%s)"
    ELAPSED="$(( NOW - START_TS ))"
    USED_MB="$(du -sm "$WORK_ROOT" 2>/dev/null | awk '{print $1}' || echo 0)"
    RSS_KB="$(ps -eo comm,rss --no-headers | awk '$1 ~ /^(osmq|cch|dem)/ {s+=$2} END {print s+0}')"
    RSS_MB="$(( RSS_KB / 1024 ))"
    LOAD1="$(awk '{print $1}' /proc/loadavg)"
    echo "${ELAPSED},${USED_MB},${RSS_MB},${LOAD1}" >> "$TELEM"
    sleep 5
  done
) &
SAMPLER_PID=$!
cleanup() {
  kill "$SAMPLER_PID" 2>/dev/null || true
  wait "$SAMPLER_PID" 2>/dev/null || true
}
trap cleanup EXIT

# Step 3: Run full pipeline under /usr/bin/time -v.
echo ""
echo "==> Running: $OSMQ ${ARGS[*]}"
/usr/bin/time -v -o "$LOG_DIR/time.txt" \
  "$OSMQ" "${ARGS[@]}" 2>&1 | tee "$LOG_DIR/pipeline.log"

cleanup
trap - EXIT

# Step 4: Output summary, peak telemetry, and SHA-256 inventory.
echo ""
echo "=== Output Inventory ==="
ls -lh "$OUT_DIR" | tee "$LOG_DIR/outputs.txt"
sha256sum "$OUT_DIR"/* > "$LOG_DIR/sha256sums.txt"

PEAK_DISK_MB="$(awk -F, 'NR>1 && $2+0>m {m=$2+0} END {print m+0}' "$TELEM")"
PEAK_RSS_MB="$(awk -F, 'NR>1 && $3+0>m {m=$3+0} END {print m+0}' "$TELEM")"

echo ""
echo "=== Summary ==="
grep -E "Elapsed \(wall clock\)|User time|System time|Maximum resident" "$LOG_DIR/time.txt" || true
echo "Sampled peak total RSS (osmq+cch+dem): ${PEAK_RSS_MB} MB"
echo "Sampled peak disk usage ($WORK_ROOT):  ${PEAK_DISK_MB} MB"
echo "Logs & checksums saved to: $LOG_DIR"
