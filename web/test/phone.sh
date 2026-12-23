#!/bin/sh
# The benchmark matrix (M6c) on a phone over USB, driver phone.mjs; see
# web/README.md "Measuring on a phone". Prints SKIP and exits 0 when no phone is
# attached (`adb devices` lists none).
#
#   web/test/phone.sh [phone.mjs options]       e.g. --paths lux-pan,lux-zoom --reps 3
#
# Steps: builds the site in the release profile (OSM_NG_RELEASE_BUILD_DIR, default
# _build-release) and copies it to a temporary directory (the maps of web/data/ and of
# EXTRA_DATA, a directory of more maps, linked into it, its subdirectories as they are); serves it on PORT (8790);
# `adb reverse tcp:PORT tcp:PORT` (the phone reaches the server at 127.0.0.1:PORT);
# `adb forward tcp:CDP_PORT localabstract:chrome_devtools_remote` (CDP_PORT 9222; with
# CHROME=beta, Chrome Beta's socket chrome_devtools_remote_<pid>); collapses the status
# bar; keeps the screen awake (a wake key event every 8 s); runs phone.mjs --adb, which
# checks before each run that the screen is on, Chrome in front and the thermal status
# at most THERMAL_MAX (0). Removes the forward and reverse and stops everything at exit.
#
# DESKTOP=1: no phone; launches this machine's Chrome (CHROME_BIN, default the first of
# google-chrome, chromium) headless on the GPU with --remote-debugging-port=CDP_PORT and
# attaches to it the same way (the validation of the harness without a phone; pass
# --emulate 412x915x2.625 for a phone-sized viewport). ADB=program replaces adb (tests).
set -e
cd "$(dirname "$0")/../.."
ADB=${ADB:-adb}
PORT=${PORT:-8790}
CDP_PORT=${CDP_PORT:-9222}
BUILD=${OSM_NG_RELEASE_BUILD_DIR:-_build-release}

if [ -z "$DESKTOP" ]; then
  if ! command -v "$ADB" > /dev/null 2>&1; then echo "SKIP: $ADB not found (install Android platform tools)"; exit 0; fi
  devices=$("$ADB" devices | awk 'NR > 1 && $2 == "device"' | wc -l)
  if [ "$devices" -eq 0 ]; then
    echo "SKIP: no phone: 'adb devices' lists none (enable USB debugging, plug the phone in, accept the prompt on it)"
    exit 0
  fi
  if [ "$devices" -gt 1 ] && [ -z "$ANDROID_SERIAL" ]; then echo "several devices: set ANDROID_SERIAL"; exit 1; fi
fi

WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-phone-XXXXXX")
SITE=$WORK/site
PIDS=""
cleanup() {
  for p in $PIDS; do kill "$p" 2> /dev/null || true; done
  [ -n "$DESKTOP" ] && sleep 2
  if [ -z "$DESKTOP" ]; then
    "$ADB" forward --remove "tcp:$CDP_PORT" 2> /dev/null || true
    "$ADB" reverse --remove "tcp:$PORT" 2> /dev/null || true
  fi
  rm -rf "$WORK"
}
trap cleanup EXIT INT TERM

echo "building the site (release profile, $BUILD)"
dune build --root . --build-dir "$BUILD" --profile release @web/site
mkdir -p "$SITE/data"
cp -rL "$BUILD/default/web/index.html" "$BUILD/default/web/main.bc.js" "$BUILD/default/web/main.bc.wasm.js" \
  "$BUILD/default/web/main.bc.wasm.assets" "$SITE/"
# The label worker (labelworker=1; without it the page places the labels itself) and the
# relief's worker (dem=).
cp -rL "$BUILD/default/web/label_worker.bc.js" "$BUILD/default/web/label_worker.bc.wasm.js" \
  "$BUILD/default/web/label_worker.bc.wasm.assets" "$BUILD/default/web/dem_worker.js" "$SITE/"
# The worker of the updates of downloaded regions.
cp -rL "$BUILD/default/web/patch_worker.bc.js" "$BUILD/default/web/patch_worker.bc.wasm.js" \
  "$BUILD/default/web/patch_worker.bc.wasm.assets" "$SITE/"
# M8: the offline store's worker and the service worker (without them the page waits
# for a store that never starts).
cp -L "$BUILD/default/web/sw.js" "$BUILD/default/web/store_worker.js" "$BUILD/default/web/store_hash.js" "$BUILD/default/web/decode_worker.js" "$SITE/"
for f in web/data/* ${EXTRA_DATA:+"$EXTRA_DATA"/*.map "$EXTRA_DATA"/*.chunks "$EXTRA_DATA"/*.mapidx}; do
  [ -f "$f" ] && ln -sf "$(realpath "$f")" "$SITE/data/"
done
# The subdirectories of EXTRA_DATA, linked whole: the maps of a variant `DIR/` (phone.mjs).
for d in ${EXTRA_DATA:+"$EXTRA_DATA"/*/}; do
  [ -d "$d" ] && ln -sfn "$(realpath "$d")" "$SITE/data/$(basename "$d")"
done
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
PIDS="$PIDS $!"

if [ -n "$DESKTOP" ]; then
  BIN=${CHROME_BIN:-$(command -v google-chrome || command -v chromium || true)}
  [ -n "$BIN" ] || { echo "SKIP: no Chrome to launch"; exit 0; }
  "$BIN" --headless=new --no-first-run --no-sandbox --disable-gpu-sandbox --enable-gpu --ignore-gpu-blocklist \
    --use-angle="${ANGLE:-gl-egl}" --hide-scrollbars --window-size=1280,900 --remote-debugging-port="$CDP_PORT" \
    --user-data-dir="$WORK/profile" about:blank > "$WORK/chrome.log" 2>&1 &
  PIDS="$PIDS $!"
  sleep 2
  node web/test/phone.mjs --cdp "$CDP_PORT" --base "http://127.0.0.1:$PORT/" "$@"
else
  socks=$("$ADB" shell cat /proc/net/unix | grep -o '@chrome_devtools_remote[_0-9]*' | tr -d '@' | sort -u)
  if [ "$CHROME" = beta ]; then
    pid=$("$ADB" shell pidof com.chrome.beta | tr -d '\r' | awk '{print $1}')
    sock=$(echo "$socks" | grep -x "chrome_devtools_remote_$pid" || true)
  else
    sock=$(echo "$socks" | grep -x chrome_devtools_remote || true)
  fi
  [ -n "$sock" ] || { echo "no Chrome DevTools socket on the phone: open Chrome on it (CHROME=beta for Chrome Beta)"; exit 1; }
  echo "phone: $("$ADB" shell getprop ro.product.model | tr -d '\r'), Android $("$ADB" shell getprop ro.build.version.release | tr -d '\r'); socket $sock"
  "$ADB" reverse "tcp:$PORT" "tcp:$PORT" > /dev/null
  "$ADB" forward "tcp:$CDP_PORT" "localabstract:$sock" > /dev/null
  "$ADB" shell cmd statusbar collapse > /dev/null 2>&1 || true
  ( while true; do "$ADB" shell input keyevent KEYCODE_WAKEUP > /dev/null 2>&1; sleep 8; done ) &
  PIDS="$PIDS $!"
  ADB="$ADB" node web/test/phone.mjs --cdp "$CDP_PORT" --base "http://127.0.0.1:$PORT/" --adb --thermal-max "${THERMAL_MAX:-0}" "$@"
fi
