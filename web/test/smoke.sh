#!/bin/sh
# Headless smoke test of the viewer: for each pack of web/data/ (monaco, liechtenstein)
# and each chunked map (monaco, liechtenstein, luxembourg: the chunks of the view loaded),
# loads the page in headless Chrome (software GL), waits for the first frame, and checks:
# no console or WebGL error, a non-blank canvas (pixel statistics), zero-copy section
# views, and that dragging and wheel-zooming (real input events) keep the point under the
# cursor in place; at device pixel ratio 2, that the drawing buffer doubles and follows
# a window resize; prints the HUD statistics and frame times. Also loads Monaco with the
# js_of_ocaml build (?target=js), and Monaco with routing on (drag and zoom unchanged, no
# point placed by a drag). The chunked maps' triangles are decoded by the Rust wasm
# decoder (data/tricodec.wasm), and with decoder=ocaml by the OCaml one (Monaco); the
# benchmark mode runs on Monaco (warm and cold), in both builds. Labels (M9), in both
# builds: expected texts drawn at fixed views of Luxembourg (the capital at country zoom,
# a street at street zoom), Monaco and the synthetic map of many scripts
# (web/test/scripts_map.py), none dropped. Prints SKIP and exits 0 when no headless
# browser starts.
#
#   web/test/smoke.sh            (after osmq render-pack ... --out web/data/monaco.pack)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
dune build --build-dir "$BUILD" @web/site
SITE=$BUILD/default/web
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-smoke-XXXXXX")
PORT=${PORT:-8765}
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
trap 'kill $SERVER 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
python3 - "$WORK" "$PORT" "$SITE" <<'PY'
import json, os, sys
work, port, site = sys.argv[1:4]
shots = []
for name in ['monaco', 'liechtenstein']:
    if os.path.exists(f'{site}/data/{name}.pack'):
        shots.append({'name': name, 'query': f'pack=data/{name}.pack', 'width': 800, 'height': 600, 'bench': 5,
                      'interact': True})
for name in ['monaco', 'liechtenstein', 'luxembourg']:
    if os.path.exists(f'{site}/data/{name}.map'):
        shots.append({'name': f'{name}-map', 'query': f'map=data/{name}.map&routing=0', 'width': 800, 'height': 600, 'bench': 5,
                      'interact': True})
if os.path.exists(f'{site}/data/monaco.map'):
    shots.append({'name': 'monaco-map-js', 'query': 'map=data/monaco.map&routing=0&target=js', 'width': 800, 'height': 600})
# The decoders of the coded triangles (M6c), both builds; the benchmark mode (a short
# path, warm then cold).
bench = "__map.bench({name: 'monaco-pan', frames: 30}).then(r => [r.valid, r.frames, r.frameMs.n, r.decoder])"
cold = "__map.bench({name: 'monaco-pan', frames: 30, mode: 'cold'}).then(r => [r.mode, r.chunks > 0, r.fetchedBytes > 0])"
if os.path.exists(f'{site}/data/monaco.map'):
    shots.append({'name': 'monaco-decoder-wasm', 'query': 'map=data/monaco.map&routing=0', 'width': 800, 'height': 600,
                  'evals': ['__map.decoder', bench, cold]})
    shots.append({'name': 'monaco-decoder-ocaml', 'query': 'map=data/monaco.map&routing=0&decoder=ocaml', 'width': 800,
                  'height': 600, 'bench': 5, 'interact': True, 'evals': ['__map.decoder']})
    shots.append({'name': 'monaco-decoder-wasm-js', 'query': 'map=data/monaco.map&routing=0&target=js', 'width': 800,
                  'height': 600, 'evals': ['__map.decoder', bench]})
if os.path.exists(f'{site}/data/monaco.pack'):
    shots.append({'name': 'monaco-dpr2', 'query': 'pack=data/monaco.pack', 'width': 800, 'height': 600, 'dpr': 2,
                  'resize': [640, 480]})
    shots.append({'name': 'monaco-js', 'query': 'pack=data/monaco.pack&target=js', 'width': 800, 'height': 600, 'bench': 5})
# Labels (M9), both builds: texts drawn in the view (__map.labels()), and none dropped.
drawn = "__map.labels().filter(l => l[2] >= 0 && l[3] >= 0 && l[2] < innerWidth && l[3] < innerHeight).map(l => l[0])"
label_views = [('luxembourg', 'country', '6.13,49.78,8.6'), ('luxembourg', 'street', '6.1300,49.6110,17'),
               ('monaco', 'whole', '7.4200,43.7380,14.3'), ('scripts', 'overview', '10.024,44.982,13.6')]
for name, view, v in label_views:
    if os.path.exists(f'{site}/data/{name}.map'):
        for target in ['', '&target=js']:
            shots.append({'name': f'{name}-labels-{view}{"-js" if target else ""}', 'width': 800, 'height': 600,
                          'query': f'map=data/{name}.map&routing=0&view={v}{target}', 'evals': [drawn, '__map.labelStats()']})
if os.path.exists(f'{site}/data/monaco.routing') and os.path.exists(f'{site}/data/routing.wasm'):
    # Pan and zoom unchanged with routing on (a drag is not a click).
    shots.append({'name': 'monaco-routing', 'query': 'pack=data/monaco.pack&routing=data/monaco.routing', 'width': 800,
                  'height': 600, 'interact': True, 'evals': ['__map.routing', '__map.routeState().logged']})
json.dump({'base': f'http://127.0.0.1:{port}/', 'out': work, 'tmp': work, 'timeout_ms': 120000, 'shots': shots},
          open(f'{work}/plan.json', 'w'))
if not shots:
    print('SKIP: no pack in web/data/ (osmq render-pack DB --out web/data/monaco.pack)')
PY
[ -s "$WORK/plan.json" ] || exit 0
set +e
node web/test/shoot.mjs "$WORK/plan.json" > "$WORK/out.json"
code=$?
set -e
if [ $code -eq 2 ]; then echo "SKIP: no headless browser"; cat "$WORK/out.json"; exit 0; fi
python3 - "$WORK/out.json" <<'PY'
import json, sys
d = json.load(open(sys.argv[1]))
drawn = "__map.labels().filter(l => l[2] >= 0 && l[3] >= 0 && l[2] < innerWidth && l[3] < innerHeight).map(l => l[0])"
print('browser:', d['browser'])
failed = 0
for r in d['results']:
    problems = []
    if r['state'] != 'ready': problems.append(f"not ready: {r['state']}")
    if r['errors']: problems.append(f"console errors: {r['errors']}")
    if r.get('gl_errors'): problems.append(f"GL errors: {r['gl_errors']}")
    p = r.get('pixels') or {}
    if p.get('nonBackground', 0) < 0.02: problems.append(f"canvas nearly blank: {p}")
    if p.get('colours', 0) < 20: problems.append(f"too few colours: {p}")
    if r.get('zero_copy') is not True: problems.append('sections copied (zero_copy false)')
    i = r.get('interaction')
    if i:
        close = lambda p, q: abs(p[0] - q[0]) < 0.5 and abs(p[1] - q[1]) < 0.5
        if not close(i['after_drag'], [400, 250]): problems.append(f"drag: point at {i['after_drag']}, expected (400, 250)")
        if not close(i['after_wheel'], [400, 250]): problems.append(f"wheel: point moved to {i['after_wheel']}")
        if abs(i['zoom_after'] - i['zoom_before'] - 1) > 1e-6: problems.append(f"wheel: zoom {i['zoom_before']} -> {i['zoom_after']}")
    a = r.get('after_resize')
    if a:
        dpr = (r.get('stats') or {}).get('dpr', 1)
        if p.get('width') != 800 * dpr: problems.append(f"drawing buffer {p.get('width')} wide at dpr {dpr}")
        if a['canvas'] != [640 * dpr, 480 * dpr]: problems.append(f"after resize: drawing buffer {a['canvas']}")
        if a['frames_after'] <= a['frames_before']: problems.append('no redraw after resize')
        c = a['old_centre_now_at']
        if abs(c[0] - 320) > 0.5 or abs(c[1] - 240) > 0.5: problems.append(f"after resize: old centre at {c}")
    e = r.get('evals') or {}
    if '-decoder-' in r['name']:
        want = 'ocaml' if '-ocaml' in r['name'] else 'wasm'
        if e.get('__map.decoder') != want: problems.append(f"decoder {e.get('__map.decoder')}, expected {want}")
        for k, v in e.items():
            if k.startswith('__map.bench') and "'cold'" in k and v != ['cold', True, True]: problems.append(f'cold bench: {v}')
            elif k.startswith('__map.bench') and "'cold'" not in k and v != [True, 30, 29, want]: problems.append(f'bench: {v}')
    if '-labels-' in r['name']:
        # Expected texts drawn in the view: the capital at country zoom, a street at
        # street zoom, a town and its streets, names in several scripts.
        expected = {
            'luxembourg-labels-country': ['Luxembourg'],
            'luxembourg-labels-street': ['Boulevard Royal'],
            'monaco-labels-whole': ['Monaco', 'Monte-Carlo'],
            'scripts-labels-overview': ['Санкт-Петербург', 'القاهرة', 'תל אביב-יפו', '東京', 'मुंबई', 'Hà Nội'],
        }[r['name'].removesuffix('-js')]
        got = e.get(drawn) or []
        missing = [x for x in expected if x not in got]
        if missing: problems.append(f'labels not drawn: {missing} (drawn: {got[:20]})')
        ls = e.get('__map.labelStats()') or {}
        if ls.get('dropped', 1) != 0: problems.append(f"labels dropped: {ls}")
        print(f"     labels: {len(got)} drawn in view, {ls.get('placed')} placed of {ls.get('candidates')}, "
              f"placement {ls.get('placeMs', 0):.1f} ms, atlas {ls.get('atlasEntries')} texts")
    if r['name'] == 'monaco-routing':
        e = r.get('evals') or {}
        if e.get('__map.routing') is not True: problems.append('routing not enabled')
        if e.get('__map.routeState().logged') != 0: problems.append('the drag placed a point')
    s = r.get('stats') or {}
    print(f"{'ok  ' if not problems else 'FAIL'} {r['name']}: load {r['load_ms']} ms, z {s.get('zoom', 0):.2f}, "
          f"{s.get('drawCalls')} draw calls, {s.get('triangles')} triangles, {s.get('segments')} segments, "
          f"{p.get('nonBackground', 0):.1%} non-background, {p.get('colours')} colours, "
          f"frame {s.get('frameMs', 0):.1f} ms CPU (HUD mean), {r.get('bench_ms', 0):.0f} ms to completion (bench)")
    for pr in problems: print('     ', pr)
    failed += bool(problems)
sys.exit(1 if failed else 0)
PY
