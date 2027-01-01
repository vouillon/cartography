#!/bin/sh
# Headless smoke test of the viewer: for each pack of web/data/ (monaco, liechtenstein)
# and each chunked map (monaco, liechtenstein, luxembourg: the chunks of the view loaded),
# loads the page in headless Chrome (software GL), waits for the first frame, and checks:
# no console or WebGL error, a non-blank canvas (pixel statistics), zero-copy section
# views (but format 3 chunks decoded by OCaml, converted by design), and that dragging
# and wheel-zooming (real input events) keep the point under the cursor in place; at
# device pixel ratio 2, that the drawing buffer doubles and follows
# a window resize; prints the HUD statistics and frame times. Also loads Monaco with the
# js_of_ocaml build (?target=js), and Monaco with routing on (drag and zoom unchanged, no
# point placed by a drag). The chunked maps' triangles are decoded by the Rust wasm
# decoder (data/tricodec.wasm), and with decoder=ocaml by the OCaml one (Monaco); the
# benchmark mode runs on Monaco (warm and cold), in both builds. Labels (M9), in both
# builds: expected texts drawn at fixed views of Luxembourg (the capital at country zoom,
# a street at street zoom), Monaco and the synthetic map of many scripts
# (web/test/scripts_map.py), none dropped. M9, second round, on Luxembourg: the labels
# of a street view are the same reached directly and after three detours (other zooms and
# places: the settled placement depends on the view only); labels centred just outside
# the view are drawn (their visible part; a regression check: the build grows label
# chunk boxes by their labels' reach for the rarer case of a chunk beyond the margin);
# one-way arrows drawn at z17.3 (at least 30, counted as shapes, at least 10 of them 8
# pixels long or more), none at z15.5;
# buildings fade in (none of their full colour at z14.02, plenty at 14.6) and the switch
# between 3D and flat ones at z17; a small label
# atlas (282 rows: each view fits, four do not) evicts shelves rather than being emptied,
# also with the label worker drawing its images (labelworker=1).
# Labels near the view (December 15, 2026: only the labels placed near the view have an
# item, made again when the view leaves their box), on Luxembourg at zoom 19, laptop and
# phone viewports: five pans of 0.3 of the view's shorter side, each leaving the box, at least
# one without a new set of label chunks, then zooms; at the last pan stop the labels
# in and around the view are those of a page opened there. LABELS_REF=DIR (a site
# directory holding the same maps, e.g. a build of the commit before) also runs the stops
# on DIR and requires the same labels (text, class, position) at every stop. Then
# web/test/inertia.mjs (flings and wheel easing through real mouse and touch events,
# on Monaco's chunked map) web/test/context.mjs (a lost WebGL context) and
# web/test/clock.mjs (the frames at the ticks of a worker) and web/test/tilted.mjs (the
# tunnels of the tilted view, and what a new location draws again), web/test/idle.mjs (no
# frame drawn for ever without a network) and web/test/fallbacks.mjs (a shader program
# refused once the map is shown, the labels drawn by the page, no 3D view).
# The pages are drawn in software GL, the same everywhere; these two on the GPU when there
# is one (OSM_NG_GL forces either for all). The pages in two browsers, three on the GPU
# (SMOKE_BROWSERS=N), when the limit of cdp.mjs allows them. NO_BUILD=1: see build.sh.
# Prints SKIP and exits 0 when no headless browser starts.
#
#   web/test/smoke.sh            (after osmq render-pack ... --out web/data/monaco.pack)
set -e
BUILD=${OSM_NG_BUILD_DIR:-_build-web}  # dune build directory (env OSM_NG_BUILD_DIR)
cd "$(dirname "$0")/../.."
[ -n "${NO_BUILD:-}" ] || dune build --root . --build-dir "$BUILD" @web/site
SITE=$BUILD/default/web
WORK=$(mktemp -d "${TMPDIR:-/tmp}/osm-ng-smoke-XXXXXX")
PORT=${PORT:-$(python3 web/test/free_port.py)}
python3 web/serve.py "$SITE" --port "$PORT" > "$WORK/http.log" 2>&1 &
SERVER=$!
REF_SERVER=
if [ -n "${LABELS_REF:-}" ]; then
  python3 web/serve.py "$LABELS_REF" --port $((PORT + 1)) > "$WORK/http-ref.log" 2>&1 &
  REF_SERVER=$!
fi
trap 'kill $SERVER $REF_SERVER 2>/dev/null; rm -rf "$WORK"' EXIT INT TERM
sleep 1
for p in $SERVER $REF_SERVER; do
  kill -0 "$p" 2> /dev/null || { echo "smoke.sh: a server did not start (port $PORT taken?)" >&2; exit 1; }
done
python3 - "$WORK" "$PORT" "$SITE" "${LABELS_REF:+$((PORT + 1))}" <<'PY'
import json, math, os, sys
work, port, site, ref_port = sys.argv[1:5]
shots = []
for name in ['monaco', 'liechtenstein']:
    if os.path.exists(f'web/data/{name}.pack'):
        shots.append({'name': name, 'query': f'pack=data/{name}.pack', 'width': 800, 'height': 600, 'bench': 5,
                      'interact': True})
for name in ['monaco', 'liechtenstein', 'luxembourg']:
    if os.path.exists(f'web/data/{name}.map'):
        shots.append({'name': f'{name}-map', 'query': f'map=data/{name}.map&routing=0', 'width': 800, 'height': 600, 'bench': 5,
                      'interact': True})
if os.path.exists(f'web/data/monaco.map'):
    shots.append({'name': 'monaco-map-js', 'query': 'map=data/monaco.map&routing=0&target=js', 'width': 800, 'height': 600})
# The decoders of the coded triangles (M6c), both builds; the benchmark mode (a short
# path, warm then cold).
bench = "__map.bench({name: 'monaco-pan', frames: 30}).then(r => [r.valid, r.frames, r.frameMs.n, r.decoder])"
cold = "__map.bench({name: 'monaco-pan', frames: 30, mode: 'cold'}).then(r => [r.mode, r.chunks > 0, r.fetchedBytes > 0])"
if os.path.exists(f'web/data/monaco.map'):
    shots.append({'name': 'monaco-decoder-wasm', 'query': 'map=data/monaco.map&routing=0', 'width': 800, 'height': 600,
                  'evals': ['__map.decoder', bench, cold]})
    shots.append({'name': 'monaco-decoder-ocaml', 'query': 'map=data/monaco.map&routing=0&decoder=ocaml', 'width': 800,
                  'height': 600, 'bench': 5, 'interact': True, 'evals': ['__map.decoder']})
    shots.append({'name': 'monaco-decoder-wasm-js', 'query': 'map=data/monaco.map&routing=0&target=js', 'width': 800,
                  'height': 600, 'evals': ['__map.decoder', bench]})
if os.path.exists(f'web/data/monaco.pack'):
    shots.append({'name': 'monaco-dpr2', 'query': 'pack=data/monaco.pack', 'width': 800, 'height': 600, 'dpr': 2,
                  'resize': [640, 480]})
    shots.append({'name': 'monaco-js', 'query': 'pack=data/monaco.pack&target=js', 'width': 800, 'height': 600, 'bench': 5})
# Labels (M9), both builds: texts drawn in the view (__map.labels()), and none dropped.
drawn = "__map.labels().filter(l => l[2] >= 0 && l[3] >= 0 && l[2] < innerWidth && l[3] < innerHeight).map(l => l[0])"
label_views = [('luxembourg', 'country', '6.13,49.78,8.6'), ('luxembourg', 'street', '6.1300,49.6110,17'),
               ('monaco', 'whole', '7.4200,43.7380,14.3'), ('scripts', 'overview', '10.024,44.982,13.6')]
for name, view, v in label_views:
    if os.path.exists(f'web/data/{name}.map'):
        for target in ['', '&target=js']:
            shots.append({'name': f'{name}-labels-{view}{"-js" if target else ""}', 'width': 800, 'height': 600,
                          'query': f'map=data/{name}.map&routing=0&view={v}{target}', 'evals': [drawn, '__map.labelStats()']})
# M9, second round (Luxembourg): placement invariance, edge labels, arrows, fades.
key = "(() => __map.labels().filter(l => l[2] > -100 && l[3] > -30 && l[2] < innerWidth + 100 && l[3] < innerHeight + 30).map(l => l[0] + '|' + l[1] + '|' + Math.round(l[2]) + '|' + Math.round(l[3])).sort())"
# Three detours (a smoke run once saw the labels of the step before reported as settled:
# __map.settled now waits until a frame has laid out what the placement shows).
def detour(views):
    steps = "".join(f"__map.setView({v}); await __map.settled(60000); " for v in views)
    return (f"(async () => {{ const k = {key}; await __map.settled(60000); const a = k(); {steps}"
            "__map.setView(6.1290, 49.6105, 16.6); await __map.settled(60000); "
            "const b = k(); return [a.length, b.length, a.filter(x => !b.includes(x)).slice(0, 5), b.filter(x => !a.includes(x)).slice(0, 5)]; })()")
detours = [['6.20, 49.65, 12.3', '6.1290, 49.6105, 15.1', '6.1350, 49.6105, 16.9'],
           ['6.1290, 49.6105, 16.85', '6.1250, 49.6080, 16.6'],
           ['6.1290, 49.6105, 14.2', '6.1300, 49.6120, 17.4', '6.1290, 49.6105, 16.4']]
zoomout = ("(async () => { await __map.settled(60000); __map.setView(6.1290, 49.6105, 14.6); "
           "await new Promise(r => requestAnimationFrame(() => requestAnimationFrame(r))); "
           "const s = __map.labelStats(); return [__map.labelOverlaps(), s.hidden, s.drawn]; })()")
edge = ("__map.labels().filter(l => (l[2] < 0 || l[2] > innerWidth || l[3] < 0 || l[3] > innerHeight) && "
        "l[2] > -80 && l[2] < innerWidth + 80 && l[3] > -12 && l[3] < innerHeight + 12).map(l => l[0])")
def colour_count(h, tol):
    return (f"(() => {{ const c = __map.readCanvas(), s = atob(c.rgba); let n = 0; "
            f"for (let i = 0; i < s.length; i += 4) if (Math.abs(s.charCodeAt(i) - {h >> 16}) <= {tol} && "
            f"Math.abs(s.charCodeAt(i + 1) - {(h >> 8) & 255}) <= {tol} && Math.abs(s.charCodeAt(i + 2) - {h & 255}) <= {tol}) n++; "
            f"return n; }})()")
# [pixels, shapes, sizes]: the pixels of a colour and their connected shapes (8-neighbours)
# of at least 3 pixels: one per arrow drawn (the arrows' antialiased cores); sizes: the
# longer side of each shape's box, in pixels, sorted.
def colour_shapes(h, tol):
    return (f"(() => {{ const c = __map.readCanvas(), s = atob(c.rgba), w = c.width, n = w * c.height, m = new Uint8Array(n); "
            f"let px = 0; for (let i = 0; i < n; i++) if (Math.abs(s.charCodeAt(4 * i) - {h >> 16}) <= {tol} && "
            f"Math.abs(s.charCodeAt(4 * i + 1) - {(h >> 8) & 255}) <= {tol} && Math.abs(s.charCodeAt(4 * i + 2) - {h & 255}) <= {tol}) {{ m[i] = 1; px++; }} "
            "let shapes = 0; const sizes = []; for (let i = 0; i < n; i++) if (m[i]) { let k = 0; const st = [i]; m[i] = 0; "
            "let x0 = w, x1 = 0, y0 = n, y1 = 0; "
            "while (st.length) { const j = st.pop(); k++; const x = j % w, y = (j - x) / w; "
            "x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, y); y1 = Math.max(y1, y); "
            "for (const d of [-w - 1, -w, -w + 1, -1, 1, w - 1, w, w + 1]) { const q = j + d, qx = q % w; "
            "if (q >= 0 && q < n && Math.abs(qx - x) <= 1 && m[q]) { m[q] = 0; st.push(q); } } } "
            "if (k >= 3) { shapes++; sizes.push(Math.max(x1 - x0, y1 - y0) + 1); } } "
            "return [px, shapes, sizes.sort((a, b) => a - b)]; })()")
if os.path.exists(f'web/data/luxembourg.map'):
    lux = 'map=data/luxembourg.map&routing=0'
    for i, d in enumerate(detours):
        shots.append({'name': f'luxembourg-m9-detour{i + 1}', 'query': f'{lux}&view=6.1290,49.6105,16.6', 'width': 800,
                      'height': 600, 'evals': [detour(d)]})
    shots.append({'name': 'luxembourg-m9-edge', 'query': f'{lux}&view=6.1300,49.6116,13', 'width': 800, 'height': 600,
                  'evals': [edge]})
    # One-way arrows: counted as shapes, not pixels. Arrows are sized from their road's
    # width (Line_program: head half height min(0.8 half width, 0.38 length)); with the
    # narrower roads of d55c831 the arrows of this view cover 267 pixels instead of 357
    # (the check was more than 300), as many of them drawn (in screenshots of the maps
    # before and after, the same 23 shapes). 38 shapes on the maps of 2026-12-16.
    # Their size (December 16, later): arrows 10 to 15 CSS pixels long with a shaft of
    # 1.6 to 2.2 (Line_program), so that the arrow's full-colour core (shaft and head)
    # is one shape about as long as the arrow where the shaft lies across pixels: at
    # least 10 shapes 8 pixels long or more (16 of 39 measured under SwiftShader; with
    # the arrows of before, 8 px long with a 1.3 px shaft whose core broke up, 1 of 38,
    # most shapes being heads of 3 to 4 pixels). With the head 1 pixel narrower than the
    # road and no arrows under 5 pixels (December 17, 2026): 17 of 42.
    for z in ['17.3', '15.5']:
        shots.append({'name': f'luxembourg-m9-arrows-{z}', 'query': f'{lux}&view=6.1290,49.6105,{z}', 'width': 800,
                      'height': 600, 'evals': [colour_shapes(0x6c70d5, 10)]})
    # A label atlas of 280 rows: four street views in turn fill it, so shelves are
    # evicted, never the whole atlas emptied, nothing dropped, the last view complete.
    # The size is the label content's: each view alone must fit with room for the
    # shelves' fragmentation, the four together not. With the house numbers, buildings
    # and land use labels of the style of 2026-12-15 (281e182) and the points of interest
    # of format 3, the views alone take 25 to 125 rows, together 300 (atlasUsed on fresh
    # pages); 112 rows (chosen for 75 and 200 before) then could not hold the last view
    # and emptied the atlas. 200 is 1.6 times the largest view (112 was 1.5 times), and
    # two thirds of the four: 160 still empties it once. With the names of points of
    # interest below their icons on up to three lines (December 17, 2026), images of
    # more heights, so more shelves: the views alone take 111 to 161 rows, together 298;
    # 200 to 264 rows empty the atlas twice, 272 to 288 evict once and never empty it:
    # 280. With priority-capped hysteresis (December 19, 2026), the four views take 273
    # rows together: 256 to 268 evict twice and never empty it: 264. On the map of
    # December 24, 2026, 294 rows: 272 to 292 evict twice and never empty it, 264 empties
    # it twice, from 296 nothing is evicted: 282.
    evict = ("(async () => { await __map.settled(60000); for (const [lon, lat] of [[6.1100, 49.6000], [6.1500, 49.6200], "
             "[6.0900, 49.6250], [6.1290, 49.6105]]) { __map.setView(lon, lat, 16.6); await __map.settled(60000); } "
             "const s = __map.labelStats(); const k = __map.labels().filter(l => l[2] > 0 && l[3] > 0 && l[2] < innerWidth && "
             "l[3] < innerHeight).map(l => l[0]); const w = __map.labelWorker ? __map.labelWorker() : null; "
             "return [s.atlasEvictions, s.atlasResets, s.dropped, k.includes('Boulevard Royal'), w ? [w.drawn, w.fallback] : null]; })()")
    shots.append({'name': 'luxembourg-m9-evict', 'query': f'{lux}&view=6.1290,49.6105,16.6&labelatlas=282&labelworker=0', 'width': 800,
                  'height': 600, 'evals': [evict]})
    # The same with the label worker (default), which draws the atlas's images (the page packs
    # and evicts): its images drawn, no fallback.
    shots.append({'name': 'luxembourg-m9-evict-worker', 'query': f'{lux}&view=6.1290,49.6105,16.6&labelatlas=282',
                  'width': 800, 'height': 600, 'evals': [evict]})
    # A zoom-out of two levels in one frame, two frames later: no two labels drawn
    # overlapping (Label_layer.set_hide). Not a regression test of the hiding: both
    # paths may show the new step within these two frames (the page's own path, its
    # steps kept, a 12 ms slice; the worker, few labels at z14.6), and then nothing is
    # hidden; labelhide=0 printed for comparison, not asserted.
    for sfx, extra in [('', '&labelworker=0'), ('-worker', ''), ('-worker-nohide', '&labelhide=0')]:
        shots.append({'name': f'luxembourg-m9-zoomout{sfx}', 'query': f'{lux}&view=6.1290,49.6105,16.6{extra}',
                      'width': 800, 'height': 600, 'evals': [zoomout]})
    # At 14.02 without the casings of the roads: their antialiased edges take that colour.
    for z, extra in [('14.02', '&casing=0'), ('14.6', '')]:
        shots.append({'name': f'luxembourg-m9-buildings-{z}', 'query': f'{lux}&view=6.1300,49.6116,{z}{extra}', 'width': 800,
                      'height': 600, 'evals': [colour_count(0xd9d0c9, 1)]})
    # The buildings with their height, then flat, then with it again, by the switch of the
    # Layers menu: [pixels changed by the switch, pixels changed once it is back].
    shots.append({'name': 'luxembourg-m9-tall', 'query': f'{lux}&view=6.1300,49.6116,17', 'width': 800, 'height': 600,
                  'evals': ["(async () => { const shot = async () => { await __map.settled(60000); "
                            "await new Promise(r => setTimeout(r, 300)); return atob(__map.readCanvas().rgba); }; "
                            "const b = document.querySelector('#toggle-buildings'); if (!b) return null; "
                            "const diff = (a, b) => { let n = 0; for (let i = 0; i < a.length; i += 4) "
                            "if (Math.abs(a.charCodeAt(i) - b.charCodeAt(i)) > 8) n++; return n; }; "
                            "const tall = await shot(); b.click(); const flat = await shot(); b.click(); "
                            "return [diff(tall, flat), diff(tall, await shot())]; })()"]})
if os.path.exists(f'web/data/monaco.routing') and os.path.exists(f'web/data/routing.wasm'):
    # Pan and zoom unchanged with routing on (a drag is not a click).
    shots.append({'name': 'monaco-routing', 'query': 'pack=data/monaco.pack&routing=data/monaco.routing', 'width': 800,
                  'height': 600, 'interact': True, 'evals': ['__map.routing', '__map.routeState().logged']})
# Labels near the view: the labels drawn in and around the view (a fifth of it on each
# side, well within the box of the items) after settling at each stop, with the sets of
# label chunks placed (labelStats().jobs: unchanged over a pan, the items were made again
# from the step shown). The pans, at zoom 19 along the view's shorter side (north on
# the laptop, east on the phone), are 0.3 of it: each leaves the box of the items (the
# view grown by a quarter on each side), and they are as short as that allows, so that
# the set of label chunks changes as rarely as it can (since the house numbers moved to
# the label set of the points of interest, 16c8d70, its small chunks changed at each of
# the three pans of 0.0012 degrees east: 35% of the laptop's width, more than the
# phone's). Five pans, then zooms out and in.
NEAR_PANS = 5
def near_stops(width, height):
    lon, lat = 6.1300, 49.6110
    deg = 0.3 * min(width, height) / 256 / 2 ** 19 * 360  # of longitude
    if height < width:
        pans = [[lon, round(lat + i * deg * math.cos(math.radians(lat)), 6), 19] for i in range(NEAR_PANS + 1)]
    else:
        pans = [[round(lon + i * deg, 6), lat, 19] for i in range(NEAR_PANS + 1)]
    return pans + [pans[-1][:2] + [18.6], [6.1310, 49.6110, 17.3], [6.1310, 49.6110, 19.4]]
near_key = ("(() => { const mx = innerWidth / 5, my = innerHeight / 5; return __map.labels().filter(l => l[2] > -mx && "
            "l[3] > -my && l[2] < innerWidth + mx && l[3] < innerHeight + my).map(l => l[0] + '|' + l[1] + '|' + "
            "Math.round(10 * l[2]) / 10 + '|' + Math.round(10 * l[3]) / 10).sort(); })")
def near_walk(stops):
    return (f"(async () => {{ const k = {near_key}; const out = []; for (const v of {json.dumps(stops)}) {{ "
            "__map.setView(...v); await __map.settled(60000); out.push([v, __map.labelStats().jobs, k()]); } return out; })()")
near_here = f"(async () => {{ await __map.settled(60000); return {near_key}(); }})()"
if os.path.exists(f'web/data/luxembourg.map'):
    for dev, w, h, dpr in [('laptop', 1280, 800, 1), ('phone', 411, 788, 2.625)]:
        stops = near_stops(w, h)
        for ref, base in [('', None)] + ([('-ref', f'http://127.0.0.1:{ref_port}/')] if ref_port else []):
            v = ','.join(map(str, stops[0]))
            shot = {'name': f'luxembourg-near-{dev}{ref}', 'query': f'map=data/luxembourg.map&routing=0&view={v}',
                    'width': w, 'height': h, 'dpr': dpr, 'evals': [near_walk(stops)]}
            if base: shot['base'] = base
            shots.append(shot)
        v = ','.join(map(str, stops[NEAR_PANS]))
        shots.append({'name': f'luxembourg-near-{dev}-direct', 'query': f'map=data/luxembourg.map&routing=0&view={v}',
                      'width': w, 'height': h, 'dpr': dpr, 'evals': [near_here]})
json.dump({'base': f'http://127.0.0.1:{port}/', 'out': work, 'tmp': work, 'timeout_ms': 120000, 'shots': shots,
           'browsers': int(os.environ.get('SMOKE_BROWSERS', '3' if os.environ.get('OSM_NG_GL') == 'gpu' else '2'))},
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
set +e
python3 - "$WORK/out.json" "$SITE" <<'PY'
import json, sys
d = json.load(open(sys.argv[1]))
site = sys.argv[2]
def chunk_format(name):
    # The chunk format of data/NAME.map: 3 from manifest version 7 (Map_manifest).
    with open(f'web/data/{name}.map', 'rb') as f:
        return 3 if int.from_bytes(f.read(12)[8:12], 'little') >= 7 else 2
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
    # The OCaml decoder (decoder=ocaml, the fallback and the oracle) converts a format 3
    # chunk to format 2 arrays (Chunk_loader): no view of the fetched bytes there.
    copies = r['name'] == 'monaco-decoder-ocaml' and chunk_format('monaco') == 3
    if r.get('zero_copy') is not True and not copies: problems.append('sections copied (zero_copy false)')
    if copies: print(f"     format 3 decoded by OCaml: zero_copy {r.get('zero_copy')} (a copy, by design; not checked)")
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
    if '-m9-' in r['name']:
        v = list(e.values())[0] if e else None
        n = r['name']
        if '-detour' in n:
            if not (isinstance(v, list) and v[0] > 0 and v[0] == v[1] and not v[2] and not v[3]):
                problems.append(f'labels differ after a detour: {v}')
            print(f'     {v[0] if v else 0} labels, the same after a detour')
        elif '-zoomout' in n:
            if not isinstance(v, list): problems.append(f'zoom-out: {v}')
            elif not n.endswith('-nohide') and v[0] != 0:
                problems.append(f'zoom-out: {v[0]} pairs of labels drawn overlapping ({v[1]} hidden, {v[2]} drawn)')
            print(f'     two levels out in one frame: [overlapping pairs, hidden, drawn] = {v}')
        elif n.endswith(('-evict', '-evict-worker')):
            if not (isinstance(v, list) and v[0] > 0 and v[1] == 0 and v[2] == 0 and v[3]):
                problems.append(f'atlas eviction: [evictions, resets, dropped, expected label drawn] = {v}')
            if n.endswith('-worker') and not (isinstance(v, list) and v[4] and v[4][0] > 0 and v[4][1] is None):
                problems.append(f'atlas eviction with the worker: [images it drew, fallback] = {v[4] if isinstance(v, list) else v}')
            print(f'     atlas of 282 rows: [evictions, resets, dropped, expected label drawn, worker] = {v}')
        elif n.endswith('-edge'):
            if not v: problems.append('no label centred just outside the view')
            print(f'     labels centred just outside the view: {v}')
        elif n.endswith('-tall'):
            if not (isinstance(v, list) and v[0] > 20000 and v[1] < 100): problems.append(f'3D buildings: [pixels changed by the switch, once back] = {v}')
            print(f'     3D buildings: [pixels changed by the switch, once back] = {v}')
        elif '-arrows-' in n:
            px, shapes, sizes = v if isinstance(v, list) else (0, 0, [])
            long = sum(1 for x in sizes if x >= 8)
            if n.endswith('arrows-17.3') and not shapes >= 30: problems.append(f'arrows: {shapes} drawn ({px} pixels of their colour)')
            if n.endswith('arrows-17.3') and not long >= 10: problems.append(f'arrows: {long} of {shapes} at least 8 pixels long (sizes {sizes})')
            if n.endswith('arrows-15.5') and (shapes > 0 or px > 30): problems.append(f'arrows at z15.5: {shapes} drawn ({px} pixels of their colour)')
            print(f'     {shapes} arrows ({long} at least 8 pixels long), {px} pixels of their colour')
        else:
            if n.endswith('buildings-14.02') and (v or 0) > 50: problems.append(f'buildings at z14.02: {v} pixels')
            if n.endswith('buildings-14.6') and not (v or 0) > 5000: problems.append(f'buildings at z14.6: {v} pixels')
            print(f'     {v} pixels of the colour')
    if '-near-' in r['name'] and not r['name'].endswith(('-direct', '-ref')):
        walk = list((r.get('evals') or {}).values())[0] or []
        res = {x['name']: x for x in d['results']}
        direct = list((res.get(r['name'] + '-direct', {}).get('evals') or {}).values())
        ref = list((res.get(r['name'] + '-ref', {}).get('evals') or {}).values())
        # The pans: the stops but the last three (zooms out and in).
        pans = len(walk) - 4
        if pans < 1 or not all(len(x[2]) > 0 for x in walk): problems.append(f'stops without labels: {[(x[0], len(x[2])) for x in walk]}')
        else:
            kept = sum(1 for i in range(1, pans + 1) if walk[i][1] == walk[i - 1][1])
            if kept == 0: problems.append(f'every pan stop placed a new set (jobs {[x[1] for x in walk]}): the items never made again')
            if not direct or direct[0] != walk[pans][2]:
                a, b = set(walk[pans][2]), set(direct[0] if direct else [])
                problems.append(f'last pan stop differs from a page opened there: {sorted(a - b)[:5]} / {sorted(b - a)[:5]}')
            if ref:
                for (v, _, la), (_, _, lb) in zip(walk, ref[0] or []):
                    if la != lb:
                        problems.append(f'{v}: labels differ from LABELS_REF: {sorted(set(la) - set(lb))[:5]} / {sorted(set(lb) - set(la))[:5]}')
            print(f"     labels in and around the view at the stops: {[len(x[2]) for x in walk]}; jobs {[x[1] for x in walk]}; {kept} of {pans} pans without a new set"
                  + (f"; the same as LABELS_REF at {len(walk)} stops" if ref and not any('LABELS_REF' in p for p in problems) else ''))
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
code=$?
# At the same time: inertia (flings, wheel easing) through real mouse and touch events, on
# Monaco; a lost context, also as on a phone, where the canvas is handed over
# ({!Frame_clock}); the frames at the ticks of a worker; the tilted view. Their lines in this order.
if [ -f "web/data/monaco.map" ]; then
  url="http://127.0.0.1:$PORT/"
  node web/test/inertia.mjs "$url" > "$WORK/inertia.txt" 2>&1 & inertia=$!
  QUERY= node web/test/context.mjs "$url" > "$WORK/context.txt" 2>&1 & context=$!
  QUERY=frameclock=worker node web/test/context.mjs "$url" > "$WORK/worker.txt" 2>&1 & worker=$!
  node web/test/clock.mjs "$url" > "$WORK/clock.txt" 2>&1 & clock=$!
  node web/test/tilted.mjs "$url" > "$WORK/tilted.txt" 2>&1 & tilted=$!
  node web/test/idle.mjs "$url" > "$WORK/idle.txt" 2>&1 & idle=$!
  node web/test/fallbacks.mjs "$url" > "$WORK/fallbacks.txt" 2>&1 & fallbacks=$!
  for test in "$inertia inertia" "$context context" "$worker worker" "$clock clock" "$tilted tilted" "$idle idle" "$fallbacks fallbacks"; do
    wait "${test% *}"
    if [ $? -eq 1 ]; then code=1; fi
    cat "$WORK/${test#* }.txt"
  done
fi
exit $code
