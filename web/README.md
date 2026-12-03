# Map viewer (M6a "first pixels", M6b chunked maps) and routing (M7)

A WebGL2 viewer written in OCaml, compiled to WebAssembly with `wasm_of_ocaml`
(`main.bc.wasm.js` and `main.bc.wasm.assets/`) and, from the same sources, to JavaScript
with `js_of_ocaml` (`main.bc.js`, loaded with `?target=js`). It draws either one map
pack built by `osmq render-pack` (M6a, the whole extract in one file), or a chunked map
built by `osmq render-chunks` (M6b: a manifest, then only the chunks the view needs,
fetched by HTTP range; see "Chunked maps" below), with pan and zoom. With a routing pack built
by `osmq routing-pack`, it routes between clicked points (car, bicycle, foot) with the
Rust routing runtime (`routing-rs/cch`, compiled to `wasm32`), all from static files.

## Build a pack and open the map

From the repository root:

```sh
dune build --build-dir _build-web ./tools/osmq.exe @web/site
OSMQ=_build-web/default/tools/osmq.exe
$OSMQ load data/monaco-latest.osm.pbf /tmp/monaco.db       # base tables
$OSMQ assemble /tmp/monaco.db                              # geometry/ tables
$OSMQ render-pack /tmp/monaco.db --out web/data/monaco.pack
web/serve.sh                                               # builds, serves on port 8000
```

Then open <http://127.0.0.1:8000/?pack=data/monaco.pack>, or the chunked map:
`$OSMQ render-chunks /tmp/monaco.db --out web/data` writes `web/data/monaco.map` and
`web/data/monaco.chunks`, opened with <http://127.0.0.1:8000/?map=data/monaco.map>.
Liechtenstein the same way
(`data/liechtenstein-latest.osm.pbf`, `--out web/data/liechtenstein.pack`). `web/serve.sh`
serves `_build-web/default/web/` with `web/serve.py` (a threaded static server with
HTTP range requests; `LATENCY=MS` delays every answer), where the `site` alias gathers
`index.html`, both builds and the packs and maps of `web/data/` (rebuild with `dune
build --build-dir _build-web @web/site` after writing a new one). `PORT=8123
web/serve.sh` changes the port. The page must be served over HTTP: `file://` breaks
both the fetch and the wasm loader.

URL parameters: `pack=` (default `data/monaco.pack`) or `map=` (a chunked map's
manifest), `view=lon,lat,zoom` (default: fit the extent), `target=js` (the js_of_ocaml
build), `hud=0` (hide the overlay), `msaa=0` (no multisampling), `dpr=X` (draw at
this device pixel ratio instead of the device's, e.g. `dpr=1` on a phone). Chunked maps
also take `decoder=ocaml` (the coded triangles decoded by `Map_format.Tri_codec`
instead of the Rust decoder) or `decoder=bytes` (the same, through OCaml bytes), `tier=K`
(draw tier K at every zoom), `cache=MB` (the cache limit, default 96), `layering=0`
(ignore the bridge layers: the M6a drawing order), `labels=0` (no labels: none fetched
nor drawn), `labelatlas=ROWS` (a smaller label atlas, to test it full), and `bench=PATH` with
`benchmode=warm|cold` and `frames=N` (the benchmark mode, below).

Controls: drag to pan, wheel or pinch to zoom around the cursor, double-click to zoom
in. The overlay shows the zoom, draw calls, triangles and segments drawn, the mean CPU
time to issue a frame (last 60 frames), and the load timings.

## Chunked maps (M6b)

`osmq render-chunks DB --out DIR [--name NAME] [--chunk-kb 128] [--no-join-lines] [--chain-px 256] [--no-labels] [--label-kb 32]`
writes `NAME.map` (the manifest, `osm/render/format/map_manifest.mli`) and `NAME.chunks`
(the data file: chunks, `map_chunk.mli`, each at a multiple of 64 bytes), and the tier
tables `render/tier<k>` to the database. Format version 3 (coded triangles only, and the
labels of M9): maps built before (version 2: no labels; version 1: explicit indices,
stencil rings or coded triangles) are refused with a message saying to rebuild them.

**Lines joined end to end** (`osm/render/line_merge.mli`), before the tiers: lines,
paths, railways, waterways and coastlines split into several ways become one polyline
where two ways of the same style class, layering bucket and layer, bridge and tunnel
tags meet at a node that ends both (complete, not closed ways); at a node where three or
more such ends meet, they are paired by straightest continuation (ties by way id), so a
through road continues and a branch ends. Never across a change of class, layer,
bridge or tunnel, nor at a node in the middle of a way. The joined line is named by its
smallest way; `render/line_chains` maps every way to its line, position and direction
(`render/lines` lists them too). `--no-join-lines` keeps one feature per way.
Measured (Luxembourg; Ile-de-France): 157,703 lines become 105,209 (1,023,993 become
617,820); in tiers 1 and 2, the stroke-only classes lose 67% and 37% of their features (56%, 36%)
and 3% (tier 2) to 17% (tier 1) of their segments, as junctions are no longer kept by
the simplification; in the full tier, cut into runs (below), they lose 21% of their
features (31%) and 4% of their points (8%: a junction saves a repeated vertex and a
break point), with the same segments. The whole map: 88.79 to 85.97 MB (478.6 to 459.2
MB), -3.2% (-4.0%), 57.5 to 56.8 MB gzipped chunk by chunk (291.7 to 286.6 MB); 723 to
701 chunks (3,919 to 3,765). Drawing is the same up to antialiasing, except at the
joints of bridges (no more square ends there).

**Runs.** Whole joined lines are longer than their ways, and a chunk's box is the union
of its features' boxes, so in the full tier they stretched the boxes of the street-level
chunks and a view met more of them (Luxembourg street view: 11 chunks and 1.84 MB
instead of 8 and 1.48 MB; averaged over views around the city centres, 1 to 6% more
bytes at zoom 16.5 and 5 to 9% more at zoom 17.5). So the full tier cuts a joined line
at its ways' junctions into runs of at most 256 pixels at zoom 16 (611 Mercator metres;
a run of one way may be larger; bridges are left whole), each a feature named by its
smallest way (`--chain-px PX` changes the bound, 0 keeps whole lines); the coarse tiers
keep the whole lines, for simplification, and are unchanged by it. The runs give back
0.5 MB of the 3.3 MB that joining saves on Luxembourg (2.1 of 21.5 MB on Ile-de-France),
and street-level views fetch no more than with unjoined ways: Luxembourg street view
5 chunks, 1.11 MB, 210 draw calls (unjoined 8, 1.48 MB, 316); at 1280 x 813, 11 chunks,
1.36 MB, 397 draw calls (13, 1.60 MB, 489); Paris street view 16 chunks, 2.27 MB, 445
draw calls (17, 2.28 MB, 484). Single views depend on where chunk boundaries fall: over a
grid of views around the two city centres (zooms 14.5, 16.5 and 17.5, 800 x 600 and
1280 x 813), the runs fetch 3 to 9% fewer bytes than unjoined ways in every case, and 9
to 14% fewer than whole lines at zooms 16.5 and 17.5 (about as many at 14.5), computed
from the manifests' boxes; moving chunk boundaries alone changes such figures by up to
about 5%.

**Tiers** (`osm/render/tiers.mli`): the map is stored four times, for zooms [0, 7),
[7, 11), [11, 14) and [14, inf). A tier holds the classes whose smallest style
`min_zoom` is below its upper zoom; the last one holds everything, unchanged. Coarser
tiers are simplified (Douglas-Peucker, 0.5 pixel at the tier's upper zoom, on projected
coordinates), drop filled areas under 8 square pixels (not sea pieces) and lines under 1
pixel. Features larger than 1024 pixels (at the upper zoom; at zoom 16 for the last
tier: 2.4 km) are cut on a grid (`Spatial_geom.Clip`); outline-only areas (boundaries)
are cut as lines. Each tier is sorted by Hilbert key and cut into chunks of about
128 kB (a chunk is a contiguous run of features: a leaf of the tier's packed R-tree,
whose upper levels are in the manifest).

**Chunks**: points as float32 relative to the chunk's origin (polylines and closed rings
separated by break points, as M6a's `line_xy`), the triangles of the filled areas coded
(below, decoded to u16 indices, u32 above 65,535 points), per-feature offsets, class and
OSM id, and one range per draw group (class, layering bucket).

**Client** (`chunk_loader.mli`, `chunk_renderer.mli`, policies in
`osm/render/format/chunk_policy.mli`, shared with the native tests): the tier from the
zoom with 0.3 levels of hysteresis; the chunks of the view (plus 10% on each side) by a
walk of the manifest's tree, and those of tier 0; missing ones fetched by HTTP range,
adjacent ones coalesced (gaps up to 32 kB, up to 1 MB per request), tier 0 first then
nearest first, 6 requests at a time, aborted when none of their chunks is wanted any
more; each chunk read in place from the response and uploaded (points texture, element
buffer), then the response dropped; an LRU of uploaded chunks bounded in GPU bytes
(default 96 MB, `cache=MB`), never evicting what is wanted or drawn. Until all the
visible chunks of the tier are loaded, the nearest tier whose visible chunks are all
loaded is drawn underneath (tier 0 at worst), so frames are never blank once tier 0 is
in. Drawing goes layer by layer (the style's z-order, bridges above, see
`osm/render/layering.mli`), and within a layer chunk by chunk, each with the view
centre relative to its origin. Polygon fills are the build-time triangles (M6c chose
them over stencil-then-cover and explicit indices, measured on a Pixel 8a; both were
removed).

The HUD adds the tier (and the fallback tier drawn under it), chunks visible, loaded,
in flight and drawn, the cache, the bytes fetched and requests (aborted), the
main-thread time to read and upload a chunk, and the GPU (`WEBGL_debug_renderer_info`,
which tells a real GPU from SwiftShader).

## Labels (M9)

Place names, road names along the roads, water and park names, stored at build time in
the chunked map and placed by the client; points of interest are not labelled (no
icons this round). Each class's look (size, weight, colours, halo, spacing) is in the
manifest, from `osm/render/label_style.ml`, so the client has no style of its own.

**Build** (`osm/render/labels.mli`, with the engine; part of `osmq render-chunks`,
`--no-labels` to skip, `--label-kb 32` the size of a label chunk): places (nodes with
`place` and `name`; priority by class, population and capital), named water, park and
wood areas (at the pole of inaccessibility of their largest polygon, from the zoom where
they are about 80 by 80 pixels) and named roads, rivers and streams (motorways by `ref`),
whose ways of one class and text are joined end to end (`Line_merge`, keyed by the text,
across bridges) so that a street is one label path. Per tier, the labels whose zooms
meet the tier's, line paths simplified at a pixel of the tier's detail zoom, dropped when
shorter than their text, and cut into pieces of 1024 pixels; sorted by Hilbert key and
stored as label chunks (`osm/render/format/map_labels.mli`) after the geometry chunks
of the data file, with their own tree per tier in the manifest. Only `name` is shipped:
`name:xx` would need a choice of language at build time (one map per language) or
several texts per label (larger chunks, and the client choosing); neither is done.

**Text** (`web/text_atlas.mli`): each label's whole text is drawn by the browser's 2D
canvas (shaping, bidi, font fallback: Arabic, Hebrew, Devanagari, Thai, CJK and the
rest come out right with no font shipped) into an atlas texture, the halo in one channel
and the glyphs in another, at the device pixel ratio, and drawn 1:1 (point labels
snapped to the pixel grid; line labels warped along their path, `Label_place.ribbon`).
Chosen over a glyph atlas with SDF after a spike: per-glyph atlases lose Arabic joining
and right-to-left order, and an SDF is softer than the canvas's own antialiasing at a
constant pixel size. The atlas is 2048 x 1024 pixels (2048 x 2048 above a pixel ratio
of 1.5): 8 or 16 MB on the GPU and as much in the canvas; texts are drawn there for the
labels near the view only, and the atlas emptied when full.

**Placement** (`osm/render/format/label_place.mli`, pure, run by the client and by the
native tests): in world pixels at the current zoom, greedily by priority then OSM id, on
a 64-pixel collision grid; line labels centred along their path, repeated every few
hundred pixels on long roads, skipped where the path bends too much under the text or
is too short, upright; the same text kept apart. It runs on the main thread when the set
of label chunks of the view changes (only once they are all loaded: never mixing
tiers, independent of arrival order) and when the zoom changes (every 120 ms at most
during a zoom), never while panning: a pan only changes uniforms, so labels do not move
nor flicker. Labels fade in (200 ms) and out (150 ms). Everything is one draw call.

**Measured** (release build, headless Chrome on the laptop's Intel GPU, the benchmark
mode, warm; `labelCpuMs`, `placeMs` and the others in its result): label chunks are 3.2%
of Luxembourg's data file (2.87 MB raw, 1.87 MB gzipped chunk by chunk; 16.6 MB, 9.2
MB gzipped, of Ile-de-France's 476 MB); a street view fetches 4 to 6 label chunks (about 30 kB each).
Panning: labels cost 0.2 ms of main-thread time per frame on average (p95 0.2 to 1.1
ms; a placement when a label chunk comes into the view, 5 to 8 ms). Zooming: 0.4 to 1
ms per frame at the median (every line label laid out again each frame), placements
every 120 ms of 3 to 5 ms at the median and up to 25 to 37 ms at their worst (Paris at
a pixel ratio of 2.625: 2 frames dropped in 480; texts are rasterised 4 ms per frame at
most). First placement of a page (texts measured, placement, the first 4 ms of
rasterising): 40 to 60 ms at street level in the wasm build (8 to 25 ms for small
views), 73 to 107 ms in the js build. Panning a third of a view and back: the labels in
view are the same, at the same places, and none of those in both views appears or
disappears (Luxembourg and Paris, street and city zooms). Draw calls: one more. The getError of every frame
(1 to 5 ms of waiting for the GPU process while label images were uploaded) is now
done every 64 frames.

## Coded triangles (M6c)

`osmq render-chunks` stores the triangles of the filled areas
without indices: per feature, its boundary walk as runs of the chunk's points, and two
bits per triangle (`osm/render/format/tri_codec.mli`, ported from the connectivity part
of `~/mountains/Corine/clc_codec.ml`: a triangulation with no interior vertex is a
binary tree hanging from a boundary edge; rings are joined by cutting along one
interior edge per extra ring, which earcut's bridges are). The chunk sections
`tri_topology` and `tri_bits` hold them; the client decodes the index buffer at upload,
then draws indexed triangles. A feature the codec cannot take (a triangle repeating
a point, a directed edge in two triangles, a point inside, a boundary that is not a
disc: earcut's fallbacks on degenerate rings) keeps explicit indices inline (0 of
402,123 features of Luxembourg's full tier, 13 of 158,555 in its coarser tiers; 3 of
3.68 million in Ile-de-France's full tier); `osmq render-chunks` prints the count by
reason. Each feature is decoded again right after it is coded and compared with its
triangulation at build time.

Decoding runs on the main thread when a chunk arrives. By default it is the Rust
decoder `tricodec-rs` (`data/tricodec.wasm`, 12 kB, built by `tricodec-rs/build-wasm.sh`;
`no_std`, no dependency, no allocation: the page copies the chunk's bytes into its
input arena and reads the indices from its output arena, see
`tricodec-rs/src/ffi.rs`), loaded with the page; `decoder=ocaml` uses
`Map_format.Tri_codec` instead (also the fallback when the module does not load).
Measured (M6c) on Luxembourg's coded map at four views, release builds, headless Chrome on
this laptop (load average 2 to 4), per chunk of about 7,800 triangles: Rust 0.15 ms
(20 ns per triangle; 31 ns from the js_of_ocaml build), OCaml 0.64 ms (82 ns; 97 ns in
js_of_ocaml), against 0.1 ms to read a chunk and 0.2 to 0.3 ms to upload it: the OCaml
decoder would double or triple a chunk's main-thread cost. Both decoders give the
same indices in the same order (`cargo test` in `tricodec-rs/` with
`TRICODEC_REFERENCE_DIR` holding dumps of `test/render/dump_decoded.exe MAP OUT`, and
`node tricodec-rs/wasm-smoke.mjs web/data/tricodec.wasm DATA.chunks DUMP`).

Sizes per tier, raw and gzipped chunk by chunk, and of the stroke-only classes (lines):
`python3 web/test/sizes.py web/data/luxembourg.map DIR/luxembourg-unjoined.map` (a map
built with `--no-join-lines --name luxembourg-unjoined`).

## Benchmark mode (M6c)

`?map=data/luxembourg.map&bench=lux-pan` (or
`__map.bench('lux-pan')` / `__map.bench({ name, path: [[lon, lat, zoom], ...], frames,
mode })`, a promise) runs a scripted path (`web/bench.mli`: `lux-zoom` country to
street, `lux-pan` street level across the city centre, `lux-mid` zoom 12, the fixed
views `lux-country`, `lux-region`, `lux-city`, `lux-street`; the same for Paris,
`paris-*`, on the Ile-de-France maps; `monaco-pan`), one frame per animation frame, the
camera a function of the frame number. `benchmode=warm` (default) first walks the path
loading and drawing everything (cache limit raised to 1000 MB), then measures drawing
only (a run that had to load is marked invalid); `benchmode=cold` empties the cache and
measures with the loading. The result (frame-time percentiles from the
`requestAnimationFrame` timestamps, frames dropped against the refresh period measured
first, CPU time to issue a frame, GPU time per frame by one
`EXT_disjoint_timer_query_webgl2` query when the device has it, draw calls, per-chunk
read/decode/upload times, bytes fetched, GPU bytes cached, time to settled, canvas size,
pixel ratio, GPU, decoder, build and profile, visibility) is shown at the bottom of the
page and left in `window.__map.benchResult`.

## Release build

```sh
dune build --build-dir _build-release --profile release @web/site   # or PROFILE=release web/serve.sh
```

The release profile is what to measure: wasm_of_ocaml then runs Binaryen's
optimisations and emits one module without source maps, js_of_ocaml minifies. Sizes
(this tree, M6c): release `main.bc.wasm.assets/` 232 kB (78 kB gzipped) plus a 28 kB
loader, `main.bc.js` 187 kB (65 kB gzipped); dev 1.11 MB of wasm in 23 modules (364 kB
gzipped) plus 1.77 MB of source maps and a 75 kB loader, `main.bc.js` 3.9 MB (905 kB
gzipped). A dev build also runs slower. The benchmark result says which profile it ran
(`profile`). Building both profiles in one dune build directory rebuilds the site at
each switch: use a directory per profile.

## Measuring on a phone

What you need: the phone (Pixel 8a) with Chrome, a USB cable, `adb` on this machine
(`/usr/bin/adb`), the maps in `web/data/` (`luxembourg`; for Paris, the Ile-de-France
map `paris` in a directory of their own, e.g. `web/data/idf/`; other variants, such as
`luxembourg-unjoined` and `paris-unjoined`, in that directory too).

1. On the phone, once: Settings > About phone > tap "Build number" seven times
   (developer options); Settings > System > Developer options > "USB debugging" on.
   Also "Stay awake" (screen on while charging) helps.
2. Plug the phone in, accept the "Allow USB debugging?" prompt (tick "Always").
3. `adb devices` must list the phone as `device` (not `unauthorized`).
4. Open Chrome on the phone (any page), keep the phone unlocked, screen up, and leave
   it alone while it runs (lock the rotation: the canvas size is recorded per run).
5. Run, from the repository root:

   ```sh
   EXTRA_DATA=web/data/idf web/test/phone.sh                 # the full matrix (long: about 1.5 h)
   web/test/phone.sh --paths lux-pan,lux-zoom --reps 3       # a part of it
   CHROME=beta web/test/phone.sh ...                         # Chrome Beta instead
   ```

   It builds the release site, serves it on port 8790, makes it reachable from the
   phone as `http://127.0.0.1:8790/` (`adb reverse`), attaches to the phone's Chrome
   (`adb forward tcp:9222 localabstract:chrome_devtools_remote`), keeps the screen awake,
   and runs every variant (`--variants`: `coded`, the map with the Rust decoder,
   default; `ocaml`, the same map with `decoder=ocaml`; any other `NAME`, the map
   `<base>-NAME`, e.g. `unjoined`) on every path at the native pixel ratio and at 1, three rounds in rotating order. Before each
   run it checks that the screen is on, Chrome is in front (else the run is refused) and
   `dumpsys thermalservice` says status 0 (else it waits up to 3 minutes and flags the
   row `throttled`). Options are those of `web/test/phone.mjs` (`--variants`, `--paths`,
   `--dpr native,1`, `--modes warm,cold`, `--reps`, `--frames`, `--target js`,
   `--out DIR`); `THERMAL_MAX=1` accepts light throttling.
6. Output (printed, and in the `--out` directory, by default a new `/tmp/osm-ng-phone-*`):
   `runs.tsv` (one row per run: frame-time percentiles, dropped frames, CPU and GPU
   time per frame, draw calls, chunk decode and upload times, MB fetched, canvas,
   thermal status before and after), `runs.jsonl` (the full results) and `table.md`
   (medians over the rounds per mode, path, pixel ratio and variant; with the device,
   Android and Chrome versions). The decision rule of PLAN.md M6c reads the `p95`
   column of the pans (`lux-pan`, `paris-pan`): the best one, unless two are within
   noise (compare the rounds in `runs.tsv`), then the smaller download (`sizes.py`).
   On the phone, frame times are quantised to the display's period (`refresh_ms`): two
   variants that both keep up tie there, and the GPU column (one timer query per frame;
   per-pass queries mean nothing on Mali) separates them.

Without a phone `web/test/phone.sh` prints `SKIP` and exits 0. `DESKTOP=1
web/test/phone.sh --emulate 412x915x2.625 ...` runs the same matrix against this
machine's Chrome (launched headless on the GPU, attached the same way), with a
Pixel-sized viewport.

Manual fallback, without USB: serve on the network (`PROFILE=release BIND=0.0.0.0
web/serve.sh`; anyone on that network can then read the site: use a trusted network,
stop it afterwards), and open on the phone
`http://LAPTOP-IP:8000/?map=data/luxembourg.map&bench=lux-pan`
(`&dpr=1` for the pixel ratio 1, `&benchmode=cold` with the loading). The result appears
at the bottom of the page after about 20 seconds; read the `frame p95` and `GPU` lines,
reload for another round, and change `map=` for the other variants.

## Routing (M7)

Build the CCH tool and the runtime, then a routing pack per extract (after the steps
above; the routing graph is extracted from the base tables if needed):

```sh
(cd routing-rs && cargo build --offline --release)        # routing-rs/target/release/cch
routing-rs/build-wasm.sh                                   # web/data/routing.wasm
$OSMQ routing-pack /tmp/monaco.db --map web/data/monaco.pack --out web/data/monaco.routing
dune build --build-dir _build-web @web/site                # copies them into the site
```

Then open
<http://127.0.0.1:8000/?pack=data/monaco.pack&routing=data/monaco.routing>. Liechtenstein
the same way. `osmq routing-pack` runs `cch build` (option `--cch BINARY`, default
`$OSM_NG_CCH`, else `routing-rs/target/release/cch`, else `cch` from the `PATH`); `--map`
takes the frame (the Mercator origin) from the map pack, so that routes overlay the map
exactly; without it the frame is computed from the geometry tables as `render-pack`
does (same result). The client refuses a routing pack whose origin differs from the map's.

URL parameters: `routing=` (the routing pack; by default the file next to the map pack
with the extension `.routing`, when it exists; `routing=0` gives the plain viewer),
`wasm=` (default `data/routing.wasm`), `profile=car|bicycle|foot`,
`route=lon,lat;lon,lat` (sets both points at load).

Controls: a click sets the origin, the next the destination, later ones move the
destination; drag a marker to move it, the route follows at every pointer move; the
selector (top right) changes the profile (the points are snapped again for it), `clear`
removes the route. Drag elsewhere pans, as before; double-click still zooms (its first
click also places a point). The HUD shows the distance and the travel time, and the
times of the last snap, the last route (CCH queries, unpacking, polyline) and of each
customisation (each profile is customised when first selected).

The routing pack (`osm/render/format/route_pack.mli`, one file): the routing graph
(`OSMGRAPH`, with `edge:length_dm` and one travel-time metric per profile) and one CCH
topology (`OSMCCH`) per profile group (`osmq routing-pack --groups`, default
`car;bicycle,foot,length`: the car network alone, the bicycle and foot networks
together with the length metric) as nested files, the arc -> edge map, the edge shapes in the map's
frame (`float32`, as `line_xy`), and the snappable segments in Hilbert order. The runtime
(`routing-rs/cch/src/ffi.rs`, which documents the export table and the memory protocol)
loads it in place, builds a packed R-tree over the segments (fanout 16, a profile mask per
node), customises on demand, snaps to the nearest segment of a road open to the profile
and in the largest strongly connected component of its open arcs (so any two snapped
points have a route), and routes between mid-edge positions: up to four CCH queries
(two exits of the origin's edge, two entries of the destination's) plus the direct route
along a shared edge, then unpacks the best one and writes the polyline.

Memory: only `rt_alloc` and `rt_open` allocate in the Rust module, so only they can grow
its memory (which detaches typed-array views); everything later calls need (metrics,
query and unpacking stacks, snapping stack, path and polyline buffers) is allocated by
`rt_open`, sized from the pack. `routing.ml` makes its views (the result record as a
`Float64Array`, the polyline as a `Float32Array`, both wrapped as Bigarrays) right after
`rt_open`, and after each call compares `memory.buffer` with the views' buffer (rebuilding
them if it changed: `routeState().viewsMade` stays 1). The route overlay is uploaded
to its texture straight from the view of the wasm memory.

Main thread: routing runs synchronously in the event handlers. Measured in headless
Chrome on Liechtenstein (`web/test/route.sh`, means over 4,000 queries, minimum of 5
blocks, machine lightly loaded): a snap 3 to 4 µs, the CCH queries of a route about
20 µs, unpacking and polyline about 17 µs; so a drag reroutes far within a frame. Not
within a frame: the customisation of a profile (3 to 4 ms here, up to 20 ms measured
under heavy load; once per profile, at the first use) and `rt_open` (26 ms, 85 to 290
ms under load), which both grow with the graph. They are what will move routing to a
worker for larger regions. `Routing` is the only module touching the wasm module,
through a synchronous request (snap, route) / result (record, polyline) interface:
moving it to a worker changes `routing.ml` and its callers in `route_ui.ml`, nothing
else.

Snapping keeps to the largest strongly connected component of the arcs open to the
profile (computed by `rt_open`), so that any two snapped points are joined by a route:
on Monaco this sets aside 145 of 2136 car edges, 524 of 5625 bicycle edges and 89 of
5968 foot edges; on Liechtenstein 196 of 12647, 515 of 26029 and 207 of 26588
(`cch bench-pack` prints these counts): roads cut by the extract's boundary, and roads
usable in one direction only from the rest (such a road is never snapped to, even as
an origin).

Known limits: no turn restrictions; barriers are folded onto edges at graph extraction,
so a barrier at a junction closes all its edges for the profile; a route may make a
U-turn at a vertex next to an endpoint, never in the middle of an edge; the travel time
of a partial edge is proportional to its length; a click anywhere snaps (no distance
limit: a click in the sea snaps to the nearest open road or pier); the first click of a
double-click places a point; a route runs up to five CCH queries (two exits by two
entries, then the best one again to unpack it); no alternative routes or guidance.

## Tests

```sh
dune test --build-dir _build-web ./test/render   # pack format, style table, areas; chunked maps
web/test/smoke.sh                                # headless browser: both builds, packs and maps, labels
web/test/chunks.sh                               # chunked maps: equivalence, paths, measurements
web/test/reference.sh /tmp/monaco.db             # screenshots against the tables (pack and map)
web/test/screenshots.sh                          # regenerates web/screenshots/
web/test/route.sh                                # routing in both builds against native
SHOTS=1 web/test/route.sh                        # also writes web/screenshots/*-route*.png
MAP=pack web/test/route.sh                       # the same on the M6a packs
(cd routing-rs && cargo test --offline)          # runtime against Dijkstra, brute force
node routing-rs/cch/wasm-smoke.mjs web/data/routing.wasm web/data/monaco.routing \
  routing-rs/target/release/cch                  # the wasm module = native, under Node
                                                 # (2000 queries per metric by default)
node routing-rs/cch/wasm-cells.mjs web/data/routing.wasm PREFIX   # cell pack: T customisation in wasm,
                                                 # full against incremental
routing-rs/target/release/cch bench-pack web/data/liechtenstein.routing   # native timings
```

M6c additions:

```sh
dune test --build-dir _build-web ./test/render   # also test_codec: the triangle codec
web/test/phone.sh                                # the benchmark matrix on a phone (SKIP without one)
DESKTOP=1 web/test/phone.sh --emulate 412x915x2.625   # the same on this machine's Chrome
python3 web/test/sizes.py web/data/*.map         # bytes per tier, raw and gzipped; lines
(cd tricodec-rs && cargo test --offline)         # Rust decoder: synthetic streams, fuzz, against OCaml dumps
tricodec-rs/build-wasm.sh                        # web/data/tricodec.wasm
dune exec --build-dir _build-web ./test/render/shared_edges.exe -- DB [WORK_DB]
                                                 # boundaries shared between area features, per tier
```

`test/render/test_codec` (native): fixed cases (holes, pinches, apart components, rings
stored backwards, skipped points; refusals: a vertex inside, overlapping or repeated
vertices), QCheck polygons triangulated by `Spatial_geom.Triangulate` (stars with holes,
collinear inserts, holes touching each other and the outer ring, walks over 256 points,
garbage): coded features decode to the same triangles, same winding, same area, and
refused ones come back from their explicit indices; 3,000 mutated or truncated streams
give `Format_error` or indices within the points, never another exception.
`test_chunks` builds the maps of Monaco and Liechtenstein and checks, per draw group,
that the decoded triangles equal a triangulation computed again from the tier table's
rows (`Build.triangles`, independently of the chunk builder, mapped to the chunk's
points), that the triangles' area equals the rings' in the last tier, and that no
feature needed the round-trip fallback (`OSM_NG_TEST_DB` adds an assembled database,
e.g. Luxembourg). It also checks the lines joined end to end against the lines they
come from: every way in exactly one line, segments unchanged, every junction at an end
of exactly the two ways joined there (same class, bucket, layer, bridge, tunnel), as
many junctions as possible at each node; the runs of the full tier: the same segments
as the full tier built without joining, every way in exactly one run, each run in the
tier under its smallest way and, when of several ways, within the bound; and the joined
lines and the files identical on two domains under a 16 MB budget. `test_line_merge`:
the pairing and chaining on synthetic junctions (T, X, symmetric Y, loops, layer,
bridge, tunnel and class changes, duplicate, self-touching, closed and incomplete
ways), and the cutting into runs.
`web/test/chunks.sh` compares the Rust and OCaml decoders on Monaco and Liechtenstein
pixel for pixel (identical), and measures Luxembourg's views. `web/test/smoke.sh` loads
the maps in both builds, with both decoders, and runs the benchmark mode (warm and cold)
on Monaco.

The scripts build into `_build-web` (set `OSM_NG_BUILD_DIR` to use another dune build
directory).

`web/test/route.sh` (driver `route.mjs`): on the chunked maps (`MAP=pack`: the M6a
packs), for both builds, Monaco and Liechtenstein, in
headless Chrome on the GPU when it starts with it (else SwiftShader; `OSM_NG_GL` forces
one). For each case: selects the profile through the page's `<select>`, clicks the
origin then the destination (mouse events at the pixels of given lon/lat), and compares
the route the page logged with `cch route` (the same Rust code, native) on the exact
query points the page used: snapped edges and points, cost, length, polyline size,
statuses, all equal; then the route's colour must be under at least 90% of points
sampled along the native polyline; then drags a marker (the destination, or the
origin) through N positions (mouse events) and checks that each move rerouted, that the
map did not move, and that every route equals the native one. Changing the profile
reroutes the previous case's route, which must equal the native one too. Then 10,000 random queries (4 metrics) through `__map.routeMany` (OCaml
-> wasm, with the views): every result field and the checksums (count, sum of costs, sum
of lengths) equal the native run, the views were made once and the wasm memory did not
grow. Fails on any console or WebGL error. Also prints timings measured in the page.

`cargo test` (routing-rs, `cch-build/tests/route.rs`): through the export table, on 24
random synthetic packs (oneway and closed directions per profile, parallel edges, loops,
zero-length segments, segments in random order) and on `web/data/{monaco,liechtenstein}.routing`
(skipped with a message when absent; `OSM_NG_ROUTE_QUERIES=10000` for more queries):
snapping equals the exhaustive nearest segment (same edge, segment, point, fraction;
the exhaustive search uses the runtime's per-profile edge masks, whose component filter
is checked on its own against reachability by search on random graphs);
routes equal Dijkstra on the graph with two virtual vertices joined to the ends of the
snapped edges, for every metric; the polyline starts and ends at the snapped points,
passes through shape points only, and its length (on the ground, for Mercator) equals
the route's length within rounding; no call after `rt_open` allocates (a counting
allocator); every section of the pack is used in place (`OUT_ZERO_COPY`); malformed
packs and bad arguments give error codes.

`test/render` (native): pack round trip and corrupted files, Mercator, and on the
Monaco and Liechtenstein extracts: index bounds, batches equal to the style table, line
ranges, and area conservation: per style class, the signed and the absolute areas of the
triangles stored in the pack equal the shoelace area of the polygons' rings (absolute:
no flipped or overlapping triangle), on the same float32 coordinates. Polygons that
differ are listed; those without assembly diagnostics must have no clockwise triangle
on their integer coordinates (a few slivers flip in Liechtenstein once projected and
rounded to float32: 15 triangles, 1.5 m2 in all).

`test/render/test_chunks` (native): chunk and manifest round trips and corruption, the
client's policies (tree search against brute force, tier hysteresis, range
coalescing, LRU), and on Monaco and Liechtenstein (`OSM_NG_TEST_DB=DIR` adds an
assembled database, e.g. Luxembourg): simplified rings of at least 3 vertices, areas
changed by at most perimeter times tolerance, shattering conserving area and length up
to the cut-point rounding (outlines cut as lines), every row of every tier table in
exactly one chunk, chunk boxes containing their points, manifest hashes equal to the
chunks' BLAKE2b-128, triangle area equal to ring area, tree search equal to brute force,
and a rebuild with 2 domains and a 16 MB budget byte-identical.

`web/test/chunks.sh` (driver `chunks.mjs`, GPU when available): Monaco, the chunked
renderer (tier 3, `layering=0`) against M6a at the three reference views, whole
canvases (differences allowed on antialiased edges only), with sea and land checked at
known places; Luxembourg on a server with 40 ms of latency: a 57-step path from the
country to the street and back with a 16 MB cache (no blank frame, cache under its
limit, no error) and a fast pan that must abort requests; four views on fresh pages
(bytes, requests, time to the settled frame, GPU time by timer queries, CPU time) for
each fill path and at two canvas sizes; the two fill paths compared pixel by pixel;
tiers 1 and 2 against the full data (measured only).

Labels (M9): `test/render/test_labels.ml` (placement independent of the order of the
candidates, no overlap, priorities, upright and repeated line labels, bent and short
paths skipped; the label chunk format round trip, rejected chunks, every truncation and
2,000 corrupted chunks failing cleanly; texts and classes) and, in `test_chunks`, the
label chunks of Monaco and Liechtenstein (read and checked, in their tier and box, ids
unique per tier, no road segment twice for a name, expected places and roads in the
expected tiers, placement of real labels independent of order, byte-identical rebuild).
`web/test/smoke.sh` checks expected texts drawn (`__map.labels()`) in both builds:
Luxembourg's capital at country zoom and a street at street zoom, Monaco, and the
synthetic map of many scripts built from `web/test/scripts_map.py` (its docstring gives
the commands; `web/data/scripts.map`).

`web/test/smoke.sh` loads each pack and chunked map of `web/data/` in headless Chrome (SwiftShader
software GL), and fails on a console or WebGL error, a blank canvas, copied sections,
a drag or wheel zoom (real input events) that does not keep the point under the cursor
in place, or, at device pixel ratio 2, a drawing buffer that does not double or does not
follow a window resize. It also loads the js_of_ocaml build. It prints `SKIP` when no
headless browser starts. Pinch zoom is not tested.

`web/test/reference.sh DB` (DB: the Monaco database the pack was built from) takes
three `hud=0` screenshots of Monaco (whole, harbour, street level) and runs
`web/test/reference.py` on each: the geometry tables are read with `osmq show` (not the
pack) and projected by its own Web Mercator code; the buildings are rasterised (scanline)
and compared with the building-coloured pixels of the screenshot (precision, which roads
drawn over buildings cannot bias; it must peak with no shift among whole-pixel and
half-pixel moves, and be low against the mirrored reference); coastline pixels must lie
within 2 px of the reference polylines; `project()` must agree with the reference
projection.

`web/test/shoot.mjs PLAN.json` is the driver of both: Chrome DevTools protocol over
Node's built-in WebSocket, no dependency.

## The debug hook `window.__map`

Set once the first frame is drawn (`__map.ready === true`; `__map.failed` holds the
error otherwise):

| Member | |
| :-- | :-- |
| `project(lon, lat)` | CSS pixel `[x, y]` (from the top left) of a point, with the camera used by the shaders |
| `unproject(x, y)` | `[lon, lat]` |
| `setView(lon, lat, zoom)` | moves and draws now |
| `stats()` | zoom, draw calls, triangles, segments, mean frame time, frames drawn, buffer sizes, device pixel ratio, drawing buffer size; chunked maps: tier, chunks visible, loaded, in flight and drawn, cache and fetched bytes, requests, aborted, uploads and their time (and decoding), complete, fallback tier |
| `pixelStats()` | draws, reads the canvas back in the same task, returns the share of non-background pixels and the number of distinct colours |
| `bench(n)` | draws `n` frames, each forced to completion by reading a pixel back; mean milliseconds |
| `bench(name \| { name, path, frames, mode })` | the benchmark mode (above): a promise of the result, also left in `benchResult` |
| `chunkTimings()` | chunked map: per chunk received, `[index, bytes, triangles, read ms, decode ms, upload ms]` |
| `only("fill" \| "line" \| "none" \| "all")` | draws only some batches (profiling) |
| `errors()` | WebGL errors and failures recorded |
| `zeroCopy` | the vertex Bigarray is a view of the fetched `ArrayBuffer` (chunked map: a function, for the last chunk read) |
| `renderer` | the GPU (`WEBGL_debug_renderer_info`) |
| `readCanvas()` | draws, returns `{ width, height, rgba }` (base64, bottom row first) |
| `gpuBench(n)` | a promise of `{ ms: [...] }`: GPU time of `n` frames (`EXT_disjoint_timer_query_webgl2`), or `null` |
| `settled(timeout)` | chunked map: a promise, true once the view's chunks (label chunks included) are loaded, nothing is in flight, the labels are placed for the current zoom and no label is fading |
| `labels()` | chunked map: the labels drawn, `[text, class, x, y, line]` (CSS pixel of the text's centre, possibly outside the view) |
| `labelStats()` | chunked map: candidates, placed, drawn, dropped (atlas full), placements and their time, layouts, atlas entries, bytes, use and resets, texts rasterised and measured, and their time |
| `setLabels(b)` | chunked map: labels on or off |
| `setTier(k)`, `setCacheLimit(mb)`, `setLayering(b)`, `requestLog()`, `decoder` | chunked map: force a tier (-1: by zoom), the cache limit, layering on or off, the requests made (`[first, last, chunks, status]`), the triangle decoder (`wasm`, `ocaml`, `bytes`) |
| `classes` | style class names |
| `frameToScreen(x, y)`, `screenToFrame(x, y)` | between frame coordinates (Mercator metres from the pack's origin) and CSS pixels |
| `pixels([[x, y], ...])` | draws, returns the `[r, g, b]` under each CSS position |
| `routing`, `routingInfo` | whether routing is on; sizes and load times of the routing pack |
| `routeState()` | profile, the two points (query and snapped), the last route, timings, `viewsMade`, wasm memory size |
| `routeLog()`, `clearRouteLog()` | every route computed (21 values each: metric, query points, then the fields of a `cch route` line) |
| `setProfile(name)`, `setRoute(x0, y0, x1, y1)`, `clearRoute()` | as the controls (frame coordinates) |
| `routeMany(queries)` | runs `[[metric, x0, y0, x1, y1, max_dist], ...]` through the routing module, returns results and checksums |
| `routeTimings(queries, runs)` | mean snap, query and unpack times over the queries (each step timed as one block), customisation times (min of `runs`) |

## How it is put together

- `osm/render/format/` (`map_format`, standard library only, shared with the build
  side): the section container (`container.mli`), Web Mercator (`mercator.mli`) and the
  pack schema (`map_pack.mli`, which documents the format).
- `osm/render/` (`osm_render`, native): the style table (`style.mli`), the queries
  that build a pack (`build.mli`), the zoom tiers (`tiers.mli`), layering
  (`layering.mli`) and the chunked map (`chunk_build.mli`). The format side
  (`map_format`) also holds the chunk (`map_chunk.mli`), the manifest
  (`map_manifest.mli`) and the client's policies (`chunk_policy.mli`).
- `web/`: `gl` (WebGL2 helpers), `pack_source` (typed-array views of the fetched
  file), `camera` (view and projection), `line_program` (the stroke program),
  `overlay` (route and markers), `renderer` (M6a: programs, buffers, draw calls),
  `chunk_renderer` and `chunk_loader` (M6b), `tri_wasm` (the Rust triangle decoder) and
  `bench` (the benchmark mode, M6c), `serve.py` (static server with ranges), `hud`, `routing` (the wasm routing runtime: instantiation, export calls,
  views on its memory), `route_ui` (markers, profile, route overlay, log), `main`
  (fetch, input, animation frames only when something changed, the hook).
- `routing-rs/cch` (Rust, `no_std` + `alloc`): the routing runtime (pack reader,
  snapping, CCH customisation and queries, routes between mid-edge positions, export
  table); `routing-rs/cch-build`: the CCH build, the oracles and the `cch` tool.

Zero copy: `pack_source` gives each section as `new Float32Array(buffer, offset,
count)` (sections are 64-byte aligned), wrapped by `Typed_array.to_genarray`; under
both `wasm_of_ocaml` and `js_of_ocaml`, a Bigarray is a header around that typed array,
and `Typed_array.from_genarray` gives the same typed array back for `bufferData`.
`__map.zeroCopy` checks that the vertex section's typed array still has the fetched
buffer as its `buffer`.

Lines: `line_xy` is uploaded as an `RG32F` texture and each batch is drawn by vertex
pulling (6 vertices per segment, endpoints fetched with `texelFetch`), expanded to a
quad in device pixels and cut to a capsule in the fragment shader, so widths follow the
zoom. A first version drew one instance per segment: in headless Chrome (SwiftShader),
Monaco's lines took 9.9 s per frame that way, 0.28 s with vertex pulling.

Overlays (the route, the markers): drawn after the map's batches with the same line
program, each from its own `RG32F` points texture allocated once (the route's at the
runtime's polyline capacity) and updated with `texSubImage2D` of the rows used, from the
typed array itself. A marker is a zero-length segment (a disc). The static path is
unchanged.
