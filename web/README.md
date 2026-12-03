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
build), `hud=0` (hide the overlay), `msaa=0` (no multisampling). Chunked maps also take
`fill=triangles|stencil` (the fill path, when the map has both), `tier=K` (draw tier K
at every zoom), `cache=MB` (the cache limit, default 96), `layering=0` (ignore the
bridge layers: the M6a drawing order).

Controls: drag to pan, wheel or pinch to zoom around the cursor, double-click to zoom
in. The overlay shows the zoom, draw calls, triangles and segments drawn, the mean CPU
time to issue a frame (last 60 frames), and the load timings.

## Chunked maps (M6b)

`osmq render-chunks DB --out DIR [--name NAME] [--chunk-kb 128] [--fill triangles|stencil|both]`
writes `NAME.map` (the manifest, `osm/render/format/map_manifest.mli`) and `NAME.chunks`
(the data file: chunks, `map_chunk.mli`, each at a multiple of 64 bytes), and the tier
tables `render/tier<k>` to the database.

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

**Chunks** need no decoding: points as float32 relative to the chunk's origin (polylines
and closed rings separated by break points, as M6a's `line_xy`), triangle indices (u16,
u32 above 65,535 points) and/or rings (first point, count: stencil fills), per-feature
offsets, class and OSM id, and one range per draw group (class, layering bucket).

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
centre relative to its origin. Polygon fills: build-time triangles (default), or
stencil-then-cover with `fill=stencil` (fans from an element buffer built at upload)
or `fill=stencil-multi` (`WEBGL_multi_draw`), on a map built with `--fill stencil` or
`both`.

The HUD adds the tier (and the fallback tier drawn under it), chunks visible, loaded,
in flight and drawn, the cache, the bytes fetched and requests (aborted), the
main-thread time to read and upload a chunk, and the GPU (`WEBGL_debug_renderer_info`,
which tells a real GPU from SwiftShader).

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
(`OSMGRAPH`, with `edge:length_dm` and one travel-time metric per profile) and its CCH
topology (`OSMCCH`) as nested files, the arc -> edge map, the edge shapes in the map's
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
web/test/smoke.sh                                # headless browser: both builds, packs and maps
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
routing-rs/target/release/cch bench-pack web/data/liechtenstein.routing   # native timings
```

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
| `stats()` | zoom, draw calls, triangles, segments, mean frame time, frames drawn, buffer sizes, device pixel ratio, drawing buffer size; chunked maps: tier, chunks visible, loaded, in flight and drawn, cache and fetched bytes, requests, aborted, uploads and their time, complete, fallback tier |
| `pixelStats()` | draws, reads the canvas back in the same task, returns the share of non-background pixels and the number of distinct colours |
| `bench(n)` | draws `n` frames, each forced to completion by reading a pixel back; mean milliseconds |
| `only("fill" \| "line" \| "none" \| "all")` | draws only some batches (profiling) |
| `errors()` | WebGL errors and failures recorded |
| `zeroCopy` | the vertex Bigarray is a view of the fetched `ArrayBuffer` (chunked map: a function, for the last chunk read) |
| `renderer` | the GPU (`WEBGL_debug_renderer_info`) |
| `readCanvas()` | draws, returns `{ width, height, rgba }` (base64, bottom row first) |
| `gpuBench(n)` | a promise of `{ ms: [...] }`: GPU time of `n` frames (`EXT_disjoint_timer_query_webgl2`), or `null` |
| `settled(timeout)` | chunked map: a promise, true once the view's chunks are loaded and nothing is in flight |
| `setTier(k)`, `setCacheLimit(mb)`, `setLayering(b)`, `requestLog()`, `fill`, `multiDraw` | chunked map: force a tier (-1: by zoom), the cache limit, layering on or off, the requests made (`[first, last, chunks, status]`), the fill path |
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
  `chunk_renderer` and `chunk_loader` (M6b), `serve.py` (static server with ranges), `hud`, `routing` (the wasm routing runtime: instantiation, export calls,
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
