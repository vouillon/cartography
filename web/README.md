# Map viewer (M6a, "first pixels")

A WebGL2 viewer written in OCaml, compiled to WebAssembly with `wasm_of_ocaml`
(`main.bc.wasm.js` and `main.bc.wasm.assets/`) and, from the same sources, to JavaScript
with `js_of_ocaml` (`main.bc.js`, loaded with `?target=js`). It fetches one map pack
built by `osmq render-pack` and draws it, with pan and zoom.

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

Then open <http://127.0.0.1:8000/?pack=data/monaco.pack>. Liechtenstein the same way
(`data/liechtenstein-latest.osm.pbf`, `--out web/data/liechtenstein.pack`). `web/serve.sh`
serves `_build-web/default/web/`, where the `site` alias gathers `index.html`, both
builds and the packs of `web/data/` (rebuild with `dune build --build-dir _build-web
@web/site` after writing a new pack). `PORT=8123 web/serve.sh` changes the port. The
page must be served over HTTP: `file://` breaks both the fetch and the wasm loader.

URL parameters: `pack=` (default `data/monaco.pack`), `view=lon,lat,zoom` (default:
fit the extent), `target=js` (the js_of_ocaml build), `hud=0` (hide the overlay),
`msaa=0` (no multisampling).

Controls: drag to pan, wheel or pinch to zoom around the cursor, double-click to zoom
in. The overlay shows the zoom, draw calls, triangles and segments drawn, the mean CPU
time to issue a frame (last 60 frames), and the load timings.

## Tests

```sh
dune test --build-dir _build-web ./test/render   # pack format, style table, areas
web/test/smoke.sh                                # headless browser: both builds
web/test/reference.sh /tmp/monaco.db             # screenshots against the tables
web/test/screenshots.sh                          # regenerates web/screenshots/
```

`test/render` (native): pack round trip and corrupted files, Mercator, and on the
Monaco and Liechtenstein extracts: index bounds, batches equal to the style table, line
ranges, and area conservation: per style class, the signed and the absolute areas of the
triangles stored in the pack equal the shoelace area of the polygons' rings (absolute:
no flipped or overlapping triangle), on the same float32 coordinates. Polygons that
differ are listed; those without assembly diagnostics must have no clockwise triangle
on their integer coordinates (a few slivers flip in Liechtenstein once projected and
rounded to float32: 15 triangles, 1.5 m2 in all).

`web/test/smoke.sh` loads each pack of `web/data/` in headless Chrome (SwiftShader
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
| `stats()` | zoom, draw calls, triangles, segments, mean frame time, frames drawn, buffer sizes, device pixel ratio, drawing buffer size |
| `pixelStats()` | draws, reads the canvas back in the same task, returns the share of non-background pixels and the number of distinct colours |
| `bench(n)` | draws `n` frames, each forced to completion by reading a pixel back; mean milliseconds |
| `only("fill" \| "line" \| "none" \| "all")` | draws only some batches (profiling) |
| `errors()` | WebGL errors and failures recorded |
| `zeroCopy` | the vertex Bigarray is a view of the fetched `ArrayBuffer` |
| `classes` | style class names |

## How it is put together

- `osm/render/format/` (`map_format`, standard library only, shared with the build
  side): the section container (`container.mli`), Web Mercator (`mercator.mli`) and the
  pack schema (`map_pack.mli`, which documents the format).
- `osm/render/` (`osm_render`, native): the style table (`style.mli`) and the queries
  that build a pack (`build.mli`).
- `web/`: `gl` (WebGL2 helpers), `pack_source` (typed-array views of the fetched
  file), `camera` (view and projection), `renderer` (programs, buffers, draw calls),
  `hud`, `main` (fetch, input, animation frames only when something changed, the hook).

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
