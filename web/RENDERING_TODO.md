# WebGL Rendering Pipeline — Pending Work

Tracking list of remaining rendering, shader, performance, and test-coverage items for `web/`, following the December 2026 shader and rendering-pipeline reviews.

---

## 1. High-Impact / Ready to Tackle

### 1.1 Depth-buffered opaque fills + `WEBGL_multi_draw` (`gl_DrawID`)
- **Files:** `web/gl.ml`, `web/chunk_renderer.ml`, `web/README.md`
- **Why:** Dense mid-zoom views (z11–z14) issue 600–1,000+ draw calls because painter's order (`layer → chunk`) rebinds each chunk's `u_points` texture, EBO, and `u_centre` for every fill layer. All 24 flat fills in `osm/render/style.ml` are opaque (`a = 1.0`, except buildings during their `14.0..14.5` fade window).
- **Design:**
  1. Enable `attrs##.depth := Js._true` in `web/gl.ml` and clear `DEPTH_BUFFER_BIT` each frame (and between fallback-tier and current-tier passes when `passes` has length 2).
  2. Draw opaque fills **chunk-outer, front-to-back** with `BLEND` disabled, `DEPTH_TEST` enabled (`LESS`), and `depthMask(true)`. With MSAA enabled, per-sample depth testing resolves polygon boundaries without AA halos.
  3. **Fast path (`WEBGL_multi_draw`):** When the extension is present (Chrome/Edge/Firefox), store per-layer `(colour, z)` in a UBO indexed by `gl_DrawID` and collapse all opaque fill layers of a chunk into **1 `multiDrawElementsWEBGL` call per chunk** (2 when relief is active).
  4. **Fallback path (Safari / iOS WebKit):** Keep the chunk-outer loop, binding `c.texture`, `c.elements`, and `u_centre` once per chunk and iterating only the chunk's non-empty opaque fill groups.
  5. Draw translucent fills (fading buildings at `14.0 ≤ zoom < 14.5`), pattern overlays (`z + 0.5` so a pattern renders over its own fill while staying clipped behind higher-`z` opaque fills), and interleaved strokes (`z = 22..36`: waterways, piers, ferries, tunnels, aeroway outlines) back-to-front with `DEPTH_TEST` on and `depthMask(false)`.
- **Edge cases & validation:**
  - Split opaque fills around `Relief.draw` when relief is active (`landcover 10..19` before relief, `sea 5` and `z ≥ 20` after; `DEPTH_TEST` off during `Relief.draw`).
  - Benchmark on a real phone (`?bench=...`) to confirm net GPU gain vs. the 4× MSAA depth-buffer memory/clear cost (~16 bytes/px, mostly transient in mobile TBDR tile SRAM).
  - Verify pixel equivalence against the current painter's-order path.

### 1.2 Refresh local test maps to manifest v13
- **Files:** `web/data/luxembourg.{map,mapidx,chunks}`, `web/test/smoke.sh`, `web/test/chunks.sh`
- **Why:** `web/data/luxembourg.map` is from Dec 10 (manifest v6), so:
  - `chunks.sh` currently skips the `dashes`, `patterns`, and `offsets` suites (`OUTDATED MAP`, exit 3).
  - `smoke.sh` fails `luxembourg-m9-evict` and `luxembourg-m9-evict-worker` (`evictions = 0` on `labelatlas=280`, which was sized for Dec 15/17 POI/house-number density).
- **Action:** Rebuild or update `web/data/luxembourg.*` with `--format-v3` (manifest v13) so all test suites execute cleanly by default.

---

## 2. Medium-Priority Rendering & Geometry Improvements

### 2.1 Closed-ring offset stroke seam
- **Files:** `osm/render/chunk_build.ml` (or polyline builder), `web/line_program.ml`
- **Why:** Closed rings rendered with an offset stroke (e.g. `protected_area` inner bands) are currently emitted as `P_0 … P_0, break`. Because `P_0` is adjacent to a `break` point at both ends, the shader cuts both ends square instead of forming a miter join at `P_0`.
- **Approach:** Emit ghost neighbor vertices (`P_{n-1}` before `P_0`, `P_1` after `P_0`) for closed offset rings (or support a ring wrap flag/encoding) so the seam joins identically to interior vertices.

### 2.2 Per-group / empty-layer culling in `Chunk_renderer.draw`
- **Files:** `web/chunk_renderer.ml`, optionally `osm/render/format/map_chunk.ml`
- **Why:** On large views (~50+ chunks), `Chunk_renderer.draw` still loops over all visible chunks for layers that are empty across every visible chunk, and draws off-screen groups of chunks that only barely intersect the viewport margin.
- **Approach:**
  - Lightweight (no format change): track per-chunk non-empty layer bitmasks / lists when uploading, or maintain a bitmask OR across visible chunks when `passes` changes.
  - Deeper (format extension): store per-group bounding boxes to skip off-screen groups within partially visible chunks.

### 2.3 Cross-chunk batching for `Segments` (lines)
- **Files:** `web/chunk_renderer.ml`, `web/line_program.ml`
- **Why:** Even after batching opaque fills per chunk (1.1), street-zoom views (z16–z18) spend most draw calls on road/casing/inline/arrow `Segments` across chunks.
- **Approach:** Pool chunk point data into shared fixed-size `RG32F` texture atlases or a `TEXTURE_2D_ARRAY` (with per-chunk slot/origin in a UBO) so `WEBGL_multi_draw` + `gl_DrawID` can merge line draws *across* chunks as well. Higher complexity (free-list / fragmentation management); evaluate only if profiling shows `Segments` draw calls bottlenecking mobile frames after 1.1.

---

## 3. Low-Priority / Keep in Mind

- **`Relief.update` steady-state fast path** (`web/relief.ml`): Currently `Relief.update` re-runs `visible`, clears `l.wanted`, and scans `prepare_labels` on every frame even when the camera hasn't moved and `t.settled` is true (e.g. during label fades). Low cost today (typically 4–9 tiles), so only worth adding if carefully tied to tile/blend/eviction invalidation.
- **`Line_program.empty` lazy-init warning** (`web/line_program.ml`): `empty` (`1×1` `RG32F` placeholder on `TEXTURE1`) is allocated with `texStorage2D` without uploading initial zeros; harmless since `u_dist` is only sampled when `u_mode == 2` (which binds real distances), but uploading `[0., 0.]` once at creation guarantees no browser lazy-clear warning if ever bound unexpectedly.
- **Sea vs. landcover layering with relief** (`web/chunk_renderer.ml:760`): `sea` (`z = 5`) is intentionally drawn after `Relief.draw` alongside `water` (`z = 20`) so hillshading doesn't darken the sea. Revisit only if coastal landcover overlaps `sea` polygons.
- **Viewer style & Outdoor theme roadmap:** Tracked separately in `OSM Map Style — Remaining Improvements.md` (road `ref` shields, offset text, multi-line wrapping, uppercase/tracking, icon-only POI fallback, 2D road-label dedup, Outdoor/Cycling themes).

---

## Recently Completed (Reference)

- `d9c31a8` — Highp label UV, butt-cap segment indexing, subpixel stroke AA, arrow vertex precomputation, power-of-two vertex pulling, uniform caching, text-atlas gutter clearing, deferred shader compile checks.
- `0541276` — High-zoom arrow shaft scaling from clamped arrow length.
- `df8bcbd` — Geometric bridge butt-cap cut (fixing dark AA seam) and miter-bisector clipping of protruding interior join caps (`way/9278124`).
- `859eab0` — `offset_join` outer miter clamping, merged neighbor `texelFetch`, offset collapsed-segment culling & bisector clip, device-pixel dash AA, `relief.ml` `u_gaps` init + `inkMask` guard + flat-terrain/fade early-outs + per-vertex `cosh` + `MAX_ARRAY_TEXTURE_LAYERS` clamp, `label_layer.ml` `std140` UBO palette (`max_classes = 512`), `chunk_renderer.ml` pattern stagger & `p_step1` zeroing.
- `f1cc3e3` — Stop idle/waiting `rAF` spinning (`Label_layer` / `Label_remote` 500 ms watchdog), `Text_atlas.send` flush after `contour_gaps`, `1×1` backing canvas when remote drawer is active, `Chunk_loader` `(camera, dirty)` fast-path + generation-stamped `wanted` + `O(1)` 5-bucket queue, `Line_program.draw` uniform caching, `dash_scratch` reuse, `TypedArray.fill` for relief mask, `ResizeObserver`-gated layout reads, throttled/skippable HUD, `webglcontextlost`/`restored` handling, `drawingBufferWidth/Height` viewports.
- `63d4eff` — `Relief.contours` tile-keyed pan cache, guarded `Chunk_loader` stale timers, `Line_program` `TEXTURE1` dirty tracking, precomputed `Chunk_renderer` layer runs, default `chunkbudget` 16 → 8 ms.
- `labelworker=1` default — Promoted `labelworker=1` to default for chunked maps (`labelworker=0` escape hatch, automatic fallback preserved); guarded `Label_remote.schedule_watch` and speculative `"images"` offers against triggering idle redraws.
