# WebGL Rendering Pipeline — Pending Work

Tracking list of remaining rendering, shader, performance, and test-coverage items for `web/`, following the December 2026 shader and rendering-pipeline reviews.

---

## 1. Medium-Priority Rendering & Geometry Improvements

### 1.1 Cross-chunk batching for `Segments` (lines)
- **Files:** `web/chunk_renderer.ml`, `web/line_program.ml`
- **Why:** Even with per-chunk opaque fill batching in place, street-zoom views (z16–z18) spend most draw calls on road/casing/inline/arrow `Segments` across chunks.
- **Approach:** Pool chunk point data into shared fixed-size `RG32F` texture atlases or a `TEXTURE_2D_ARRAY` (with per-chunk slot/origin in a UBO) so `WEBGL_multi_draw` + `gl_DrawID` can merge line draws *across* chunks as well. Higher complexity (free-list / fragmentation management); evaluate only if profiling shows `Segments` draw calls bottlenecking mobile frames.

---

## 2. Low-Priority / Keep in Mind

- **Sea vs. landcover layering with relief** (`web/chunk_renderer.ml`): `sea` (`z = 5`) is intentionally drawn after `Relief.draw` alongside `water` (`z = 20`) so hillshading doesn't darken the sea. Revisit only if coastal landcover overlaps `sea` polygons.
- **Viewer style & Outdoor theme roadmap:** Tracked separately in `OSM Map Style — Remaining Improvements.md` (road `ref` shields, offset text, multi-line wrapping, uppercase/tracking, icon-only POI fallback, 2D road-label dedup, Outdoor/Cycling themes).

---

## Recently Completed (Reference)

- `d9c31a8` — Highp label UV, butt-cap segment indexing, subpixel stroke AA, arrow vertex precomputation, power-of-two vertex pulling, uniform caching, text-atlas gutter clearing, deferred shader compile checks.
- `0541276` — High-zoom arrow shaft scaling from clamped arrow length.
- `df8bcbd` — Geometric bridge butt-cap cut (fixing dark AA seam) and miter-bisector clipping of protruding interior join caps (`way/9278124`).
- `859eab0` — `offset_join` outer miter clamping, merged neighbor `texelFetch`, offset collapsed-segment culling & bisector clip, device-pixel dash AA, `relief.ml` `u_gaps` init + `inkMask` guard + flat-terrain/fade early-outs + per-vertex `cosh` + `MAX_ARRAY_TEXTURE_LAYERS` clamp, `label_layer.ml` `std140` UBO palette (`max_classes = 512`), `chunk_renderer.ml` pattern stagger & `p_step1` zeroing.
- `f1cc3e3` — Stop idle/waiting `rAF` spinning (`Label_layer` / `Label_remote` 500 ms watchdog), `Text_atlas.send` flush after `contour_gaps`, `1×1` backing canvas when remote drawer is active, `Chunk_loader` `(camera, dirty)` fast-path + generation-stamped `wanted` + `O(1)` 5-bucket queue, `Line_program.draw` uniform caching, `dash_scratch` reuse, `TypedArray.fill` for relief mask, `ResizeObserver`-gated layout reads, throttled/skippable HUD, `webglcontextlost`/`restored` handling, `drawingBufferWidth/Height` viewports.
- `63d4eff` — `Relief.contours` tile-keyed pan cache, guarded `Chunk_loader` stale timers, `Line_program` `TEXTURE1` dirty tracking, precomputed `Chunk_renderer` layer runs, default `chunkbudget` 16 → 8 ms.
- `1c0ce0a` — Promoted `labelworker=1` to default for chunked maps (`labelworker=0` escape hatch, automatic fallback preserved); guarded `Label_remote.schedule_watch` and speculative `"images"` offers against triggering idle redraws.
- `4c74507` — Depth-buffered front-to-back opaque fill pass with `WEBGL_multi_draw` (`gl_DrawID`) fast path and chunk-outer fallback (`?depth=0`, `?multidraw=0`), depth-tested translucent fills/patterns/strokes (`Line_program` `u_depth`); pixel-identical (`0` differing pixels across v6/v13 Paris, Luxembourg, and Liechtenstein+relief), −13–49% draw calls, and −6–10% GPU time on Pixel 8a (`paris-mid`, `paris-city`).
- `9a71ff8` — Refreshed local `web/data/luxembourg.*` to manifest v13 (all suites in `chunks.sh` and `smoke.sh` now exit `0`); added per-chunk run-presence bitmasks (`layered_mask` / `flat_mask` ORed into `pass_mask`), upload-time tight `Segments` group bounding-box culling, and a zero-alloc single-layer `Segments` fast path in `Chunk_renderer` (−14–48% additional draw calls and −22% GPU time on Pixel 8a `paris-street`, pushing `paris-mid` to `8.11 ms`).
- `1f50db0` — Dedicated `solid` stroke shader in `Line_program` (no `discard` so Mali Early-Z / FPK stay enabled, `mediump` FP16 distance/alpha, 3 varying floats, 2 `texelFetch`es, no `u_last`) + VS screen-space segment culling with dense `drawArrays` (4-vertex `drawElementsInstanced` was benchmarked on Intel Xe and Pixel 8a Mali G715 and rejected due to underfilled SIMD vertex lanes). Pushed Pixel 8a `paris-mid` to `7.85 / 9.96 ms`, `paris-city` p95 to `7.77 ms`, `paris-street` to `3.39 ms`, `paris-pan` to `2.99 ms`, `lux-city` to `4.10 ms`.
- `closed-ring offset seam + bind cache + triangle bbox culling + high-DPR msaa=0` — Zero-format-change closed-ring offset seam fix (`Line_program` `~wrapped` / `u_butt == 2` + compact per-chunk `offset_tex` packing `[P_prev, P_0 .. P_0, P_next]` for closed offset rings while reusing `c.distances` via `dist_shift`); cached `bound_points` and `bound_dist` in `Line_program` (plus zero-initialized `empty`); fixed `groups_by_key` to skip `Map_pack.is_break` (`1e30`) points and added per-group bbox culling to `Pattern`, translucent, and opaque `Triangles` draws; defaulted `msaa=false` when effective `dpr >= 2.5` (`?msaa=1`/`?msaa=0` override). Pixel 8a (native DPR 2.625, 0 GL errors): `paris-mid` GPU `7.85/9.96 → 6.36/7.92 ms` (CPU p95 `4.65 → 3.60 ms`, draws `1284 → 1103`), `paris-city` GPU `6.54/7.77 → 5.05/6.62 ms` (draws `765 → 675`), `paris-street` GPU `3.39/4.25 → 2.34/3.32 ms` (draws `381 → 256`), `paris-pan` GPU `2.99/4.25 → 2.15/3.36 ms` (draws `245 → 152`), `lux-city` GPU `4.10/5.89 → 3.33/4.46 ms` (draws `470 → 394`).
- `a528bd4` — Chunk loading, OPFS store, paging, and label fetching review fixes (`Chunk_loader`, `Map_pages`, `Store`, `Label_layer`).
- `d417d60` / `0ba6252` / `50ea3d8` — `tricodec` ABI v4 renderer-ready v3 decode (bboxes, dashes, offset rings, row padding), SIMD128 v3 vertex unpacking, off-main-thread chunk decode worker, and direct `store_worker` → `decode_worker` `MessagePort` transfer with packed buffers.
- `1b0f9f0` — Labels pipeline review fixes (`Label_layer`, `Label_remote`, `Label_worker`, `Text_atlas`): memory leaks, worker/layout bottlenecks, and lifecycle guards.
- `4836561` — Relief / DEM review fixes (`Dem_source`, `dem_worker.js`, `Relief`): worker recovery, failure backoff, bounds checks, and steady-state path.
- `de356dc` — Offline store & service worker review fixes (`Store`, `store_worker.js`, `store_hash.js`, `Offline`, `sw.js`).
- `2c96239` / `58c3004` — Slab-backed OPFS storage (`index.json` v2, kept-open `SyncAccessHandle` + secondary-tab `getFile().slice()` fallback), prestarted decode worker pool (`WebAssembly.Module` sharing + `packBuf` recycling), and parallel startup manifest fetches + OPFS handle opens.
- `100a464` — Viewer shell, camera, motion, inertia, and HUD review fixes (`main.ml`, `Camera`, `Motion`, `Inertia`, `Hud`, `Label_remote`).
- `d8c9eb0` — Routing & Overlays review fixes (`Routing`, `Route_ui`, `Overlay`, `main.ml`): `c.pending` cleanup, float-checked slicing, dependency retry ordering, JS `Error` rejections, `TEXTURE0` binding + stall removal, and async redraw wiring.
