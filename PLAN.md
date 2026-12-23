# Implementation plan: columnar engine, OSM pipeline, offline web map

Companion to `Columnar OSM Database & Offline Web Mapping Architecture.md` (the "design note").
This plan says what to build, in what order, how each step is checked, and where it departs from the design note.

## Status (2026-12-02)

| Milestone | State |
| :-- | :-- |
| M0 skeleton | Done |
| M1 engine core, storage, `Db.materialize` | Done, in memory only. Window operator, `Q.limit` and projection pushdown were added with M7. |
| M2 PBF to base tables | Done. Exit check matches osmium on Monaco and Liechtenstein. |
| Geometry library (`spatial/geom`) | Done ahead of M3: ring assembly, predicates, triangulation, clipping, polylabel. |
| M3 geometry assembly through the engine | Done: points, lines, polygons and coastlines tables, validated against GDAL and osmium. Pending: sea polygons, super-relations. |
| M7 routing | Done: graph extraction, CCH in Rust, routing pack, snapping, and routing in the browser (click, drag, three profiles) through the Rust wasm module. Browser results equal native ones. Missing: turn restrictions, worker. |
| M5 spatial index | Done: packed Hilbert R-tree, size tiers, bbox, nearest and point-in-polygon queries equal to brute force. Finding: query cost is row-group decoding, so spatially queried tables need small row groups or leaf-aligned decode units (M6b). |
| M6a first pixels | Done: Monaco and Liechtenstein in the browser through a WebGL2 renderer in OCaml (wasm_of_ocaml), one pack file, no labels. |
| M4 engine performance | Done: typed batch evaluation, radix sort, order-preserving lookup join, memory budget with spill, domain pool, unsorted PBF input. Pipelines cost 3 to 6 times fewer instructions and give byte-identical tables under tiny budgets and several domains. Not run: Île-de-France under 2 GB (Luxembourg under 64 MB stood in). Open: group_by, UDF aggregates and joins are single-domain; the budget does not bound lookup indexes or mapped pages. |
| Engine debts (after M4) | Done: `Q.flat_map` / `Q.unnest` row functions, `group_by` without keys storable, PBF header kept in `base/header` (sea without `--pbf`), parallel `group_by` / window / sort with output identical on any number of domains, `--drop-intermediate`, `Memory` reporting. Île-de-France with `--memory 2G`: assemble peaks at 2.0–2.2 GB of anonymous memory (3.0–3.3 before) and takes 103 s wall on 4 domains (215 before). Costs: routing-graph uses about 65% more CPU on 4 domains, assemble about 30% more on one (allocator and GC settings; `OCAMLRUNPARAM=M=100` to be measured at France scale). Not bounded by the budget: one huge group (the coastline `group_by []`, to split before a planet run), dictionaries, `Q.to_table`. The tiers' simplification and shattering run as a `Q.flat_map` (statistics as queries; maps byte-identical to the sequential version). Pending: France run. Fixed on 2026-12-11 (seed 487056102 of the engine test "parallel: same rows on 1 and several domains"): a lookup join with an empty right side, partitioned because other operators held more than the budget, raised `Invalid_argument` (its one partition had no right chunk); a crash under `--memory`, never different rows, pinned by the test "joins: empty right side under an exceeded budget". Also on 2026-12-11: a lookup join whose right side is empty is no longer partitioned but joined in memory, the left rows streaming through (4 million left rows under an exceeded budget: no scratch file instead of 43–88 MB, 5–28 ms instead of 55–160 ms; merge joins never partition); the engine tests skip the generated cases whose row bound, computed from the data, exceeds 100,000 (about 0.05% of cases; seeds 29 and 539 had taken more than 2 GB) and write their scratch files in the build tree rather than `/tmp`. |
| M6b scalable map delivery | Done: four zoom tiers, range-fetched chunks with a manifest, bounded cache, sea polygons, bridge layering. Lines that meet end to end (same class, bucket, layer, bridge, tunnel) are joined before the tiers (`Line_merge`; forks paired by straightest continuation): Luxembourg 157,703 lines to 105,209, map 88.8 to 85.5 MB; open: chunk boxes grow at street level (split chains by extent). Fill path undecided (M6c). |
| M6c fill path decision on a phone | Preparation done: two-bit triangulation codec (`triangles-coded`, coded triangles cost 2.3% of explicit indices; a coded map is within 2% of a stencil map gzipped), Rust wasm decoder (20 ns/triangle), benchmark mode, phone harness, release build. Laptop GPU time: triangles ≈ coded < stencil < stencil-multi. Measured on a Pixel 8a (2026-12-03, 264 valid runs): every variant holds 60 fps (frame p95 16.9 ms); GPU time at native resolution is 1.5–2.7× higher for stencil than for triangles on most paths. **Decision: coded triangles.** Stencil, stencil-multi and explicit indices removed (chunk and manifest format version 2; older maps are refused with a "rebuild" message); both decoders kept (Rust default, `decoder=ocaml`). |
| Render follow-ups (after M6c) | Done: coded triangles only (chunk format 2), lines joined end to end before the tiers (Luxembourg 157,703 → 105,209 lines; maps 3–4% smaller; coarse tiers simplify 33–39% better), tier 3 cuts joined lines into runs of at most 256 px at z16 at way boundaries (street views fetch no more than without joining), shattering through `Q.flat_map`. |
| M8 offline (routing side) | Done: better CCH order (chain contraction, flow cutter: Île-de-France 28% fewer triangles), routing pack split into a skeleton T and cells fetched by HTTP Range, strict and hybrid modes, every browser route equal to the native monolithic one. Format 3: one CCH topology per profile group (`--groups`, default `car;bicycle,foot,length`; Île-de-France: car 2.1 M arcs, customised in 70 ms instead of 360 ms in a shared topology; bicycle and foot shared: 131 MB against 253 MB for two topologies, for 16–18% more triangles and 18–22% more search-space arcs), each with its own order, separator tree, cells and T; edge geometry in chunks shared between groups; a client fetches only its profile's group (Luxembourg, against 92 kB and 4.5 MB before: car starts on 19 kB, a short route 4.3 MB; bicycle and foot 84 kB, 6.3 MB). Incremental customisation of T (only the T vertices a loaded cell changes, bit-identical to the full pass; Île-de-France median 3.5 ms instead of 10 for car, 28–33 ms instead of 92–96 for the others, worst case above the full pass). Perfect customisation measured, not shipped (no query gain with the elimination-tree query). Open: fewer requests (a long bicycle route on Luxembourg makes 74: geometry chunks interleave with other parts' chunks), a fallback to the full pass of T when the incremental one grows, OPFS storage and eviction, worker. Follow-ups done (cell pack format 4): cells cut by bytes per profile group with tight boxes and their geometry next to them, ranges coalesced by the client (Luxembourg short bicycle route 6.2 MB / 26 requests → 2.0 MB / 4; chunk files +17–20%), incremental skeleton step bounded below a full pass, Île-de-France cell pack checked route by route. |
| M8 offline (storage) | Done: OPFS store in a dedicated worker (`web/store_worker.js`), map, label and routing chunks keyed by content hash and checked against the manifest's hash before use (map side SHA-256/128 by `crypto.subtle` for maps of manifest version 8, format 3, since December 11; BLAKE2b-128 in JavaScript for older maps; routing chunks hash64); manifest identity (hash) with atomic replacement, so a regenerated map never mixes with old chunks; LRU eviction under a byte cap, downloaded regions pinned; service worker for the app shell; region download panel. `web/test/offline.sh`: warm reload with 0 range requests, server stopped with same pixels and route, regeneration, eviction, region download with 120 of 120 offline routes equal to the native full graph. A map update keeps the version of the downloaded regions whole for offline use, beside the newest used online, until an update on demand (resumable, atomic) replaces it. Open: no default cap nor quota handling, routing files not dated on the server (a routing update breaks the open pages of the version before), no crash test mid-write (an update killed between writes is tested), `persist()` to check on a phone. |
| M9 cartography | Two rounds done. Round 1: labels. Whole strings drawn by the browser's 2D canvas into an atlas (shaping, bidi and font fallback for free; no font shipped), label chunks per tier in the map file, places, roads and rivers per joined chain, water/park names at the pole of inaccessibility, deterministic placement shared by browser and native tests, text along roads. Round 2 (manifest version 4): place density by isolation at build time (a place shows from the least zoom where no more important place shown is within 110 px; villages from z9–10 instead of z12); placement by a chain of quarter-zoom steps (hysteresis: zooming in only adds point labels; placement churn in a zoom walk -40 to -60%, flickers -80%; a settled view's labels a function of its label chunks and zoom, tested), cut into 4 ms slices per frame (worst slice 4–14 ms in every benchmark, was up to 74; the canvas draws texts when read, so uploads now come every four texts); label chunk boxes grown by their labels' reach; atlas LRU shelf eviction and per-shelf uploads; road casing (bridges darker with square ends, tunnels as pale classes under buildings; two passes kept: the casing pass costs 0.1–1.4 ms GPU and 0.1–0.7 ms CPU per frame at the median, +30–40% draw calls); one-way arrows from z16 (one-way buckets joined head to tail; `oneway=-1`, roundabouts, motorways), +0.2–0.3% data; per-layer fade zooms (buildings fade in from z14 to 14.5). After review: `__map.settled` waits for the placement to be laid out by a frame (a detour check once read the labels of the step before); coarse tiers without one-way buckets (lines joined a second time without one-way keys) nor a second bridge level, and a class's one-way and two-way groups drawn together: Paris zoom 12 draws 2,763 calls (round one 2,795, round two first 3,701), no frame dropped; street level still +26–38% calls (arrows). Open: POIs and icons, `name:xx` (measured: 1.4–3% of the label chunks), arrows on curves of short segments, dashed tunnels, labels' latency after a new set of label chunks (20–150 ms at the median, 280 at worst),  |
| M9 label CPU (planned, later) | Pixel 8a after round two (`bench/m9-phone-pixel8a.md`): 60 fps everywhere, GPU unchanged, but CPU p95 per frame doubled where labels work (panning 4 to 8 ms, Luxembourg zoom 6 to 12 ms, Paris zoom 13.7 ms); labels are 1.2 to 3.6 ms of the mean frame on those paths. Plan: (1) placement in a worker (30 to 130 ms of work per new set of label chunks, today in 4 ms slices on the main thread); (2) zoom scaling of point labels in the vertex shader, road labels laid out again per quarter-zoom step only (today a 1.2 ms layout on every zoom frame); (3) text rasterisation on an `OffscreenCanvas` in the worker (110 to 270 ms per run), to measure before deciding. Stopgap if needed: 2 ms slices. |
| Assembly speed (to do after the France build) | The user asked on 2026-12-04 to make geometry assembly faster: better algorithms, more concurrency. Start from a profile of the France and Île-de-France assemblies (per query: CPU, wall, share of sort, join, GC, spill I/O, and how much of the time runs on one domain). |
| Style review (planned, later) | The user asked on 2026-12-05 for a review of the map style (`osm/render/style.ml`) as a whole: what is assembled but never drawn (e.g. `man_made=bridge` areas: only piers, breakwaters, quays and groynes of `man_made` have a class), class by class against the tags present in the data (counts on France), zoom ranges, colours and order. Folds in the open cartography items: POIs, dashed tunnels, muddy casings at z11–13, bridge-end specks, arrows on tight curves, street-level draw calls. Changes the class list, so the maps are rebuilt. |
| Map chunk v3 (in progress, experimental: `--format-v3`) | Spec: the user's "Map Chunk Format v3.md"; measurements in `bench/m10-france.md`. Done (2026-12-08): phase 1 (codec in OCaml and Rust, manifest version 6, one `td_decode` per chunk in the browser; a third of v2's bytes); points in split-stream Rice, one k per block of 32 (10% fewer point bytes than BP32, same decode time per chunk); phase 2 (geometry snapped to the tier's grid before shattering and triangulation; fallback to the unsnapped triangulation for polygons that snapping makes invalid). Square cells in v3 at today's cell area were tried and not kept (−0.10% bytes on Luxembourg, but a wood in the Grünewald, cut elsewhere, was triangulated over its clearings at tier 3; cause not found, see the next row). Decided, queued in this order: (1) container: no padding, groups table as varints, compact section table with a fixed order, feature metadata (ids, types) last in the chunk with the geometry length in the manifest, so the client fetches the geometry prefix and the metadata on demand (expected 3.5–4% of the chunk bytes, and about 10% less fetched per view); with it, bound the wasm decoder's arenas by the chunk's byte length (the page sizes them from the chunk's own header: a hostile chunk can grow wasm memory towards 4 GB); Triangulation measured on 2026-12-09 (`osmq map-sizes --triangles`), nothing adopted: Lawson flips cut the (triangle, 16-pixel tile) pairs by 8% on Luxembourg and 4% on Île-de-France (14% at best on a tier; 40% and 30% by bounding box), remove most slivers and leave the triangle codec's size unchanged; Forsyth's order would save 1–2% of vertex fetches over the walk's. Proxies only: no GPU or phone measured. Measured and not adopted: PFOR, per-axis widths, second-order prediction, BP16 (−3.3% with 5-bit widths), role streams. Open: feature metadata to reduce (the user, 2026-12-08: the ids of all features will probably never be used; the tail is 10–11% of the chunk bytes): ids only for classes the style marks as interactive, or only at the finest tier, or none in the map and a separate index by position shared with search; count tail bytes per class and tier first; decide with the style review and POIs; runs shared between features (−15% of the points on Luxembourg, −5% on Île-de-France), part lengths in Rice (0.3%), parallelogram corners for 4-vertex rings (buildings −2.5 to −4.5%); Île-de-France and France not yet built in v3; POIs and content hashes are later phases. Label chunks `OSMLABEL` v2 done on 2026-12-11 for format 3 maps (bench: "Label chunks in format 2"; format 2 maps byte-identical): columns per field, ids as plain varints (zigzag deltas were larger after deflate: ids are in Hilbert order), points on the tier's grid in two Rice streams, texts last, the body in raw deflate (camlzip level 6, inflated in the browser by `DecompressionStream`); no manifest change (the record length is the stored length, the chunk carries its version). Label bytes 29 to 31% of format 1 (Luxembourg 3.07 to 0.96 MB, Île-de-France 17.6 to 5.3 MB, data file 139.6 to 127.4 MB; France estimated at 150 MB against 490, not built); build +0.5% instructions. Label chunks are cut at jumps like geometry chunks (format 3 only): label bytes per view -18 to -25% at tier 3 on Luxembourg, -25 to -48% on Iceland. Reading a chunk takes 2 to 2.9 times format 1 on the laptop (2.0 to 2.4 ms on the page thread, outside the per-frame budget; not measured on the phone). Quantised points move one or two street names at z18.5. Deflate output depends on the zlib version. Content hashes of the map side in SHA-256/128 done on 2026-12-11 for format 3 maps, routing left on hash64 by the user's decision (bench: "Map hashes in SHA-256/128"): manifest version 8 is version 7 with SHA-256/128 hashes (the version is the only marker); format 2 stays version 6 with BLAKE2b and is byte-identical; version 7 maps built before (France) still load with BLAKE2b; Rust SHA-256 in kernels-rs with a SHA-NI path (1.4 GB/s against 0.9 for BLAKE2b); the store worker checks with `crypto.subtle`, the chunks of a request together, store keys `s<hex>` for SHA content and `m<hex>` for BLAKE2b; in Chrome 13 to 15 times faster than the JS BLAKE2b (Île-de-France, 114 MB: 87 ms against 1,310 ms). The JS BLAKE2b stays until format 2 and version 7 maps are retired and routing packs move to v6. Points of interest, first milestone done on 2026-12-12 for format 3 maps (bench: "Points of interest, first milestone"; design accepted by the user on 2026-12-11; `--no-pois` gives the previous output; format 2 byte-identical): 58 categories in 3 groups (from z14, z15.5, z17) as rows of label chunks, one class per category, in two label sets of tier 3 of their own (groups 1-2 loaded with the tier, group 3 from z16.5; the existing label chunks stay byte-identical), manifest version 9 (label sets, icon per class, 48 icons from Maki and Temaki, CC0, provenance in `osm/render/poi_icons.tsv`); placed in a second chain after the existing labels, which are placed exactly as without them (test: every step of 25-30 views per map); bus and tram stops merged by name within 100 m; unnamed ones only for ATMs, toilets, drinking water and public parking of 2,500 m2 or more. Luxembourg 13,045 points, label bytes +30.5%, data file +1.06%; Île-de-France 136,702, label bytes +55.5% (groups 1-2 alone +21.8%), data file +2.36%. Not met: label bytes per view in dense centres (Châtelet about +100%), desktop frame CPU p95 on street views (about 1 to 4-7 ms). Open: an unexplained 253 ms label job on the Paris zoom path with the new page; content defects (stations twice, metro stations too early, attraction too broad, unnamed toilets cluttering z17); no phone run; tapping, attribute chunks and group 4 are later milestones. 2026-12-15 (bench: "Label order on a change of chunks"): the client sorts each label chunk once and merges the order when the set of chunks changes, with candidates cached per chunk and the preparation inside the per-frame budget; same order as the full sort, ties included (property test). Warm pan at z14 over Paris, frame CPU p95 99-135 to 12-20 ms. A set replaced before it is ready is now dropped, so labels of a new set appear later during a pan. Same day (bench: "Label items limited to the view"): the client keeps label items only for the view grown by 25% and rebuilds them from the kept step when the view leaves that box; each placed instance has its own key (type, id, piece, class, arc length to the centimetre), hashed on integers (the old hash put 3,544 of 5,004 keys in one bucket in wasm). Pan at z19 over Paris: applying a placement 87-91 to 1.7-1.9 ms, worst frame 118-133 to 17-21 ms. Placement unchanged; `__map.labels()` now lists labels near the view only. Same day (bench: "House numbers below points of interest"): in format 3 maps with points of interest, house numbers are rows of the z16.5 label set and placed in the second pass after every point of interest (format 2 and `--no-pois` unchanged, byte-identical); manifest still version 9, but a client before this change refuses the new maps (second-pass class without an icon). Label bytes per view at z14.5-15.5 fall by 35-51%; the first pass is unchanged up to z17 and gains room above. Open: Luxembourg `test_chunks` is killed under the 3G cap and fails one tier-1 fill check, both already on a2beee8. Same day (bench: "Map chunks before label chunks"): the loader requests and reads tier 0, then the geometry of the view, then the label chunks of the view, then the margins; a label chunk arriving no longer asks for a frame unless it completes the set. Warm reload of Paris at z14: map complete at 1,143 to 546 ms, labels 1,016 to 1,187 ms. Same day (bench: "A kept house number against a point of interest"): each step tries labels with an icon before labels without, kept ones first within each band, so a house number kept from the step below no longer holds a place against a point of interest (node 4966187139, a supermarket hidden by "37" at every zoom, now shown from z17.25); first chain unchanged. Dense views: points of interest drawn +40-70%, house numbers -25-33%. Open: the same pattern among points of interest (Paris z16.5: about a fifth of those placed are blocked by kept ones of lower priority). Also that day: inertia (flings, eased wheel; `inertia=0`), road widths capped in pixels and reached at zoom 18, aerialways above roads, rivers under piers. Then (bench: "A kept point of interest against one of another category"): a kept point of interest is tried first only against its own category; those refused because of lower-ranked kept ones fall from 4,204 to 234 on 12 Paris views (all within a category), at the price of 1,609 drops while zooming in; first chain identical. Dashed strokes merged (manifest 10; bench "Dashed strokes"): tracks, footways, paths, steps, ferries, boundaries, tunnel casings; rail ties and aerialway ticks; distances computed on the client, chunks unchanged. Open: `smoke.sh` fails four checks on main (`monaco-decoder-ocaml`, `luxembourg-m9-evict`, `luxembourg-near-*`); `web/data/luxembourg.map` predates dashes, so the `dashes` suite of `chunks.sh` fails on it until rebuilt. |
| Simplification and topology (steps 0 and 1 done, 2 and 3 not started) | Done on 2026-12-09 (`osm/render/topology.ml`, called from `Tiers.transform_full`; numbers in bench/m10-france.md, "Simplification that keeps polygons valid"): step (0), in the tier builder rather than at assembly (the database keeps OSM's rings; maps rebuild from existing databases), merges the rings of a fill polygon that share edges (Luxembourg: 165 polygons, 382 rings fewer; none refused); point contacts are left as they are, and a polygon with one counts as invalid for the repair although OSM allows it (an independent count finds one such grass polygon whose hole crosses its outer ring after simplification at tier 2, and no polygon clean in OSM that is not clean afterwards). Step (1): a polygon valid in OSM that Douglas–Peucker leaves invalid gets dropped vertices back until it is valid (Luxembourg: 1,156 of 1,159 repaired at tier 1 with 4,621 vertices, 662 of 669 at tier 2; the rest are invalid in OSM and simplified as before; at most 5 rounds); polygons valid in OSM and invalid after simplification: 1,083 and 653 before, 0 after. Build time +0.3 to 0.5 s per tier on Luxembourg; France extrapolated to about 50 s CPU, not built. Still open after these: v3 grid snapping makes 588 (tier 1) and 279 (tier 2) valid polygons invalid on the grid, which go to the fallback and leave clockwise triangles (the repair checks validity in 1e-7 degrees, not on the grid: a grid-aware repair is a possible follow-up); the wood painted over with square cells (relation 17875238) is explained: the clipper's (Sutherland–Hodgman) piece has an outer ring that touches itself at a cell corner and doubles back along the cell border, and earcut bridges holes into it wrongly (exact without the repeated corner), fixed in the triangulator on 2026-12-09, after the user's other triangulator (`~/mountains/Corine/polygon_triangulation.ml`): for polygons with holes, the Rust ear clipper now removes spikes, splices a hole at its leftmost point when the outer ring passes there, and ends a bridge at the pass of a repeated point whose sector holds it, with exact integer predicates (bench: "Triangulating clipper output and point contacts"). Measured: that project's 1,057 regression polygons, rounded to 1e-7 degrees, were already 1,055 exact before (the 2 others have holes crossing each other); cut by our clipper on square grids, 54 of 425,015 pieces were inexact before and 3 after (a hole vertex on a border edge of the outer ring without a shared vertex); with square cells Luxembourg tier 3 goes from 11 to 10 fills not covered exactly (area error 6.32e-4 to 1.66e-9), the 10 left being polygons that cross after snapping. With the normal cells no fill is fixed and all counters are unchanged (some triangulations differ, same sizes); triangulation is 5 to 10% slower. Point contacts were never the problem: every fallback polygon without a crossing was already triangulated exactly on the grid, so the remaining fallbacks (Luxembourg 269, 135, 9 inexact) are real crossings made by snapping, which only a grid-aware repair removes. Square cells adopted for format 3 later on 2026-12-09 after the user's remark that the cells in degrees get taller on screen with latitude (1.55 times at 50 degrees, 2.4 at 65), with the keep-whole fix (bench: "Square cells adopted"; Iceland extract and database kept in osm-ng-scratch/v3/north/): side 1024 pixels at the tier's detail zoom at every latitude (`Tiers.grid_cell`), so cells are cos(lat) times smaller in area than before. Measured: data file +0.65% on Luxembourg and +7.0% on Iceland (tier 3 +11%, more than half of it the sea cut into more pieces); bytes per view at tier 3 -1 to -3.5% on Luxembourg and -3.5 to -8% on Iceland, tier 2 -1 to -7% on Luxembourg and about unchanged on Iceland; no new fill not covered exactly. The side is still open: squares of equal area to the old cells cost nothing in file size but make views heavier at tier 3 on Luxembourg (+1 to +6%) and at tiers 0 to 2 on Iceland; sides of 1536 and 2048 pixels measured the same day (bench: "Cell side"; patch for 1536 kept in osm-ng-scratch/v3/side/), not adopted: 1536 brings the Iceland file back to the old cells' size (-6.4% against 1024) and saves 1.3% on Luxembourg, but makes Luxembourg views 3 to 9% heavier at tiers 2 and 3. The Iceland tier-3 per-view figures are not reliable for any side, 1024's gain included: chunks are cut by bytes only along the Hilbert order (key in degrees), and a run that crosses a jump (sea pieces along the edge of the sea's rectangle, 2.86 degrees between two consecutive rows) gives one chunk a box of 851 by 861 km; which build gets one depends on where the cuts fall (neighbouring sides 1450, 1500, 1600 give +17 to +21%, -5 to -3%, +15 to +18%). Both done on 2026-12-10 for formats 2 and 3 (bench: "Chunk order in Mercator and cuts at jumps"): the key of the tier's final sort is the Hilbert key of the row's box centre in Web Mercator (`Spatial.Hilbert.of_mercator`; same sort as before, the databases' own keys unchanged), and a chunk is cut short of its byte target when the next row would more than double the area of its box grown by a 2048-pixel margin. Bytes per view against the previous order: Luxembourg v3 -6 to -24% at tier 2 and -19 to -36% at tier 3, Iceland -17 to -28% and -6 to -9%, Luxembourg v2 -15 to -31% at tier 3; data files +0.2% at most, chunks +0.7%; largest Iceland tier-2 box 852,191 to 163,074 km2. Label chunks are not cut at jumps yet. With this order the side measurement is smooth and 1024 pixels is the lightest side tried at tiers 2 and 3 on both maps (1536: Iceland file -6.5% for views +6 to +17%; 2048: -9.2% for +2 to +10%); part of 1024's and 2048's advantage is that such cells coincide with the curve's quadtree cells. Side kept at 1024. Île-de-France built in format 3 for the first time on 2026-12-10 (bench: "Île-de-France in format 3"; maps kept in osm-ng-scratch/v3/idf/maps/): data file 139.6 MB against 499.6 MB in format 2 (geometry 121.9 MB, as the conversion had estimated), 59 s CPU against 41 s on one domain, same memory (2.15 GB), nothing stuck or unmatched, decoders agree bit for bit; France extrapolated to +25 to 35% CPU over format 2, not built. Found there: (1) a visible defect, grass relation 20740468 at tier 1 drawn at 9.9 times its area (also 7 other polygons, one on Luxembourg: way 1029317124): in `Tiers.snap_full` the polygon is classed "invalid before snapping" because the test looks only at the source positions of the vertices kept after cleaning, which cross once cleaning has dropped some, so it gets no fallback and earcut runs over crossing rings; fixed the same day (bench: "The wrong fill, fixed"): when that test fails and the cleanup dropped vertices, the polygon is judged on its whole rings before snapping, and if those are valid the fallback triangulates them, each dropped vertex standing for the kept vertex it was merged into (`Topology.clean_ring_into`); all 8 polygons now flagged, relation 20740468 drawn at 1.15 times its area in absolute triangle area (signed sum exact), tier-1 area error 8.2e-5 to 9.5e-7 on Île-de-France and 1.5e-5 to 0 on Luxembourg; a new counter reports fills whose triangles add up to more than twice their area (0 on all maps); format 2 byte-identical, Île-de-France included. Format 3 on the Pixel 8a, 2026-12-10 (bench: "Format 3 on the phone"; 132 runs, v2 and v3 interleaved, native pixel ratio): 60 fps in every warm view in both formats, GPU time and memory the same within noise (lux-street 15% less GPU, 248 draws against 404), 2.9 to 4.6 times fewer bytes fetched on a cold load, no page or WebGL error, screenshots equal to v2 up to edges moved by a pixel. One regression, not traced: cold paris-zoom stalls longer in v3 (frame p99 84 ms against 50, max 102 to 119 against 67 to 85) although total chunk work is lower; hypothesis, untested: more of the smaller chunks land in one merged range response and are handled in one task. Traced the same day (bench: "The cold-zoom stall"): every chunk of an answer is read, decoded and uploaded in the task that receives it, with no limit between two frames; per chunk the cost is the same in both formats (about 3 ms), but format 3 chunks are 3.4 times smaller, so each MB received brings 3.4 times the main-thread work (longest task 84 to 120 ms against 30 to 38). Capping requests at 256 kB does not help (the answers arrive back to back). A per-frame budget (`chunkbudget=MS`, `Chunk_loader.create ?budget`, off by default) at 16 ms brings cold paris-zoom p99 from 67 to 34 ms and max from 119 to 51 in format 3 (format 2: 50 to 34, 84 to 51), same requests and bytes, last chunk on screen at the same time, at the price of more frames drawn over a coarser tier (24 to 57); on by default at 16 ms since 2026-12-10 (user decision; `chunkbudget=0` turns it off). The time per chunk rose with the budget (phone 3 to 4-5 ms); explained and removed on 2026-12-10 (bench: "Chunk cost under the budget, and the web test suites"): nearly all of a chunk's main-thread cost was the `gl.getError()` after each upload, a synchronous round trip to the GPU process (2 ms per chunk, 8 to 9 ms for the first chunk handled after a frame; the texture and buffer calls take 0.1 ms). The check is no longer made on upload (`uploadcheck=1` brings it back; errors are still caught every 64 frames). Pixel 8a, cold paris-zoom, format 3: frame p99 84 to 17.8 ms, dropped frames 31 to 5, chunk work per run 591 to 92 ms, last chunk 0.5 s earlier; format 2 the same (p99 50.5 to 17.0). Without the check the budget makes no measurable difference on this phone; kept at 16 ms as a guard. Web suites repaired the same day: `chunks.sh` fast pan now runs with `store=0` (its chunks came from the offline store, whose reads are never aborted); `offline.sh` no longer hangs (one server at a time, every wait bounded) and passes on data rebuilt in osm-ng-scratch/v3/budget/offline-data (pass `OFFLINE_DATA` and `PACKS`; the script's defaults still point at data of December 4 that the page refuses); index-page and routing-pack refusals now reject with a readable message. France built in format 3 on 2026-12-11 (bench: "France in format 3"; map kept in osm-ng-scratch/v3/france/maps/france-v3; no source change): data file 2.97 GB against 9.73 GB for format 2 built with the same code (geometry 2.48 against 9.23 GB, 0.7% over the estimate), wall 859 s against 787 s (+9%), CPU 2,666 s against 1,827 s (+46%, above the +25 to 35% extrapolated; the excess is at tier 3, where format 2 passes rows through and format 3 transforms every row, not measured), peak anon 4.02 against 3.84 GB; nothing stuck, undecided, unmatched or too big; decoders agree bit for bit on all 72,338 geometry chunks; 23 browser views without errors, 24% of the bytes of format 2 over 16 views. Polygons flagged on their whole rings then shattered: 2, one piece inexact by about 100 m2. Worst errors are over-coverage on polygons invalid in OSM (farmland relation 964700 at tier 2: 1.29 km2 against 0.04 in format 2), not visible in the views shot. `render-chunks` spills query scratch into the source database directory (`<db>/.tmp`), removed afterwards; France was built from a shadow directory of symlinks. Tier-3 CPU looked at on 2026-12-11 (bench: "Tier-3 CPU in format 3"): France costs 1.5 to 1.8 times more per vertex than Île-de-France at tier 3 in both formats (cause not measured), which explains most of the gap to the extrapolation; profile of Île-de-France (instructions): format 3's tier stage 151 G against 56 G (projection, snapping bookkeeping and copies, cleaning, self-intersection tests), chunk stage 168 G against 144 G with Rice coding a third of it. Byte-identical optimisations (Rice parameter search bounded, `self_intersects` and `Topology.clean` without copies or generic equality, `snap_full` concatenating once, `merge_shared` only with holes): whole Île-de-France build -15% instructions, tier 3 37.8 to 31.9 s on one domain, format 3's tier-3 extra over format 2 from about 120 G to 50 G; all four maps identical in both formats. France rebuilt the same day with the patch: byte-identical map, CPU 1,822 s against 2,666 s before (format 2: 1,827 s the day before, not rebuilt alongside), wall 592 s against 859 s; single builds under different load. Not done: word-at-a-time Rice writer, oracle off in production (`--no-check-fills`, identical output), arrays for `check_fill`, projection in Rust, reusing piece-check triangles. Found on the way, both also at HEAD: `web/test/chunks.sh` fails "fast pan: no request aborted" on Luxembourg, and `web/test/offline.sh` hangs because its maps in osm-ng-scratch/offline are manifest version 4. (2) 5 fills need explicit triangles in the codec, all from polygons invalid in OSM (crossing rings, repeated inner edges, duplicate inner rings); lossless, accepted for now. First measurement, before that decision: square cells retried on 2026-12-09 and not adopted (bench: "Square cells, not adopted"; patches kept in osm-ng-scratch/v3/square/): Luxembourg data file -0.09%, bytes per view -1 to -5% at tier 2 and +0 to +4% at tier 3, build time unchanged, and on their own two new fills not covered exactly (a cut point rounded across a nearby vertex; a polygon invalid on the grid cut so that a piece has no valid source). Clipping on grid-aligned borders does not rule out T-junctions: a snapped vertex can lie on a cell side inside the piece's border edge (one fill with the current cells). A "keep whole" fix (a fill whose pieces are covered worse than the whole feature is not cut when it fits in a chunk) makes one more Luxembourg fill exact with either kind of cells, for about 2% of build time; not adopted, needs its own tests. Repair on the grid, done on 2026-12-09 (bench: "Repair on the grid"; v3 tiers 1 and 2 only, v2 byte-identical): after the 1e-7 repair, a polygon invalid on the grid (crossing, overlap or T-junction; point contacts allowed) gets more dropped vertices back until it is valid there; Luxembourg fallback polygons 588 to 214 (tier 1) and 279 to 150 (tier 2), rows with the fallback's triangles 269 to 39 and 134 to 23, clockwise triangles 487 to 78 and 153 to 28, data file +0.008%, tier time +0.3 to 0.5 s. Left invalid on the grid: 73, 31, 19 (tier 3 is not simplified), mostly necks and inlets narrower than the quantum where a ring comes onto itself; putting vertices back cannot fix these, and dropping zero-area holes or merging coinciding edges fixes none or one. Options for them, undecided: cancel edges that fold back within one ring or split rings at necks (no vertex moves), drop sub-loops smaller than the tolerance, or keep the fallback. Original findings and plan follow. Found on 2026-12-08 while reviewing phase 2: each ring is simplified on its own, so a valid OSM polygon can come out invalid (wood relation 13116122 at tier 1: holes crossing the simplified outer ring; verified: two holes about 5 m from the outer ring cross it after simplification at 38 m, near 6.42964 E 49.81641 N and 6.41280 E 49.82210 N; on Luxembourg, polygons valid in OSM and invalid after simplification: 1,083 at tier 1, 653 at tier 2, of which a ring crossing itself 1,037 and 637, a hole crossing its outer ring 41 and 15, two holes crossing 5 and 1; at tier 3, not simplified, 174 polygons are not simple in the strict (OGC) sense: 165 have two holes sharing a stretch of edge and 6 have rings touching at a point, both allowed by OSM's multipolygon rules, and 3 are woods whose ring touches itself), and a border shared by two features becomes two different lines, with slivers of background between them (about 12,000 one-pixel gaps in a z10.9 view of Luxembourg). v2 hides the first by drawing outside the rings. Plan, in order: (0) at assembly, merge the holes of a multipolygon that share edges into one hole (drop the shared stretch, join the rings: same nodes, so no clipper needed): the triangulator is given such holes today and treats a legitimate OSM construct as a defect; not the cause of the wood painted over its clearings with square cells (relation 17875238: its holes sharing edges are 3 km from the broken piece, whose rings do not touch; cause found on 2026-12-09, see above), but validity is decided per polygon, so such holes deny the whole polygon the phase-2 fallback; changes v2 output slightly; (1) a Saalfeld-style sidedness check in the existing Douglas–Peucker simplifier, constrained by the polygon's own rings (keeps the tolerance; changes v2 output; dropping holes that collapse onto the outer ring would fix under 5% of the cases); (2) shared borders simplified once (find the stretches common to two features, simplify each once with the others' points as constraints, rebuild the rings), which removes the gaps and prepares measured on 2026-12-09: of the ring edges of fill-only features, 54% are shared with another feature on Luxembourg (20% with the same class, 33% with another fill-only class) and 33% on Île-de-France (4% and 26%), so most of the gain is in (2); (3) merging adjacent polygons of the same fill-only class (land use has no outline, so the border between two is invisible: fewer points, no gaps; costs the identity of the merged features for picking). Visvalingam–Whyatt against Douglas–Peucker is a question of appearance at tiers 0 and 1, for the style review. A polygon clipper (union) would repair everything, snapping included, but needs a robust boolean-operations kernel we do not have: only if merging needs a true union. |
| M10 to M11 | Not started |

Resolved API point: `Q.repeat_boundary` of the second sketch in §4.1 was not needed. `Q.window` with `Win.lead` turns node rows into hops, `Win.running_count` numbers the pieces, and a plain `group_by` builds the edges (see `osm/routing/extract.ml`).

## 1. Starting point

### What the old code (`~/sources/osm`) teaches

| Old code | Verdict | Why |
| :-- | :-- | :-- |
| `database/column.ml`, `join.ml`, `projection.ml`, `sorting.ml` | Rewrite | Every column is an untyped stream of 63-bit ints. Joins take four positional columns and return two. Each step names its output file by hand. `osm/highway.ml` is 500 lines of this for what is about six relational statements. |
| `TODO.txt` wishes: track sortedness and uniqueness, combine filters with streaming instead of materialising, recompute only what changed, size sorts to available memory, readahead | Adopt as requirements | They are exactly the features of a planner with physical properties, pipelined execution and a materialisation cache. |
| `generic/protobuf.ml`, `osm/parser.ml` | Port | Working PBF decoder, a good OCaml reference implementation. |
| `osm/multipolygons.ml` (ring stitching, nesting, old-style tags) | Port the algorithm | It becomes the group-aggregate UDF of Stage 2. Its `XXX` notes list the edge cases to test. |
| `osm/douglas_peucker.ml`, `clipping.ml`, `line_smoothing.ml`, `geometry.ml` (Hilbert) | Port as needed | Small, self-contained. |
| `osm/contraction.ml`, `routing.ml` | Drop, keep as reference | Classic contraction hierarchies over a dynamic graph, needing about 100 GB for the planet. Replaced by CCH. |
| `database/rtree.ml` | Rewrite, same idea | Already Hilbert-sorted and filled sequentially through an append stream, with nearest-point search. The new one keeps the principle and changes the node layout (blocked SoA, 4 KB pages) and the build (group-aggregates in the engine). |
| `osm/linear.ml`, `surfaces.ml`, `category.ml` | Mine for rules | Feature classification, leaf packing and the simplification notes (shared nodes, size-tiered trees) feed M5 and M6b. I only skimmed these, so what is reusable is to be confirmed. |
| `WebGL/lines.ml`, `polygons.ml` | Reuse the ideas | Line tessellation and polygon shaders are the seed of the new renderer. |
| `osm/coastline.ml` | Port | Coastlines came from a separate shapefile. The design note forgets them (see §6). |

### This machine

4 cores / 8 threads (i7-1165G7, AVX2 and AVX-512), 30 GB RAM, **22 GB of free disk**.
OCaml 5.4.0, dune, a pinned `wasm_of_ocaml` dev build, rustc 1.99 with `wasm32-unknown-unknown`, `wasm-opt`, node.
Not installed: `osmium`, GDAL, `wasm-bindgen`/`wasm-pack`.

Consequences:

- Development datasets are Monaco (tests, seconds) and Île-de-France (benchmarks, about 300 MB of PBF).
- France (about 5 GB of PBF) needs roughly 20 to 30 GB of scratch space, so it needs disk freed or an external drive.
- Europe and the planet are a late milestone on rented hardware (32 cores, 128 GB, 2 TB NVMe). Nothing before that milestone may depend on it.

## 2. Principles

1. **The API is the product.** The engine exists because the old one was unreadable. Every milestone that adds an operator also rewrites a piece of OSM pipeline with it, and that code is reviewed for readability.
2. **Vertical slice first.** A map of Monaco with a route on it, in the browser, before any optimisation. Then widen: bigger data, faster kernels, more features.
3. **Generic means "the operators OSM needs, with no OSM in them".** The operator set is derived from the pipeline. Non-goals: SQL, a cost-based optimiser, updates and transactions, general hash joins (until something needs one).
4. **OCaml first, Rust behind a fixed seam.** Each kernel has an OCaml reference implementation. Rust replaces it only after a profile says so, and the OCaml version stays as the differential-test oracle.
5. **Every stage has an oracle.** Engine operators against naive list implementations (QCheck), geometry against osmium/GDAL, CCH against plain Dijkstra, the renderer against screenshots.
6. **The design note's numbers are hypotheses.** Each one becomes a benchmark with a recorded result, not a target (see §6).

## 3. Repository layout

```
osm-ng/
  engine/          OCaml: generic columnar engine (no OSM knowledge)
    buffer/        off-heap typed buffers, mmap, arena, memory budget
    kernels/       OCaml reference kernels + externals to the Rust ones
    storage/       column files, encodings, row groups, zone maps, catalog
    plan/          expressions, logical plan, physical properties, planner
    exec/          push pipelines, operators, domain pool, spill
  kernels-rs/      Rust crate: hot kernels, C ABI (native staticlib + wasm32)
  osm/             OCaml: PBF reader, base tables, assembly, tags, tiers
  spatial/         OCaml: Hilbert keys, packed R-tree build/query, simplify, triangulate
  routing/         graph extraction (OCaml), CCH build (Rust), chunk writer
  runtime-rs/      Rust → wasm32: R-tree query, CCH customise/query, decoders
  web/             browser app: worker, OPFS cache, renderer, UI
  tools/           CLI (`osmq`): load, run, explain, inspect, export-parquet
  test/ bench/     oracles, datasets, benchmark harness with recorded results
```

## 4. The engine

### 4.1 User-facing API

Three ideas remove the low-level feel of the old API:

- **Logical types, not physical widths.** A column is `int`, `float`, `bool`, `string` (dictionary-encoded) or `list of T`. Bit widths, delta encoding and dictionaries are storage decisions the user never writes.
- **Named, typed columns and composable queries.** A query is a value. Nothing runs until it is written or iterated.
- **The planner owns sort order and temporaries.** No hand-named intermediate files, no manual "sort, then join, then permute back".

Typing: expressions are statically typed (`int Expr.t`, `string Expr.t`). Table schemas are checked when the plan is built, before any data is read, not by the OCaml type checker. Row-typed schemas through objects or a ppx can come later if the dynamic check proves annoying.

Two sketches serve as readability acceptance tests. The first is way assembly (Stage 1 of the design note), restricted to highways:

```ocaml
open Engine
open Osm.Base            (* Way_tags.{way,key,value}, Way_nodes.{way,seq,node}, Nodes.{id,lon,lat} *)

let highways =
  Q.scan Way_tags.table
  |> Q.filter E.(Way_tags.key = string "highway")
  |> Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]

let highway_nodes =
  Q.scan Way_nodes.table
  |> Q.semi_join ~on:[ Way_nodes.way, Way_tags.way ] highways

let located =
  highway_nodes
  |> Q.join ~on:[ Way_nodes.node, Nodes.id ] (Q.scan Nodes.table)
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]

let ways =
  located
  |> Q.group_by [ Way_nodes.way ]
       [ Agg.list Nodes.lon; Agg.list Nodes.lat
       ; Agg.first Way_nodes.node |> as_ "first_node"
       ; Agg.last  Way_nodes.node |> as_ "last_node" ]
  |> Q.with_column "hilbert"
       E.(hilbert (list_mid_range Nodes.lon) (list_mid_range Nodes.lat))

let () = Db.materialize db "highway/ways" (ways |> Q.order_by [ col "hilbert" ])
```

The second is what the old `highway.ml` actually did, routing graph extraction. A vertex is a node used twice or more, or a way endpoint. Ways are cut at vertices:

```ocaml
let refcount =
  highway_nodes
  |> Q.group_by [ Way_nodes.node ] [ Agg.count |> as_ "uses" ]

let marked =
  highway_nodes
  |> Q.join ~on:[ Way_nodes.node, Way_nodes.node ] (refcount |> Q.alias "rc")
  |> Q.order_by [ Way_nodes.way; Way_nodes.seq ]
  |> Q.with_column "is_vertex"
       E.(col "uses" >= int 2 || is_first_in Way_nodes.way || is_last_in Way_nodes.way)
  (* segment number within the way: vertices seen so far, this row excluded *)
  |> Q.with_column "segment"
       E.(running_sum (to_int (col "is_vertex")) ~within:Way_nodes.way ~exclusive:true)

let edges =
  marked
  |> Q.repeat_boundary ~when_:(col "is_vertex") ~bump:(col "segment")
       (* an interior vertex ends one edge and starts the next *)
  |> Q.group_by [ Way_nodes.way; col "segment" ]
       [ Agg.first Way_nodes.node |> as_ "source"
       ; Agg.last  Way_nodes.node |> as_ "target"
       ; Agg.list  Way_nodes.node |> as_ "shape" ]
```

`Q.repeat_boundary` is the one awkward step and its final shape is an open point for M1: it may be better expressed as a generic "split list at flags, sharing the cut element" aggregate.

Column naming rule: a column descriptor is bound to its table, so `Way_nodes.node` is unambiguous. When the same table appears twice in a query (self-joins, super-relations), one side must be given `Q.alias`, and its columns are then referred to as `col "alias.name"`. An ambiguous reference is a plan-time error.

Further API surface:

- `Q.explain` prints the physical plan with the properties of each edge (`sorted_by`, `unique`, `dense`, row estimate).
- `Agg.udf` receives a group as column slices plus an output builder. Multipolygon assembly, triangulation and simplification use it.
- `Q.iter_batches` and typed cursors are the escape hatch for imperative code.
- `Db.materialize` stores a fingerprint of the plan and its inputs, and skips the work when nothing changed. This is the "rules" item of the old TODO.

### 4.2 Operator set (derived from the pipeline)

| Operator | Needed by |
| :-- | :-- |
| Scan with projection and zone-map predicate pushdown | everything |
| Filter, project, computed columns | tag filters, Hilbert keys, bboxes |
| External sort (radix on fixed-width keys), top-level and per-partition | Hilbert ordering, re-sorting by `(way, seq)` |
| Merge join: inner, left, semi, anti | WayNodes ⋈ Nodes, RelWays ⋈ Ways, active-way pruning |
| Lookup join on a dense key (gather with prefetch) | Strategy B of the design note, dense id remapping |
| Range partition, k-way merge (loser tree) | out-of-core joins and sorts |
| Sorted group-aggregate with built-in aggregates and UDFs | way assembly, relation assembly, R-tree levels |
| List columns (offsets + child), `unnest` | geometries, tag lists, way node lists |
| Distinct, union of sorted inputs, `row_number` | used-node sets, dense ids |
| Ordered window expressions within a group: running sum, first/last flags, lag | cutting ways at junctions, ring-closing vertex removal |
| Sink: column files, R-tree, chunk files | all outputs |

### 4.3 Planner

Rule-based. Each plan edge carries `sorted_by`, `unique`, `dense(key)` and `partitioned_by`. The rules:

- Both inputs sorted on the key: merge join, no sort.
- Build side keyed by a dense integer and fitting the memory budget (per partition if needed): lookup join.
- Otherwise: sort the unsorted side, then merge join.
- A requested order already implied by the properties is elided.
- Filters and projections are pushed to scans. Adjacent non-breaking operators fuse into one pipeline.

Sortedness of base tables is recorded by the loader and verified while writing, never assumed (see §6 on PBF order).

### 4.4 Execution

- **Batches** of 4,096 rows over off-heap buffers, with selection vectors for filters.
- **Push-based pipelines**, broken only at sort, partition and join-build.
- **Parallelism** over OCaml 5 domains with a fixed pool. Work units are row groups, so ordered pipelines keep their order by reassembling chunks by index.
- **Memory budget** given at start-up. Sort and partition spill to scratch files when over budget.
- **I/O** with `pread`/`pwrite` and explicit readahead for sequential scans, `mmap` for random access to finished tables.

### 4.5 Storage

One directory per table, one file per column, a manifest with schema, row count, sort order and plan fingerprint.
Row groups of 65,536 rows, each with min/max zone maps. Encodings per row group: plain, delta + bit-packing, dictionary, run-length, with optional zstd on top.
This is deliberately not Parquet: page-aligned, mmap-friendly layouts matter more than interchange. `osmq export-parquet` (Rust, `arrow`/`parquet` crates) exists for inspection with DuckDB, which also serves as an oracle for query results.

### 4.6 The OCaml/Rust seam

- All column data lives in `Bigarray`s (off the OCaml heap, never moved by the GC).
- A kernel is a function over raw pointers and lengths: `(src ptrs, len, selection, dst ptrs) -> count`. The same signature is implemented in OCaml and in Rust.
- Batch-sized kernels (microseconds) are `[@@noalloc]` externals with unboxed arguments.
- Long kernels (sorting a run, decoding a PBF blob, building a CCH) release the runtime lock, so they do not delay stop-the-world sections of other domains.
- `kernels-rs` builds as a static library linked by dune, and the subset needed in the browser also builds for `wasm32`.
- Expected first candidates for Rust, to be confirmed by profiles: radix sort and partition, bit-packing codecs, merge and gather joins, PBF blob inflate and varint decode, Hilbert keys.

## 5. Milestones

Each milestone ends with something that runs, a test oracle, and recorded benchmark numbers.

### M0. Skeleton and oracles (small)

- dune workspace, Rust crate wired into the build, CI script, `osmq` stub.
- Install `osmium-tool` and GDAL. Fetch Monaco and Île-de-France extracts.
- Benchmark harness that appends results to a versioned file.

Exit: `dune build && dune test` runs an OCaml test calling one Rust kernel.

### M1. Engine core, in memory (large)

- Buffers, batches, logical types, expressions, schema checking.
- Only the operators M2 and M3 use, in OCaml reference form: scan, filter, project, in-memory sort, merge join, sorted group-aggregate with UDFs, list columns, distinct.
- Planner limited to property tracking and sort elision, with `explain`.
- Column files with plain and delta/bit-packed encodings.

M1 is deliberately not the whole of §4. Window expressions arrive with M7, pushdown and the lookup join with M4. The API is then shaped by pipeline code as it is written, and each addition is driven by a query that needs it.

Exit: QCheck differential tests of every operator against a naive list-of-rows implementation. The way assembly sketch above runs on synthetic tables.

### M2. PBF to base tables (medium)

- Port the PBF reader. Blobs decoded in parallel across domains, output order preserved.
- Base tables: `nodes`, `node_tags`, `ways`, `way_nodes`, `way_tags`, `relations`, `rel_members`, `rel_tags`, plus the string dictionary.
- Check the `Sort.Type_then_ID` header feature and verify order while writing. Unsorted input takes a sort path.

The normalised base layer is kept on disk (as the old `base/` was). Every derived product is then a query over it, and nothing downstream re-parses PBF.

Exit: row counts and checksums of ids, coordinates and tags match `osmium` output for Monaco and Île-de-France.

### M3. Geometry assembly (large)

- Stage 1: way assembly as the query of §4.1, on Strategy A (sort-merge), since generic operators give it for free.
- Stage 2: relation assembly. Port ring stitching, winding, nesting and old-style tag lifting as an `Agg.udf`. One pass of super-relation expansion.
- Point features: tagged nodes (about 300 million on the planet: POIs, place names, peaks) as their own table, filtered by tag relevance.
- Dangling references through left joins and a per-feature completeness flag.
- Polygon-or-line decision from tags (the old `surfaces.ml` and `category.ml` likely hold the rules; to be confirmed).
- Coastlines: import the prebuilt land/water polygons from osmdata.openstreetmap.de, as the old code did. Assembling coastlines ourselves is deferred.

Exit: feature counts, total line length and total polygon area within tolerance of `ogr2ogr`/`osmium export` on both extracts. A list of the multipolygons that differ, each explained.

### M4. Out-of-core and parallel execution (large)

- External radix sort, range partitioning, loser-tree merge, spill under a memory budget.
- Domain pool and row-group parallelism.
- Lookup join on dense keys (Strategy B as a generic operator). Benchmark A against B.
- First Rust kernels, chosen from profiles.

Exit: Île-de-France end to end under a 2 GB budget with identical output to the in-memory run. France once disk is available. Scaling curve from 1 to 8 threads recorded.

### M5. Spatial layout and index (medium)

- Hilbert keys, Hilbert-ordered feature tables (points, lines, polygons), feature bboxes.
- Static packed R-tree builder as a chain of group-aggregates, with the blocked 4 KB node layout.
- Size tiers for oversized features. Shattering of long lines and huge polygons on a coarse grid.
- Tag model: promoted dictionary columns for the top keys, CSR for the long tail. Tag bundles only if measurements justify them.
- Query API: bbox, k-nearest, point-in-polygon. A SIMD node scan in Rust.

Exit: bbox and k-NN results equal to brute force on random queries. Measured index size and query latencies replace the design note's table.

### M6a. First pixels (small, can start right after M3)

- One uncompressed file for Monaco: Hilbert-ordered lines and polygons, a handful of hard-coded style classes, polygons triangulated at build time.
- A page that loads the whole file and draws it with WebGL2, with pan and zoom.

No tiers, no chunks, no R-tree on the client, no worker. Its purpose is to exercise the path from PBF to pixels early and to exercise the `wasm_of_ocaml` plus Rust split of §7 on real code.

Exit: Monaco on screen, recognisable.

### M6b. Scalable map delivery (large)

- Importance tiers 0 to 3 with simplified geometry, compiled style classes (`style_class`, `z_order`, `min_zoom`), build-time triangulation.
- Chunk files aligned on R-tree subtrees, and a manifest.
- `runtime-rs` (wasm32): chunk decoding and R-tree query in a worker.
- Renderer: WebGL2, lines and polygons only, fed by transferable buffers. No labels yet.
- Static file server with HTTP range requests. No OPFS yet.
- Polygon fill: compare build-time triangulation with stencil-then-cover, as the old Android renderer did (`~/sources/osm/Android/OpenGL/app/src/main/java/org/vouillon/app/Scene.java`: two-sided stencil with increment on front faces and decrement on back faces, colour writes off, then a cover pass of the same geometry testing stencil ≠ 0 and resetting it, with MSAA for edges; its notes suggest triangle fans with primitive restart). Measure fill cost, pack size and build time on both, then pick one, since the choice changes the pack format.
- Chunk geometry laid out for vertex pulling: raw points, per-feature offsets and a style index, usable through instancing in WebGL2 and through storage buffers in WebGPU.

Exit: pan and zoom Île-de-France at 60 fps on this laptop, frame times recorded. Screenshot regression tests on fixed views.

### M6c. Fill path decision, measured on a phone (medium)

M6b measured stencil-then-cover against build-time triangulation on a laptop GPU only (triangulation 1.1 to 1.8 times faster, stencil 22% smaller). The decision waits for a phone, and for a third candidate that removes the byte cost of indices.

- **Compact triangulation codec**, ported from `~/mountains/Corine/clc_codec.ml` (same author). A triangulation of a polygon with no interior vertex is a binary tree hanging from a boundary edge. Its preorder, with two bits per triangle (has a left child, has a right child), gives every apex, so no index is stored. Holes are handled by cutting the component along one interior edge per extra ring, which is what earcut's bridges already do. Encoder at build time in OCaml. Decoder at chunk load: a linear stack walk producing the index buffer, first in OCaml to measure, in Rust wasm if it shows up.
  - Expected: indices go from 6 bytes per triangle (19.6 MB of Luxembourg's 79.5 MB full tier) to a quarter of a byte.
  - The same codec stores boundaries shared between neighbouring features once, as arcs. Measure how often OSM polygons share boundaries point for point (landuse often does) before porting that part. If the rate is high, simplifying arcs instead of rings would also remove the cracks between simplified neighbours.
- **Benchmark mode in the page**: a scripted pan and zoom path per extract, reporting frame-time percentiles from `requestAnimationFrame` timestamps, dropped frames, time to settled, per-chunk decode and upload times, bytes fetched and GPU bytes. GPU timer queries are used when the device has them.
- **Phone harness**, following `~/mountains/PERFORMANCE.md`: Pixel 8a (Mali-G715), Chrome driven over CDP through `adb forward` to `chrome_devtools_remote`, the local server reached through `adb reverse`. `web/test/cdp.mjs` learns to attach to an existing browser instead of launching one. Keep the phone awake and check Chrome is in the foreground and the thermal status before each run. Release builds only.
- **Variants compared**: triangles with shipped indices, triangles with the two-bit codec, stencil with a fan buffer, stencil with multi-draw. Views: Luxembourg country, region, city and street, Paris city and street, at the native device pixel ratio and at 1.
- **Decision rule**: pick the variant with the best p95 frame time during the pan on the phone, unless two are within noise, in which case the smaller download wins. Remove the losing paths from the renderer and the chunk format.

Exit: a table of the four variants on the phone and on the laptop, and one fill path left in the code.

### M7. Routing (large)

- Graph extraction as engine queries over the base layer: node reference counts across routable ways, vertices where the count is 2 or more, at way endpoints (otherwise dead ends vanish), and where the node carries a barrier; ways split into edges with length and attributes. This must use `way_nodes`, not assembled geometry (see §6).
- Profiles (port `profile_car.ml`, `profile_pedestrian.ml`), oneway and access flags, barriers folded onto edges.
- Oracle: bidirectional Dijkstra in OCaml.
- CCH in Rust: nested-dissection order by inertial flow, contraction, customisation by triangle relaxation, elimination-tree query, path unpacking. RoutingKit and KIT's `rust_road_router` are the references to read first.
- Snap-to-road with the R-tree. Route drawn in the M6a or M6b viewer, dragging a waypoint.

Exit: distances equal to Dijkstra on 10,000 random pairs per profile. Customisation and query times measured natively and in wasm.

### M8. Offline application (medium)

- OPFS storage in a worker with `FileSystemSyncAccessHandle`, a small page cache, persistent storage request.
- Region selection against the manifest, download, atomic swap, content-addressed chunks.
- CCH split into cell chunks and a separator skeleton, per-cell customisation, partial-download queries.
- Depends on M6b for chunked map delivery.
- The `.cchcell` layout of the design note is a starting sketch. Freeze the format only after M7 measurements.

Exit: download a region, go offline (service worker), pan and route. Routes inside downloaded cells equal the full-graph routes.

### M9. Cartography (large, can run in parallel with M7 and M8)

- Text: glyph atlas (SDF), point labels, labels along lines, collision grid in the worker.
- Label anchors computed at build time. Icons. Road casing and layering by `z_order`.
- A style definition compiled to style classes at build time.

Exit: a map a person would use for navigation at every zoom level, judged on a fixed set of reference views.

### M10. Planet scale (medium, rented hardware)

- Europe, then planet. Join skew handling for giant relations.
- Storage profiles: zstd on disk, bit-packed in RAM. Measure the footprint table of the design note.
- Rust replacements for whatever still dominates profiles.

Exit: planet build completes under a stated memory budget, with measured time, I/O volume and output sizes.

### M11. Later, in rough priority order

Turn restrictions by selective junction expansion. Turn-by-turn guidance and alternatives. Elevation (Copernicus GLO-30 DEM, with bridge and tunnel interpolation). With the DEM, relief on the map: hillshading (shadows) and contour lines, built per zoom tier like the other layers (asked for by the user on 2026-12-04; `~/mountains` is the user's own terrain viewer, to read for how it does shading). Search (FST plus postings, admin hierarchy by spatial join). Search includes addresses (asked for by the user on 2026-12-04): house numbers from `addr:housenumber` / `addr:street` / `addr:place` on nodes, buildings and entrances, `addr:interpolation` ways and `associatedStreet` relations, matched to the named street and the admin hierarchy; postcodes; results usable offline per downloaded region and as routing endpoints. OSM address coverage is uneven, so allow other address sources as separate tables merged at search-index time (never mixed into the OSM tables; per-source licence and attribution kept): for France the Base Adresse Nationale (BAN, Licence Ouverte), elsewhere national open registers, or the aggregators OpenAddresses and Overture Maps (addresses theme). Check current licences and formats before choosing. Incremental updates with pinned CCH partitions. Own coastline assembly. WebGPU as a second backend behind the same renderer interface (decided, low priority), with timestamp queries to decide what is worth moving to compute shaders.

### Dependencies

```
M0 → M1 → M2 → M3 → M6a
                M3 → M5 → M6b → M8, M9
                M3 → M4 (needed for France and beyond, not for the slice)
           M2 → M7 (graph extraction needs only base tables; display needs M6a)
                M4 + M5 + M7 → M10
```

The shortest path to a routed map in the browser is M0, M1, M2, M3, M6a, M7, on in-memory execution with Monaco. M5 and M6b then make it scale to Île-de-France and beyond.

## 6. Departures from the design note

| Design note | Problem | Plan |
| :-- | :-- | :-- |
| Routing topology kept as `first_node_id`/`last_node_id` | Roads cross at interior way nodes. Endpoints alone lose most junctions. They suffice only for ring stitching. | Extract the routing graph from `way_nodes` reference counts before node ids are dropped (M7). |
| Untagged nodes dropped at ingestion | Barriers, turn restrictions and graph extraction need node identity. | Keep the normalised base layer on disk. Geometry tables are derived from it. |
| "PBF elements are sorted by id" | A convention, announced by an optional header feature, not a format guarantee. | Check the header, verify while reading, sort if needed (M2). |
| §7 renders with MapLibre GL JS and MLT in PMTiles. §8 and §9.3 render from LOD R-trees with a custom client. | Two different products. | Decided: custom renderer over LOD R-tree chunks. MapLibre, MLT and PMTiles are out of scope. |
| Coastlines and sea polygons | Not mentioned. OSM coastlines are not ordinary polygons. | Import prebuilt land polygons first (M3). |
| Elevation | No data source named. | Copernicus GLO-30, deferred to M11. |
| Planet in 3 to 4 minutes, about 800 GB of I/O | Implies over 3 GB/s sustained, including inflating 90 GB of PBF. Unverified, and it looks optimistic. | Benchmark. No target until M4 gives real numbers. |
| Point-in-polygon in 1.5 to 4 µs including a block decompression | Unverified. Decompressing a block may alone cost that much. | Measure in M5. |
| Engine overhead table (1.3x to 2x of bespoke) | No source. | Strategy A against B in M4 is the measurement. |
| Tag bundles, relative u16 bboxes, `10^-6` quantisation | Size optimisations with real complexity cost. | Only after the M10 footprint measurement shows what dominates. |
| `.cchcell` byte layout | Specified before any CCH exists. | Treat as a sketch. Freeze after M7. |

## 7. Decisions

### Settled

- **Renderer: custom**, WebGL2 first, over LOD R-tree chunks. One format serves display, picking and offline sync. Text and label placement are ours to build (M9). No tile pipeline, so §7's MapLibre/MLT/PMTiles material in the design note is dropped, and its §8.1 and §9.3 become the reference.
- **Client: OCaml through `wasm_of_ocaml` for the application, Rust for kernels.**
  - OCaml side: UI, renderer orchestration (WebGL calls, scene and style tables, label collision), manifest and download logic, and the format readers shared with the build side.
  - Rust side (`runtime-rs`, `wasm32-unknown-unknown`, linear memory): chunk decoding, R-tree search, CCH customisation and query, running in a worker.
  - Interface: a small hand-written C-style export table (pointers and lengths into the Rust memory), no `wasm-bindgen`. The OCaml side sees results as typed arrays wrapped in Bigarrays.
  - Wrapping is zero-copy: a typed array over the Rust memory or over an OPFS read buffer becomes a Bigarray directly, and can be sliced with `Bigarray.Array1.sub`. So the engine's Bigarray-based readers run unchanged in the browser.
  - One rule to design around: growing the Rust module's memory detaches every typed-array view on it. Either the Rust side works in arenas preallocated at start-up, or the OCaml side re-creates its views after any call that can allocate.
  - To decide in M6b: whether the OCaml application also runs in the worker, or only on the main thread with the worker being pure Rust plus a thin JS shim.

### Open

Each has a default the plan assumes, to be revisited when measurements arrive.

1. **Stage 1 join.** Default: Strategy A first, Strategy B added in M4 as the generic dense-key lookup join, then chosen by measurement.
2. **Schema typing.** Default: typed expressions with plan-time schema checks. Alternative: fully static row types through a ppx.
3. **Storage format.** Default: own column files with a Parquet exporter for inspection. Alternative: Arrow IPC or Parquet as the native format, which costs control over page alignment and mmap layout.
4. **Hardware for France and the planet.** France needs about 30 GB of scratch disk on this machine. The planet needs a rented server for M10.
