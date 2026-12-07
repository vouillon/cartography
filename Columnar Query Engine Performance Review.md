# Columnar Query Engine Performance Review

## Executive Summary

The columnar query engine (`engine/` + `kernels-rs/`) is a compact (~7,500 lines of OCaml, 105 lines of Rust), well-structured system with strong foundations: off-heap `Bigarray` columns, global dictionary encoding with an off-heap hash index, property-driven sort elimination (`sorted_by`, `unique`, `monotone`), top-down column pruning, zone-map skipping, budgeted out-of-core spilling, and deterministic OCaml 5 domain-pool parallelism.

Cross-referencing the implementation against the France end-to-end profiles in `bench/m10-france.md` (where **storage codec accounts for 23% of CPU, GC 20%, OCaml runtime/stdlib 15%, columns/eval 12%, and kernel/page faults 12%**, with **~26–34% of wall time still serial**) reveals concrete, high-leverage bottlenecks in three areas:

1. **Engine hot-path bugs and boundary overhead**: a polymorphic `Bigarray` loop in `Column.chunk_gatherer` causing a C call and heap boxing per element on every multi-chunk lookup join; per-row/per-group schema resolution, string formatting, and `record_out` allocation in `Row.get`, `Record.set`, and `Group.column`; and an expensive `Bigarray → list → array → list → Builder` round-trip whenever list columns cross into UDFs.
2. **Storage codec & out-of-core execution**: scratch spills pay the full archival `Column_file` codec (multi-pass RLE trials, unused zone maps, checksums, and word-by-word `Bytes` serialization); `kernels-rs` is barely wired in (even the existing `delta_decode_int64` kernel is unused by `Codec.prefix_sum`); and `lookup_join_partitioned` decodes the entire build table twice, partitions probes on 1 domain, and emits ~60,000 single-batch spills that prevent parallel final merges.
3. **Consumer query patterns**: `Build.extent` classifies and sorts 57M polygons three times; `Tiers.build` materializes `tierK-pieces` (759M vertices) to disk and scans it three times (including sorting all rows by `cls` just to sum 30 class counts); `Line_merge` re-zips tags 7× per row and executes its classification scan 4×; `Extract.ways` runs 6 separate tag UDFs instead of 1 `udf_record`; and `Chunk_build` uses `Q.iter_rows` with 10 `Row.get` calls per feature plus per-polygon `gettimeofday()` and shared atomic increments.

---

## 1. Baseline Profile Context (France, `--memory 2G`, 4 domains)

From `bench/m10-france.md` (assembly: 1,558–1,825 s wall / 3,873 s CPU; render: 2,712–3,022 s wall / 5,385 s CPU):

| Category / Stage | France Share / Cost | Primary Causes Identified in Code |
| :-- | --: | :-- |
| Storage codec (`Engine_storage`) | **23% of assembly CPU** (48% `points`, 30% `polygons`, 27% `way_shapes`) | Archival multi-pass codec + checksum + unused zone maps used for scratch spills; scalar OCaml bitpacking; double validation on decode |
| GC + OCaml runtime/stdlib | **20% GC + 15% stdlib** (42% combined in `areas`) | `Bigarray ↔ list` boxing on list columns; per-row `Row.get` (`Schema.resolve`), `Record.set`, `Group.column`, `Expr.record_out`; polymorphic `Bigarray` gather |
| Columns & expression eval | **12% of assembly CPU** (19–26% in `polygons`, `absorbed`, `lines`) | Per-batch `Dict.find` mutex contention; per-row string tag UDFs; `Eval_ref` fallbacks (`Coalesce`, `List_append`); row-by-row `If` |
| `way_shapes` (`way_nodes ⋈ nodes`) | **563–611 s wall, 1,157–1,241 s CPU** (37–48× IdF) | Partitioned lookup join decodes `nodes` twice, partitions probes on 1 domain, spills 60k single-batch chunks (disabling parallel merge), polymorphic `chunk_gatherer` |
| Serial tails (≤ 1.5 cores busy) | **26–34% of assembly wall, 44% of render wall** | Single-domain probe partitioning, single-domain merge fallback, unpipelined `Table_file` writer, single-domain `Order_check`, `Build.extent`, `Line_merge` single-class groups |

---

## 2. Engine Hot-Path Bugs & Low-Hanging Wins

### 2.1 Polymorphic `Bigarray` Access in `Column.chunk_gatherer`

**Location**: `engine/core/column.ml` (lines 529–535)

```ocaml
let typed (type e f) (src : (e, f) B.t array) (kind : (e, f) Bigarray.kind) n nulls ids offsets =
  let dst = B.create kind n in
  for k = 0 to n - 1 do
    A.unsafe_set dst k (A.unsafe_get (Array.unsafe_get src (id nulls ids k)) (off nulls ids offsets k))
  done;
  dst
```

- **Problem**: As documented elsewhere in the codebase (`engine/core/column.ml` lines 246–249, `engine/kernels/reference.ml` lines 3–5), a loop polymorphic in the `Bigarray.kind` cannot be specialized by `ocamlopt`. Every element read/write compiles to `caml_ba_get_1` / `caml_ba_set_1` C calls and heap-allocates a boxed `int64`/`float`/`int32`. In addition, `id` and `off` are called inside the loop and re-check `nulls` on every row, after `check` and `validity` have already scanned `ids` and `offsets`.
- **Where it hurts**: Every multi-chunk lookup join (`way_shapes`, `points`, `edges`, `areas`) and `Sort_op.emit_sorted`.
- **Fix**:
  - Replace `typed` with monomorphic `gather_chunks_i64`, `gather_chunks_f64`, and `gather_chunks_i32`, each splitting `not nulls` (branchless tight loop) vs. `nulls` outside the loop.
  - In `engine/exec/sort_op.ml` (lines 78–84), `emit_sorted` currently calls `Column.gather_chunks` *inside* the per-4,096-row batch loop (re-mapping chunk IDs into `used` and rebuilding `src` arrays and closures every batch). Hoist `Column.chunk_gatherer` once per column over `chunks` before the `while !pos < n` loop and pass chunk indices directly as `ids`.

### 2.2 Per-Row / Per-Group Name Resolution, String Formatting, and `record_out` Allocation

**Locations**:
- `engine/engine.ml` lines 339–343 (`Row.get_opt`), lines 149–162 (`Group.column`)
- `engine/plan/schema.ml` lines 47–101 (`Schema.resolve`)
- `engine/plan/expr.ml` lines 243–283 (`record_out`, `record_set`)
- `engine/exec/flat_map_op.ml` line 47, `engine/exec/group_op.ml` lines 93 and 300

- **Problems**:
  1. `Row.get` invokes `Schema.resolve` on **every single cell access**. Even on the success path, `Schema.resolve` formats `what` with `Expr.describe` / `Printf.sprintf`, allocates `List.init (Array.length s) Fun.id`, filters it, and compares names. On France tier 3, `chunk_build.ml` calls `Row.get` 10× per feature (> 700M calls); `tiers.ml` calls it 6× per feature.
  2. `Flat_map_op.flat_map` and `Group_op` call `Expr.record_out` on **every emitted row** and **every group** (57M groups in `areas`), allocating `Array.of_list r.outputs` and `Array.make ... Unset` each time.
  3. `Record.set` runs on **every output field of every emitted row**, stripping the expression, linearly scanning `out.fields` by string name, running `static_type` + `Type.equal`, and allocating a `Set (ty, v)` GADT box.
  4. `Group_op.group_rows` allocates `Array.to_list (Array.mapi ...)` per group, and `Group.column` linearly searches it with `List.find_opt` + `Expr.same_ref` + `Type.equal` 5–7× per group.
- **Fix**:
  - **Zero-API-change fixes**:
    - Pre-store `fields` as an array on `Expr.record_udf`, allocate one reusable `record_out` per operator instance (resetting `slots` via `Array.fill`), and keep `group.inputs` as an array indexed directly instead of converting to an association list per group.
    - Delay `what` string formatting (`Expr.describe` / `Printf.sprintf`) in `Schema.resolve` so it only runs on error paths.
  - **Bound accessor API** (high leverage for `flat_map`, `udf_record`, `iter_batches`):
    - Allow resolving column handles and record-slot handles once per query/batch (e.g., `Row.bind` / `Record.field` / `Group.bind`), turning every hot per-row read/write into an O(1) array index without type equality checks or string comparisons.

### 2.3 The `List` Column Boxing Round-Trip (`Bigarray → list → array → list → Builder`)

**Locations**:
- `engine/core/column.ml` lines 28–31 (`Column.get`), lines 185–190 and 219–222 (`Builder.add`), line 131 (`of_offsets`)
- `engine/engine.ml` lines 418–434 (`Q.unnest`)
- `engine/exec/eval.ml` lines 352–354 (`List_append`)

- **Problem**:
  - Internally, `Type.List` columns are flat Arrow-style `(offsets : int64s, values : Column.t)`.
  - At every UDF boundary (`E.func`, `Agg.udf_record`, `Q.flat_map`, `Q.iter_rows`), `Column.get` allocates an OCaml linked list via `List.init` (24 bytes/element). Nearly every consumer (`shapes.ml`, `tiers.ml`, `line_merge.ml`, `labels.ml`, `chunk_build.ml`, `build.ml`) immediately calls `Array.of_list`.
  - Returning geometry to the engine reverses the round-trip: `Array.to_list` allocates another linked list, which `Column.Builder.add` walks via `List.iter (add s.values)` calling `reserve` + `grow` per element — **and allocating/writing a validity byte per list element**, even though `Column.of_offsets` explicitly forbids nulls in list `values`!
  - On France (57M polygons in `areas`, 759M vertices in tier 3, 116M routing edge points), billions of integer coordinates pass through this boxing pipeline.
  - `Q.unnest` converts every list into `P.Expr.Set` arrays and pushes them row-by-row through `Flat_map_op` instead of operating directly on `(offsets, values)`.
  - `Eval.List_append` falls back to `Eval_ref`, executing `l @ [ x ]` (O(N) list copy) on all 22.4M routing edges in `extract.ml`.
- **Fix**:
  - Add zero-copy list accessors on `Slice` / `Row` (e.g., `Slice.list_sub` returning `(values_slice, pos, len)` or `Slice.get_int_array` copying directly from `B.int64s` without intermediate cons cells) and bulk writers (`Builder.add_int_array`, `Record.set_int_array`) that grow once and blit/copy directly.
  - Skip allocating/updating `validity` in `Builder` for non-nullable list element builders.
  - Implement `Q.unnest` directly on `(offsets, values)`: gather passthrough rows using an index map built from `offsets` and slice/gather `values` directly without per-element boxing.
  - Implement a typed vectorized `Eval.List_append` directly on `(offsets, values)` buffers.

---

## 3. Storage Codec & Scratch I/O (23% of France CPU)

**Locations**: `engine/storage/page.ml`, `engine/storage/codec.ml`, `engine/storage/column_file.ml`, `engine/storage/words.ml`, `engine/exec/store.ml`, `kernels-rs/src/lib.rs`

### 3.1 Ephemeral Scratch Files Pay the Full Archival Codec Cost

`Store` (`engine/exec/store.ml`) spills temporary sort runs and partitioned-join buffers through `Column_file.add` / `Column_file.read` — the exact same path as permanent database tables. Every spilled page currently incurs:

1. **Redundant multi-pass trial encoding** (`page.ml` lines 95–124): evaluates `frame_cost` (`min_max`), `delta_cost` (`delta_min_max`), and `runs_of` (**2 full passes + allocating 2 `int64s` bigarrays** even when run count is high), then *re-scans* `min_max`/`delta_min_max` inside `encode_frame`/`encode_delta`.
2. **Unused zone maps** (`column_file.ml` line 54): `Page.zone` scans every spilled column even though `Store` never queries zone maps.
3. **Unnecessary checksums** (`column_file.ml` lines 55, 160): `Codec.checksum` hashes every word on write and re-hashes every word on read for temporary local scratch files.
4. **Byte-by-byte output copy** (`words.ml` lines 25–36): `Words.output` loops `Bytes.set_int64_le` into a 64 KB `Bytes` buffer instead of writing the `Bigarray` directly via a C `write()` stub.
5. **Double validation on decode**: `Page.decode` (`page.ml` lines 294–321) validates every string code and list offset while constructing the column, then calls `Column.of_codes` / `Column.of_offsets` (`column.ml` lines 118–137), which scans and validates every element a second time. `Page.encode` for `Strings` also allocates a temporary `int64s` copy of all `int32` codes before encoding.

**Fix**:
- Add a fast **scratch codec mode** for `Store` (plain/raw `Bigarray` dump or fast single-pass bitpack/LZ4, no RLE trial, no zone map, no checksum, unchecked internal constructors `of_codes_unchecked` / `of_offsets_unchecked`, direct C `write` from `Bigarray`). Since spills are written once and read once from NVMe/page cache, trading modest scratch disk size for ~5–8× less codec CPU directly attacks the 27% codec share in `way_shapes` and 30–31% in `polygons`/`lines`.

### 3.2 Wire and Expand `kernels-rs` for Page Codecs

`kernels-rs/src/lib.rs` is already linked into the engine, yet only `radix_sort` is exposed in `Engine_kernels.Active`:
- `osmk_delta_decode_i64` is already implemented and tested in Rust, but `Codec.prefix_sum` (`engine/storage/codec.ml` lines 115–119) still runs an OCaml loop instead of calling it!
- `Codec.pack`, `Codec.unpack`, `Codec.pack_deltas`, `Codec.min_max`, `Codec.delta_min_max`, `Page.runs_of`, and `Codec.checksum` operate over 128-element miniblocks (`page.ml` line 16) — the classic **BP128 SIMD bitpacking** layout. Moving these into `kernels-rs` (with a single fused stats pass for min/max, delta min/max, and run count, plus AVX2/NEON bitpacking and `caml_release_runtime_system` for large pages) should yield a 5–10× speedup on persistent table encoding/decoding as well (e.g., `points` spends **48% of CPU** in the codec).

---

## 4. Execution Engine & Planner Improvements

### 4.1 Partitioned Lookup Join (`way_shapes`: 563–611 s wall on France)

**Location**: `engine/exec/join_op.ml` lines 447–769

Four concrete bottlenecks dominate `way_shapes` (`way_nodes [693M] ⋈ nodes [531M]` at `--memory 2G`):

1. **Full decode of the build table just to compute partition cuts** (`join_op.ml` lines 611–616): `lookup_join_partitioned` calls `Store.read build c` on every chunk — decoding all 531M `lon` and `lat` coordinates — purely to read `key_range` and `columns_bytes`. When `build` is a `Store.of_table` (sorted on `right_key`), `Table.zone` and `Table.chunk_start` already provide exact per-chunk `(min, max)` and row counts from the manifest/column directory with **zero page decoding**.
2. **Single-domain, allocation-heavy probe partitioning** (`join_op.ml` lines 650–672): Runs on 1 domain (~2 minutes serial on France), prepends row indices to ~80 `int list`s per 4,096-row batch, converts each to an array, and gathers tiny ~50-row chunks into `pending.(p)` before calling `concat_chunks`. Partitioning probe chunks in parallel on pool workers (or scattering directly into per-partition column builders) removes this serial bottleneck.
3. **~60,000 single-batch output spills preventing parallel final merge** (`join_op.ml` lines 733–745): Once `Budget.available () < 0`, every 4,096-row output batch triggers `Store.spill`, producing tens of thousands of tiny chunks. In `Sort_op.range_rows` (`sort_op.ml` line 152), `by_chunks = 2 * runs * (rows / chunks)` then grows or fragments such that the final merge falls back to **1 domain** (360–540 s at 1.65 cores in `m10-france.md`). Buffering each partition's output up to ~1 MB before flushing via `Store.add_to_disk` eliminates the tiny spills and enables parallel range merging.
4. **O(1) `chunk_of` and batch `Key_index` probing** (`join_op.ml` lines 457–464, `key_index.ml` lines 100–127):
   - `lookup_prepare` binary-searches `starts` on *every matched row* even when all chunks except the last have uniform length `row_group_size = 65_536` (where `chunk = j lsr 16`, `offset = j land 0xffff` is O(1)).
   - `Key_index.find` + `chunk_of` are the top hotspots on IdF `way_shapes`. A Rust batch-probe kernel (`keys[0..n] → rows[0..n]`) with software prefetching on `dir` and `keys` hides DRAM latency during random probes.

### 4.2 Expression Evaluator (`Eval`) & Dictionary (`Dict`)

**Locations**: `engine/exec/eval.ml`, `engine/core/dict.ml`

- **Cache `Dict.find` in string equality** (`eval.ml` lines 382–384): Every `col = "const"` filter calls `Dict.find dict k` on **every 4,096-row batch**, acquiring `d.lock` (`dict.ml` line 189) from all 4 domains concurrently. Caching `(dict_phys_id, code)` per operator/expression eliminates mutex contention and repeated hashing.
- **Dictionary-lifted 1-arg string UDFs**: `Rules.kept_key` and `Rules.significant_key` (`osm/geometry/rules.ml` lines 135–136) run over hundreds of millions of `way_tags` / `node_tags` rows via `Eval.func`, materializing strings with `Dict.get` and checking 20 prefixes per row. Lifting `Type.String -> 'r` UDFs to evaluate once per distinct dictionary code (memoized per `(dict, code)` or via a per-batch/per-chunk code cache) reduces hundreds of millions of string checks to a few thousand table lookups.
- **Typed `Coalesce` and `If`** (`eval.ml` lines 288–319): `Coalesce` falls back to row-by-row `Eval_ref` whenever the first column has any null (heavily hit in `extract.ml`, `line_merge.ml`, `labels.ml`); `If` evaluates both branches eagerly and copies row-by-row through `Column.Builder.add_from`. Specialized typed loops over `Ints`/`Floats`/`Bools`/`Strings` avoid both `Eval_ref` and `Builder.add_from`.
- **Specialize `cmp_ints` / `cmp_int_const`** (`eval.ml` lines 192–206): Replace `Int.compare` + `outcome` lookup-table indirection with direct `<`/`<=`/`=`/`<>`/`>`/`>=` loops per operator.
- **`Dict.compare` and `Dict.get` contention** (`dict.ml` lines 71–80, 219–240):
  - `Dict.compare` allocates two closures and two pairs per comparison (hot inside `Array.sort` during `Permutation.normalize_strings` and `Merge`). Inline the 4 `(base/tail) × (base/tail)` cases directly without closures.
  - `Dict.get` initializes `d.cache` lazily without synchronization (`dict.ml` line 71) and mutates the shared 65,536-entry cache array across domains on misses (causing false sharing) while copying strings char-by-char via `String.init`. A domain-local small cache (or direct C blit from `chars` bigarray to OCaml `string`) avoids both contention and byte-by-byte copies.

### 4.3 Planner & Storage Pipeline Improvements

1. **Hash aggregation / partial pre-aggregation for `Group_by`** (`engine/plan/physical.ml` lines 200–219):
   - Currently `Group_by` *always* inserts a full `Sort` when input is not sorted by `keys`.
   - For low-cardinality groupings (e.g., grouping 70M rows by ~30 style classes in `tiers.ml`) or decomposable aggregates (`Count`, `Sum`, `Min`, `Max`, `First` in `extract.ml`'s `uses` and `vertices`), an in-memory hash aggregate (falling back to sort-based if distinct keys exceed a budget threshold) or a per-batch combiner avoids sorting and spilling tens of millions of rows.
2. **Filter / Project / Flat_map pushdown (especially through `Union`)** (`engine/plan/physical.ml`):
   - Zone maps (`exec.ml` lines 90–95) only apply when `Filter` sits directly on `Scan`. Pushing filters past `Project` and pushing `Filter`/`Project`/`Flat_map` into `Union` branches unlocks zone maps and `parallel_scan` automatically (avoiding manual workarounds like `tiers.ml` lines 628–639, and fixing `build.ml` lines 130–135).
3. **Streaming `Union` right sides in `Merge_join`** (`engine/exec/exec.ml` lines 423–426):
   - `Store.of_table` is only used when `right.op` is a bare `Scan`. For `polygons` (`assemble.ml` lines 232–260), `tags` is a tagged `Union` over `relations` and `ways`, so `store ctx right` copies all 57M rows (4.2 GB) into a scratch store on 1 domain before the merge join starts. Allowing a composite/virtual `Store` over a `Union` of tables (or streaming filtered scans) removes that 4.2 GB copy.
4. **Cost/budget-aware join choice** (`engine/plan/physical.ml` lines 158–169):
   - `Lookup_join` is chosen purely on schema uniqueness (`rows_distinct_on`), ignoring whether the right side fits in the memory budget. When `right` far exceeds the budget (e.g., `nodes` at 531M rows under `--memory 2G`) and `right` is already sorted on the join key, a `Merge_join` (sort left by `node`, stream `nodes` in place with zero copy and zero index, sort back if needed) avoids partitioning and indexing `nodes`.
5. **Pipelined `Table_file` writer & faster `Order_check`** (`engine/storage/table_file.ml` lines 68–78, `engine/storage/order_check.ml` lines 80–190):
   - `Table_file.flush` calls `wait w` before encoding the next row group, allowing at most 1 row group in flight. Using a bounded queue (e.g. 2–3 row groups encoded on pool tasks, written sequentially to `Out_channel`) keeps domains busy and overlaps encoding with upstream production.
   - `Order_check.add` runs synchronously on the main domain for every written row using list-recursive closures and bounds-checked `A.get`. Specialize the common 1-key / 2-key non-null `Int` case with `unsafe_get` (or check intra-chunk order inside the pool task and only check chunk boundaries on the main domain).
6. **Compact 32-bit integer columns (`Type.Int32` or internal representation)**:
   - Coordinates (`lon`/`lat` in `1e-7` deg fit in signed `int32`), `rings`, `polygons`, `cls`, `bucket`, `piece`, and `seq` currently occupy 8 bytes/element in memory and scratch buffers. Supporting 32-bit integer columns would halve memory footprint, cache traffic, and scratch I/O for geometry and render tables.

---

## 5. Consumer / Query-Usage Improvements

These bottlenecks live in how the OSM pipelines construct queries and consume results; most can be fixed locally with immediate wins:

| Location | Current Behavior | Impact | Recommended Fix |
| :-- | :-- | :-- | :-- |
| `osm/render/build.ml` lines 40–72 (`extent`) | Calls `centres t` (classifies 57M polygons + redundant `group_by [osm_type; osm_id]` sort) **3 times**: `Q.to_table` (materializes 57M rows in RAM just for `Table.length`), plus 2 full `Q.window` sorts on `lon` and `lat`. Called at the start of every `render-chunks` (`chunk_build.ml` line 297). | Huge startup cost & RAM spike on France (3 full scans + 5 sorts of 57M rows). | Drop the redundant `group_by` (`polygons` is already unique on `(osm_type, osm_id)`); compute 0.1%/99.9% quantiles in one parallel pass (histogram or quickselect over flat `int32` arrays). |
| `osm/render/tiers.ml` lines 626–694 (`build`) | Materializes `render/tierK-pieces` (759M vertices in tier 3) to disk, scans it 3× (totals, `group_by [cls]` sorting all 70M rows just to sum 30 classes, final `order_by [hilbert]`), then drops it. | Multi-GB redundant disk write/read, codec CPU, and a 70M-row sort for 30 counters. | Accumulate the 6 scalar totals and 30-element `class_vertices` array on the fly in a single streaming pass (or via `Q.iter_batches`) feeding the final sort/writer directly, with no `tierK-pieces` table. |
| `osm/render/line_merge.ml` lines 270–286, 490–493 | `classified` runs **7 separate `E.func`s** per line, each converting `tag_keys`/`tag_values` to lists, zipping them, and calling `Layering.oneway` 4×. `materialize` passes the lazy `lines` query to both `places` and `joined`, running `classified` twice per variant (**4× total**). `ends` allocates full vertex lists/arrays just for endpoints. | Major contributor to the 856–987 s France `line_merge` CPU. | Fuse `classified` into a single `Q.flat_map` (1 tag zip, 1 `oneway` check); share/materialize `classified` once per variant; compute bbox + hilbert inside `concat_udf` (removing 5 chained `with_column`s); read only first/last 2 vertices in `ends`. |
| `osm/routing/extract.ml` lines 32–69, 85–98, 198–199 | `ways` runs **6 separate `way_speed` `Agg.udf`s** (3 profiles × 2 directions), rebuilding `(k, v)` tag lists 6× per way and calling `p.way` twice per profile. `points` evaluates the lazy `route_rows` (`way_nodes ⋈ ways`, 693M rows) **twice** (no CTE sharing). `edges` calls `list_append` (`Eval_ref` `l @ [x]`) on 22.4M edges. | Extra 693M-row scan + semi-join, 6× tag parsing overhead, O(N) list copies on 116M points. | Combine `way_speed` into one `Agg.udf_record`; materialize or share `route_rows` (or add engine CTE/DAG support); use vectorized `Eval.List_append` (or append inside a `group_by` UDF). |
| `osm/render/chunk_build.ml` lines 259–272, 381–409 | `Q.iter_rows` calls `Row.get` 10× per feature (~700M `Schema.resolve` calls on France tier 3). `triangulate` calls `Unix.gettimeofday ()` twice and `Atomic.fetch_and_add` on a single shared atomic for *every filled polygon* across 4 domains. | High per-row overhead + cache-line bouncing on tier 3 chunk building. | Switch to `Q.iter_batches` resolving columns once per batch; accumulate triangulation time per batch/domain (or remove per-polygon syscalls). |
| `osm/geometry/assemble.ml` lines 189–202, `shapes.ml` lines 94–103 | `way_areas` runs `Q.group_by [Ways.way]` on 57M singleton groups (paying `Group_op` + `Group.column` + `record_out` per way). `Shapes.with_bbox` chains 5 `Q.with_column` (`Project`) nodes and scans `lons` and `lats` twice each. | Extra GC/stdlib overhead in `areas` (335–383 s wall) and `polygons`/`lines`. | Use a row-level transform (`Q.flat_map` or direct ring check) for singleton `way_areas`; fuse `min_lon`/`max_lon`/`min_lat`/`max_lat`/`hilbert` into one operator/expression. |

---

## 6. Recommended Roadmap (Prioritized by Effort vs. Expected Impact)

### Phase 1 — Quick, Localized Fixes (Highest ROI)
1. **Monomorphize `Column.chunk_gatherer`** (`engine/core/column.ml`) and hoist it out of the batch loop in `Sort_op.emit_sorted` (`engine/exec/sort_op.ml`).
2. **Eliminate per-row/per-group metadata overhead**: reuse `record_out` in `Flat_map_op` and `Group_op`, keep `group.inputs` as an array, make `Schema.resolve` error strings lazy, and switch `chunk_build.ml` to `Q.iter_batches` (also fixing per-polygon `gettimeofday` + shared atomic contention).
3. **Cache `Dict.find` in `Eval.Compare`** and add **dictionary-lifted 1-arg string UDFs** (for `kept_key`, `significant_key`).
4. **Fix the top consumer redundancies**: `Build.extent` (single pass, no 57M-row sorts), `Tiers.build` (drop `tierK-pieces` materialization + `cls` sort), `Extract.ways` (single `udf_record`), and `Line_merge.classified` (single fused pass).

### Phase 2 — Major France CPU & Wall-Time Reductions
1. **Fast scratch page format + Rust SIMD codecs**:
   - Strip RLE trials, zone maps, checksums, and double decode validation from `Store` scratch files; write `Bigarray`s directly without 64 KB `Bytes` copying.
   - Wire `osmk_delta_decode_i64` into `Codec.prefix_sum` and move 128-element miniblock bitpacking/unpacking, fused stats, and checksum into `kernels-rs`.
2. **Fix `lookup_join_partitioned` (`way_shapes` & `routing/points`)**:
   - Use `Table.zone` / `Table.chunk_start` instead of decoding `nodes` twice.
   - Parallelize probe partitioning across domains.
   - Buffer partition outputs to ~1 MB before flushing to disk so `Sort_op.merge_runs` runs in parallel.
   - Use O(1) division/shift `chunk_of` for uniform row groups and add a Rust batch-probe kernel for `Key_index.find`.
3. **Zero-copy list slice/array boundary for UDFs** + vectorized `Q.unnest`, `Eval.List_append`, `Eval.Coalesce`, and `Eval.If` (attacks the 20% GC + 15% stdlib share).

### Phase 3 — Larger Architectural Upgrades
1. **Hash aggregation** (with sort fallback) for `Group_by` and **CTE / DAG sharing** (or explicit materialization helpers) for reused subplans like `route_rows` and `Line_merge.classified`.
2. **Planner rewrites**: filter/project pushdown (especially through `Union`), streaming `Union` right sides in `Merge_join`, and budget-aware join strategy selection (`Lookup_join` vs. `Merge_join`).
3. **Pipelined `Table_file` writer** (multiple row groups encoding concurrently) with specialized/parallel `Order_check`.
4. **Compact 32-bit integer columns** (`Type.Int32` or internal representation) to halve memory and scratch I/O for coordinates and index columns.

---

## 7. Expected Speed-Ups (France & Île-de-France)

Estimates below are grounded in the France profiles in `bench/m10-france.md` (4 cores / 4 domains, `--memory 2G`), accounting for overlapping gains, all-core turbo drop on the laptop, and Amdahl's law (non-engine work such as geometric ring validity, triangulation, PBF zlib decoding, and Rust CCH builds).

### 7.1 Per-Stage Impact (France, 4 domains, `--memory 2G`)

| Stage | Current Baseline (wall / CPU) | After All 3 Phases (est. wall / CPU) | Expected Wall Speed-Up | What Caps Further Gains |
| :-- | --: | --: | --: | :-- |
| **`assemble`** | ~1,560 s / ~3,870 s (26 min) | **~550–720 s** / ~1,900–2,300 s (9–12 min) | **~2.2×–2.8×** | Ring assembly & geometric validity (~300 s CPU), kernel page faults & NVMe I/O |
| **`routing-graph`** | ~718 s / ~1,292 s (12 min) | **~200–280 s** / ~600–800 s (3.5–4.5 min) | **~2.5×–3.5×** | Graph edge length/time math, final sort of 22.4M edges |
| **`render-chunks`** *(incl. parallel chunk build)* | ~2,200–2,300 s / ~5,385 s (37 min) | **~1,100–1,400 s** / ~3,200–3,800 s (18–23 min) | **~1.6×–2.1×** | Simplification/shattering, triangulation, chunk encoding, serial `Line_merge` large class groups |
| **`load`** *(PBF → base)* | ~638 s / ~1,211 s (10.5 min) | **~510–550 s** (8.5–9 min) | **~1.15×–1.25×** | Dominated by PBF protobuf/zlib decoding (only table writing speeds up) |
| **`routing-pack` + `cch cells`** | ~820 s (13.5 min) | **~750–780 s** | **~1.05×** | Dominated by Rust `cch build` / `cch cells` (only the 165 s `osmq` export improves) |

- On `assemble`, the **2.2×–2.8×** wall-time reduction combines **~1.7×–2.0× less CPU** (~530–670 s saved in storage codec, ~700–1,100 s saved across GC/stdlib/eval/join, ~160–250 s saved removing redundant scans/copies) with higher concurrency (`avg_busy` rising from **~2.5 → ~3.2–3.5** cores, notably dropping `way_shapes` from 563 s to ~130–200 s and `polygons` from 293 s to ~90–130 s).
- On **in-memory extracts like Île-de-France** (`--memory 4G`, no spilling), expect roughly **1.7×–2.2×** on `assemble` (~48 s → ~22–28 s) and **1.5×–2.0×** on `routing-graph` and `render-chunks`.

### 7.2 Cumulative Speed-Up by Phase (France, 4 domains, `--memory 2G`)

| Phase | `assemble` (wall) | `routing-graph` (wall) | `render-chunks` (wall) |
| :-- | --: | --: | --: |
| **Phase 1** *(quick fixes)* | **~1.3×–1.5×** | **~1.4×–1.7×** | **~1.3×–1.5×** |
| **+ Phase 2** *(codec, partitioned join, zero-copy lists)* | **~2.0×–2.5×** | **~2.3×–3.0×** | **~1.5×–1.9×** |
| **+ Phase 3** *(hash agg, union stream, pipelined writer, `Int32`)* | **~2.2×–2.8×** | **~2.5×–3.5×** | **~1.6×–2.1×** |

---

## 8. Hardware Scaling: Hyper-Threading & Larger Machines

### 8.1 Hyper-Threading (SMT)

- **On a 4-core / 8-thread laptop with a tight memory budget (`--memory 2G`)**: setting `--domains 8` is expected to give **0% to +10% at best, and can regress performance** because:
  - Budgeted operators divide budgets by `domains`: `lookup_join_partitioned` targets `budget / (2 * domains)` (`join_op.ml` line 617, doubling partitions from ~80 to ~160), `parallel_chunks` keeps `2 * domains` row groups in flight (`pool.ml` line 134, starving sort buffers), and `Sort_op.range_rows` halves its merge cap (`sort_op.ml` line 149).
  - OCaml 5 minor GCs require an all-domain stop-the-world (STW) barrier; at 20% GC CPU with 2 domains per physical core, STW stall overhead increases.
  - Shared L1/L2 caches, laptop TDP clock throttling, and current shared locks (`Dict.find` mutex, `Dict.get` cache false sharing, `chunk_build.ml` atomic counter) eat SMT gains.
- **On desktop/server hardware with ample RAM (no spilling) after Phase 1–2 fixes**: SMT (`1.5×–2×` physical cores) can add **+15% to +25%** on memory-latency-bound and OCaml-heavy stages (`Key_index.find`, `Column.chunk_gatherer`, `Dict` lookups, page faults), with smaller gains on SIMD Rust codec loops that saturate vector ports on one thread per core.

### 8.2 Larger Machines (16–32+ Physical Cores, 64–128 GB RAM)

Moving to a larger server produces a **super-linear speed-up** on France from two separate multipliers:

1. **Eliminating spilling (`--memory 32G–64G`)**:
   - `way_shapes` (531M `nodes` + `Key_index` ≈ 21 GB) switches from `lookup_join_partitioned` to an in-memory `Lookup_join`, dropping its CPU by **~3×** (~1,157 s → ~350–400 s) before adding any cores or code fixes.
   - All external sorts run via the in-memory `parallel_groups` path (zero scratch codec CPU / NVMe I/O), and `france.db` stays resident in Linux page cache.
2. **Core scaling & structural bottlenecks past ~8–12 cores**:

| Scaling Bottleneck | Why It Caps 16–32+ Core Scaling | Fix for High Core Counts |
| :-- | :-- | :-- |
| **In-memory sort final merge** (`sort_op.ml` lines 271–273) | Sorts `d` groups in parallel, then merges them with a **single-domain loser tree** (parallel merge was disabled to save 0.5 GB at 4 cores). | Re-enable `Merge.parallel_merge` for in-memory sorts when budget allows and `domains >= 4–8`. |
| **`Table_file` writer & `Order_check`** (`table_file.ml` lines 68–124) | `Order_check.add` and `Builder.append` run on the main domain; `flush` spawns only 1 task per column (a 3-column table caps at **3 cores**). | Pipeline multiple row groups in flight; run intra-chunk `Order_check` inside pool tasks (check only chunk boundaries on main domain). |
| **`Key_index.build_chunks`** (`key_index.ml` lines 24–98) | Builds the index for 531M `nodes` entirely on **1 domain** (~15–20 s serial). | Parallelize counting, key copy, bucket directory build (and parallel radix sort when unsorted). |
| **Main-domain sink funnel** (`exec.ml`, `chunk_build.ml` lines 381–410) | Completed batches funnel sequentially through the calling domain; in `chunk_build.ml`, the main domain decodes and projects every feature via `Q.iter_rows` before handing chunks to workers. | Hand raw batches to chunk worker tasks so decoding/projection runs in parallel. |
| **`Line_merge` single-class groups** (`line_merge.ml` line 391) | All residential roads of France form 1 group on **1 core**, regardless of machine size. | Partition by connected component or coarse spatial grid before chaining. |
| **OCaml 5 GC STW & pool mutex** (`pool.ml` lines 5–86) | High allocation rates trigger frequent STW minor-GC syncs across all domains, slowing scaling past ~16–24 domains. | Phase 1–2 allocation reductions (zero-copy lists, `record_out` reuse) directly improve multi-domain scaling. |
| **NUMA (multi-socket / multi-CCD)** | Large shared structures (`Key_index`, `_strings`) allocated on one NUMA node bottleneck remote cores. | Run with `numactl --interleave=all`. |

### 8.3 Estimated France Wall Times on Larger Hardware

| Setup (France) | `assemble` | `routing-graph` | `render-chunks` |
| :-- | --: | --: | --: |
| **Current laptop: 4c / `--memory 2G` (current code)** | **26 min** (1,560 s) | **12 min** (718 s) | **~37 min** (2,250 s) |
| **Current code on 16c / 64 GB (`--memory 48G`)** | **~5–7 min** | **~2.5–3.5 min** | **~13–17 min** |
| **With review fixes on 16c / 64 GB** | **~1.5–2.5 min** | **~45–75 s** | **~5–8 min** *(~3–4 min if `Line_merge` split)* |
| **With fixes + multi-core fixes on 32c / 128 GB** | **~1–1.5 min** | **~30–50 s** | **~3–5 min** |

---

## 9. Scaling to the Whole World (`planet.osm.pbf`)

OSM Planet is roughly **15–18× France**:

| Metric | France | Planet (est.) |
| :-- | --: | --: |
| PBF input | 5.1 GB | ~75–85 GB |
| `nodes` / `way_nodes` | 531 M / 693 M | ~9.5–10 B / ~10–12 B |
| `polygons` / `lines` | 57 M / 16.5 M | ~750–850 M / ~250–300 M |
| Distinct strings (`_strings`) | 8.9 M | ~150–200 M |
| `db` (final / peak w/ scratch) | 16 GB / ~42 GB | ~250–300 GB / ~600–800 GB |
| Map `.chunks` (today / w/ delta+deflate) | 9.7 GB / ~3.0 GB | ~140–160 GB / ~45–50 GB |
| Routing vertices / edges | 17.5 M / 22.4 M | ~250–300 M / ~350–400 M |

The engine's out-of-core design, paginated `.mapidx`, and grid-based sea assembly make a full Planet build realistic on a single server, **after fixing six Planet-scale blockers**:

### 9.1 Planet Blockers & Hard Limits in Current Code

1. **Silent `int32` row-index overflows at 2.15B rows**:
   - `Key_index` (`engine/exec/key_index.ml` lines 6, 10, 51) stores `rows : B.int32s` and `dir : B.int32s`. Indexing > 2.147B rows (e.g., 10B `nodes` in memory on a 512 GB machine, or a partition exceeding 2.1B rows) silently wraps `Int32.of_int` negative.
   - `Permutation.radix` (`engine/exec/permutation.ml` lines 154–166) stores `idx : B.int32s` and reads it via signed `Int32.to_int` (same 2.147B ceiling per sort buffer).
   - **Fix**: Cap partition/buffer row counts below `2^31` or promote `rows`/`dir`/`idx` to `int64` (or unsigned `uint32` up to 4.29B) when `size >= 2^31`.
2. **Global `_strings` dictionary during `load` and process startup**:
   - `osm/base/load.ml` line 290 only commits (calling `Dict_file.persist`) at the very end of `load`. On Planet, all ~150–200M new strings live in `Dict.t.tail` (`string array` in the **OCaml heap** ≈ 15–20 GB live heap marked on every major GC), and `Dict_file.persist` (`dict_file.ml` lines 65–71) copies them all into one 5–8 GB OCaml `Buffer` before flushing.
   - On every subsequent stage, `Dict.index` (`dict.ml` lines 161–182) hashes all ~200M strings **single-threaded on 1 domain** into a ~2 GB hash table (~30–60 s serial startup per process).
   - **Fix**: Store appended tail strings in an off-heap byte buffer + offset array with incremental flushing, and either persist/parallelize `Dict.index` or separate tag keys (~100k) from tag values (~200M).
3. **`Line_merge` single-class group OOM**:
   - `osm/render/line_merge.ml` line 391 puts all ~50–80M residential roads on Earth into **one group on 1 domain**, requiring ~20–30 GB of OCaml heap in `chains_udf`. Must be partitioned by spatial cell / connected component before chaining.
4. **`Build.extent` OOM & Mercator pole / antimeridian edge cases**:
   - `osm/render/build.ml` line 60 materializes all 800M polygons via `Q.to_table (centres t)` (~25 GB RAM) just to count rows, then sorts 800M rows 5 times. Planet should use fixed Web Mercator world bounds (`[-180°, 180°] × [-85.0511°, 85.0511°]`).
   - `osm/render/format/mercator.ml` line 4 does not clamp latitude: Antarctica (`lat = -90°`) produces `-infinity`, overflowing `int_of_float` in `tiers.ml` line 282 and `labels.ml` line 13. Clamp latitude to `±85.051129°` and split polygons/coastlines crossing `±180°`.
5. **`Labels.places` unbounded global group**:
   - `osm/render/labels.ml` lines 148–202 collects all places worldwide (~3–5M) into one `group_by []` (~1–2 GB RAM, single domain). Manageable on a server, but benefits from spatial partitioning.
6. **Global routing (`cch build` / `cch cells`)**:
   - A single global graph (~250–300M vertices, ~350–400M edges) requires ~80–120 GB RAM for `cch build`, yields a ~75–90 GB `.routing` pack, and explodes the flat cell skeleton `T`. Requires the path-wise separator-tree skeleton (`bench/m10-france.md` lines 944–963) and/or splitting routing packs by landmass/continent.

### 9.2 Hardware & Build-Time Estimates for Planet

Assuming the engine/consumer fixes (Sections 2–6) and Planet blockers (Section 9.1) are in place:

| Hardware | `load` | `assemble` | `routing-graph` | `render-chunks` | **Total Map Build** *(load + assemble + render)* | Notes |
| :-- | --: | --: | --: | --: | --: | :-- |
| **16c / 64 GB / 2 TB NVMe** (`--memory 40G`) | ~2.5–3.5 h | ~1.5–2.5 h | ~45–75 min | ~3–5 h | **~7–11 hours** | `way_shapes` (~350–400 GB w/ index) runs in ~10–15 partitions; large sorts spill cleanly |
| **32c / 256 GB / 2 TB NVMe** (`--memory 180G`) | ~1.5–2 h | ~30–50 min | ~15–25 min | ~1.5–2.5 h | **~3.5–5.5 hours** | `way_shapes` runs in 2–3 partitions; most other stages fit in RAM; requires Section 8.2 multi-core fixes |
| **64c / 512 GB / 2 TB NVMe** (`--memory 400G`) | ~1–1.5 h | ~20–35 min | ~10–15 min | ~1–1.5 h | **~2.5–3.5 hours** | Even 10B `nodes` fit in RAM (with 64-bit `Key_index`); diminishing returns past ~32–48 OCaml domains |

*(Routing `cch build` + `cch cells` adds ~2–5 hours on 32–64 cores depending on FlowCutter threading and continental splitting.)*

---

## 10. Comparison with Tilemaker & Architectural Lessons

Tilemaker's [`perf/planet-3min` effort](https://github.com/systemed/tilemaker/discussions/977) builds the **entire OSM planet** (OpenMapTiles `.pmtiles`) in **3 min 08 s** on **96 threads / 178 GB RAM** (in-memory), **24 min 57 s** on **16 cores / 64 GB RAM** (`--store`), and **1 h 36 min** on **8 cores / 32 GB RAM**.

The ~15–25× wall-time gap vs. `osm-ng`'s columnar pipeline on comparable hardware is **primarily architectural rather than C++ vs. OCaml** (language/codegen alone accounts for ~1.5–2×):

### 10.1 Why Tilemaker Is Faster

| Dimension | Tilemaker (`perf/planet-3min`) | `osm-ng` Columnar Pipeline |
| :-- | :-- | :-- |
| **Data flow & persistence** | Single-pass streaming compiler (`PBF → compact stores → tiles`); drops unused tags/nodes while reading PBF. Coordinates touched **~2×**. | General-purpose columnar DB; writes, compresses, checksums, reads, decodes, joins, and sorts **~15–20 intermediate tables**. Coordinates touched **12–15+×**. |
| **Node coordinate lookup** | `SortedNodeStore` compresses sorted node chunks in place with delta + StreamVByte/varint (**~3.5–5 B/node**, ~35–50 GB for Planet; `CompactNodeStore` ~6–8 B/node). Resolves way coords directly while reading PBF; never stores `way_nodes` (10B rows). | Generic relational `way_nodes ⋈ nodes` join decoding `nodes` to flat `int64` coords + `Key_index` (**~40 B/node**), partitioning/spilling and sorting back by `(way, seq)`. |
| **Spatial organization** | Immediate bucketing into z14 tiles (with shared z8 clip pieces, PR #1001). Clipping, simplification, line merging, and encoding run **independently per tile across 96 threads** with **zero global sorts**. | Multiple **global Hilbert/key sorts** over all 57M polygons, 16.5M lines, and 70M tier-3 pieces, plus a **global** single-group `Line_merge` per road class. |
| **Memory & runtime scaling** | Flat `int32` C++ vectors + `jemalloc` + THP + memoized Lua classification (PR #993); zero GC / STW barriers, scaling cleanly to **96 threads**. | ~35% CPU in GC + stdlib (driven by `Bigarray ↔ OCaml list ↔ array` boxing and per-row name resolution); OCaml 5 STW minor-GC barriers limit scaling past ~16–32 domains unless allocation rate drops. |
| **Scope of output** | Raw MVT polygon rings (client triangulates), external pre-built `water_polygons.shp` for sea, tile-local line merging, single fixed style, no retained DB or routing. | Server-side triangulation + `Tri_codec` topology compression, OSM coastline-to-sea assembly, global line merging, queryable columnar DB, and routing graph/CCH extraction. |

### 10.2 Why Node Lookup Still Scales on 64 GB RAM (and Where It Cliffs)

Uniformly random lookups into an 80 GB mmap on a 64 GB machine would indeed thrash the SSD (billions of 4 KB page faults). Three factors prevent that in practice:

1. **In-place chunk compression**: Tilemaker's `SortedNodeStore` is **~35–50 GB** for Planet (delta + varint), not 80 GB, so it fits largely inside 64 GB of page cache. The thrashing cliff appears at **32 GB RAM** (16c/64 GB = 25 min vs. 8c/32 GB = 1 h 36 min: 4× slower for only 2× fewer cores).
2. **Temporal & changeset locality in OSM IDs**: Ways in `.osm.pbf` are ordered by `way_id` (roughly creation time), and a way's nodes usually come from the same changeset/import. Consecutive nodes of a way share the same 4 KB page / compressed chunk, and the hot working set sweeps forward as a sliding window much smaller than the full store.
3. **Partitioned joins beat `mmap` when RAM is truly smaller**: When the node store genuinely exceeds RAM, `osm-ng`'s `lookup_join_partitioned` turns random SSD page faults into **pure sequential NVMe I/O** (e.g., splitting an 80 GB table into 2–3 partitions on 64 GB RAM takes < 1 min of sequential NVMe bandwidth, then 100% in-RAM probes). Notably, `osm-ng`'s `Column_file` **already stores `nodes` delta+bitpacked on disk at ~4–5 B/node** — it only inflates to ~40 B/node when fully decoded into `int64` bigarrays + `Key_index` in RAM.

### 10.3 High-Leverage Lessons Applicable to `osm-ng`

Even while preserving `osm-ng`'s clean general-purpose columnar DB model, four of Tilemaker's core wins translate directly:

1. **Compact `int32` coordinates and/or compressed-miniblock node lookup**: Storing `lon`/`lat` as `int32` (~8–12 B/node) shrinks France `nodes` from ~21 GB to ~4.5 GB (fitting in RAM) and cuts Planet `way_shapes` on 64 GB to 2–3 sequential partitions. Alternatively, probing sorted `nodes` chunks directly through their already-compressed 128-element miniblocks (~4–5 B/node) with a small decoded-miniblock cache exploits OSM ID locality just like Tilemaker's `SortedNodeStore` (~2 GB for France, ~40–50 GB for Planet).
2. **Coarse spatial bucketing (e.g., z8 / top Hilbert prefix) early in `render`**: Partitioning features into coarse spatial cells once allows `Line_merge`, shattering (including shared coarse clip pieces, akin to Tilemaker PR #1001), triangulation, and chunk encoding to run per-cell across all domains with small in-memory Hilbert sorts instead of global external sorts.
3. **Eliminate throwaway materialized tables & use fast scratch I/O**: Stop materializing `tierK-pieces` (and fuse stages whose intermediate tables are not queried independently), and strip archival codec/checksum overhead from ephemeral scratch spills.
4. **Flat zero-copy geometry + memoized tag predicates**: Eliminating `Bigarray ↔ list` boxing at UDF boundaries and lifting tag predicates over dictionary codes (mirroring Tilemaker PR #993's Lua memoization) attacks the 35% GC/stdlib tax and unlocks scaling to higher domain counts.

---

## 11. Unimplemented Ideas Still Relevant from the Original Architecture Doc

Comparing the current implementation against the starting architecture (`Columnar OSM Database & Offline Web Mapping Architecture.md`) shows that most of the vision was realized (SoA list columns, fixed-point `1e-7` coords, Hilbert sorting, `first_node`/`last_node` endpoint retention, Strategy B partitioned lookup join + loser tree, `sorted_by`/`unique`/`monotone` property tracking, LOD-tiered Hilbert R-tree chunks, build-time triangulation, label anchors, nested-dissection CCH cells + skeleton `T`, content-addressed OPFS sync). However, several high-leverage design elements from the original doc were skipped or simplified and remain directly relevant:

### 11.1 Engine & Storage Elements

| Original Doc Design | Reference | Current Gap & Value |
| :-- | :-- | :-- |
| **`int32` coords, `uint32` offsets, compact ID widths** | §2 (L58–69), §3 (L144), §6 (L417) | All integers are stored as `int64` in RAM and scratch buffers. Switching coordinates and indices (`lon`, `lat`, `rings`, `polygons`, `seq`, `cls`, `bucket`) to 32-bit halves memory/scratch traffic. |
| **SIMD BP128 / StreamVByte codecs + monomorphized kernels + `_mm_prefetch`** | §3 (L195), §4 (L269), §6 (L415) | `page.ml` adopted the 128-element miniblock layout (BP128) but runs it in scalar OCaml (23% of France CPU); `Key_index.find` lacks batch prefetching; `Column.chunk_gatherer` was left polymorphic. |
| **Zero-copy Arrow `List<i32>` UDF boundary** | §4 (L258, L271) | Internal buffers are Arrow-style `(offsets, values)`, but UDFs still box every list through `Bigarray → OCaml list → array → list → Builder` (35% GC + stdlib CPU). |
| **Separate `key_id` (`u16`) / `val_id` (`u32`) dicts + promoted columns / compiled style classes + row-group tag bundles** | §2 (L71–97), §6 (L408), §9.3 (L656) | Currently all keys (~100k) and values (~9M France / ~200M Planet) share one `_strings` dict and tags are re-zipped/re-classified across `ways`, `build`, `tiers`, `line_merge`, and `labels`. Splitting key vs. value dicts eliminates the Planet `_strings` startup cliff; compiling style classes / tag bundles once eliminates repeated tag parsing. |
| **Early semi-join pruning of `way_nodes` before `way_nodes ⋈ nodes`** | §3 (L146–177) | Implemented in `routing/extract.ml`, but `assemble.ml` (`way_shapes`) still joins all `way_nodes` before filtering to significant ways + active relation members (modest win on building-dense France; major win on selective/filtered builds). |
| **`partitioned_by` & `has_nulls` planner properties** | §4 (L268) | Tracking `partitioned_by` avoids merging partitioned joins/sorts back into a single global stream before another operator; static `has_nulls` avoids runtime validity checks. |
| **Omit redundant ring-closing vertices (`IS_CLOSED` flag)** | §6 (L407) | Independently confirmed in `bench/m10-france.md` (closing vertices are 5.7% of all map points and 13.5% of building points). |
| **Two-tier page granularity (65k row groups → 256–1k sub-pages) & relative `u16` L0 bboxes** | §5 (L330–355), §6 (L418) | Relevant if the columnar DB is queried interactively (point-in-polygon, K-NN, tight viewport reads) rather than only batch-scanned at 65,536-row granularity. |
| **Skew detection for giant groups/keys** | §3 (L239) | Directly applies to `Line_merge`'s single-group residential road class and huge boundary relations. |

### 11.2 Application & Delivery Elements (Next Milestones)

- **Offline Search & Geocoding** (§9.1, L629–636): build-time admin-hierarchy spatial join via the R-tree, compact FST prefix index + postings in Wasm, and street-grouped house-number compression.
- **Routing Realism** (§9.2, L638–649): selective junction expansion for turn restrictions (< 10% of intersections), DEM elevation with bridge/tunnel interpolation + hysteresis deadband, and named cycle/hiking route relations (`route=bicycle`/`hiking`).
- **Pinning CCH Cell Partitions for Incremental Updates** (§9.4, L663–664): pinning top-level geographic cell assignments across monthly OSM snapshots so small road edits don't shift nested-dissection separators and invalidate cached `.rchunks` on clients.

---

## 12. Measured Results After Phases 1–3 (Commits `7233ae4`, `df08bdb`, `35c0ce8`)

All three phases were implemented and verified for **100% byte-identical outputs** across all unit/property/oracle/out-of-core tests (258/258 byte-identical DB files across budgets and domains), Luxembourg (`lux.chunks`, `lux.map`, `lux.mapidx`), and Île-de-France (`geometry/` diff across `--memory 4G` vs. `--memory 160M`).

### 12.1 Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, `--profile release`)

Compared against the baseline figures recorded in `bench/m10-france.md`:

| Stage | Baseline (`bench/m10-france.md`, wall / CPU) | **After Phases 1–3 (wall / CPU)** | **Speed-Up (wall / CPU)** | Instructions / Cycles (`perf stat`) |
| :-- | --: | --: | --: | --: |
| **`load` (4G)** | 31.9 s / 81.8 s | **13.2 s / 36.0 s** | **2.42× / 2.27×** | 276.9 B / 140.7 B |
| **`routing-graph` (4G)** | 42.5 s / 73.9 s | **12.1 s / 35.3 s** | **3.50× / 2.09×** | 261.3 B / 122.8 B |
| **`assemble` (4G)** | 68.6 s / 173.5 s *(47–50 s / 158–168 s post-m10)* | **39.3 s / 119.7 s** *(peak anon 2.55 GB)* | **1.75× / 1.45×** *(1.25× vs. post-m10)* | 674.1 B / 323.2 B |
| **`assemble` (160M, spilling)** | 83.7 s / 225.2 s *(peak anon 1.07 GB)* | **61.2 s / 156.7 s** *(peak anon **0.56 GB**)* | **1.37× / 1.44×** *(−48% anon RAM)* | 822.8 B / 412.1 B |
| **`render-chunks` (4G)** | 110–116 s / 255–275 s | **79.8 s / 246.4 s** *(tier 3: 49.6 s; chunks: 26.7 s wall)* | **1.42× wall** | 1,202.9 B / 581.7 B |
| **Total (all 4 stages @ 4G)** | **253–259 s / 584–604 s** | **144.4 s / 437.4 s** | **1.77× wall (−43%) / 1.36× CPU** | — |

Per-stage `assemble` (Île-de-France, `--memory 4G`, 4 domains):

| Stage | Baseline (`m10-france.md`, wall / CPU) | **After Phases 1–3 (wall / CPU)** | Speed-Up |
| :-- | --: | --: | --: |
| `way_shapes` | 16.5 s / 26.1 s *(7.4 / 27.1 s post-m10)* | **4.58 s / 16.22 s** | **3.6× wall / 1.6× CPU** |
| `ways` | 9.3 s / 27.3 s | **4.60 s / 13.59 s** | **2.0× wall / 2.0× CPU** |
| `areas` | 17.2 s / 57.8 s | **12.88 s / 41.70 s** | **1.34× wall / 1.39× CPU** |
| `polygons` | 12.3 s / 26.2 s | **8.99 s / 24.12 s** | **1.37× wall** |
| `lines` | 4.2 s / 9.7 s | **2.63 s / 6.90 s** | **1.60× wall / 1.41× CPU** |
| `points` | 5.3 s / 14.9 s | **2.73 s / 8.05 s** | **1.94× wall / 1.85× CPU** |

### 12.2 Post-Phase-3 `perf` Profile Highlights (Île-de-France, `--memory 4G`, 4 domains)

- **Storage codec collapsed from 17–23% down to ~3.2% in `assemble` and ~1.2% in `render-chunks`** (`osmk_unpack_i64` 2.14%, `osmk_checksum_i64` 1.10%; `min_max`, `pack`, `runs_of`, `pack_bits`, `unpack_bits` all fell below 1%).
- **GC share dropped from ~20% down to ~12.4% in `assemble` and ~9.2% in `render-chunks`**.
- **Top remaining hotspots surfaced by the new profiles**:
  1. **`render-chunks` — polymorphic `compare_val` (5.16% #1 symbol!)**: unspecialized `compare` calls inside rendering/geometry sorting and maps.
  2. **`render-chunks` — `caml_string_equal` (1.57%) + `Schema.resolve` (1.34%)**: per-row `Row.get` column lookup inside `Q.flat_map` callbacks (would vanish with a batch-scoped column handle or `Q.flat_map_batch`).
  3. **Memory bandwidth & allocation in `assemble`**: `do_some_marking` (7.66%), `pool_sweep` (3.66%), `osmk_key_index_probe` (2.44%), `Column.append` (2.37%), `caml_uniform_array_make` (2.22%), `Column.gather_chunks_i64` (1.74%), `Column.gather` (1.64%) — directly addressable by compact 32-bit integer columns (`lon`/`lat`/`rings`/`polygons`) and software prefetching in `osmk_key_index_probe`.

### 12.3 Perf-Surfaced Wins Pass (Post-Phase-3)

Addressing the three hotspots surfaced in §12.2:
1. **Eliminated polymorphic `compare_val` and `Hashtbl` churn**:
   - Replaced polymorphic `List.assoc_opt` / `List.mem` on tag lists in `osm/render/{style,layering,label_style,line_merge}.ml` and `osm/geometry/rules.ml` with monomorphic `String.equal` lookups and `String_tbl`.
   - Eliminated polymorphic `compare`/`=`/`<>` and per-feature `Int_tbl.create` / `Array.make 256 0` allocations in `osm/render/format/tri_codec.ml` (packed 60-bit triangle normalization, zero-alloc `is_identity_walk`, inline small-polygon `twins`/`apex` fast paths for `n <= 24` / `nt <= 16`, reusable round-trip scratch buffers on `writer`), plus typed comparators / `Int_tbl` in `spatial/geom/{ring_assembly,simplify,clip,predicates}.ml`, `osm/render/{chunk_build,tiers,labels,line_merge}.ml`, `osm/render/format/{label_place,map_labels,map_chunk}.ml`, and `engine/storage/order_check.ml`.
   - Added a `k = 1` zero-`Hashtbl` fast path in `Ring_assembly.stitch` and `Ring_assembly.assemble` (covering ~97% of OSM polygons).
2. **Eliminated per-row `Schema.resolve` and `caml_string_equal`**:
   - Added 0-based `index : int` to `Expr.column_ref` (`Table.column`), enabling an O(1) direct-slot fast path in `Expr.record_set` / `Expr.record_set_int_array` and integer-keyed `Expr.same_ref`.
   - Added `Q.flat_map_batch` so callbacks resolve `Batch.column` once per 4,096-row batch instead of per row, and wired it into `tiers.ml` (`runs`, `transform`), `labels.ml` (`areas`, `label_ways`, `chains`, `build`), `line_merge.ml` (`classified`, `ends`), `shapes.ml` (`assemble_way`, `with_bbox`), and `extract.ml` (`edge_len`), plus `Q.iter_batches` in `chunk_build.ml`.
3. **3-stage pipelined software prefetching in `osmk_key_index_probe`** (`kernels-rs/src/lib.rs`): `_mm_prefetch` (`_MM_HINT_T0`) 16 probes ahead for `dir[b]` and 8 probes ahead for `keys`/`rows` via a stack ring buffer.

Measured on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, `--memory 4G`, NVMe disk, **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, `idf.mapidx`):

| Stage | Post-Phase-3 (wall / CPU) | **After Perf Pass (wall / CPU)** | **Delta vs. Phase 3** | **Total Speed-Up vs. Baseline** | Instructions / Cycles (`perf stat`) |
| :-- | --: | --: | --: | --: | --: |
| **`assemble` (4G)** | 39.3 s / 119.7 s | **32.1 s / 93.1 s** *(areas: 8.87 s / 29.4 s; polygons: 7.52 s / 19.2 s)* | **−18% wall / −22% CPU** | **2.14× wall / 1.86× CPU** | 638.0 B / 314.2 B |
| **`render-chunks` (4G)** | 79.8 s / 246.4 s | **53.8 s / 167.3 s** *(tier 3: 29.6 s CPU; chunks: 18.9 s wall; lines: 29.2 s CPU)* | **−33% wall / −32% CPU** | **2.10× wall / 1.58× CPU** | 1,016.5 B / 460.0 B *(−186 B inst / −122 B cyc)* |
| **Total (all 4 stages @ 4G)** | 144.4 s / 437.4 s | **114.0 s / 337.7 s** *(load 15.0 s, routing 13.1 s on NVMe)* | **−21% wall / −23% CPU** | **2.25× wall (−56%) / 1.76× CPU** | — |

In the updated `render-chunks` `perf` profile, `caml_string_equal`, `Schema.resolve`, and `caml_hash` all dropped below 0.8%, and `compare_val` dropped from 5.16% of 581.7 B cycles to 2.05% of 460.0 B cycles (**−68% absolute cycles**).

### 12.4 Option A — `Tri_codec` Fast Paths & Zero-Boxing Dictionary-Code Tag Classification

1. **`Tri_codec` scratch reuse & canonical fast paths** (`osm/render/format/tri_codec.ml`):
   - Added zero-allocation canonical fast paths in `add_feature` for single triangles (`n = 3`) and 2-triangle 4-vertex quads (`n = 6`, covering the majority of OSM buildings).
   - Skipped redundant second `trace`/`fans` on single-loop polygons (`nl = 1 && !ncomp = 1`), reused encoder/round-trip scratch arrays on `writer`, used insertion sort for `nt <= 16` in `normalise_packed_into`, and copied `w.rt_topo` via `Buffer.add_buffer` instead of encoding twice.
2. **Zero-boxing dictionary-code tag classification**:
   - Added `Slice.String_list_codes` (`engine/core/slice.ml{,i}`, `engine/engine.ml{,i}`) exposing direct read-only access to `int32` dictionary codes of `string list` columns.
   - Added per-domain dictionary-cached compiled matchers: `Rules.compile_way_kind` (`Assemble.ways`), `Style.compile_classifier` (`Build`, `Tiers`, `Line_merge`, `Labels`), `Layering.compile` + `Line_merge.compile_state`, and `Label_style.compile_text`, plus pushing `in_tier` into `Tiers.areas` and replacing list-decoding `one_part`/`no_polygon` with `E.list_length`.

Measured on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, `--memory 4G`, NVMe disk, **100% byte-identical MD5s**):

| Stage | Commit `525df9c` (wall / CPU) | **After Option A (wall / CPU)** | **Delta vs. `525df9c`** | **Total Speed-Up vs. Baseline** | `perf stat` (inst / cycles) |
| :-- | --: | --: | --: | --: | --: |
| **`render-chunks` (4G)** | 53.8 s / 167.3 s | **47.7 s / 145.8 s** *(tier 3 chunks: 14.5 s wall / 50.5 s CPU; labels: 11.3 s CPU)* | **−11.4% wall / −12.8% CPU** | **2.37× wall / 1.82× CPU** | 908.4 B / 459.5 B *(−108 B inst)* |
| **`assemble` (4G)** | 32.1 s / 93.1 s | **33.8 s / 98.6 s** *(instructions −4.8 B; `pool_sweep` 4.05% → 3.08%)* | −0.7% inst | **2.03× wall / 1.76× CPU** | 633.3 B / 337.4 B |
| **Total (all 4 stages @ 4G)** | 114.0 s / 337.7 s | **109.6 s / 316.9 s** *(load 15.1 s, routing 13.1 s on NVMe)* | **−3.9% wall / −6.2% CPU** | **2.34× wall (−57%) / 1.87× CPU** | — |

In `render-chunks`, `Array.maxson`, `Tri_codec.trace`, `Tri_codec.next`, `Dict.get`, `Column.get`, `Column.add`, and `caml_apply2` all dropped below 0.9%, `caml_uniform_array_make` fell from 2.79% to 2.17%, and `pool_sweep` fell from 3.83% to 3.00%.

### 12.5 Option B — Transparent 32-Bit Integer Columns (`Column.Ints32`) & `Line_merge` Optimizations

1. **Rust & OCaml `int32` decode/narrowing kernels** (`kernels-rs/src/lib.rs`, `engine/kernels/*`):
   - Added `osmk_unpack_i32`, `osmk_delta_decode_i32`, and `osmk_try_narrow_i64_to_i32` (plus OCaml reference fallbacks), verified across all bit widths and edge cases in `test/test_kernels.exe` (13/13).
2. **Transparent `Column.Ints32` backing** (`engine/core/column.ml{,i}`, `engine/storage/{page,column_file,order_check}.ml`, `engine/exec/{permutation,keys,merge,key_index,join_op,group_op,eval}.ml`, `spatial/rtree/rtree.ml`):
   - Added `Ints32 : B.int32s -> int data` under the same `int Column.t` type (zero public API change, 100% archival DB format compatibility).
   - `Column.Builder` lazily allocates either `int32` or `int64` on first write (`init_cap` preserved on promotion) and promotes in-place to `int64` only when a value falls outside signed 32-bit.
   - `Page.decode ?zone` unpacks `frame`/`delta` pages directly into `B.int32s` when the column's zone map fits in 32-bit (zero `int64` temp buffer), and narrows unzoned `List Int` elements (`lons`, `lats`, `rings`, `polygons`) via `try_narrow_i64_to_i32`.
   - Scratch spills (`~fast:true`) encode `Ints32` with tag `4L` (`plain32`, packing two `int32`s per 64-bit word, halving scratch spill volume); archival writes (`~fast:false`) preserve the byte-identical on-disk format.
   - Added native `Ints32` fast paths in `Column` (`get`, `get_int_array`, `int_list_min_max_opt`, `sub`, `append`, `add_from`, `add_int_array`, `gather`, `chunk_gatherer`, `comparator`, `equality`), `Order_check`, `Permutation`, `Keys`, `Merge`, `Join_op`, `Group_op`, and `Eval`.
3. **`Line_merge` optimizations** (`osm/render/line_merge.ml`):
   - Replaced `List.map` + `Record.set` in `links` and `places` with `Record.set_int_array`, and added a singleton (`Group.length g = 1`) zero-copy fast path in `concat_udf` (~475K lines skip sort/list/concat copy).

Measured on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, NVMe disk, **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, `idf.mapidx`, and byte-identical `geometry/` `.col` files across 4G vs. 160M):

| Stage | Peak Anon RAM (Before → **After Option B**) | `perf stat` Inst / Cycles (Before → **After Option B**) | Wall / CPU (After Option B) |
| :-- | --: | --: | --: |
| **`load` (4G)** | — | 305 B / — → **293.6 B / 147.2 B** | 14.8 s / 40.5 s *(cool)* |
| **`assemble` (4G)** | `polygons` 2.55 → **1.76 GB (−31%)**<br>`areas` 1.12 → **0.68 GB (−39%)**<br>`lines` 0.67 → **0.50 GB (−25%)** | 633.3 B / 337.4 B → **641.9 B / 311–328 B** | 31.7–37.5 s / 91.3–108.6 s |
| **`render-chunks` (4G)** | `tiers/chunks` 2.70 → **1.73 GB (−36%)**<br>`lines joined` 0.63 → **0.38 GB (−40%)** | 908.4 B / 459.5 B → **893.6 B / 417.8 B (−9.1% cyc)** | 49.0–49.7 s / 151.8–153.9 s *(`lines joined`: 26.4 s CPU)* |
| **`routing-graph` (4G)** | `vertices` 1.09 → **0.75 GB (−31%)**<br>`edges` 0.94 → **0.67 GB (−29%)**<br>`points` budget 1.42 → **1.08 GB** | 261.3 B / 122.8 B → **254.9 B / 111.9 B (−8.9% cyc)** | 14.5–15.0 s / 41.5–42.7 s |
| **`assemble` (160M, spilling)** | `scratch` **1.39 GB** | 822.8 B / 412.1 B → **796.8 B / 389.9 B (−5.4% cyc)** | **51.1–56.4 s / 124.4–137.9 s** *(vs. 61.2 s / 156.7 s post-Phase-3; **1.5–1.6× wall** vs. baseline)* |

Across the full pipeline, transparent `Column.Ints32` cut peak anonymous memory by **30–40%** in `assemble`, `render-chunks`, and `routing-graph` while cutting CPU cycles by **5–9%** across `render-chunks`, `routing-graph`, and spilling `assemble` (160M).

### 12.6 Comparison Against Section 7 Expectations

Comparing cumulative verified Île-de-France results through commit `881c14b` (`--domains 4`, NVMe) against the Section 7 projections:

| Stage | §7 Expected (IdF 4G / France 2G) | **Measured on IdF** (Baseline → `881c14b`) | Assessment |
| :-- | --: | --: | :-- |
| **`load` (4G)** | 1.15×–1.25× | 31.9 s → **13.2–14.8 s** (**2.2×–2.4× wall**, 2.1×–2.3× CPU) | **Far above target** — Rust codecs, pipelined `Table_file`, fast `Words.output`, and zero-alloc `Order_check` removed almost all storage-write CPU (PBF zlib was ~50%, not ~80%). |
| **`routing-graph` (4G)** | 1.5×–2.0× *(2.5×–3.5× spilling)* | 42.5 s → **12.1–14.5 s** (**2.9×–3.5× wall**, 1.8×–2.1× CPU, −30% RAM) | **Far above target** — reached the upper bound of the spilling France estimate even in-memory (fused `way_speed`, `route_rows` sharing, Rust `Key_index` prefetch, `Ints32`). |
| **`render-chunks` (4G)** | 1.5×–2.0× *(1.6×–2.1× France)* | 110–116 s → **47.7–49.7 s** (**2.28×–2.37× wall**, 1.75×–1.82× CPU, −36% RAM) | **Above target** — Option A (`Tri_codec` canonical fast paths + dictionary-code tag matchers) and Option B (`Ints32` + `Line_merge`) pushed past §7's upper bound. |
| **`assemble` (4G)** | 1.7×–2.2× *(~48 s post-m10 → 22–28 s)* | 68.6 s *(47–50 s post-m10)* → **31.7–33.8 s** (**2.16× vs. baseline**, **1.5× vs. post-m10**, −31% RAM) | **On target vs. baseline; ~20% shy of aggressive post-m10 target** — OCaml geometric work (`areas` ring assembly/validity) and Linux `sys` time (19–20 s of page faults/`munmap`) now dominate. |
| **`assemble` (160M, spilling)** | 2.2×–2.8× *(France 2G est.)* | 83.7 s → **51.1–56.4 s** (**1.5×–1.64× wall**, **1.63×–1.81× CPU**) | **Below France 2G projection** — `way_shapes` spilling is a smaller fraction on IdF than on France (36% of France wall time), plus 27 s of kernel `sys` time and `polygons` 160M sort-buffer over-budget churn (`883x`). |
| **Total (all 4 stages @ 4G)** | ~1.6×–2.0× | **253–259 s → ~106–113 s** (**~2.3×–2.4× wall**, **−57% total time**, **−30–40% peak RAM**) | **Exceeded overall §7 expectations.** |

### 12.7 Track 1 Fixes & Track 2 Sprint 1 (Commit `bbae543` + Working Tree)

1. **Track 1 — 160M `polygons` overshoot fix (`bbae543`) & `OCAMLRUNPARAM` check**:
   - Added adaptive `?window_fn` to `Pool.map_ordered` and capped `Exec.parallel_chunks` to ~1/3 of the memory budget based on observed chunk size (preventing 8 in-flight scan chunks from starving `Sort_op` under tight budgets, while staying at `2 * domains` at 2G/4G).
   - Made `Sort_op.push` await in-flight `pending` spill runs before forcing over budget and capped spill runs to ~1/3 budget once spilling starts for pipelined overlap.
   - Cut IdF `assemble` (160M) `polygons` peak anon RAM from **0.97 GB → 0.36 GB (−63%)**, `polygons` CPU **24.3 s → 16.9 s (−30%)**, and total `assemble` 160M to **47.9 s wall / 104.0 s CPU** (100% byte-identical `.col` files vs. 4G).
   - Measured `OCAMLRUNPARAM="s=2M"`: cuts `assemble` (4G) by **−7.9% cycles** (**29.3 s wall / 85.7 s CPU**, 304.8 B cycles), while slightly increasing `render-chunks` cycles (+1.5%, −13 B inst) because 4 × 16 MB minor heaps exceed L3.
2. **Track 2.4 — Parallel `load` block prep, per-block `Dict.remap_codes`, and unified `Engine_pool.Pool`**:
   - Added `Dict.remap_codes` (single lock + lazy per-source-dict remap array, preserving exact first-seen string order) in `Column.Builder.append` when `s.dict != src.dict`, eliminating ~47M per-row `Dict.add` lock/hash lookups on IdF (~800M on France).
   - Added `Osm_pbf.Reader.map_with` and split `Load.add_block` into pure `prepare_block` (running `owners`, `owner_only` without throwaway `seq` arrays for tags, tag sorting, `int32` permutations, and `Column.ints_of_int32s` via `of_ints32` inside `Engine_pool.Pool` workers) + ordered `write_prepared`, removing the second private domain pool.
   - Cut IdF `load` (4G) from **13.8–14.8 s → 8.59–8.98 s wall** (**−38% cycles**, **−32.5% instructions**: 293.6 B → **198.2 B**, **3.6×–3.7× wall** vs. baseline), verified 100% byte-identical 1-domain vs. 4-domain on Luxembourg.
3. **Track 2.1a — Fast C `memcpy` `plain32` pack/unpack & `Strings` `plain32` scratch spills**:
   - Added `caml_words_pack_i32` / `caml_words_unpack_i32` (`memcpy`) in `engine/storage/words_stubs.c` and encoded `Column.Strings` codes with `plain32` (`4L`) on `~fast:true` scratch spills (halving string scratch spill volume without duplicate `mmap` PTE faults).
   - Cut IdF `assemble` (160M) instructions to a new low of **769.6 B** (down from 782.3 B / 796.8 B Option B / 822.8 B post-Phase-3).
4. **Track 2.2 — `Slice.Int_list`, `Record.copy_from`, `Tiers` tier-3 zero-copy passthrough & bbox pre-drop, and `Line_merge`**:
   - Added `Slice.Int_list` (zero-alloc read-only `int list` view) and `Record.copy_from` (direct `Slice → Column.Builder` copy via `Builder.add_from`).
   - Wired `Record.copy_from` + precomputed bbox/Hilbert reuse into `Tiers.transformed` (tier-3 ~98% single-cell fast path, cutting tier 3 `tier s` **29.1 s → 23.7 s CPU (−18.5%)**), exact unsnapped bbox pre-drop for tiers 0–2, `Tiers.joined` (`runs`), and `Line_merge` (`classified` non-reversed lines, `ends` via `Slice.Int_list`, singleton `concat_udf`, cutting `lines joined` **26.4 s → 23.9 s CPU**).
   - Cut `render-chunks` (4G) instructions to **879.9 B** (down from 894.4 B) with **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, and `idf.mapidx`.

### 12.8 Track 2 Sprint 2 — Hot Geometry Kernels & Allocator `mallopt`/`malloc_trim` Fix

1. **Zero-alloc geometry fast paths & reusable DLS scratch buffers**:
   - `spatial/geom/predicates.ml{,i}`: added exact zero-allocation `n = 3` and `n = 4` (strictly convex + concave) fast paths and per-domain (`Domain.DLS`) reusable sweep-line scratch buffers (with insertion sort for `n <= 24`) to `ring_self_intersects`, plus direct `int array` entry points (`ring_sign_arrays`, `ring_self_intersects_arrays`).
   - `spatial/geom/ring_assembly.ml` & `osm/geometry/shapes.ml`: added a zero-`Bigarray` single-closed-way fast path in `Shapes.assemble_way` (eliminating ~25M C-heap `Bigarray` allocations + custom-block GC finalizers across 3.7M `areas`), plus a `k = 1` fast path in `Ring_assembly.assemble` and fast-path `diagnostic_kinds [] = ""`.
   - `spatial/geom/triangulate.ml`: added exact zero-allocation `n = 3` and strictly-convex `n = 4` earcut fast paths and a per-domain (`Domain.DLS`) reusable `Triangulate.t` with lazy `z`/`prevz`/`nextz` (only allocated/touched for `n > 80`), eliminating ~33M per-polygon array allocations in tier 3.
2. **Eliminated the 16–25 s Linux kernel `sys` time (`engine/exec/{exec.ml,memory_stubs.c}`)**:
   - Replaced the hardcoded `mallopt(M_MMAP_THRESHOLD, 16384)` (which forced every 4K–65K batch `Bigarray` through `mmap`/`munmap` + zero-page faults + cross-domain TLB shootdowns: ~7.8M page faults / 21 s `sys` on IdF `assemble`) with a budget-scaled threshold (`min 8 MB (max 512 kB (budget / 64))`) plus `malloc_trim(0)` at query boundaries (`with_ctx`), releasing free arena pages via `MADV_DONTNEED` between stages (peak anon drops to `0.09–0.10 GB` on idle stages).

Measured on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, NVMe, zero env vars, **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, `idf.mapidx`):

| Stage | Baseline (`m10-france.md`, wall / CPU) | Post-Phase-3 (`perf` inst / cyc) | **After Track 2 Sprint 2 (wall / CPU)** | **`perf stat` (inst / cycles / sys)** | **Total Speed-Up vs. Baseline** |
| :-- | --: | --: | --: | --: | --: |
| **`load` (4G)** | 31.9 s / 81.8 s | 276.9 B / 140.7 B | **8.6–10.0 s / 24.6–28.6 s** | **200.3 B / 95.2 B / 0.9 s** | **3.2×–3.7× wall / 2.9×–3.3× CPU** |
| **`assemble` (4G)** | 68.6 s / 173.5 s *(48 s post-m10)* | 674.1 B / 323.2 B | **25.3 s / 71.4 s** *(`areas`: 5.2 s / 15.4 s; `polygons`: 5.4 s / 15.9 s)* | **486.5 B / 234.5 B / 4.1 s** *(−79% faults)* | **2.71× wall / 2.43× CPU** *(1.90× vs. post-m10)* |
| **`render-chunks` (4G)** | 110–116 s / 255–275 s | 1,202.9 B / 581.7 B | **45.8 s / 136.1 s** *(tier 3 `tier s`: 18.9 s CPU)* | **830.6 B / 372.1 B / 4.9 s** *(−36% cyc vs. P3)* | **2.47× wall / 1.95× CPU** |
| **`routing-graph` (4G)** | 42.5 s / 73.9 s | 261.3 B / 122.8 B | **13.6 s / 38.6 s** | **247.1 B / 99.6 B / 1.9 s** | **3.14× wall / 1.91× CPU** |
| **Total (all 4 @ 4G)** | **253–259 s / 584–604 s** | — | **94.6 s / 274.7 s** *(under 95 s!)* | — | **2.70× wall (−63%) / 2.16× CPU** |
| **`assemble` (160M, spilling)** | 83.7 s / 225.2 s *(1.07 GB anon)* | 822.8 B / 412.1 B | **44.3 s / 94.3 s** *(peak anon **0.49 GB**)* | **601.1 B / 266.9 B / 6.7 s** *(−35% cyc vs. P3)* | **1.89× wall / 2.39× CPU** *(−54% anon RAM)* |

### 12.9 Full France End-to-End Validation (`france-261203.osm.pbf`, Commit `4af0fb5`)

Measured on full France (`france-261203.osm.pbf`, 5.13 GB, 530.6M nodes, 693.2M `way_nodes`, 57.0M polygons, 16.5M lines, 4 domains, `--memory 4G` for `load` and `--memory 2G` for `assemble`/`routing-graph`/`render-chunks` — matching `bench/m10-france.md`):

- **100% bit-for-bit identical `france.chunks`** across all **9,726,984,728 bytes** (86,656 chunks, 758.9M points, 358.3M triangles, MD5 `1ba84cde2fac6a1f36c14ffe140d54b7`) against the pre-optimization reference `france.chunks`.

| Stage (France, 4 domains) | Baseline (`m10-france.md`, wall / CPU) | §7 Target (wall / CPU) | **Measured (`4af0fb5`, wall / CPU)** | **Speed-Up (wall / CPU)** | `perf stat` (inst / cycles / `sys`) |
| :-- | --: | --: | --: | --: | --: |
| **`load` (4G)** | 638 s / 1,211 s | 510–550 s | **164.5 s / 437.8 s** *(2.7 min)* | **3.88× / 2.77×** | 2.85 T / 1.34 T / 12.3 s |
| **`assemble` (2G)** | 1,560 s / 3,870 s | 550–720 s / 1,900–2,300 s | **1,364.6 s / 1,508.5 s** *(non-`way_shapes`: 593 s wall)* | **1.14× wall / 2.57× CPU** | 11.29 T / 4.76 T / 90.4 s |
| **`routing-graph` (2G)** | 718 s / 1,292 s | 200–280 s / 600–800 s | **444.5 s / 745.3 s** *(7.4 min)* | **1.62× / 1.73×** | 4.85 T / 2.11 T / 45.5 s |
| **`render-chunks` (2G)** | ~2,250 s / 5,385 s | 1,100–1,400 s / 3,200–3,800 s | **1,393.9 s / 3,373.5 s** *(23.2 min; `Line_merge`: 419 s CPU; `tier 3` chunks: 309 s wall; `labels`: 637 s CPU)* | **1.61× / 1.60×** | 18.21 T / 8.87 T / 78.7 s |
| **Total (all 4 stages)** | **5,166 s (86 min) / 11,758 s** | ~2,400–2,900 s | **3,367.5 s (56 min) / 6,065.1 s** | **1.53× wall / 1.94× CPU** | — |

**Three France-scale findings surfaced by this run** (invisible on in-memory Île-de-France):
1. **Uncompressed `~fast:true` scratch I/O bottleneck in `way_shapes` & `routing/points`**: `assemble` CPU (`1,508.5 s`) already **beat §7's CPU target (`1,900–2,300 s`) by 25%**, and `routing-graph` CPU (`745.3 s`) landed inside §7's CPU target (`600–800 s`). However, `way_shapes` burned only `428.2 s` CPU across **`772.0 s` wall (0.55 cores busy)** and `polygons` `241.1 s` CPU across `218.6 s` wall because `~fast:true` uncompressed `plain`/`plain32` scratch wrote **25.14 GB** to NVMe (overflowing Linux page cache and saturating NVMe I/O). Switching `~fast:true` scratch to **1-pass Rust SIMD bitpacking** (`frame`/`delta` with no RLE trials, no zone map, no checksum) should shrink France scratch ~3× (**25 GB → ~8–9 GB**) at ~5 GB/s, saving ~400–550 s wall on `assemble` and ~120–150 s wall on `routing-graph`.
2. **Intra-stage glibc arena retention under `--memory 2G`**: `M_MMAP_THRESHOLD = 8 MB` allowed `way_shapes` (4.96 GB), `areas` (5.19 GB), `lines` (5.13 GB), and `routing/points` (4.88 GB) to hold ~2.5–3 GB of free arena holes during long stages before `malloc_trim(0)` released them between stages (`sea` dropped to `0.44 GB`). Tightening `M_MMAP_THRESHOLD` to ~1–2 MB under tight budgets and calling `malloc_trim(0)` periodically during long spills/flushes will hold peak anon near ~2.5 GB while keeping `sys` time low.
3. **`labels` is a major France `render-chunks` hotspot**: `labels` took **637.4 s CPU (~7 min wall, low parallelism)** — 19% of all `render-chunks` CPU, ahead of both `Line_merge` (419 s CPU) and `tier 3` tier build (484 s CPU), and second only to `tier 3` chunk building (1,004 s CPU / 309 s wall, of which 268 s is triangulation).

### 12.10 Track 2 Sprint 3 — France-Scale Fixes (1-Pass SIMD Scratch, Tighter Arena Trim, `labels.ml`)

Addressed all three France-scale findings from §12.9:

1. **1-pass Rust SIMD bitpacked scratch (`engine/storage/{page,column_file}.ml`)**:
   - Added `encode_frame_fast`, `encode_delta_fast`, `encode_ints_fast`, and `encode_ints32_fast` (using a 129-element L1-resident per-domain `Domain.DLS` scratch buffer) for `~fast:true` scratch pages: samples only the first 128-element miniblock to choose `frame`, `delta`, or `plain`/`plain32` in 1 pass via Rust `osmk_min_max`/`osmk_delta_min_max`/`osmk_pack`/`osmk_pack_deltas` with zero RLE trials, zero plan arrays, no zone-map scan, and no checksum.
   - Tagged `Column.Ints32` scratch entries with an O(1) `fast_zone` (`Int32.min_int .. Int32.max_int`) so `Page.decode ?zone` unpacks `frame`/`delta` scratch pages directly into `int32` arrays via `osmk_unpack_i32` / `osmk_delta_decode_i32`.
   - **Shrinks IdF `assemble` (160M) scratch volume 3.5×**: **`1.39 GB → 0.40 GB` (−71%)**, projecting France `way_shapes` scratch from **25.14 GB → ~7.2 GB**!
2. **Tighter `M_MMAP_THRESHOLD` & periodic spill `malloc_trim` (`engine/exec/{exec,store}.ml`)**:
   - Tightened `tune_gc` `M_MMAP_THRESHOLD` to `min 2 MB (max 256 kB (budget / 512))` and added periodic `osmng_malloc_trim` every 64 `Store.spill` calls when a memory budget is active, capping intra-stage arena retention while keeping kernel `sys` time low.
3. **`osm/render/labels.ml` France-scale & zero-copy optimizations**:
   - Replaced `Labels.isolate`'s single 31 km polymorphic `(int * int)` `Hashtbl` with a **two-level spatial grid** (zoom 13 ≈ 1.95 km fine grid for hamlets/neighbourhoods/localities + zoom 9 ≈ 31 km coarse grid dropped after `last_coarse`), packed 63-bit `Int_tbl` keys + intrusive linked-list buckets (zero tuple/cons allocs), flat `float array`s (`px`, `py`, `until`, `vis_r2`), concentric-ring scanning from `(cx, cy)` outward with dynamic search-radius shrinking, and skipping occluded inserts (`z >= p.until`). Verified **0 float differences** vs. the original oracle on 20,000 random places and **9.88 s** on **1,000,000 France-like places** (~50–60× faster than France's ~500–600 s single-grid blowup).
   - Added dictionary-code `name` / `ref` pre-filters in `places`, `areas`, and `label_ways` (skipping >99% of unnamed polygons and ~80% of unnamed lines before classification), fused `floor_zoom` into `Place_row`, switched `area_anchor`/`areas` to `Slice.get_int_array`, used `Record.copy_from` in `label_ways`, singleton `chains`, and `Point` labels in `build`, vectorized `label_in_tier`, and switched `materialize` stats to `Q.iter_batches`.

Measured on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, NVMe, **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, `idf.mapidx` and **100% byte-identical `geometry/`** 4G vs. 160M):

| Stage (IdF, 4 domains) | After Sprint 2 (`4af0fb5`, wall / CPU) | **After Sprint 3 (wall / CPU)** | **`perf stat` (inst / cycles / `sys`)** | Key Win |
| :-- | --: | --: | --: | :-- |
| **`load` (4G)** | 8.6–10.0 s / 24.6–28.6 s | **8.67 s / 25.3 s** | 198.8 B / 93.5 B / 0.84 s | **3.68× wall** vs. baseline |
| **`assemble` (4G)** | 25.3 s / 71.4 s | **22.17 s / 61.9 s** | **488.8 B / 222.2 B / 4.16 s** | **−12% wall / −13% CPU**, **3.09× wall** vs. baseline |
| **`render-chunks` (4G)** | 45.8 s / 136.1 s | **43.17 s / 129.4 s** | **825.7 B / 366.7 B / 5.51 s** | `labels` **13.65 s CPU**; **−5 B inst** vs. Sprint 2 |
| **`routing-graph` (4G)** | 13.6 s / 38.6 s | **14.10 s / 39.0 s** | 247.8 B / 104.0 B / 1.90 s | **3.01× wall** vs. baseline |
| **Total (all 4 @ 4G)** | **94.6 s / 274.7 s** | **88.1 s / 255.6 s** *(under 89 s!)* | — | **2.90× wall (−66%) / 2.32× CPU** |
| **`assemble` (160M, spilling)** | 44.3 s / 94.3 s *(0.49 GB anon, 1.39 GB scratch)* | **38.6 s / 79.5 s** *(**0.44 GB anon**, **0.40 GB scratch**)* | **650.7 B / 277.3 B / 6.16 s** | **−71% scratch (3.5×)**, **−13% wall / −16% CPU**, **−10% anon RAM** |

### 12.11 Track 2.3 — Rust Hot Geometry Kernels & `Map_chunk`/`Tri_codec` Optimizations

Wired `spatial_geom` to `kernels-rs` via zero-overhead `[@@noalloc]` C stubs (`spatial/geom/geom_stubs.c` + `kernels-rs/src/geom.rs`, sharing `libkernels_rs.a` through `engine_kernels` with zero extra crate dependencies) and eliminated the top `perf`-surfaced OCaml allocation bottlenecks in `render-chunks`:

1. **Fast C `int array → int32 Bigarray` conversion & zero-copy `Builder` (`spatial/geom/geom.ml{,i}`, `geom_stubs.c`)**:
   - Replaced `Geom.buffer_of_array`'s polymorphic `Engine_buffer.init` closure loop (2.68% of `assemble`, 1.05% of `render-chunks`) with `caml_osmg_int_array_to_i32_ba`, removed intermediate `Array.sub`/`Ints.to_array` copies in `Builder.coords`/`with_zero`, and exposed `Ints.unsafe_ensure`/`unsafe_set_len` and `Builder.unsafe_xs`/`unsafe_ys` so Rust kernels write directly into OCaml backing arrays.
2. **Rust `osmk_triangulate_polygon` (`kernels-rs/src/geom.rs`, `spatial/geom/triangulate.ml`)**:
   - Complete bit-exact Rust port of Earcut (native `i128` `orient`/`det_sign`, hole bridging, Morton Z-order indexing for `n > 80`, `cure_local_intersections`, `split_earcut`, and `thread_local!` reusable scratch buffers), keeping zero-FFI OCaml fast paths for `n = 3` and strictly convex `n = 4` polygons.
   - Cut IdF triangulation CPU by **−34% to −46%** across tiers (tier 1: `0.31 s → 0.20 s`, tier 2: `1.38 s → 0.75 s`, tier 3: `14.27 s → 9.43 s`, even under thermally throttled ~2.48 GHz clocks; 100K-vertex smooth ring in `0.05 s`).
3. **Rust `osmk_ring_self_intersects`, `osmk_simplify_{line,ring}`, and `osmk_clip_ring_{x,y_finish,full}` (`kernels-rs/src/geom.rs`, `spatial/geom/{predicates,simplify,clip}.ml`)**:
   - Ported sweep-line ring self-intersection (both `int32` Bigarray and zero-copy OCaml tagged `int array`), Douglas-Peucker line & ring simplification, and Sutherland-Hodgman 4-pass + column-cached polygon clipping to flat Rust with native `i128` exact predicates and `thread_local!` scratch (cutting QCheck `clip polygon by column` from `23.1 s` to `< 3 s`).
4. **`Map_chunk.group_bounds` & `Tri_codec` zero-alloc cleanups (`osm/render/format/{map_chunk,tri_codec}.ml`)**:
   - Replaced per-point boxed `box` allocations in `Map_chunk.group_bounds` (eliminating ~86M allocations on IdF / **~1.5 billion on France**) with 4 local unboxed `float ref`s.
   - Replaced `h mod 3` divisions with 63-bit magic-multiply `div3`, replaced per-polygon `Int_tbl.create` and `Stack.create` in `Tri_codec` with reusable generation-stamped open-addressed hash tables and growable flat stacks, added in-place heapsort in `normalise_packed_into`, and eliminated `Buffer.contents`/`bits_contents` string allocations in `round_trip`.

Measured on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, NVMe, **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, `idf.mapidx` and **100% byte-identical `geometry/`** 4G vs. 160M):

| Stage (IdF, 4 domains) | Sprint 3 (`9f4559a`, inst / cycles) | **Track 2.3 (`perf stat` inst / cycles)** | **Delta vs. Sprint 3** | **Total vs. Post-Phase-3** |
| :-- | --: | --: | --: | --: |
| **`assemble` (4G)** | 488.8 B / 222.2 B | **482.1 B / 220.6 B** | **−6.7 B inst / −1.6 B cyc** | **−28.5% inst / −31.7% cyc** |
| **`assemble` (160M)** | 650.7 B / 277.3 B *(0.40 GB scratch)* | **643.1 B / 280.3 B** *(0.40 GB scratch)* | **−7.6 B inst** | **−21.8% inst / −32.0% cyc** |
| **`render-chunks` (4G)** | 825.7 B / 366.7 B *(tier 3 triang. 14.3 s)* | **747.0 B / 342.0 B** *(tier 3 triang. **9.4 s**, chunk wall **14.3 s**)* | **−78.7 B inst (−9.5%) / −24.8 B cyc (−6.8%)** | **−37.9% inst / −41.2% cyc** |

### 12.12 Track 3 — Planet-Scale Readiness

Removed the core engine and rendering Planet-scale blockers from §9.1 while keeping **100% bit-for-bit identical** outputs across all extracts:

1. **Eliminated silent 32-bit row-index overflows at 2.15B rows** (`engine/exec/{key_index.ml{,i},permutation.ml,join_op.ml,sort_op.ml,exec.ml}`):
   - Added explicit `Key_index.max_rows` (`2^31 - 1`) guard in `Key_index.build_chunks`.
   - Capped `Join_op.lookup_join_partitioned` partitions to `1_000_000_000` rows per partition and routed any lookup build side `> Key_index.max_rows` through `lookup_partitioned` in `Exec` (even with unlimited `--memory` on 512 GB servers).
   - Added a `max_radix_rows` fallback in `Permutation.sort` and capped `Sort_op` in-memory runs to `1_000_000_000` rows so multi-billion-row sorts spill into fast 32-bit radix runs and merge via loser tree.
2. **Off-heap `Dict` tail, 4 MB streaming `Dict_file.persist`, and Rust `osmk_dict_build_index`** (`engine/core/{dict.ml{,i},dune}`, `engine/storage/dict_file.ml`, `kernels-rs/src/lib.rs`, `engine/kernels/*`):
   - Kept small non-persistent dicts (`<= 4,096` strings) in a lightweight `small_tail` array while promoting persistent DB dicts (`_strings`) and large dicts to lock-free atomic-swap off-heap Bigarrays (`tdata`/`tends`), removing the 15–20 GB OCaml GC heap cliff on Planet (`load` page faults dropped **−43%** on IdF: `107.8K → 62.0K`).
   - Added `Dict.byte_length`/`Dict.blit_bytes` and rewrote `Dict_file.persist` to stream `data` and `ends` in bounded **4 MB chunks** (with crash-safe `data`-before-`ends` ordering), dropping persist peak RAM from ~11 GB on Planet to **8 MB**.
   - Added `osmk_dict_build_index` in `kernels-rs` (with `caml_release_runtime_system` above 65K strings) to build the exact 62-bit FNV-1a open-addressed dictionary index in native Rust during DB startup and large rehashes.
3. **Pole-safe `Mercator` clamping & O(1)-RAM exact `Build.extent`** (`osm/render/format/mercator.ml`, `osm/render/build.ml`, `test/render/test_render.ml`):
   - Clamped `Mercator.y_of_lat` and `units_per_metre` to the exact Web Mercator square limit `±85.05112877980659°` (100% bit-identical for all non-polar latitudes; prevents `-infinity` overflow on Antarctica).
   - Upgraded `Build.extent` to buffer up to 4M rows in memory (1 pass on IdF) and transparently switch to an exact 2-pass 16-bit radix histogram (**~1 MB RAM** instead of 6.4 GB on Planet) while returning the 100% exact 0.1th/99.9th percentiles.
4. **Exact 2-stage spatially partitioned `Line_merge`** (`osm/render/line_merge.ml`):
   - Partitioned `Line_merge.places` over a 0.5° (~55 km) spatial grid in Pass 1: >99% of chains stay inside one cell and finalize in parallel across all domains with zero-copy Pass-2 passthrough (`pass2_key = cell >= 0`), while only components touching a cell-crossing bridge way defer their raw links (`pass2_key = -1`) for exact global stitching — removing both the Planet 30 GB single-group OOM and France's 1-core `Line_merge` bottleneck with **100% mathematically identical** chains.

Verified on Île-de-France (`ile-de-france-latest.osm.pbf`, 4 domains, NVMe, **100% byte-identical MD5s** on `idf.chunks`, `idf.map`, `idf.mapidx` and **100% byte-identical `geometry/`** 4G vs. 160M):

| Stage (IdF, 4 domains) | Baseline (`m10-france.md`, wall / CPU) | **After Track 3 (wall / CPU)** | **`perf stat` (inst / cycles / `sys`)** | **Total Speed-Up vs. Baseline** |
| :-- | --: | --: | --: | --: |
| **`load` (4G)** | 31.9 s / 81.8 s | **8.95 s / 25.8 s** | **199.5 B / 96.5 B / 0.80 s** *(−43% faults)* | **3.56× wall / 3.17× CPU** |
| **`assemble` (4G)** | 68.6 s / 173.5 s | **22.30 s / 61.6 s** *(`areas`: 4.13 s / 11.0 s)* | **488.3 B / 223.0 B / 4.15 s** | **3.08× wall / 2.82× CPU** |
| **`render-chunks` (4G)** | 110–116 s / 255–275 s | **37.19 s / 108.1 s** *(tier 3 chunks: **10.9 s wall**, triang. **6.9 s**; `labels`: **11.3 s**)* | **774.2 B / 349.6 B / 5.38 s** | **3.04× wall / 2.45× CPU** |
| **`routing-graph` (4G)** | 42.5 s / 73.9 s | **13.84 s / 39.1 s** | **245.6 B / 100.6 B / 1.97 s** | **3.07× wall / 1.89× CPU** |
| **Total (all 4 @ 4G)** | **253–259 s / 584–604 s** | **82.3 s / 234.5 s** *(under 83 s!)* | — | **3.11× wall (−68%) / 2.53× CPU** |

### 12.13 Full France End-to-End Validation After Track 2 Sprint 3 + Track 2.3 + Track 3 (`france-261203.osm.pbf`, Commit `94455ab`)

Re-validated on full France (`france-261203.osm.pbf`, 5.13 GB, 530.6M nodes, 693.2M `way_nodes`, 57.0M polygons, 16.5M lines, 4 domains, `--memory 4G` for `load` and `--memory 2G` for `assemble`/`routing-graph`/`render-chunks`):

- **100% bit-for-bit identical `france.chunks`** across all **9,726,984,728 bytes** (86,656 chunks, 758.9M points, 358.3M triangles, MD5 `1ba84cde2fac6a1f36c14ffe140d54b7`) against the pre-optimization reference `france.chunks`.
- **Total wall time dropped to `2,200.1 s` (36.7 minutes)** — **beating even §7's most optimistic full-France target (`2,400–2,900 s`) by over 3 minutes**, cutting **49.4 minutes (−57%)** off the 86.1-minute baseline and **19.5 minutes (−35%)** off `4af0fb5` (§12.9)!

| Stage (France, 4 domains) | Baseline (`m10-france.md`, wall / CPU) | Sprint 2 (`4af0fb5`, wall / CPU) | **Measured (`94455ab`, wall / CPU)** | **Speed-Up vs. Baseline** | `perf stat` (inst / cycles / `sys`) |
| :-- | --: | --: | --: | --: | --: |
| **`load` (4G)** | 638 s / 1,211 s | 164.5 s / 437.8 s | **149.7 s / 426.2 s** *(2.5 min)* | **4.26× wall / 2.84× CPU** | 3.15 T / 1.43 T / 12.6 s |
| **`assemble` (2G)** | 1,560 s / 3,870 s | 1,364.6 s / 1,508.5 s *(25.14 GB scratch)* | **781.8 s / 1,549.9 s** *(13.0 min; `way_shapes`: **273 s wall**; **7.61 GB scratch**)* | **2.00× wall / 2.50× CPU** | 11.29 T / 4.70 T / 97.0 s |
| **`routing-graph` (2G)** | 718 s / 1,292 s | 444.5 s / 745.3 s | **325.7 s / 693.6 s** *(5.4 min; **2.32 GB scratch**)* | **2.20× wall / 1.86× CPU** | 4.92 T / 2.10 T / 39.5 s |
| **`render-chunks` (2G)** | ~2,250 s / 5,385 s | 1,393.9 s / 3,373.5 s | **942.9 s / 2,736.0 s** *(15.7 min; tier 3 triang.: **156 s**; `labels`: **301 s**; **4.58 GB scratch**)* | **2.39× wall / 1.97× CPU** | **15.51 T / 7.18 T** / 104.9 s |
| **Total (all 4 stages)** | **5,166 s (86.1 min) / 11,758 s** | **3,367.5 s (56.1 min) / 6,065.1 s** | **2,200.1 s (36.7 min) / 5,405.7 s** | **2.35× wall / 2.18× CPU** | — |

**Key France-scale gains verified vs. `4af0fb5` (§12.9)**:
1. **1-pass SIMD bitpacked scratch**: shrunk `assemble` scratch **3.3× (`25.14 GB → 7.61 GB`, −70%)**, cutting `way_shapes` wall time **2.83× (`772.0 s → 273.0 s`, −499 s)**, total `assemble` wall **−583 s (−9.7 min)**, and `routing-graph` wall **−119 s (−2.0 min)**.
2. **Rust geometry kernels + `labels.ml` + `Tri_codec` + `Map_chunk` + spatial `Line_merge`**: cut `render-chunks` wall **−451 s (−7.5 min)**, CPU **−638 s (−19%)**, instructions **−2.70 trillion (`18.21 T → 15.51 T`)**, cycles **−1.69 trillion (`8.87 T → 7.18 T`)**, `labels` CPU **2.12× (`637.4 s → 300.5 s`)**, and tier-3 triangulation CPU **−42% (`268 s → 156.1 s`)**.

### 12.14 Option A + Option B Full France Validation (`france-latest.osm.pbf`, Commits `e82d0db` + `7625777`)

Following a full `perf` profiling pass across all 4 stages, we implemented two targeted sprints:

- **Option A (`e82d0db` — Hot-path specialization & adaptive GC tuning)**:
  - Fixed missing concrete Bigarray annotations in `engine/core/dict.ml` (eliminating all 37 polymorphic `caml_ba_get_1`/`caml_ba_set_1` C calls in `Dict`).
  - Added Rust SIMD `osmk_min_max_i32` (`kernels-rs/src/lib.rs`) and replaced `Page.zone`'s per-row boxing scan with zero-alloc SIMD/unboxed loops; replaced hot `Engine_buffer.init` boxing closures across `page.ml`, `column.ml`, `batch.ml`, `engine.ml`, `flat_map_op.ml`, `join_op.ml`, `exec.ml`, `load.ml`, and `rtree.ml`.
  - Eliminated polymorphic `compare_val` in `osm/routing/profile.ml`, `osm/render/labels.ml`, `engine/exec/exec.ml`, `join_op.ml`, and `permutation.ml`; cached primary/secondary integer keys in `Merge`'s loser tree and added a specialized single-int-key fast path in `Join_op.merge_join`.
  - Added budget-scaled OCaml 5 custom-block GC tuning (`minor_heap_size`, `custom_major_ratio`, `custom_minor_ratio`, `custom_minor_max_size`) in `Exec.tune_gc` (also invoked from `Config.set_memory_budget` and `Osm_base.Load.load`).
- **Option B (`7625777` — Shared `Line_merge`, single-pass polygon classification, parallel spilling merges)**:
  - Reused clean two-way and non-directed chains across `Line_merge`'s directed/undirected passes (~85–90% of lines; standalone-vs-reused parity regression test in `test/render/test_line_merge.ml`).
  - Removed the obsolete `Q.group_by [osm_type; osm_id]` from `Build.centres`, added `Table.with_int8_column` for chunk-level pre-filtering, and cached single-pass 1-byte-per-row polygon classifications from `Build.extent` across Pass 2 of `extent` and all 4 zoom tiers (`Tiers.build`), freeing the buffer after Tier 3.
  - Added `Column.Builder.append_rows` for direct scatter in `Join_op.lookup_join_partitioned` (eliminating millions of temporary gathered Bigarrays and `concat_chunks` copies), parallelized `Store.spill probes`, sized per-partition output chunks for parallel final merge, widened `Sort_op.range_rows` with a `domains + 1` merge window, and removed `Merge.parallel_merge`'s `Persistent_dict` serial fallback (flushing / switching to per-batch transient dicts when persistent DB dictionaries mix).

**Île-de-France (4 domains, 100% byte-identical MD5s on both spilling and 4G budgets)**:
- Spilling budgets (`load` 4G, `assemble` 160M, `routing-graph` 160M, `render-chunks` 256M): **`107.55 s → 70.34 s` wall (−34.6%, `1.53×`)** / **`265.80 s → 174.54 s` CPU (−34.3%)**.
- 4G in-memory budgets: **`82.3 s → 58.15 s` wall (−29.3%)** / **`234.5 s → 165.23 s` CPU (−29.5%)** (**4.4×** faster than the 256 s baseline).

**Full France end-to-end validation (`france-latest.osm.pbf`, 5.13 GB, 4 domains, `--memory 4G` for `load` and `--memory 2G` for `assemble`/`routing-graph`/`render-chunks`)**:
- **100% bit-for-bit identical `france.chunks`** across all **9,726,984,728 bytes** (MD5 `1ba84cde2fac6a1f36c14ffe140d54b7`).
- **Total wall time dropped to `1,802.3 s` (30.0 minutes)** — cutting another **6.6 minutes (−18.1%)** off §12.13 (`36.7 min`) and **56.1 minutes (−65.1%)** off the 86.1-minute baseline (**2.87× wall / 2.36× CPU**)!

| Stage (France, 4 domains) | Baseline (`m10-france.md`, wall / CPU) | Track 3 (`94455ab`, wall / CPU) | **Option A + B (`7625777`, wall / CPU)** | **Speed-Up vs. Baseline** | `perf stat` (inst / cycles / `sys`) |
| :-- | --: | --: | --: | --: | --: |
| **`load` (4G)** | 638 s / 1,211 s | 149.7 s / 426.2 s | **100.3 s / 309.5 s** *(1.67 min; RSS 0.93 GB)* | **6.36× wall / 3.91× CPU** | **1.86 T (−41%)** / **0.96 T (−33%)** / 12.3 s |
| **`assemble` (2G)** | 1,560 s / 3,870 s | 781.8 s / 1,549.9 s | **551.8 s / 1,225.7 s** *(9.2 min; `way_shapes`: **152 s wall** −44%; `polygons`: **146 s**; 7.58 GB scratch)* | **2.83× wall / 3.16× CPU** | **8.43 T (−25%)** / **3.46 T (−26%)** / 83.9 s |
| **`routing-graph` (2G)** | 718 s / 1,292 s | 325.7 s / 693.6 s | **269.7 s / 659.9 s** *(4.5 min; `points`: **163 s wall** −18%; 2.29 GB scratch)* | **2.66× wall / 1.96× CPU** | **3.99 T (−19%)** / **1.71 T (−19%)** / 43.7 s |
| **`render-chunks` (2G)** | ~2,250 s / 5,385 s | 942.9 s / 2,736.0 s | **880.6 s / 2,777.5 s** *(14.7 min; `Line_merge`: **353 s** −19%; `labels`: **284 s**; 4.58 GB scratch)* | **2.56× wall / 1.94× CPU** | **13.55 T (−13%)** / **6.61 T (−8%)** / 111.2 s |
| **Total (all 4 stages)** | **5,166 s (86.1 min) / 11,758 s** | **2,200.1 s (36.7 min) / 5,405.7 s** | **1,802.3 s (30.0 min) / 4,972.5 s** | **2.87× wall / 2.36× CPU** | — |

> **Peak-memory note at `--memory 2G`**: Setting `custom_major_ratio = 500` for budgets `>= 512 MB` in `Exec.tune_gc` worked well on `load 4G` (0.93 GB RSS), but on France `--memory 2G` (where OCaml's major heap reaches `0.3–2.0 GB` in `assemble`/`render-chunks`) it deferred freeing dead off-heap Bigarrays up to `5×` the major heap, raising peak anon to `5.68 GB` in `assemble` and `8.31 GB` (`heap 2.03 GB`) in `render-chunks` (which also added memory pressure in Tier 3). Lowering `custom_major_ratio` to `150–200` (and `custom_minor_max_size` to `512 kB`) for budgeted runs `<= 2G` should reclaim tight 2G RSS while keeping the GC speedup.

### 12.15 Adaptive GC, Engine/Codec Specialization & Render/Routing Hot-Path Sprint (`france-latest.osm.pbf`, Commits `8bff44a`–`c593442`)

Building on §12.14 (`7625777`) and guided by LBR `perf` call-graph profiles, ten targeted commits addressed the remaining hot paths across GC pacing, engine execution, storage codecs, routing extraction, and chunk rendering:

- **Dynamic GC pacing & core engine specialization (`8bff44a`, `0636a37`, `ed45148`, `c593442`)**:
  - Dynamically adapted `custom_major_ratio` to live heap size under memory budgets (`8bff44a`), cutting `render-chunks` peak anon in half (`8.31 GB → 3.86 GB`, heap `2.03 GB → 0.66 GB`) and `assemble` peak anon from `5.68 GB → 5.01 GB`.
  - Eliminated polymorphic `min`/`max`, specialized `Lists` gather/append and batch `Dict` remaps, unboxed `Flat_map_op` / `record_out` staging, hoisted gather validation, added `[@@noalloc]` C `memmove`/`memset` (`Engine_buffer.unsafe_blit_*` / `unsafe_fill_u8`, with inline OCaml loops for small ranges `<= 16` / `<= 8` to avoid C-call/branch overhead), and introduced monomorphic `Slice.{Int,Bool,String_codes}` views wired into `Tiers` and `Build`.
- **Direct `int32` page codecs & Rust SIMD kernels (`c158566`)**:
  - Added 4×-unrolled `osmk_unpack_i64`/`osmk_unpack_i32` and 7 new Rust + OCaml kernels (`delta_min_max_int32`, `pack_int32`, `pack_deltas_int32`, `count_runs_bounded_int64`, `count_runs_bounded_int32`, `unpack_delta_int32_checked`, `lengths_to_offsets_int64`).
  - Wired direct `int32` encoding/decoding for `Ints32` and `Strings` (removing `widen_chunk` / `tmp64_dls` copies), header pre-scan (`frame_blocks_fit_i32`), single-pass checked `i32` delta unpack, and in-place `decode_list_offsets`.
- **Single-pass `routing/points` & dict-code `Profile` (`f6b80c6`, `c593442`)**:
  - Replaced `routing/points`'s two-pass scan with single-pass `Win.has_peers` + specialized `Window_op`, and added per-domain cached `dict -> slot` table lookup in `Extract.way_speeds` / `Profile.way_from_slots`.
- **`Merge_union`, `Line_merge`, `Labels`/`Polylabel`, `Build.triangles`, and `Tri_codec` (`c6f04ed`, `ea0750f`, `4b358dd`, `5ae6cec`)**:
  - Added push-driven `Merge_union` physical op and flat-array `Line_merge` chains.
  - Added named-area bit-7 cache, single-pass `Labels.places`, zero-alloc singleton `Labels.chains`, flat `Labels.cut`, and precomputed flat edges in `Polylabel`.
  - Added zero-alloc list fast paths in `Build.triangles` (triangles & strictly convex quads) plus `Triangulate.polygon_sub` with `Domain.DLS` scratch Bigarrays (eliminating `Bigarray.Array1.sub` proxy/finalizer churn), and added direct identity/reversed single-loop disc walk (`try_fast_walk`) + zero-alloc `encode_feature_into` + O(nt) generation-stamped multiset check in pure-OCaml `Tri_codec`.

**Full France end-to-end validation (`france-latest.osm.pbf`, 5.13 GB, 4 domains, `--memory 4G` for `load` and `--memory 2G` for `assemble`/`routing-graph`/`render-chunks`)**:
- **100% bit-for-bit identical `france.chunks`** across all **9,726,984,728 bytes** (86,656 chunks, 758.9M points, 358.3M triangles, MD5 `1ba84cde2fac6a1f36c14ffe140d54b7`).
- **Total wall time dropped to `1,420.2 s` (23.7 minutes)** — cutting another **6.4 minutes (−21.2% wall / −28.7% CPU)** off §12.14 (`30.0 min`), **13.0 minutes (−35.4%)** off §12.13 (`36.7 min`), and **62.4 minutes (−72.5%)** off the 86.1-minute baseline (**3.64× wall / 3.32× CPU**)!
- Across all 4 stages combined, retired instructions dropped **−7.67 trillion (`27.83 T → 20.16 T`, −27.6%)**, cycles dropped **−3.27 trillion (`12.74 T → 9.47 T`, −25.7%)**, and kernel `sys` time dropped **−47.7 s (`251.1 s → 203.4 s`, −19.0%)**.

| Stage (France, 4 domains) | Baseline (`m10-france.md`, wall / CPU) | Option A + B (`7625777`, wall / CPU) | **Measured (`c593442`, wall / CPU)** | **vs. `7625777` / vs. Baseline** | `perf stat` (inst / cycles / `sys`) |
| :-- | --: | --: | --: | --: | --: |
| **`load` (4G)** | 638 s / 1,211 s | 100.3 s / 309.5 s | **88.7 s / 252.6 s** *(1.48 min; RSS 0.91 GB)* | **−11.6% wall** / **7.19× wall, 4.79× CPU** | **1.75 T (−6%)** / **0.89 T (−7%)** / 10.3 s |
| **`assemble` (2G)** | 1,560 s / 3,870 s | 551.8 s / 1,225.7 s | **516.0 s / 998.4 s** *(8.60 min; `polygons`: **115.6 s** −21%; peak anon **5.01 GB**; 7.57 GB scratch)* | **−6.5% wall, −18.5% CPU** / **3.02× wall, 3.88× CPU** | **6.86 T (−19%)** / **2.93 T (−15%)** / 74.9 s |
| **`routing-graph` (2G)** | 718 s / 1,292 s | 269.7 s / 659.9 s | **190.9 s / 481.3 s** *(3.18 min; `points`: **94.2 s** −42%; peak anon **3.45 GB**; 2.16 GB scratch)* | **−29.2% wall, −27.1% CPU** / **3.76× wall, 2.68× CPU** | **2.50 T (−37%)** / **1.22 T (−28%)** / 37.9 s |
| **`render-chunks` (2G)** | ~2,250 s / 5,385 s | 880.6 s / 2,777.5 s | **624.6 s / 1,811.6 s** *(10.41 min; `Line_merge`: **309.7 s** −12%; `labels`: **149.0 s** −47%; T3 triang.: **88.5 s**; peak anon **3.86 GB** −54%)* | **−29.1% wall, −34.8% CPU** / **3.60× wall, 2.97× CPU** | **9.05 T (−33%)** / **4.43 T (−33%)** / 80.3 s |
| **Total (all 4 stages)** | **5,166 s (86.1 min) / 11,758 s** | **1,802.3 s (30.0 min) / 4,972.5 s** | **1,420.2 s (23.7 min) / 3,543.8 s** | **−21.2% wall, −28.7% CPU** / **3.64× wall, 3.32× CPU** | **20.16 T (−28%)** / **9.47 T (−26%)** / **203.4 s** |

---

## 13. Roadmap for Further Optimizations

With Phases 1–3, the perf-surfaced wins pass, Option A, and Option B complete, engine overhead (storage codecs, dictionary lookups, expression evaluation, boxing, and `int64` bloat) is no longer the primary bottleneck on in-memory extracts. Further gains split into four prioritized tracks:

### Track 1 — Full-France Validation & Quick Runtime Checks (`france-latest.osm.pbf`, `--memory 2G`)
1. Run an end-to-end France benchmark (`load`, `assemble`, `routing-graph`, `render-chunks` at `--memory 2G`, 4 domains) with `perf` profiles to measure the true spilling multiplier (especially `way_shapes` and `render-chunks`).
2. Diagnose and fix the `assemble` 160M `polygons` budget overshoot (`sort buffer +0.10 GB (883x)`, `parallel scan output +0.11 GB`) introduced when smaller 4-byte `Ints32` chunks increased batch/sort fan-out.
3. **Zero-code runtime & compiler baselines**: benchmark larger OCaml 5 minor heaps (`OCAMLRUNPARAM="s=2M"` / `"s=4M"` to reduce all-domain STW minor-GC frequency) and an OCaml **Flambda / Flambda2** switch (cross-module inlining and unboxing across `Column`, `Slice`, `Batch`, `Record`, `Tri_codec`, and `spatial/geom`).

### Track 2 — Next Single-Machine Speed-Ups (Targeting Another ~1.5×–2×)
1. **Eliminate Bigarray `mmap`/`munmap` kernel `sys` time (15–27 s per stage) & zero-copy scratch reads**:
   - `assemble` (4G) spends ~19 s in `sys`, `render-chunks` ~15 s, and `assemble` (160M) ~27 s, largely in Linux zero-page faults and TLB shootdowns from allocating and GC-freeing multi-MB `Bigarray`s.
   - Introduce a small recycled `Bigarray` buffer pool for transient sort/scratch/chunk buffers (a good fit for a per-domain `DLS` front cache overflowing to a lock-free `Saturn.Stack` per size class) and/or test `jemalloc` + `MADV_HUGEPAGE`.
   - **Zero-copy `mmap` scratch reads**: align `~fast:true` `plain` / `plain32` scratch page payloads to 8 bytes so `Page.decode` can return a zero-copy `Bigarray.Array1.sub` slice directly over the `mmap`'d scratch file (zero allocation, zero `memcpy`, zero zero-page faults, OS-managed eviction).
2. **Spatial partitioning, single-pass tiers & fast Mercator in `render-chunks`**:
   - Partition `osm/render/line_merge.ml` by coarse spatial grid cells (with boundary stitching) so giant road classes (`residential`, `service`, `footway`) run across all cores instead of 1 domain — both a France wall-time win and a Planet OOM fix. Also share classified/non-oneway work across `Line_merge`'s two variants (with and without one-way keys) to avoid chaining identical two-way roads twice.
   - Bucket features into coarse spatial cells early in `render-chunks` to replace global Hilbert sorts over 57M–70M tier-3 features with per-cell in-memory sorts, shared coarse clip pieces, and parallel chunk decoding (removing the main-domain sink funnel in `osm/render/chunk_build.ml`).
   - **Single-pass multi-tier dispatch**: read and classify `geometry/polygons` and `geometry/lines` once (instead of 5× across tiers 0–3 + `labels`) and route features to qualifying tiers.
   - **Fast Mercator projection**: project `int32` coordinates once across tiers or use a lookup-table / polynomial approximation (accurate to `< 1` unit in `int32` Web Mercator) instead of calling `Float.log (Float.tan ...)` on 35M–759M vertices per tier.
3. **Rust/SIMD hot geometry kernels (`spatial/geom/` → `kernels-rs/`)**:
   - Port the heaviest remaining CPU sinks to flat `int32` Rust kernels: polygon triangulation (~17 s CPU on IdF tier 3), Douglas-Peucker simplification + polygon clipping (`tier 3`: 29 s CPU), and `Ring_assembly`/validity checks (`areas`: 37–45 s CPU).
4. **Parallelize `load` block prep, PBF decompression & optional tag pruning** (`osm/base/load.ml`, `osm/pbf/{reader,file}.ml`):
   - `Osm_pbf.Reader.iter` already decodes blobs in parallel, but `add_block` still runs serially on the main domain (`owners` expansion, per-element tag sorting, `int32` permutations, `Column.ints_of_int32s`, and per-row `Dict.add` across 47M+ tag strings on IdF / 800M+ on France), and `Reader.iter` spawns a second private domain pool (`2 * domains` total workers fighting `Engine_pool.Pool`).
   - Move pure per-block prep into workers unified with `Engine_pool.Pool`, intern each block's deduplicated string table into the DB `Dict` once per block (remapping codes via an `int32 array` instead of per-row hashing), and swap `camlzip` in `osm/pbf/file.ml` for `libdeflate` (via `kernels-rs`, ~2–3× faster single-shot whole-blob inflate).
   - **Optional `--profile map+routing` tag allowlist during `load`**: keep full tags by default for ad-hoc querying, while allowing map+routing builds to drop unused tags (`source`, `created_by`, `tiger:*`, `ref:FR:FANTOIR`, `import`, `check_date`, etc. — 50–70% of tag rows and >80% of distinct strings).
5. **Remaining engine, planner & cross-stage refinements**:
   - Propagate `partitioned_by` across operators to avoid redundant re-merges between partitioned joins/sorts.
   - Stream `Union` right sides in `Merge_join`.
   - Re-enable `Merge.parallel_merge` for in-memory sorts when `domains >= 4` and RAM allows.
   - Push early semi-join pruning of `way_nodes` into `assemble` (`way_shapes`), and consider reusing resolved way coordinates (or the Track 3.3 compressed-miniblock `nodes` cache) so `routing-graph` (`routing/points`, ~45% of its CPU) does not repeat the full `way_nodes ⋈ nodes` join from scratch.

### Track 3 — Planet-Scale Readiness (Option C / §9.1)
1. **64-bit row indices**: promote `Key_index` (`rows`/`dir`) and `Permutation.radix` (`idx`) to `int64` (or cap partitions `< 2^31`) to remove silent 2.15B-row overflows.
2. **Dictionary scaling & Parquet-style raw UTF-8 fallback**:
   - Move `Dict` tail off-heap with incremental flushing during `load`, split tag keys (~100K) from tag values (~200M), and persist or parallelize `Dict.index` to eliminate 15–20 GB OCaml heap and 30–60 s serial startup.
   - Better yet, add a **raw UTF-8 (`offsets + bytes`) string column encoding** (or Parquet-style per-column dictionary falling back to raw UTF-8 above e.g. 64K distinct values): ~99% of `_strings` are high-cardinality values (`addr:housenumber`, `name`, `ref:*`, `wikidata`, `source`), so keeping dictionary encoding only for low-cardinality columns (`key`, `cls`, `role`, `member_type`, common tag values) shrinks `_strings` by ~100–1,000× (Planet: 200M → ~200K strings) and makes `Dict.index` startup instant (< 5 ms).
3. **Compressed-miniblock `nodes` lookup**: probe `nodes`'s existing 128-element delta+bitpacked pages directly through a small decoded-miniblock cache (~4–5 B/node → ~2 GB for France, ~40–50 GB for Planet), matching Tilemaker's `SortedNodeStore` inside the columnar DB.
4. **Planet geometry & routing**: fixed Web Mercator bounds in `Build.extent` (avoiding 800M-row `Q.to_table`), latitude clamping (`±85.051129°`) in `mercator.ml`, antimeridian (`±180°`) splitting, spatially partitioned `Labels.places`, and path-wise separator-tree skeleton for global CCH routing.

### Track 4 — High-Core-Count Scaling (16–32+ Cores / §8.2)
1. Move intra-chunk `Order_check` into pool tasks (checking only chunk boundaries on the main domain).
2. Remove main-domain batch sink funnels (`exec.ml`, `chunk_build.ml`) so projection/decoding run in parallel across workers.
3. Enable `Merge.parallel_merge` for in-memory sorts and validate NUMA interleaving (`numactl --interleave=all`) on multi-socket/multi-CCD servers.
4. **Work-stealing scheduler (`Saturn.Work_stealing_deque` / `Moonpool`)**: keep `engine/pool/pool.ml` dependency-light at 4–8 cores (`DLS` + `Atomic` + coarse `Mutex` suffices for millisecond chunks, and `Dict` must stay off-heap rather than moving to `Saturn.Htbl`), but when scaling to 16–32+ domains with finer-grained nested tasks (e.g., per-cell `render-chunks` + nested chunk encoding/triangulation), replace the central mutex queue and `not in_task` restriction with a work-stealing scheduler (`Moonpool`, which pairs Saturn's Chase-Lev work-stealing deques with proper worker parking).
