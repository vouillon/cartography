# M10 step 1: France end to end

France (Geofabrik `france-261203.osm.pbf`, 5,128,404,317 bytes, md5
5bbb6da1c6e9e200b40f14dc170bda4a, checked) built from the PBF to the chunked map, the
routing cell pack and the web app. Every number here comes from the logs under
`/home/jerome/tmp/osm-ng-scratch/france/logs/` (`NAME.out`: output and
`/usr/bin/time -v`; `NAME.mem`: one sample a second of the cgroup's memory, anonymous
memory, file cache and CPU time).

## Machine and conditions

- Intel i7-1165G7 (4 cores, 8 threads), 30 GB of RAM, 8 GB of swap, NVMe disk.
- Shared machine: the user worked on it throughout. Its load average went from 2 to 26
  during these runs, with swap full and up to 22% I/O wait at times (other processes'
  memory pressure). **Wall times vary by 2 to 4 times between identical runs** (the
  unchanged `way_shapes` stage of Île-de-France took between 15 and 74 s): compare CPU
  times, peaks and outputs, not small wall-time differences. The load is noted with
  the runs where it matters. The laptop also suspended itself twice during
  `render-chunks` runs (`journalctl`, "PM: suspend"): 29 minutes (18:40:37 to
  19:09:47, a run that was later stopped) and 101 minutes (21:42:31 to 23:23:37, the
  final run). Wall times are given with the suspensions taken out.
- Every heavy job ran alone (a global lock) in its own cgroup with `MemoryMax=8G` and no
  swap (`capped 8G`); the engine budget was `--memory 2G` (4 GB for Île-de-France, as
  in the earlier reference), on 4 domains.
- **One job escaped the cap.** The browser checks and the first native-route check
  ran through `node`, which on this machine is a snap: snap moves the process into
  its own systemd scope, out of the capped cgroup, and its children with it. The
  `cch route` child it started (before the fix below) grew to 8.97 GB anon and was
  killed by the **kernel's global OOM killer** at 00:23:40 (only that process was
  killed). After this, `cch route` ran directly under `capped`, and the browser runs
  (a few hundred MB, swiftshader) were not repeated under the cap.
- Release build (`dune build --profile release`), routing-rs with `cargo --release`.
- "anon" is the cgroup's anonymous memory (what can't be dropped: the heap, buffers,
  Rust allocations), sampled each second; the engine's own line gives its process
  peak. The cgroup's `memory.peak` reached 8 GB in the long stages: that is page cache
  of the mapped tables, which the kernel reclaims under the cap (no stage was killed
  after the fixes below).

## Per stage

**France was built end to end under the 8 GB cap** (every stage in `capped 8G`,
engine `--memory 2G`, except `load` at `--memory 4G`; 4 domains). Which code each
row ran:

- `assemble` and `routing-pack`: the final code. `assemble` was re-run from the base
  tables with every fix (`france-assemble-final`); it gave the same row counts as the
  run the map and the routing tables were built from (the column files of that run
  were not kept, so they were not compared byte for byte). `routing-pack` was re-run
  with the `Graph_file` fix and gave the same bytes.
- `render-chunks`: the final render code, over the geometry of the previous
  assembly run.
- `cch cells`: the final cells code.
- France `load` and `routing-graph`, and IdF `load`, `routing-graph` and `cells`,
  ran earlier in the session, before some engine changes (sort reservations,
  table-read joins, stores, `Chunked`). Those changes leave outputs unchanged (checked
  on IdF for assembly and render), but these rows' times and peaks are of the
  earlier binary.
- IdF ran at `--memory 4G`, France at 2 GB: the ratios mix budgets (IdF's stages
  fit in memory, which is part of what the ratios show).

| stage | wall | CPU (user+sys) | anon peak (cgroup, sampled) | process peak / notes | scratch peak | output | IdF wall / CPU | France ÷ IdF wall / CPU |
| :-- | --: | --: | --: | :-- | --: | :-- | --: | --: |
| load | 638 s | 1,211 s | 2.60 GB | RSS 2.55 GB | – | `base`: 1,587 M rows (531 M nodes, 693 M way nodes, 73.9 M ways, 1.1 M relations), 7.7 GB | 31.9 / 81.8 s | 20× / 15× |
| assemble | 1,825 s | 3,883 s | 4.31 GB | 4.74 GB (`areas`) | 7.37 GB | 57.0 M polygons, 16.5 M lines, 26.1 M points, 25,677 sea pieces; database 28.4 GB, 15.9 GB after dropping the intermediate tables | 68.6 / 173.5 s | 27× / 22× |
| routing-graph | 718 s | 1,292 s | 3.81 GB | 3.90 GB (`points`) | 2.25 GB | 17.5 M vertices, 22.4 M edges, 115.9 M points; 1.4 GB | 42.5 / 73.9 s | 17× / 17× |
| render-chunks | 3,022 s (9,088 s with 6,066 s suspended) | 5,520 s | 3.78 GB | 3.82 GB | 4.21 GB | `france.map` 7.13 MB (86,656 chunks), `france.chunks` 9.73 GB | 116.3 / 274.6 s | 26× / 20× |
| routing-pack (with `cch build` ×2) | 688 s | 2,522 s | 5.09 GB | `cch build` bicycle,foot RSS hwm 4.48 GB | – | `france.routing` 5.11 GB | 31.3 / 81.9 s | 22× / 31× |
| cch cells | 132 s | 84 s | 6.85 GB | process anon 4.8 GB, RSS hwm 8.16 GB with the mapped pack | – | `france.rcells` 191 kB, `france.rchunks` 4.41 GB | 4.2 / 4.1 s | 31× / 20× |
| **total** | **7,023 s (1 h 57)** | **14,512 s** | | | | | 295 / 690 s | 24× / 21× |

Per stage of `assemble` (engine lines; IdF: run `idf-final-new-2`):

| stage | rows | France wall / CPU | anon (process) | IdF wall / CPU | rows ÷ | wall ÷ / CPU ÷ |
| :-- | --: | --: | --: | --: | --: | --: |
| way_shapes | 73.9 M | 611 / 1,241 s | 3.85 GB | 16.5 / 26.1 s | 14.8× | 37× / 48× |
| ways | 73.4 M | 170 / 405 s | 2.56 GB | 9.3 / 27.3 s | 15.0× | 18× / 15× |
| relations | 287,860 | 15.7 / 47.4 s | 1.64 GB | 0.9 / 2.3 s | 7.7× | 17× / 21× |
| areas | 57.0 M | 383 / 1,156 s | 4.74 GB | 17.2 / 57.8 s | 15.4× | 22× / 20× |
| absorbed | 127,894 | 13.5 / 34.1 s | 1.73 GB | 0.8 / 1.9 s | 20× | 17× / 18× |
| polygons | 57.0 M | 360 / 517 s | 4.30 GB | 12.3 / 26.2 s | 15.4× | 29× / 20× |
| lines | 16.5 M | 109 / 169 s | 2.71 GB | 4.2 / 9.7 s | 13.5× | 26× / 17× |
| coastlines, sea | 9,556 ways, 25,677 pieces | 12.6 / 39.3 s | 2.29 GB | 1.1 / 3.2 s (no coast) | – | – |
| points | 26.1 M | 86 / 149 s | 3.17 GB | 5.3 / 14.9 s | 9.7× | 16× / 10× |

The base data is 15.5× IdF's rows. Where France scales worse than linearly, and why:

- **`way_shapes` (48× CPU)**: IdF's join and sort fit in memory, France's spill
  (7.4 GB of scratch at a 2 GB budget). See the profile below. It also reserves
  3.21 GB at a 2 GiB (2.15 GB) budget (see the budget note after this list).
- **Wall worse than CPU in `polygons`, `lines`, `assemble` as a whole**: the serial
  parts (after merge joins, the sorts' final merges, the writers) take a larger share
  when the data no longer fits: 34% of France's assembly wall runs on at most 1.5
  domains, 21% on IdF.
- **render (20× CPU, 26× wall)**: rural France brings far more large polygons
  (forests, farmland: tier 1 input vertices 162 M vs 5.2 M, 31×) whose shattering is
  still cells × vertices, and the line merge is one group per class (one domain).
- **routing-pack (31× CPU)**: the nested-dissection ordering of the bicycle/foot
  graph, 19× IdF's time for 12.9× the vertices (FlowCutter's cuts grow with the
  graph).
- **cells (31× wall)**: page faults on the 5.1 GB mapped pack; CPU is 20×.

**The budget is exceeded in several stages.** `--memory 2G` is 2.15 GB; the engine's
peak reservation was 3.21 GB in `way_shapes`, 3.07 GB in routing-graph `points`,
2.68 GB in `areas`, 2.36 GB in `polygons` and 2.27 GB in render's tiers. The budget
allows forced reservations (`Scratch.force`) for working sets that cannot be split:
one chunk per sort run, a group, a store's chunk being filled, a lookup join's
index, a partition of a partitioned join (`engine/exec/{sort_op,group_op,store,
join_op,exec}.ml`). In the partitioned lookup join (`way_shapes`, routing `points`),
each partition is at most budget / (2 × domains), but every partition has its own
probe and output stores, each filling a chunk, and their number grows with the data
over the budget (about 80 on France, estimated from `nodes`' size). That is the likely cause; it was not
instrumented. The anon peaks stay far below the cap (3.85 GB at most in
assembly), but "under a 2 GB budget" holds only with this caveat. A fix would
make the probe/output stores of a partitioned join share one budgeted buffer, or
cap the number of partitions open for writing.

## What broke at France scale, and the fixes

Each fix was checked on Île-de-France (IdF) for identical outputs (column files
byte-identical to the previous binary; the only manifest change is a unique key that
`polygons` now declares) and for time and memory (next section).

### Geometry assembly

The first France assembly (`--memory 4G`) was killed by the 8 GB cap in `areas`, with
`way_shapes` already at 8.14 GB of anonymous memory for a 4 GB budget. In order:

1. **Sorts under-counted their memory.** The external sort reserved the bytes of the
   rows' columns but not its per-row sort temporaries (keys, permutation), so the
   `way_nodes ⋈ nodes` sort of `way_shapes` ran far over budget. The sort now reserves
   `16 × keys + 32` bytes a row on top of the data (`engine/exec/sort_op.ml`).
2. **Partitioned joins concatenated each partition** before probing it (a copy of the
   partition outside the budget): the chunks are now probed as they are, and the
   partition's key index is reserved (`engine/exec/join_op.ml`).
3. **Spilled chunks of long lists were huge.** A chunk of 4,096 rows of long lists
   (relation member lists, geometry) could weigh 8–64 MB, and a merge holds one chunk
   per run: 77 such buffers (1.9 GB) during `areas`. Chunks written to scratch are now
   cut into pieces of about 1 MiB (`engine/exec/store.ml`; test `store pieces`).
4. **`areas` sorted all area members with their geometry** (an external sort of
   every member way's shape) to group them. It is now a union of the relation areas
   (members joined with their shapes, grouped by relation) and the way areas (grouped
   straight from `ways`, which is sorted by way): no sort, no join for the 57 million
   way areas. The planner learnt that such a union (each input tagged with a constant
   column, constants increasing) is ordered by the tag then the inputs' common order,
   and unique (`engine/plan/physical.ml`, `Q.union` doc; tests in `test_engine.ml`),
   so `polygons` merges it with the areas without sorting.
5. **The string dictionary's index lived in the OCaml heap.** France has 8.9 million
   distinct strings; the `Hashtbl` from strings to codes cost about 80 bytes a string
   of heap (2.5 GB of heap in `relations` and `areas`) and every major GC marked it. It
   is now an open-addressing table of int32 codes off the heap, hashing the
   dictionary's bytes in place (`engine/core/dict.ml`; tests `dict`, `dict
   duplicate`). Heap peaks went from 2.35–2.50 GB to 0.1–0.4 GB.
6. **Writers verified unique keys with a whole-table hash set.** `polygons` (57 M
   rows, unique `(osm_type, osm_id)`) and `lines`/`points` (unique `osm_id`, sorted by
   Hilbert key) kept every key of the table in a `Hashtbl`. Keys that the planner
   proves unique but that are not a prefix of the sort order are now recorded as
   trusted instead of re-verified (`Db.create_columns ?trusted_unique`,
   `Table_file.create ~trusted_unique`, `Order_check.checked_in_order`).
7. **Stored tables were copied to scratch before joins.** The right side of a merge
   join (and a lookup join's right side larger than the budget) was first copied into
   a scratch store, on one domain: 4.2 GB of `way_shapes` took minutes. It is now read
   in place (`Store.of_table`; a large lookup-join right side is partitioned straight
   from the table, in parallel; `engine/exec/{exec,join_op,store}.ml`; tests in
   `partitioned lookup` with stored, chunked right sides, sorted and not).
8. **Ring validity was slow**: `Predicates.ring_self_intersects` recomputed vertex
   coordinates and segment extents inside its sweep; precomputing them halved the
   CPU cycles of `areas` on IdF (210 G to 112 G cycles,
   `spatial/geom/predicates.ml`).
9. **The sea** (before this session's France runs) was built as one global polygon
   from all coastline chains; it is now built cell by cell (a 500 km grid): a global
   pass keeps only the chain ends, each cell assembles its own coastline fragments, and
   the cells without coastline are filled from their neighbours
   (`spatial/geom/coastline.ml` "Grid assembly", `osm/geometry/coast.ml`, new
   `geometry/sea_cells` table; tests in `spatial/test/test_coastline.ml` (grid sea +
   grid land = rectangle, close to the global sea, random cases) and
   `test/geometry/test_sea.ml` (Monaco equals the pure reference)). France: 9,556
   coastline ways, 5,545 chains (5,540 closed), 10 dangling ends extended to the
   extract's sides, 1,705 cells with coastline, 25,677 pieces, 11 s in all.

### Routing pack and cells

At IdF scale the routing side already used 2.5 GB (`osmq routing-pack`) and 1.4 GB
(`cch cells`), extrapolating to 10–20 GB for France:

- `osmq routing-pack` kept the shapes in a `Dynarray` of boxed floats and built the
  whole pack in memory (`Route_pack.to_bytes`, a second copy). It now streams the pack
  (`osm/routing/flat_out.ml`: header and table first, then each section), keeps shapes
  in bigarrays built in two passes, sorts packed ints for the snapping segments, and
  passes the graph and the CCH topologies through temporary files. `--reuse` takes
  the graph tables of `routing-graph` instead of extracting them again. IdF: anon
  2.52 GB to 0.60 GB, same bytes (test `check_routing_pack` compares the streamed
  pack with `to_bytes`).
- `cch build` (routing-rs): subgraphs without attributes, arrays moved instead of
  copied, one malloc arena and `malloc_trim` after the ordering, the graph mapped
  instead of read, the topology streamed: IdF peak 766 to 432 MB RSS, same bytes
  (test `cch_streamed_write_is_to_bytes`).
- `cch cells`: the pack mapped, chunks streamed to the file, per-cell vectors
  replaced by one sorted array, edge data built per part: IdF anon 1.36 GB to 0.38 GB,
  same bytes.

On France, the routing pack still came within 0.4 GB of the cap: 8.16 GB sampled
anon, all in `osmq` while it built the graph file, before `cch build` ran.
`Graph_file` scanned the whole `routing/edges` table, including the shape lists of
126 million points that it never reads. Both passes now scan only the columns they
use (`osm/routing/graph_file.ml`, `scan_edges`). With the CCH builds replaced by a
stub that writes empty topologies (`bin/fake-cch`, so that only `osmq` is measured),
the peak is 4.68 GB anon. IdF: same bytes, 0.60 → 0.41 GB. The full France pack
re-run with the fix: **same bytes (md5 900eb41f…), sampled anon peak 8.16 →
5.09 GB** (reached while `cch build` orders the bicycle/foot graph), 688 s wall,
2,522 s CPU of which `osmq` 165 s.

`cch route` (the native router used to check the web routes) copied the whole
5.1 GB pack into memory and then customised every group: France ran out of memory.
It now routes over the mapped pack in place (`rt_open_static` in
`routing-rs/cch/src/ffi.rs`, `Owned::borrowed` in `cellrt.rs`,
`Runtime::open_static`): 6.7 GB anon, 21.5 s for the two routes. The web runtime
still copies (it receives the pack in its own memory). Test: in
`routing-rs/cch-build/tests/route.rs`, one synthetic pack in three is opened in
place and checked against the oracles like the others.

### Web

Two bugs that only show at France scale (`web/routing.ml`, `web/overlay.ml`,
`osm/render/format/route_pack.ml`):

- **Byte offsets above 2 GiB.** In js_of_ocaml/wasm, `int` is 31/32-bit. The cell
  chunks of `france.rchunks` (4.4 GB) start past 2 GiB, and the offsets overflowed:
  the first long route requested the whole file (4.4 GB) with a broken `Range`.
  Offsets are now floats from the manifest to the `Range` header
  (`Route_pack.chunk_range` returns a float start and an int length; the offline store
  already used floats). Test `chunk ranges past 2 GiB` in
  `test/routing/test_routing.ml` (native ints are 63-bit there, so it checks the
  contract, not the 32-bit overflow itself; the France browser run checks that).
- **The route overlay had a fixed capacity.** The route layer's texture was sized for
  the routing graph's points (126 M on France: beyond WebGL's texture limits,
  `INVALID_VALUE`, no route drawn). It now starts at 65,536 points and grows
  (doubling) when a longer line is set. Checked by the France browser run only (no
  unit test: it needs a WebGL context).

### Render

`render-chunks` (code of the cartography milestones) did not fail on France but would
have taken hours: three runs were stopped and fixed in turn. Three fixes, all with
byte-identical IdF outputs (`idf.map`, `idf.chunks`; IdF render 171 s → 116 s wall,
last tier 94 s → 65 s):

- **The tier row function ran on one domain.** Each tier's pieces were computed by a
  filter and a row function (simplify, drop, shatter) applied *after* the union of the
  sources (polygons, joined lines, sea); the engine runs a chain of filters and row
  functions on all domains only directly over a scan, so this ran on the main domain
  (France: tiers 1 and 2 took about 6 and 12 minutes at 115% CPU). The chain now goes
  into each source of the union (`osm/render/tiers.ml`, `build`).
- **Shattering lines cost cells × vertices.** A line or an outline-only ring (the
  administrative boundaries: France's, its regions', departments') was clipped against
  every cell of its bounding box, each clip going over all its vertices: on France the
  last tier sat for more than 15 minutes on one row group. `Tiers.clip_lines` puts each
  segment in the cells its bounding box touches and clips, per cell, only the runs of
  consecutive segments found there: the same pieces in the same order (`Clip.line` is
  segment-local, and a segment that misses the cell ends the piece), in time
  proportional to the segments' cells. Test `clip_lines = Clip.line cell by cell`
  (3,000 random cases, 76,310 cells with pieces) in `test/render/test_chunks.ml`.
  With it, France's last tier's pieces took 5 minutes.
- **A parallel group by was cubic in the size of a group.** `Chunked.sink` (the engine's
  key-range parallelism for `group_by` and `window`) looks for the last run boundary
  among its pending batches on every push; inside one long run it searched back to the
  run's first batch each time, copying the batch list at every step. The tier
  statistics group the last tier by class (one group: every building of France) and sat
  there for more than 20 minutes on one domain. The search now stops at the batches
  already known to be one run (`engine/exec/chunked.ml`; test `Chunked.sink: rows in
  order, runs never split, long runs` in `test/engine/test_exec.ml`). The statistics
  also take the vertex counts before grouping instead of sorting the geometry by class
  (`tiers.ml`).

## Assembly: time as well as memory

The memory fixes were checked against the coordinator's limit (IdF assembly within
about 1.3× the 86 s reference, 4 domains). The binary from before this step
(`osmq-base`) and the final one ran back to back, alternating, twice each, on
copies of the same IdF database (`--memory 4G --domains 4 --drop-intermediate`,
load average about 3–4 from the user's work). Outputs are identical: every column
file of `polygons`, `lines`, `points`, `sea`, `coastlines`, `absorbed` and `relations`
is byte-identical; only the `polygons` manifest changes (its declared unique key).

| | wall | CPU (user + sys) | engine CPU | sampled anon peak (cgroup) |
| :-- | --: | --: | --: | --: |
| before, run 1 | 84.4 s | 200.5 s | 194.4 s | 3.12 GB |
| before, run 2 | 90.1 s | 219.8 s | 213.5 s | 3.08 GB |
| after, run 1 | 70.6 s | 176.3 s | 169.6 s | 2.53 GB |
| after, run 2 | 68.6 s | 173.5 s | 168.2 s | 2.54 GB |
| after, under `perf` (lower load) | 58.8 s | | 140.6 s (samples) | 2.56 GB |

So the final code is about **20% faster in wall and CPU on IdF and uses 0.55 GB
less memory**: no slowdown was traded for memory. Per stage (run 2 of each, engine
CPU / wall / process anon peak):

| stage | before | after | why |
| :-- | :-- | :-- | :-- |
| way_shapes | 26.8 s / 16.9 s / 1.32 GB | 26.1 s / 16.5 s / 1.32 GB | unchanged (the sort's reservation is larger, but IdF fits in memory) |
| ways | 32.7 s / 10.7 s / 1.19 GB | 27.3 s / 9.3 s / 0.13 GB | `way_shapes` read in place instead of copied to a store |
| relations | 2.3 s / 1.1 s / 1.18 GB | 2.3 s / 0.9 s / 0.36 GB | dictionary off the heap |
| areas | 81.7 s / 27.1 s / 3.26 GB | 57.8 s / 17.2 s / 1.08 GB | way areas without sort or join; faster ring validity |
| polygons | 33.4 s / 15.9 s / 2.76 GB | 26.2 s / 12.3 s / 2.56 GB | union merged without sort; trusted unique key |
| lines | 12.3 s / 5.9 s / 2.68 GB | 9.7 s / 4.2 s / 0.68 GB | table-read join |
| points | 19.5 s / 8.1 s / 1.78 GB | 14.9 s / 5.3 s / 0.51 GB | trusted unique key, table-read join |

The intermediate measurements of the session (`logs/summary.tsv`, `idf-asm-*`) are
noisier (load 4–26). One intermediate version took 309 s (`idf-assemble-new`, the
3.6× slowdown that was flagged); it is not what was kept.

### Profile

Measured with `perf record` (user-space and kernel samples, no call graphs: OCaml
code has no frame pointers here) on the whole `osmq assemble`, the samples split
by stage with the stage end times, and by symbol into categories (script
`bin/perfcat.py` in the scratch directory). "Domains busy" is the samples per
100 ms divided by the sampling rate, averaged over the stage; "wall at ≤ 1.5 busy"
is the share of the stage's 100 ms windows where at most one and a half domains
worked, i.e. a serial section. Categories: `gc` (marking, sweeping, minor
collections, allocation), `storage codec` (page encoding and decoding:
`Engine_storage`), `sort/merge`, `join` (`Join_op`, `Key_index`), `group_by`,
`columns/eval` (the rest of the engine: column copies, builders, expression
evaluation), `row functions` (ring assembly, validity, Hilbert keys, rules),
`ocaml runtime/stdlib` (polymorphic compare, `Array`, `List`, `String`), libc,
kernel (page faults, I/O).

IdF, final code (`--memory 4G`, 4 domains, `perf -F 499`, 70,000 samples; the
stage walls are those of this run, 58.8 s in all):

| stage | wall s | CPU s (samples) | avg domains busy | wall at ≤ 1.5 busy | gc | storage codec | sort/merge | join | group_by | store/spill | columns/eval | row functions | ocaml runtime/stdlib | libc | kernel |
| :-- | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: |
| way_shapes | 14.9 | 25.5 | 1.70 | 33% | 19% | 15% | 0% | 19% | 2% | 0% | 8% | 0% | 17% | 3% | 17% |
| ways | 7.8 | 21.3 | 2.73 | 5% | 20% | 24% | 0% | 2% | 2% | 0% | 15% | 1% | 18% | 3% | 15% |
| relations | 0.7 | 2.5 | 3.13 | 12% | 18% | 1% | 0% | 2% | 0% | 0% | 9% | 31% | 27% | 3% | 7% |
| areas | 12.5 | 40.8 | 3.24 | 3% | 21% | 10% | 0% | 0% | 2% | 0% | 15% | 18% | 19% | 7% | 9% |
| absorbed | 0.7 | 0.8 | 1.20 | 100% | 20% | 9% | 0% | 2% | 0% | 0% | 33% | 11% | 6% | 1% | 19% |
| polygons | 11.6 | 24.7 | 2.13 | 41% | 19% | 20% | 1% | 1% | 0% | 0% | 23% | 4% | 7% | 4% | 21% |
| lines | 3.9 | 9.5 | 2.38 | 15% | 19% | 26% | 2% | 1% | 1% | 0% | 17% | 2% | 10% | 3% | 19% |
| coastlines | 0.5 | 1.5 | 2.57 | 17% | 17% | 10% | 0% | 3% | 3% | 0% | 19% | 10% | 33% | 2% | 2% |
| points | 4.7 | 13.9 | 2.96 | 0% | 18% | 24% | 2% | 1% | 1% | 0% | 17% | 4% | 16% | 2% | 15% |
| all | 57.3 | 140.6 | 2.45 | 21% | 19% | 17% | 1% | 4% | 1% | 0% | 16% | 7% | 16% | 4% | 15% |

("all": the wall at ≤ 1.5 busy is weighted by the stages' walls.) On IdF the
serial sections are `way_shapes` (the join's build and the sorted output on one
domain: `Key_index.find` and `Join_op.chunk_of` lead the samples) and `polygons`
(after the merge join, see below). `areas` is now well parallel (3.2 domains).
Kernel time (15%) is page faults on mapped tables and scratch I/O; "spill I/O"
proper is not separated by `perf` without call graphs, but there is no scratch at
all on IdF at 4 GB.

France, final code, the whole assembly from the base tables (`--memory 2G`, 4
domains, `perf -F 99`, 375,000 samples; run `france-assemble-final`):

| stage | wall s | CPU s (samples) | avg domains busy | wall at ≤ 1.5 busy | gc | storage codec | sort/merge | join | group_by | store/spill | columns/eval | row functions | ocaml runtime/stdlib | libc | kernel |
| :-- | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: | --: |
| way_shapes | 611.5 | 1288.6 | 2.11 | 33% | 17% | 27% | 5% | 7% | 1% | 0% | 7% | 0% | 13% | 3% | 20% |
| ways | 170.5 | 452.7 | 2.65 | 8% | 20% | 26% | 0% | 2% | 1% | 0% | 13% | 6% | 18% | 3% | 12% |
| relations | 15.7 | 52.9 | 3.37 | 0% | 18% | 4% | 0% | 0% | 0% | 0% | 5% | 36% | 26% | 3% | 7% |
| areas | 383.5 | 1067.5 | 2.78 | 17% | 22% | 10% | 0% | 0% | 2% | 0% | 14% | 20% | 20% | 6% | 5% |
| absorbed | 13.5 | 15.6 | 1.15 | 99% | 17% | 21% | 2% | 1% | 0% | 0% | 26% | 5% | 7% | 3% | 17% |
| polygons | 359.9 | 512.9 | 1.43 | 65% | 21% | 30% | 2% | 1% | 0% | 0% | 19% | 3% | 6% | 6% | 12% |
| lines | 109.5 | 203.3 | 1.86 | 38% | 21% | 31% | 1% | 2% | 1% | 0% | 16% | 4% | 13% | 3% | 8% |
| coastlines | 11.2 | 26.3 | 2.34 | 12% | 17% | 8% | 0% | 4% | 3% | 0% | 18% | 12% | 32% | 3% | 4% |
| sea_cells | 1.2 | 1.7 | 1.43 | 50% | 18% | 6% | 0% | 4% | 2% | 0% | 18% | 13% | 36% | 2% | 1% |
| points | 86.0 | 163.9 | 1.90 | 34% | 26% | 48% | 1% | 0% | 0% | 0% | 9% | 0% | 3% | 1% | 10% |
| all | 1762.5 | 3785.3 | 2.15 | 34% | 20% | 23% | 2% | 3% | 1% | 0% | 12% | 8% | 15% | 4% | 12% |

The stages add up to 1,762 s of the 1,825 s wall; the rest is opening the tables,
the final summary and dropping the intermediate tables. **A third of the wall time
(600 s) runs on at most one and a half domains**, mostly in `polygons` (234 s) and
`way_shapes` (202 s), then `areas` (65 s), `lines` (42 s) and `points` (29 s). By
operator: the storage codec is the largest single share (23% of CPU: encoding the
written tables and every spill, decoding mapped pages), then the GC (20%), then the
row functions (8%, almost all in `areas` and `relations`: ring assembly and
validity). Sort, join and group-by code proper are small (2%, 3%, 1%): their cost
shows up as codec work (spills and merges), column copies and kernel time (20% of
`way_shapes`: page faults and scratch I/O). The engine's own timing gives the same
split by stage (the stage lines in `logs/france-assemble-final.out`).

`way_shapes` (the `way_nodes ⋈ nodes` lookup join, 693 M node references into
531 M nodes, then a sort back by way and position) is the stage that scales worst:
37× IdF's wall and 48× its CPU for 15× the rows. On IdF the 31 M nodes fit in the
budget and the join is a plain in-memory lookup; on France the join is partitioned
to scratch and the sort spills (7.4 GB of scratch at 2 GB), so every row is
encoded and decoded twice more (codec 27% and kernel 20% of its CPU, against 15%
and 17% on IdF), and a third of the stage runs on at most 1.5 domains.

Where the serial time goes (France, samples in the windows with at most 1.5 domains
busy, from the previous France run `france-assemble5`, 371 s and 67% serial for
`polygons`, close to the final run): in `polygons` 34% on the main domain and 27% on one pool domain; the leading
symbols are page encoding (`delta_min_max`, `runs_of`, `min_max`, `put`: the writer
and the sort's spills), `Column.append` (builders), `list_extremum` and
`Hilbert.go` (the bounding box and Hilbert key computed after the merge join), and
GC marking. The plan explains it: in `polygons`, `lines` and `points` only the
scans and the filters directly over them run on all domains; everything after a
merge join (the projections, the sort's input) runs on the main domain, the right
side of a merge join that is not a bare scan is first copied into a scratch store
on the main domain (the tags of `polygons`: 4.2 GB of scratch), the sort's final
merge is one loser tree, and the writer encodes one row group at a time.

### Speed-ups

Done in this step (all with identical outputs):

| change | effect |
| :-- | :-- |
| all of the assembly fixes together | France assembly: killed by the cap (first run) → 1,825 s wall, 4.31 GB anon at a 2 GB budget; `ways` 366 → 170 s and 6.09 → 2.56 GB anon (first run at 4 GB vs final at 2 GB); IdF 84–90 s → 69–71 s, 3.1 → 2.54 GB |
| `areas` without sort or join for way areas | France `areas` 930 s → 383 s wall (526 s in a run under heavier load), 7.8 GB → 0.1 GB scratch |
| routing pack: `Graph_file` scans only its columns | France `routing-pack` 8.16 → 5.09 GB anon, same bytes |
| `cch route` over the mapped pack | the France native check: out of memory → 6.7 GB, 21.5 s |
| dictionary index off the OCaml heap | France heap 2.5 GB → 0.1–0.4 GB; less GC marking in every stage |
| unique keys trusted instead of re-verified | `polygons` no longer slower than before with its new unique key (IdF 13.7–14.4 s → 12.7–13.1 s) |
| stored tables read in place by joins | no single-domain copy of `way_shapes` (4.2 GB) or `nodes`; IdF `ways` anon 1.19 → 0.13 GB |
| `ring_self_intersects` with precomputed coordinates | IdF `areas` 210 G → 112 G cycles |
| render: tier row function on all domains | France tier 1: about 6 → 1 min; tier 2: about 12 → 6 min |
| render: lines shattered per segment's cells | France last tier's pieces: stuck > 15 min on one row group → 5 min |
| parallel group by linear in the group's batches | France last tier's statistics: > 20 min (unfinished) → seconds; IdF last tier 94 → 65 s |

Ranked by expected gain on France (wall of the current code, at `--memory 2G` on 4
domains; estimates from the profile, not measured). None of these was implemented
here: items 1–4 change how the executor schedules joins, sorts and writers (they
need their own tests of order and determinism across domains and budgets), and
items 5–8 are each a few percent.

1. **Parallel merge joins and what runs above them** (`polygons` 360 s, `lines`
   110 s, `points` 86 s, `absorbed`, routing `edges`/`vertices`). Cut the left input
   into row groups and seek the right input by key (zone maps of the sorted key
   column give each row group's key range), run the join and the projections above it
   in pool tasks, results pushed in order (as `parallel_scan` does). Expected: these
   stages from 1.4–1.7 domains busy to about 3, roughly −250 s on France.
2. **Do not copy a merge join's right input when it is a union of scans**: read each
   input of the union in turn as its own store-of-table (`polygons`' tags: 4.2 GB
   written and read back on one domain). −60 to −100 s.
3. **Parallel final merge of the external sort and a pipelined writer**: split the
   runs by sampled splitter keys and merge the ranges in parallel; let the writer
   encode several row groups at once (it waits for each flush before the next). The
   serial tails of `polygons`/`lines`/`points` are mostly this and item 1. −100 s.
4. **`way_shapes` (611 s, 37× IdF for 15× the rows)** spilled 7.4 GB at a 2 GB
   budget and went over that budget (3.21 GB reserved, 3.85 GB anon): the
   `way_nodes ⋈ nodes` join probes 693 M node references into 531 M nodes. An
   ordered approach (sort the node references by node id, merge with `nodes`, which is
   already sorted, then sort back by way) replaces a partitioned hash join with two
   external sorts and a merge. Needs measuring first; −100 to −300 s.
5. **GC (20% of CPU on France, 19% on IdF)**: minor-heap and major-slice work of
   short-lived lists and arrays in row functions, and major cycles triggered by
   bigarray buffers (`custom_major_ratio`). Tuning does not help: IdF with
   `OCAMLRUNPARAM=o=200` (space overhead doubled), twice, with a default run in
   between, took 226 and 223 s CPU against 218 s (load average 7, runs
   `idf-gc-*`): no gain within the noise. The work comes from allocation volume, so
   the remedy is allocating less (reused buffers, unboxed coordinates in the ring
   code, fewer intermediate lists in `Eval`). −5% to −10% CPU, spread over stages.
6. **Page codec (23% of CPU on France, 17% on IdF)**: `runs_of`, `min_max`, `delta_min_max` and `checksum`
   are separate passes over each page; one fused pass, and a cheaper codec for scratch
   files (written once, read once), would remove about half. −5% to −8% CPU.
7. **Row functions of `areas` (23% of its CPU)**: allocation in ring assembly
   (`caml_uniform_array_make`, `Array.init`), polymorphic `compare_val` in sorts of
   int pairs; specialised comparisons and reused buffers. −10% of `areas`.
8. **Tag predicates per row** (`String.starts_with`, `List.exists` in `kept`,
   `significant`, `coastline`): evaluate them once per dictionary code instead of once
   per tag. Small for assembly (2–9% of `ways`, `coastlines`, `points`).

Render, from the France run (in order): the line merge (`render/line_chains`) is a
group by (class, bucket, state) whose UDF links all the lines of a class at once:
one group holds every residential road of France, run on one domain (13 minutes for
both variants); splitting the groups by connected component or by a coarse spatial
key would parallelise it. After it, the last tier's chunks (1,195 s CPU, of which
203 s triangulation, mostly encoding 58,180 chunks), the labels (800 s CPU, joined
named ways grouped by name) and the polygon part of shattering, which still clips
each large polygon against every cell of its bounding box (O(cells × vertices);
the forests and farmland of tier 1–2 at France scale; a sweep over the polygon's
edges by cell row, like `clip_lines`, would remove it).

## Web

The France files served from a private site directory (symlinks to the outputs),
Chromium headless with swiftshader (software WebGL: frame and upload times are
much slower than a GPU), 1200×900, empty cache and no offline store, one fresh page
per case (`bin/web.mjs`). Results in `tmp/web/france-results.json`, screenshots in
`/home/jerome/tmp/osm-ng-scratch/france/shots/` (`run1/` holds the first run, before
the two web fixes). No errors in any case.

| case | view | ready / settled | map chunk requests (bytes) | routing requests (bytes) | all requests (bytes) |
| :-- | :-- | --: | --: | --: | --: |
| country | zoom 5.5, tier 0, 20 chunks drawn | 462 / 1,527 ms | 4 (2.42 MB) | 1 (3.18 MB, skeleton) | 21 (14.09 MB) |
| Lyon | zoom 12, tier 2, 68 chunks | 428 / 4,398 ms | 22 (12.06 MB) | 1 (3.18 MB) | 39 (23.73 MB) |
| Paris streets | zoom 16, tier 3, 22 chunks | 425 / 3,102 ms | 9 (3.83 MB) | 1 (3.18 MB) | 26 (15.50 MB) |
| short route, Paris, car | zoom 15 | route at 9.6 s | 22 (10.28 MB) | 4 cells (35.92 MB) | 42 (54.69 MB) |
| Lille – Marseille, car (hybrid) | country view | route at 5.2 s | 4 (2.42 MB) | 16 (218.12 MB, 21 cells) | 36 (229.04 MB) |

Every case also fetches the map manifest (7.13 MB, `france.map`, whole) and the
routing manifest (0.19 MB, `france.rcells`); the rest are the page's own files.

- Skeleton customisation (the `T` graph of the car group, 5,427 vertices, 741,793
  arcs) on first load: 444 ms in wasm (country case), 14.7–14.8 ms when routing
  afterwards.
- Short route: 2.07 km, cost 2,693, 122 points; customisation 20.8 ms (T 14.8 ms,
  cells 6 ms), wasm memory 183 MB. Long route: 1,000.7 km, cost 294,914, 10,614
  points, 1,576 arcs, 21 cells loaded; customisation 206.7 ms (cells 192 ms), wasm
  memory 882 MB.
- **Both routes equal the native router** (`cch route` over `france.routing`, same
  endpoints and profile): same cost, length, points and arcs.
- Screenshots: `france-country.png`, `france-city-lyon.png`, `france-street-paris.png`,
  `france-short-route-paris.png`, `france-long-route-lille-marseille.png`.

## Still too slow or too big

In order of what hurts most:

1. **Routing cells are too big at country scale.** The cell count is about the same
   for IdF and France (150 vs 162 car cells), so France cells are 14× larger: median
   2.85 MB (car) and 6.2 MB (bicycle/foot), 9.8 / 17.8 MB with their geometry chunks.
   A 2 km route fetched 36 MB; Lille–Marseille fetched 218 MB and grew wasm memory to
   882 MB (too much for a phone). Recommendation: size cells by vertex count (IdF's
   ~5,000–8,700 vertices a cell gives ~2,000 cells for France) with a second
   skeleton level so that `T` stays small, and stop copying shared geometry chunks
   into each cell (2.9 GB of copies for 1.9 GB of geometry).
2. **The map manifest is 7.13 MB** (86,656 chunks), fetched whole before the first
   draw. Split it by tier, or by area for the last tier.
3. **Render takes 50 minutes on 1.8 domains** (5,519 s CPU). The serial line merge
   (13 minutes), then tier 3's chunks and the labels (above).
4. **Assembly**: 30 minutes (see the profile and the ranked list); `polygons`,
   `lines`, `points` at 1.4–2.1 domains busy.
5. **`cch cells` peaks at 6.85 GB** (cgroup anon; 4.8 GB in the process's own
   accounting, RSS 8.16 GB with the mapped pack): within the cap but close. The
   geometry data (`gdata`, 1.5 GB) and the per-cell boxes are all held at once; they
   could be built and written group by group.
6. **`cch build` bicycle/foot ordering**: 361 s and 4.48 GB RSS for 17.4 M vertices
   (car: 73 s, 2.4 GB). FlowCutter on 4 directions; `threads: 0` here.
7. **`cch route` (native check) 6.7 GB** over the mapped 5.1 GB pack (not
   investigated further: a test tool; its memory is the customised metrics and the
   unpacking state).
8. **The engine's budget is exceeded by forced reservations** (up to 3.21 GB
   reserved at a 2.15 GB budget, `way_shapes`; see "Per stage").
9. **Sizes**: `france.chunks` 9.73 GB (tier 3: 7.1 GB, buildings 319 M vertices,
   points coded at 5.8 GB); `france.rchunks` 4.41 GB; `france.db` 15.9 GB without
   the render tables (7.6 GB more when they are kept).

## Disk

Scratch (`/home/jerome/tmp/osm-ng-scratch/france/`) peaked at about 42 GB (the
database with base, geometry, render and routing tables, the outputs and
`france.routing`); kept under the 60 GB limit by dropping intermediate tables. At the
end: 32 GiB (`du`): `france.db` 15 GiB (base 7.7, geometry 5.6, routing tables
1.4, strings 0.25), `france.chunks` 9.1 GiB, `france.rchunks` 4.2 GiB, `idf/`
2.6 GiB (the IdF reference), `tmp/` 0.9 GiB (one IdF database copy, perf scripts,
web logs), logs, screenshots, binaries. Removed: `france.routing` (rebuilt identically in 11 minutes
by `routing-pack --reuse`), the render tables of `france.db` (rebuilt by
`render-chunks`), the debug binaries and the old routing-rs traces.

## Build speed, round one

Goal: geometry assembly and render faster through better algorithms and more
concurrency, with outputs byte-identical to the M10 step 1 binary (commit 0a91344,
saved as `osmq-base`) for every domain count and budget.

How identity was checked:
- **IdF and Luxembourg assembly:** every column file of `geometry/`, `render/` and
  `_strings` compared with `osmq-base`'s (`diff -rq`), at `--memory 4G` and, for IdF,
  also at `--memory 160M`, where every sort and join spills.
- **IdF render:** the render tables and `idf.chunks`, at `--memory 4G` (twice) and
  `160M`.
- **Not compared:** `idf.map`, which differs from byte 9. The other agent's uncommitted
  map manifest change (`osm/render/format/`) is in the tree.
- **Determinism across domains and budgets:** the m4 gate (`test/m4/test_out_of_core.ml`)
  and the new engine tests below.

How it was measured:
- Every run under `capped 6G` with 4 domains.
- Base and new alternated, on a shared laptop. Load from the user's work makes wall
  times vary by 2–4×.
- "Busy": CPU / wall, from the cgroup's CPU counter sampled every second.
- "Serial": the share of seconds with under 1.5 cores busy.

### The changes

1. **Parallel merge joins and the operators above them** (`engine/exec/exec.ml`,
   `join_op.ml`, `store.ml`).
   - **Where it applies:** a pipeline of filters, projections, flat maps, merge joins and
     lookup joins now runs in pool tasks, results pushed in input order.
   - **The left input:** cut either into the row groups of its scan (zone maps prune
     them), or into pieces of about `chunk_rows` rows when it is not a scan (a sort, a
     group by, another join).
   - **The right side of a merge join:** a shared, closed store, never copied when it is
     a stored table.
     - Each task seeks its first left key by binary search over the first keys of the
       right chunks, then within the chunk.
     - Decoded right chunks are reference-counted and shared between tasks, with the
       last `2 × domains` idle ones kept. Without this, the chunks at piece boundaries
       were decoded twice.
   - **Lookup joins:** they build their index once and probe it from every task. A
     partitioned one, whose right side does not fit, feeds the pieces above it.
   - **Budget:** pieces in flight are counted (inputs and outputs), and at most
     `domains` of them are in flight.
   - **Tests** (`test/engine/test_engine.ml`):
     - `parallel joins: pieces joined by tasks = one domain = reference`: 300 cases,
       4 join kinds, 1 or 2 keys, nulls, repeated keys straddling pieces and chunks,
       2–4 domains, budgets from none to 500 bytes, chunk_rows from 1.
     - `parallel joins: a limit stops early`.
     - Breaking the seek by one row makes these tests and the domains test fail.
2. **Parallel final merge of the external sort** (`engine/exec/merge.ml`,
   `sort_op.ml`).
   - **The algorithm:** splitter keys are taken among the first rows of the runs'
     chunks, and each run is cut at the first row not below each splitter by binary
     search, so equal keys stay in one range. The ranges are merged by pool tasks and
     emitted in order: the same rows in the same order as the loser tree.
   - **Where it is used:** a spilled sort's runs and the partitioned lookup join's
     output merge.
   - **Where it is not:** the in-memory parallel sort keeps the loser tree. Merged by
     ranges, its runs took 0.5 GB more on IdF at `4G` (`polygons` 2.55 → 3.09 GB of
     budget, anon 2.54 → 3.06 GB) for no gain in wall: 44.9 s without against
     49–54 s with.
   - **Range size:** a range must cover at least two chunks of every run, because a
     range decodes every chunk it overlaps. With smaller ranges, IdF's `polygons` sort
     at `--memory 160M` (902 runs) took 76 s of CPU instead of 38.
   - **Budget:** the ranges in flight must fit half the budget, and their outputs are
     reserved up front with `try_reserve`. Otherwise the merge stays on one domain.
     - So at IdF scale and `160M`, only the `points` and `relations` sorts merge in
       parallel.
     - At France scale and `2G`, the large sorts meet the rule. The France run below
       is the check.
   - **Database dictionary:** a range never adds strings to it (`Dict.persistent`),
     since the order would depend on scheduling. A range that would merges the rest
     on the calling domain, so the rows and the dictionary come out as with the serial
     merge.
   - **Tests:**
     - `Merge.parallel_merge = Merge.merge` (test_exec, 400 cases): empty chunks, spilled
       and in-memory runs, ranges of one row, 1–4 domains, runs on the database's
       dictionary and runs on private ones. The outputs are written to the dictionary
       as a table writer does, and the dictionary must come out the same.
     - `sorts: spilled runs merged by ranges on the pool = one domain`.
     - `lookup join: partitioned on several domains, outputs merged by ranges`.
     - Mutations caught: dropping a range fails four tests; breaking ties fails three;
       disabling the dictionary guard fails the merge test.
3. **Line merge chains on int arrays** (`osm/render/line_merge.ml`).
   - **The algorithm:** ways sorted and numbered densely, partners in an int array,
     chains walked iteratively. The same chains, ids and errors as before.
   - **Speed:** 1 M links in 0.71 s instead of 3.03 s. The test in
     `test/render/test_chunks.ml` checks it against a copy of the previous code on 3,000
     random inputs (291 of them faulty).
   - **On IdF:** no measurable change in render's line merge (48.5 / 59.5 s CPU before,
     61.3 / 60.3 s after, within the noise). The chain function is not where IdF's line
     merge spends its time.
4. **Polygon shattering by column** (`spatial/geom/clip.ml`, `osm/render/tiers.ml`).
   - **The algorithm:** a polygon is clipped to each column of cells once (the two x
     passes of Sutherland–Hodgman), and then only the y passes run per cell of the
     column. Before, all four passes ran per cell.
   - **Speed, in isolation** (`spatial/test/bench_geom.exe`, a ring cut into a grid's
     cells): n = 20,000, 32 × 32 cells: 1.19 → 0.06 s; n = 100,000, 64 × 64 cells:
     24.2 → 0.56 s.
   - **In the build, not isolated:** France's tiers 1–3 took 230 / 480 / 1,310 s
     against 204 / 551 / 1,149 s in the reference, and IdF's tiers at `160M` were also a
     little slower. Those times include chunk building and other loads; this round did
     not measure what share of a tier shattering takes.
   - **Test:** `clip_column_same` checks the result against `Clip.polygon` for every
     cell.
5. **Hilbert key by table** (`spatial/hilbert.ml`).
   - **Why it works:** the level-by-level rotations only swap and complement the
     coordinates, so a 4-state machine and a table of 4 states × 16 × 16 give 8 bits
     of key per lookup, without allocation.
   - **Speed:** at order 31, 45 ns per key instead of 289 ns.
   - **On IdF** (`--memory 160M`, `perf`): 1.03% → 0.14% of cycles. On France it was
     0.7% of assembly's samples, so about 25 s of CPU.
   - **Test:** `spatial/test/test_hilbert.ml` compares the keys bit for bit with the
     previous code, kept as `Hilbert.key_reference`: random points at every order,
     corners and bit patterns, the extreme OSM coordinates.
6. **Over-budget report** (`engine/exec/budget.ml`, the stage line in
   `tools/osmq.ml`).
   - Forced reservations are labelled by operator. A stage line now ends with the
     operators that took the reservations beyond the budget, e.g.
     `over budget: parallel scan output +0.21 GB (57x), sort buffer +0.20 GB (900x)`
     (IdF `polygons` at `160M`).

### IdF before and after

The final code (every change above), base and new alternated, twice each.

Assembly (`--memory 4G`):

| run | wall | CPU (user+sys) | busy | serial | anon peak |
| :-- | --: | --: | --: | --: | --: |
| base 1 | 63.2 s | 154.2 s | 2.44 | 10% | 2.54 GB |
| new 1 | 50.1 s | 167.8 s | 3.33 | 0% | 2.55 GB |
| base 2 | 62.1 s | 154.0 s | 2.47 | 8% | 2.55 GB |
| new 2 | 47.0 s | 158.5 s | 3.33 | 0% | 2.55 GB |

Stages, base run 2 against new run 2 (CPU / wall):

| stage | base | new |
| :-- | :-- | :-- |
| `way_shapes` | 25.9 / 16.3 s | 27.1 / 7.4 s |
| `polygons` | 24.5 / 11.7 s | 24.2 / 8.1 s |
| `lines` | 8.4 / 3.7 s | 8.2 / 2.8 s |
| `points` | 12.9 / 4.6 s | 19.8 / 5.8 s |

What the numbers say:

- **Wall:** −20 to −25% (busy 2.45 → 3.33, nothing serial left at this budget).
- **CPU:** +3 to +9%. With 3.3 of 4 cores busy (8 threads), each core runs slower,
  so the same work costs more CPU seconds.
- **Anon peak:** unchanged.

Assembly (`--memory 160M`), where everything spills:

| run | wall | CPU | busy | serial | anon peak |
| :-- | --: | --: | --: | --: | --: |
| base | 83.6 s | 209.4 s | 2.49 | 15% | 1.17 GB |
| new | 83.7 s | 225.2 s | 2.71 | 12% | 1.07 GB |

What the numbers say:

- **No gain at this budget.** The final merges stay on one domain (their ranges would
  not fit), and the parallel pipelines' outputs in flight shrink the sorts' buffers,
  which then write more runs (see "What remains").

Render (`--memory 4G`, from the same assembled database):

| run | wall | CPU | busy | serial | anon peak | tier 3 | line merge CPU |
| :-- | --: | --: | --: | --: | --: | --: | --: |
| base 1 | 110.0 s | 261.6 s | 2.39 | 21% | 2.66 GB | | |
| new 1 | 110.1 s | 264.8 s | 2.42 | 18% | 2.65 GB | | |
| base 2 | 109.9 s | 254.8 s | 2.33 | 25% | 2.67 GB | 60.1 s | 49.9 s |
| new 2 | 136.6 s | 304.5 s | 2.25 | 30% | 2.66 GB | 69.0 s | 67.9 s |
| base, `160M` | 175.1 s | 331.9 s | 1.92 | 38% | 0.48 GB | 75.0 s | 71.7 s |
| new, `160M` | 168.0 s | 334.0 s | 2.01 | 38% | 0.45 GB | 71.7 s | 87.3 s |

What the numbers say:

- **No render gain shown on IdF.** The runs differ by up to 25% under the same binary
  (new 1 against new 2).
- An earlier pair of the same comparison (under more load, before the last changes)
  gave 121 / 132 s against 113 / 112 s.
- **The longest serial part is chunk building** (`osm/render/chunk_build.ml`, not
  changed here): from about 51 s to 91 s of a 112 s run, at 1.4–1.6 cores.

### The partitioned lookup join over its budget

This is the 3.21 GB reserved at a 2 GB budget in France's `way_shapes`.

**What the over-budget report shows.** In France run 1:

- `lookup partition +1.04 GB (49x)` and `store chunk +1.04 GB (78,372x)`.
- On IdF at `160M`: +0.08 GB, half the budget there too.

**The cause.** The probe rows (the left input numbered and split by partition) fill
the budget while the left input comes in. When the partitions are joined, `domains` at
a time, each forces its right side (up to `budget / (2 × domains)`) on top of them.

From then on, every output store is over budget and spills at every batch.

**The fix** (`engine/exec/join_op.ml`):

- Before the joins, the probes go to disk if the partitions joined at once would not
  fit beside them.
- A partition finished while over budget spills its output.

**The effect, same outputs:**

| | budget peak | excess | anon | wall |
| :-- | --: | --: | --: | --: |
| France `way_shapes`, before | 3.19 GB | +1.04 GB | 3.77 GB | 608 s |
| France `way_shapes`, after | 2.42 GB | +0.27 GB | 2.99 GB | 563 s |
| IdF at `160M`, before | 0.25 GB | +0.08 GB | 0.33 GB | |
| IdF at `160M`, after | 0.18 GB | +0.02 GB | 0.25 GB | |

**What remains.** About 60,000 single-batch spills: the outputs of the partitions in
flight still spill at every batch once the budget is full.

### France

France ran on a copy of `france.db` in this round's scratch directory, at `--memory 2G`
with 4 domains under `capped 6G`. Single runs, compared with the M10 step 1 runs in
`osm-ng-scratch/france/logs` (other loads, the reference assembly under `perf -F 99`),
so the walls are indicative only.

**Identity.**

- Assembly: `geometry/` byte-identical in both runs.
- Render: `france.chunks` byte-identical.
- Not compared:
  - The render tables, since the original database no longer has them.
  - `france.map`, because of the format change in the tree.

**Every stage fits in 6G.**

- Anon peaks: 4.44 and 4.58 GB in assembly, 3.39 GB in render.
- The cgroup's peak reaches the cap: that is page cache, reclaimed, and no job was killed.

| run | wall | CPU | busy | serial | anon peak |
| :-- | --: | --: | --: | --: | --: |
| assembly, M10 step 1 (`perf -F 99`) | 1,825 s | 3,883 s | | | 4.31 GB |
| assembly, new, run 1 | 1,587 s | 3,830 s | 2.43 | 28% | 4.44 GB |
| assembly, new, run 2 (with the partition fix) | 1,558 s | 3,873 s | 2.51 | 26% | 4.58 GB |
| render, M10 step 1 | 3,022 s (suspension excluded) | 5,520 s | | | 3.78 GB |
| render, new | 2,712 s | 5,385 s | 2.00 | 44% | 3.39 GB |

Assembly stages (CPU / wall):

| stage | M10 step 1 | new, run 1 | new, run 2 |
| :-- | :-- | :-- | :-- |
| `way_shapes` | 1,241 / 611 s | 1,222 / 608 s | 1,157 / 563 s |
| `ways` | 405 / 170 s | 449 / 141 s | 384 / 120 s |
| `areas` | 1,156 / 383 s | 953 / 303 s | 1,051 / 335 s |
| `polygons` | 517 / 360 s | 588 / 277 s | 629 / 293 s |
| `lines` | 169 / 109 s | 233 / 122 s | 199 / 88 s |
| `points` | 149 / 86 s | 177 / 68 s | 220 / 85 s |

What the numbers say:

- **Assembly: about −15% wall.**
  - It comes from `polygons`, `ways`, `lines` and `points` running their joins on all
    domains, and from `way_shapes` in run 2.
- **CPU is not lower in the stages changed.**
  - It rose: `polygons` 517 → 588 / 629 s, `lines` 169 → 233 / 199 s, `points`
    149 → 177 / 220 s.
  - The total stays near 3,850 s only because `areas`, which did not change, took less
    (1,156 → 953 / 1,051 s).
  - The cause of the rise is not known. Candidates:
    - slower cores when all of them are busy (seen on IdF too);
    - the shared right chunks decoded by several tasks;
    - load.
- **Render: −10% wall, outside the tiers.**
  - The line merge took 987 → 856 s CPU and the labels 650 s.
  - Tiers 0–3 took 76 / 230 / 480 / 1,310 s, against 86 / 204 / 551 / 1,149 s.
  - Render still runs 44% of its wall on at most 1.5 cores. After the first 20 minutes
    it is mostly under 2 cores: tier 3's chunks (1,164 s CPU, `chunk_build.ml`) and the
    labels.
- **Which binary.**
  - France render and assembly run 1 used the binary without the partition fix, the
    Hilbert table and the in-memory merge change.
  - Assembly run 2 had the partition fix, but not the Hilbert table or the in-memory
    merge change.

### What remains, ranked

By expected gain on France:

1. **Chunk building in render** (`osm/render/chunk_build.ml`; another agent's file,
   not changed here).
   - On France, 1,164 s of CPU in tier 3, at about 1.5 cores.
   - On IdF, the longest serial window of render (51–91 s of 112 s, at 1.5 cores).
   - Encoding the chunks of a tier on all domains would take about 15 minutes off
     France's render.
2. **The start and the middle of `way_shapes`.**
   - Its first two minutes run at 1.1–1.2 cores: the probe side is split by partition
     on one domain.
   - 360–540 s run at 1.65 cores: the merge of the partitions' outputs back into
     the left order.
   - That merge stays on one domain because its run chunks are small, from the spills
     at every batch above. Writing partition outputs in chunks of about 1 MB would let
     it run by ranges.
   - The ordered approach of the earlier list (sort the node references, merge with
     `nodes`) is still open.
3. **Render's line merge and labels** (856 + 650 s CPU on France).
   - The chain function is no longer a cost (0.7 s per million links).
   - What remains are the sorts and group-bys around it, and the one group per class.
     Splitting by connected component needs a component pass first: not done.
4. **Small budgets and the parallel pipelines.**
   - Up to `2 × domains` row-group outputs of a parallel scan wait to be pushed,
     counted in the budget.
   - At small budgets they starve the sort above: IdF `polygons` at `160M` wrote
     902 runs of about 1 MB (`parallel scan output +0.21 GB` in the over-budget report).
   - Sizing the window of `parallel_chunks` by the budget would bound it.
5. **Not done:**
   - Item 2 of the earlier list (the union right side without a copy).
   - A pipelined writer.
   - Items 5–8 (GC, codec).
