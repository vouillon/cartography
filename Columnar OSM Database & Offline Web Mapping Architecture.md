# **Columnar OSM Database & Offline Web Mapping Architecture**

# **1\. Vision & Architectural Overview**

The goal of this system is to replace traditional relational and document-oriented OpenStreetMap (OSM) pipelines with a **vectorized columnar execution engine** engineered specifically for spatial topology processing, high-density analytics, and offline artifact generation. Traditional OSM processors suffer from massive memory overhead, non-local pointer chasing, and inefficient flat-node RAM arrays (often exceeding 100–110 GB during planet builds).

This architecture addresses these issues by treating OSM ingestion as a pure, join-based relational execution problem. By consuming raw `.osm.pbf` files directly into out-of-core columnar primitives, the build pipeline eliminates runtime node lookups, pre-assembles geometry structures into spatial vector layouts, and sorts data along Hilbert space-filling curves.

```
       RAW PLANET DATA                         COLUMNAR BUILD ENGINE                       TARGET RUNTIMES
 ┌─────────────────────────┐               ┌───────────────────────────┐               ┌───────────────────────┐
 │                         │               │  Filter & Semi-Joins      │               │   Full-Planet In-RAM  │
 │  Planet PBF Files       │               │  (Discard 50-95% unneeded)│               │   (64–128 GB RAM Server)  │
 │  (~89-93 GB Compressed) │               └─────────────┬─────────────┘               └───────────────────────┘
 └────────────┬────────────┘                             │                                         ▲
              │                                          ▼                                         │
              │ Streaming Ingestion        ┌───────────────────────────┐               ┌───────────┴───────────┐
              └───────────────────────────►│  Stage 1: Way Assembly    ├──────────────►│ Packed Hilbert R-Tree │
                                           │  Stage 2: Rel Assembly    │               │ Fixed-Point Delta SoA │
                                           └─────────────┬─────────────┘               └───────────┬───────────┘
                                                         │                                         │
                                                         ▼                                         ▼
                                           ┌───────────────────────────┐               ┌───────────────────────┐
                                           │  Spatially Clustered      │               │  Offline Browser Web  │
                                           │  GeoArrow Layout          │               │  OPFS + Wasm + CCH    │
                                           └───────────────────────────┘               │  MapLibre Tile (MLT)  │
                                                                                       └───────────────────────┘
```

The system is split into two primary operational modes:

* **Planet-Scale Analytical Engine:** Designed to fit full-planet datasets into **64–128 GB of system RAM** (or **\~65–80 GB compressed on disk**). It operates on a GeoArrow-inspired Struct-of-Arrays (SoA) layout, backing a static packed Hilbert R-tree for ultra-fast vector operations and K-nearest-neighbor (K-NN) queries.  
* **Offline-First Web Compiler Target:** Serves as the compiler for browser-native, zero-backend mapping and routing runtimes. It converts planetary columnar row groups into highly compressed regional binary packs (\~10–100 MB) accessible directly within the browser via the Origin Private File System (OPFS), WebAssembly (Wasm) Customizable Contraction Hierarchies (CCH), and MapLibre Tile (MLT) vectors packaged within PMTiles.

---

# **2\. Core Columnar Data Model Decisions**

## **Raw Topological Graph vs. Pre-Assembled Geometries**

Traditional graph models maintain OSM topology as separate Node, Way, and Relation primitives. While ideal for collaborative editing, this model requires multi-hop joins to assemble a single linestring or polygon.

| Architectural Dimension | Raw Topological Graph (Nodes / Ways / Rels) | Pre-Assembled Geometries (GeoArrow SoA Layout) |
| :---- | :---- | :---- |
| **Storage Model** | Normalized primitive tables. Requires separate node lookup arrays (\~100 GB RAM). | Denormalized, contiguous coordinate streams with offset pointers. |
| **Untagged Nodes (\~90%+ of raw OSM)** | Stored explicitly as individual records with ID, lat, lon, and metadata. | Materialized directly into Way/Polygon coordinate vectors; standalone unreferenced nodes dropped. |
| **Query Execution** | High latency. Requires pointer chasing or dynamic multi-table joins per feature. | Zero-copy SIMD scans, instant spatial filtering, direct GPU vector buffer upload. |
| **Topology & Diffs** | Retains full graph topology for micro-edits and incremental node updates. | Structural endpoints retained in scalar columns (`first_node_id`, `last_node_id`) for routing; graph re-assembly required for diff edits. |

**Key Takeaway:** Pre-assembling geometries during ingestion eliminates runtime multi-hop joins for rendering, spatial extraction, and spatial analytics. Selective retention of structural endpoint node IDs maintains full support for routing graph construction without the storage overhead of unreferenced intermediate nodes.

## **Native Columnar Geometry (GeoArrow-style Struct-of-Arrays) vs. Opaque WKB Blobs**

Standard databases store geometries as opaque Well-Known Binary (WKB) blobs. WKB introduces significant performance bottlenecks: it requires float64 representations (16 bytes per vertex), involves per-row heap allocations, and hides coordinates behind variable-length headers that break SIMD vectorization.

This engine adopts a GeoArrow-style Struct-of-Arrays (SoA) memory model:

```
Geometry Layout (SoA):
  lon[]:          [ i32, i32, i32, i32, i32, i32, ... ]   (Fixed-point 10^-7 deg)
  lat[]:          [ i32, i32, i32, i32, i32, i32, ... ]   (Fixed-point 10^-7 deg)
  ring_offsets[]: [ u32, u32, u32, ... ]                 (Sub-geometry boundaries)
  geom_offsets[]: [ u32, u32, ... ]                      (Top-level feature boundaries)
  bbox_min_x[]:   [ i32, i32, ... ]                      (Precomputed row-group Bounding Boxes)
```

* **Fixed-Point Coordinate Quantization:** Longitudes and latitudes are stored as contiguous delta-encoded `int32` arrays using \$10^{-7}\$ degree fixed-point precision. This offers \$\\approx 1.1\\text{ cm}\$ spatial resolution at the equator—exceeding OSM source accuracy while cutting raw coordinate storage by 50% compared to `float64`.  
* **Contiguous Offsets:** Coordinates are laid out sequentially in memory. Geometry boundaries are defined by contiguous `uint32` arrays (`ring_offsets`, `geom_offsets`).  
* **SIMD Bounding Boxes:** Precomputed scalar bounding box columns (`min_x`, `min_y`, `max_x`, `max_y`) sit alongside coordinates to enable vectorized spatial predicate evaluation.

## **Solving the Sparse Tag Problem**

OSM tags follow a strict power-law distribution. A tiny fraction of keys (`building`, `highway`, `name`, `amenity`) appear on millions of entities, while hundreds of thousands of long-tail keys (`ref:historichydrant`, `artist:wikidata`) appear only a few times planet-wide.

To prevent matrix sparsity and column bloat, the engine uses a hybrid dictionary and CSR layout:

```
                           OSM TAG INGESTION STREAM
                                      │
              ┌───────────────────────┴───────────────────────┐
              ▼                                               ▼
   High-Frequency Keys (Top ~50)                 Long-Tail Sparse Tags
   (highway, building, name, etc.)             (artist:wikidata, ref:*, etc.)
              │                                               │
              ▼                                               ▼
  Dictionary-Encoded Columns                   Compressed Sparse Row (CSR)
  ┌──────────────────────────┐                 ┌──────────────────────────┐
  │ highway_id: [u8]         │                 │ key_id:   [u16]          │
  │ building_id: [u16]       │                 │ val_id:   [u32]          │
  │ Zone-Map Bloom Filters   │                 │ offsets:  [u32]          │
  └──────────────────────────┘                 └──────────────────────────┘
```

1. **Promoted Dense Columns:** High-frequency keys are extracted into dedicated, dictionary-encoded columns (e.g., `highway` mapped to `u8`, `building` to `u16`). Each row-group maintains min/max zone maps and per-column Bloom filters for metadata pruning.  
2. **Row-Group Tag Bundles:** Frequently co-occurring tag sets (e.g., `highway=residential` \+ `oneway=no` \+ `maxspeed=50`) are assigned deduplicated, 16-bit `tag_bundle_id` dictionary tokens local to each row group.  
3. **Dictionary-Encoded CSR for Long-Tail Keys:** All remaining long-tail tags are packed into a Compressed Sparse Row (CSR) structure containing flat `key_id` (`u16`) and `val_id` (`u32`) arrays sorted by `key_id` per feature, managed via continuous `row_offsets`.

## **Spatial Ordering & the Oversized-Geometry Trap**

Row groups are sorted along a 2D Hilbert space-filling curve applied to the spatial centroids of the geometries. Hilbert sorting guarantees that features stored adjacent on disk are physically adjacent in 2D space. This maximises coordinate delta-compression ratios and enables tight row-group bounding boxes for pruning.

```
                    HILBERT CURVE SPATIAL PARTITIONING
 ┌───────────────────────┬───────────────────────┐
 │ Row Group 0 (Hilbert) │ Row Group 1 (Hilbert) │
 │ ┌───┐   ┌───┐         │         ┌───┐   ┌───┐ │
 │ │ 1 ├───┤ 2 │         │         │ 5 ├───┤ 6 │ │
 │ └───┘   └───┴───┐     │     ┌───┴───┘   └───┘ │
 │                 │     │     │                 │
 │ ┌───┐   ┌───┐   │     │     │   ┌───┐   ┌───┐ │
 │ │ 0 │   │ 3 ├───┘     │     └───┤ 4 │   │ 7 │ │
 │ └───┘   └───┘         │         └───┘   └───┘ │
 └───────────────────────┴───────────────────────┘
   [OVERSIZED GEOMETRY (e.g., Coastline / Country Boundary)]
 ═══════════════════════════════════════════════════════════════► (Crosses all R-Groups)
```

**The Oversized-Geometry Trap:** Large features (such as international boundaries, long rivers, or ocean coastlines) have huge bounding boxes that span dozens of Hilbert cells. If placed in standard row groups, they degrade spatial index pruning by forcing matches across unrelated queries.

**Mitigation Strategies:**

* **Size-Tiered Hierarchical Bucketing:** Geometries are sorted into spatial tier buckets based on their maximum spatial extent (\$\\max(\\text{width}, \\text{height})\$). Global and continental features live in an "Oversized Global Bucket" managed outside standard spatial row groups.  
* **Spatial Shatting (Linestring Splitting):** Exceptionally long linestrings are automatically split at row-group boundaries during ingestion, preserving shared node references at split points.

---

# **3\. Join-Based OSM Geometry Assembly Pipeline**

Building geometries through traditional node-array lookups requires an uncompressed in-memory direct array of all \$11\\times 10^9\$ planet nodes. At 8 bytes per coordinate pair plus validity flags, this consumes **\~100–110 GB of static DRAM** before processing begins, generating random memory accesses with high cache-miss rates.

Reframing geometry construction as out-of-core columnar joins replaces random memory access patterns with high-throughput sequential disk I/O, bounded memory budgets, and pushdown optimizations.

## **Input Tables & Free PBF Sort Orders**

The `.osm.pbf` file format stores data in strict sequential blocks: all Nodes, followed by all Ways, followed by all Relations. Internal elements within these blocks are sorted by their integer IDs.

| Table | Schema / Columns | Natural Input Order | Planet Scale Count (Late 2026\) | Raw Footprint |
| :---- | :---- | :---- | :---- | :---- |
| **Nodes** | `node_id` (u64), `lon` (i32), `lat` (i32) | `node_id` ASC | \~11.03 Billion | \~110–150 GB |
| **WayNodes** | `way_id` (u64), `seq` (u16), `node_id` (u64) | `(way_id, seq)` ASC | \~13.14 Billion | \~180 GB |
| **Ways** | `way_id` (u64), `tags` (CSR), `node_count` (u16) | `way_id` ASC | \~1.24 Billion | \~25–40 GB |
| **RelWays** | `rel_id` (u64), `member_seq` (u32), `way_id` (u64), `role` (u8) | `(rel_id, member_seq)` ASC | \~152 Million | \~3–5 GB |

*Dense ID Remapping Note:* High-bit `node_id` and `way_id` values are remapped into dense 32-bit (`u32`) or 40-bit (`u40`) integer spaces during streaming ingestion. This packs `(way_idx, seq)` composite keys into 48-bit scalar primitives to minimize join memory overhead.

## **Early Pruning via Semi-Joins**

Before executing large joins, the execution engine runs semi-join filtering passes to drop unneeded data early:

```
  Relations Table                  Ways Table                     WayNodes Table
┌─────────────────┐             ┌─────────────────┐             ┌─────────────────┐
│ Filter by Tags  │             │ Standalone Tags │             │ Full Ingestion  │
└────────┬────────┘             └────────┬────────┘             └────────┬────────┘
         │                               │                               │
         ▼                               ▼                               │
  Active RelWays                 Filtered Ways                           │
  (Way IDs only)                 (Way IDs only)                          │
         │                               │                               │
         └───────────────┬───────────────┘                               │
                         ▼                                               │
                  Union Distinct                                         │
                  (ActiveWays Set)                                       │
                         │                                               │
                         └───────────────────────┬───────────────────────┘
                                                 ▼
                                        Streaming Semi-Join
                                     (Discard 50–95% unneeded)
                                                 │
                                                 ▼
                                     Pruned WayNodes Stream
```

1. **Relation Tag Filtering:** Relations are filtered by relevant tags (e.g., `type=multipolygon`, `type=route`). The set of `way_id`s referenced by these active relations forms the `ActiveRelWays` list.  
2. **Way Union & Flagging:** Standalone ways matching target visual or analytical criteria are unioned with `ActiveRelWays` to form an `ActiveWays` set. A 2-bit flag (`IS_STANDALONE | IS_REL_MEMBER`) is attached to each entry.  
3. **WayNodes Streaming Semi-Join:** The incoming `WayNodes` stream is evaluated against `ActiveWays`. Way-nodes belonging to untagged, unreferenced standalone ways are discarded immediately. This drops 50% to 95% of unneeded vertices before the main join stage.

## **Stage 1: Way Assembly (WayNodes JOIN Nodes)**

Stage 1 joins `WayNodes` (which contains `node_id` references) with `Nodes` (which contains `lon`/`lat` coordinates).

```
                            STAGE 1 JOIN ARCHITECTURES
                            
STRATEGY A: External Sort-Merge Join       STRATEGY B: Partitioned Range Join + Prefetch
┌──────────────────────────────────┐      ┌──────────────────────────────────┐
│ Partition WayNodes by node_id    │      │ Range-partition by node_id       │
│ Radix-sort each partition        │      │ Preserve (way_id, seq) order     │
│ Linear merge-join vs Nodes       │      │ Dense Rank/Select Bitset Lookup  │
│ Resort output by (way_id, seq)   │      │ P-Way Loser-Tree Merge           │
└──────────────────────────────────┘      └──────────────────────────────────┘
```

* **Strategy A (Pure External Sort-Merge Join):** Range-partition `WayNodes` by `node_id`, radix-sort each partition, and execute a linear merge-join against corresponding `Nodes` slices. Scatter the output and radix-sort by `(way_id, seq)` to restore line continuity.  
* **Strategy B (Order-Preserving Partitioned Join \+ P-Way Loser-Tree Merge):** Maintain `(way_id, seq)` ordering during initial `node_id` partitioning. Probe compact \~150–180 MB rank/select bitset filters per partition alongside a packed `(lon, lat)` coordinate array with software prefetching (`_mm_prefetch`). Finally, assemble coordinates using a P-way loser-tree merge with zero sorting passes.

| Execution Metric | Strategy A: External Sort-Merge | Strategy B: Partitioned Range Join \+ Prefetch |
| :---- | :---- | :---- |
| **Disk Round-Trips** | 2 full I/O passes (partition/sort \+ resort). | 1 pass (write assembled streams directly). |
| **Sorting Work** | Heavy (\$\\mathcal{O}(N \\log N)\$ on 13B elements twice). | Minimal (\$\\mathcal{O}(N \\log K)\$ via loser tree). |
| **Lookup Memory Access** | Sequential streaming access. | Semi-random within tuned 180 MB L3 cache bounds. |
| **Engine Generality** | High (uses standard relational relational ops). | Medium (requires specialized spatial buffer operators). |

*Scalar Endpoint Retention:* Stage 1 writes `first_node_id` and `last_node_id` as direct scalar columns on `AssembledWays`. This allows Stage 2 to stitch polygon rings using fast integer matching without decompressing coordinate arrays.

## **Stage 2: Relations & Multipolygons**

`AssembledWays` exits Stage 1 sorted by `way_id`. It is stream-merged with in-memory `RelWays` sorted by `way_id`.

```
 AssembledWays (Sorted by way_id) ──────┐
                                         ├─► Stream-Merge Join
 RelWays (Sorted by way_id)       ──────┘         │
                                                  ▼
                                      Emit Standalone Ways
                                      Copy Member Coordinates ──► RelWayGeoms
                                                                      │
                                                                      ▼
                                                          Sort/Group by rel_id
                                                                      │
                                                                      ▼
                                                          Group-Aggregate UDF
                                                          ├── Ring Stitching
                                                          ├── Winding Normalization
                                                          └── BBox / PIP Ring Nesting
```

1. **Standalone vs. Member Routing:** Standalone ways pass directly to the output stream. Way geometries belonging to relations are copied into a `RelWayGeoms` working buffer.  
2. **Rel-ID Group-Aggregation:** `RelWayGeoms` is sorted by `rel_id`. A custom group-aggregate User Defined Function (UDF) processes each relation:  
   * **Endpoint Ring Stitching:** Matches `first_node_id` and `last_node_id` values across member ways to construct closed linear rings.  
   * **Winding Normalization:** Computes signed area using the Shoelace formula to set outer rings counter-clockwise (CCW) and inner hole rings clockwise (CW).  
   * **Inner/Outer Ring Assignment:** Uses bounding-box containment tests backed by Point-in-Polygon (PIP) ray-casting to map inner hole rings to their parent outer rings.  
3. **Super-Relation Resolution:** Multi-level relation hierarchies (e.g., relations containing other relations) are resolved using 1 to 2 iterative semi-join expansion passes prior to ring assembly.

## **Practical Edge Cases**

* **Dangling References:** Regional extracts often contain ways referencing nodes outside the extract bounding box. The engine uses `LEFT JOIN` semantics during Stage 1 assembly. Unresolved nodes drop an error flag into a `matched_count` column, allowing down-stream processes to safely split or cap degraded linestrings.  
* **Multipolygon Tag Inheritance:** Old-style OSM multipolygons place tags on the outer `Way` rather than the `Relation`. The pipeline detects untagged multipolygon relations and lifts tags from the outer member way during Stage 2 aggregation.  
* **Join Skew:** Exceptional entities (such as boundary relations spanning thousands of ways, like the border of Canada) cause partition skew. The execution planner detects high-cardinality `rel_id` keys using preliminary stream statistics and routes them to a dedicated single-threaded fallback worker.  
* **Hilbert Key Computation:** Feature centroids, spatial bounding boxes, and 64-bit Hilbert keys are generated inline at the end of Stage 1 and Stage 2, before data flows into the sorting and layout pipelines.

---

# **4\. General-Purpose Vectorized Engine vs. Bespoke OSM Pipeline**

A key design goal is using a general-purpose vectorized execution engine (such as DataFusion, DuckDB, or a custom SIMD execution core) rather than writing custom hand-rolled ingestion scripts.

Benchmark analysis demonstrates that a general-purpose vectorized engine is only **\~1.3x to 2.0x slower** than an optimized, hand-written C++ pipeline (compared to **5x to 15x slower** for naive row-oriented engines). This small performance delta occurs because the `WayNodes JOIN Nodes` operation is bottlenecked by DRAM and NVMe bus bandwidth rather than query execution dispatch.

## **Engine Overhead Breakdown**

| Overhead Source | Naive Engine Penalty | Lean Vectorized Engine Penalty | Architectural Cause |
| :---- | :---- | :---- | :---- |
| **Sort-Order Blindness** | 1.5x – 3.0x | \~1.0x | Naive engines re-sort streams. Lean engines preserve sorted inputs (`sorted_by`). |
| **Per-Row Dispatch** | 3.0x – 6.0x | \~1.05x | Virtual method calls per row vs. vectorized block operations over 2,048-element vectors. |
| **Tuple Width & Spill Bloat** | 1.3x – 1.8x | 1.15x – 1.35x | Wide uncompressed tuples vs. projection pushdown with zero-copy array views. |
| **General Sort-Merge vs. Lookup** | 1.2x – 1.6x | 1.15x – 1.35x | Standard comparison sorts vs. dense array lookups for dense ID keys. |
| **Nested List & Geometry Boundary** | 1.2x – 2.0x | 1.05x – 1.15x | Serializing to standard geometry formats vs. direct native Arrow `List<Struct>` buffers. |

## **Planet Byte Accounting & Pipeline Throughput**

* **Bespoke Pipeline (Strategy B):** Processes total disk I/O of **\~800 GB** (reading PBF, writing interim binary partitions, emitting final columns). Execution takes **\~3–4 minutes** on a modern 8+ core PCIe 4.0 NVMe system (\~12 seconds for the France extract).  
* **General-Purpose Vectorized Pipeline (Strategy A):** Processes **\~985 GB** total disk I/O (**\~1.23x I/O multiplier** relative to custom code due to intermediate vector spilling). Execution completes in **\~5–6 minutes** for the full planet (\~18 seconds for France).

## **Five Design Choices That Close \~90% of the Gap**

1. **Fixed-Size Primitive Vectors with Selection Vectors:** Operate on vectorized column batches (2,048 to 4,096 elements) using `u16` selection vectors to prevent unnecessary physical memory copying during filter execution.  
2. **Physical Property Tracking:** Pass physical sorting properties (`sorted_by`), partitioning states (`partitioned_by`), and null distributions (`has_nulls`) through the logical query planner to eliminate redundant sort and repartition operations.  
3. **Monomorphized Hot Kernels:** Use monomorphic code paths for core inner loops (`radix_partition`, `radix_sort`, `merge_join`) optimized for fixed primitive widths (`u32`, `u64`, `i32`).  
4. **Push-Based Pipelining:** Implement push-based vector processing pipelines. Data batches remain in CPU L1/L2 cache across multiple operators, breaking pipeline execution only at hard data boundaries (`Partition`, `Sort`, `HashBuild`).  
5. **Flat Arrow Offset-Indexed Lists:** Store variable-length geometry arrays as flat offset-indexed primitive lists (`List<i32>`). Use custom group-aggregate escape hatches to handle spatial topological construction cleanly within standard vector batches.

---

# **5\. Spatial Indexing: Static Packed Hilbert R-Tree**

Once geometry tables are fully assembled and sorted by 64-bit Hilbert keys, building a static packed Hilbert R-tree (similar to Flatbush or FlatGeobuf) requires no dynamic node insertions or complex tree balancing.

The complete index is constructed bottom-up in a single pass:

```
                          STATIC PACKED HILBERT R-TREE
                          
 Level 2 (Root)            ┌───────────────────────────────┐
 (B=16 Fan-out)            │        Root MBR Node          │
                           └───────────────┬───────────────┘
                                           │
 Level 1                   ┌───────────────┴───────────────┐
 (Internal)                │        Internal MBR 0         │
                           └───────────────┬───────────────┘
                                           │
 Level 0 (Leaves)    ┌─────────────────────┴─────────────────────┐
 (Row Groups)        │  RG 0 MBR   │  RG 1 MBR   │  RG 2 MBR     │
                     └─────────────┴─────────────┴───────────────┘
                     [Data Block 0][Data Block 1][Data Block 2]
                     ▲                                           ▲
                     └──────── Contiguous Memory ────────────────┘
```

1. **Project:** Quantize bounding box centroids to 64-bit integer Hilbert spatial keys.  
2. **Sort:** Radix-sort the data rows based on their Hilbert keys.  
3. **Group-Aggregate:** Iteratively calculate the minimum bounding rectangle (MBR) for contiguous node groups of fan-out size \$B\$ (where \$B=16\$ or \$B=64\$) moving up the tree.

Because fan-out is fixed, total internal tree node generation requires processing only \$\\frac{1}{B-1}\$ of the leaf level size. This leaves a small index memory footprint: **\~6.7% space overhead** at \$B=16\$, and **\~1.6% overhead** at \$B=64\$.

## **Flat Blocked-SoA (AoSoA) Layout & SIMD Traversal**

Dynamic R-trees rely on heap-allocated node pointers, which cause pointer chasing and CPU cache misses during tree traversal. The static Hilbert R-tree uses an implicit array layout where child node offsets are derived mathematically:

\$\$\\text{child\_start} \= i \\times B, \\quad \\text{child\_end} \= (i+1) \\times B\$\$

To maximize SIMD vector throughput during bounding box intersection tests, internal nodes are stored in an Array-of-Struct-of-Arrays (AoSoA) blocked structure. A 256-element node block is laid out as 4 contiguous arrays (`min_x[256]`, `min_y[256]`, `max_x[256]`, `max_y[256]`).

```
 AoSoA Blocked Layout (256-box Node Page):
 ┌─────────────────────────┬─────────────────────────┬─────────────────────────┬─────────────────────────┐
 │      min_x[256]         │      min_y[256]         │      max_x[256]         │      max_y[256]         │
 │  (256 x int32 = 1 KB)   │  (256 x int32 = 1 KB)   │  (256 x int32 = 1 KB)   │  (256 x int32 = 1 KB)   │
 └─────────────────────────┴─────────────────────────┴─────────────────────────┴─────────────────────────┘
 Total Page Size = 4 KB (Fits exactly inside a single OS Memory Page / NVMe Sector)
```

During a spatial intersection query, a single AVX2 instruction (`_mm256_cmpgt_epi32`) evaluates 8 bounding box bounds in parallel per CPU clock cycle. Because a 256-box block matches standard 4 KB OS memory page alignment, index probes fetch exactly one memory page per level.

## **Oversized Features & STR Comparison**

* **Size-Tiered Trees:** Features exceeding predefined spatial extents are removed from the base R-tree and indexed in 2 to 3 higher-level scale-tiered trees. This isolates large bounding boxes and prevents false-positive intersections across fine-grained leaf nodes.  
* **Packed Hilbert vs. Sort-Tile-Recursive (STR):** STR R-trees construct squarer leaf bounding boxes by executing multi-axis sorting passes per slice. However, Hilbert packing requires only a single 64-bit radix sort, preserves global 2D spatial locality, and maximizes continuous coordinate delta-compression across adjacent row groups.

## **Granularity Comparison: Zone Maps vs. Page vs. Feature Level**

Sizing breakdown for a planet dataset containing **\~1.0 Billion indexed features** (16 bytes per bounding box, \$B=16\$ fan-out):

| Index Level | Feature Scale | Entry Count | Cumulative Size | Cache Target / Storage Tier |
| :---- | :---- | :---- | :---- | :---- |
| **L7 – L5** | 1M – 1B features | 1,019 entries | \~16.3 KB | **L1 Data Cache** (Instant Hit) |
| **L4** | 65,536 (Coarse Row-Group) | 15,259 entries | \~260 KB | **L2 CPU Cache** |
| **L3** | 4,096 (Fine Row-Group) | 244,141 entries | \~4.17 MB | **L3 CPU Cache** |
| **L2** | 256 (4 KB Page-Level) | 3.91 Million | \~66.7 MB | **System RAM** (Always Hot) |
| **L1** | 16 (Leaf Parents) | 62.5 Million | \~1.07 GB | **OS Page Cache** |
| **L0** | 1 (Individual Feature MBRs) | 1.00 Billion | \~17.07 GB | **Disk Storage / mmap** |

### **Storage Mechanics & Performance Considerations**

1. **The 4 KB Page Floor:** Indexing down to individual features (\$L0\$) requires **\~17 GB** of bounding box data. If a spatial query targets cold disk storage, reading feature-level bounds introduces small, non-sequential I/O reads. Stopping explicit index tree nodes at \$L2\$ (256-feature blocks, **\~66.7 MB total planet index size**) ensures the entire index tree fits permanently inside host system RAM.  
2. **Compression-Block Coupling:** Row groups are aligned directly with spatial index leaf boundaries. Decompressing a spatial data block inflates all associated feature records for that region, eliminating partial block decompression overhead.  
3. **Composite Tag-Filter Execution:** Attribute filters are evaluated concurrently with spatial checks. Zone-map dictionary ranges and Bloom filters are integrated into leaf index evaluation, dropping non-matching row groups before loading feature arrays.  
4. **Workload Latency Profiles:**  
   * *Point-in-Polygon:* \$\\approx 1.5 \- 4.0\\ \\mu\\text{s}\$ (Traverses L7 \$\\rightarrow\$ L2 in RAM; decompress 1 target block).  
   * *Zoom-14 Tile Bounds Query:* \$\\approx 15 \- 50\\ \\mu\\text{s}\$ (Scans bounding boxes across 4–12 target leaf blocks).  
   * *Regional Extract Selection:* \$\\approx 2.5\\ \\text{ms}\$ (Bulk range scan over contiguous Hilbert row groups).  
   * *K-Nearest-Neighbor (K-NN):* \$\\approx 3.0 \- 8.0\\ \\mu\\text{s}\$ (Priority-queue traversal over branch MBR distances).  
   * *Dense Spatial Join:* Vectorized bounding-box cross-match running at \$\\approx 85\\text{ Million boxes/sec/core}\$.

**Architectural Recommendation:** Use a two-tiered index structure. High-level analytical processing relies on **65,536-row groups** with zone maps and Bloom filters. These groups are subdivided into **4–16 KB independently readable pages** (\$R=256\\text{ to }1,024\$). For local NVMe execution, tree indexing stops at **L2** (\$R=256\$, \~67–105 MB total index footprint). For remote HTTP range-request targets, tree indexing stops at **L3** (\$R=4,096\$, \~4–6 MB total index footprint).

---

# **6\. Planet-Scale Footprint, Compression & In-RAM Architecture**

## **Real-World Planet Benchmarks (Late 2026\)**

* **Raw `.osm.pbf` Source File:** 89 – 93 GB  
* **GeoDesk GOB Format:** 67.4 GB  
* **GeoDesk GOL Format:** 131.9 GB  
* **Planet GeoParquet v1:** 190.9 GB

## **Detailed OSM Planet Data Distribution**

* **Nodes:** 11.03 Billion total (300.5 Million / 2.72% tagged; 10.72 Billion untagged spatial vertices).  
* **Ways:** 1.24 Billion total (871 Million closed rings/polygons; 13.14 Billion total way-node references).  
* **Relations:** 15.3 Million total (152 Million way-member references).  
* **Tag Metadata:** 4.03 Billion tag instances across 116.5k distinct keys and 199.7 Million distinct `(key, value)` pairs.  
* **Assembled System Total:** \~1.55 Billion distinct spatial features; \~13.5 Billion raw coordinate pairs (\~12.6 Billion coordinates when dropping redundant ring-closing vertices).

## **Column-by-Column Planet Storage Budget**

| Column Data Component | Raw i32 SoA Array Footprint | Fast mmap / SIMD Bitpack (No ZSTD) | Balanced Columnar Delta \+ ZSTD-3 | Curated Aggressive Compression (ZSTD-9) |
| :---- | :---- | :---- | :---- | :---- |
| **Vertices (lon/lat)** | \~186.0 GB | \~103.0 GB – 123.0 GB | \~58.0 GB – 81.0 GB | \~33.0 GB – 56.0 GB |
| **Offsets & Structures** | \~14.2 GB | \~8.5 GB | \~5.2 GB | \~3.8 GB |
| **Tags & Attributes** | \~48.0 GB | \~28.0 GB | \~14.5 GB | \~8.2 GB |
| **OSM Entity IDs** | \~12.4 GB | \~6.2 GB | \~2.1 GB | \~0.5 GB (Optional Drop) |
| **Feature Bounding Boxes (L0)** | \~24.8 GB | \~12.4 GB | \~6.8 GB | \~3.1 GB |
| **Packed R-Tree Index (L2+)** | \~0.11 GB | \~0.11 GB | \~0.08 GB | \~0.05 GB |
| **TOTAL PLANET FOOTPRINT** | **\~285.51 GB** | **\~158.21 GB – 178.21 GB** | **\~86.68 GB – 109.68 GB** | **\~48.65 GB – 71.65 GB** |

## **Key Size-Reduction Levers**

```
                 STRATEGIC SIZE-REDUCTION LEVERS
┌──────────────────────────────────────────────────────────────┐
│ Drop Non-Analytical Metadata (Edits, Users, Timestamps)      │ -15 to 25 GB
├──────────────────────────────────────────────────────────────┤
│ Separate Standalone Point Geometries from Polyline/Polygons  │ -2 to 5 GB
├──────────────────────────────────────────────────────────────┤
│ Omit Redundant Ring-Closing Vertices via 1-Bit Flags         │ -2.5 to 3.5 GB
├──────────────────────────────────────────────────────────────┤
│ Deduplicate Co-occurring Tag Sets via Row-Group Bundle IDs   │ -4 to 8 GB
├──────────────────────────────────────────────────────────────┤
│ Apply 10^-6 Degree Coordinate Quantization (~11 cm Precision)│ -10 to 12 GB
└──────────────────────────────────────────────────────────────┘
```

1. **Drop Non-Analytical Metadata:** Stripping user IDs, change sets, version numbers, and edit timestamps removes **15–25 GB** of bloat.  
2. **Separate Point Tables:** Splitting single-point entities into a dedicated table removes empty geometry offset fields, saving **2–5 GB**.  
3. **Omit Duplicate Closing Vertices:** Closed OSM ways repeat their initial vertex at the end of the coordinate list (e.g., \$N\_0, N\_1, N\_2, N\_0\$). Dropping this redundant coordinate and setting a `IS_CLOSED` bit flag saves **2.5–3.5 GB**.  
4. **Local Tag-Bundle Deduplication:** Replacing repeated tag sets with 16-bit `tag_bundle_id` keys local to each row group saves **4–8 GB**.  
5. **Coordinate Quantization Adjustment:** Truncating fixed-point coordinates from \$10^{-7}\$ degrees (\$\\approx 1.1\\text{ cm}\$) to \$10^{-6}\$ degrees (\$\\approx 11\\text{ cm}\$) drops storage requirements by 2 bits per integer, saving **10–12 GB**.

## **Optimizing for Full-Planet In-RAM Execution (64–128 GB RAM)**

To query the entire planet in host RAM without ZSTD decompression bottlenecks, the engine replaces general-purpose block compressors with high-speed SIMD bitpacking encodings:

* **SIMD Bitpacking Encodings:** Coordinate deltas are encoded using **BP128**, **FastPFOR**, or **StreamVByte**. These formats decompress at **15–25+ GB/s per CPU core**, matching native system memory bus bandwidth.  
* **Fast String Handling:** Text metadata uses Fast Small String Table (FSST) dictionary encoding, enabling string searches directly over compressed memory buffers.  
* **Compact ID Widths:** Standard 64-bit integer IDs are truncated to dynamic bit-widths (`u32` for ways/relations, `u40` for planet node sequences).  
* **Relative Bounding Boxes:** Feature bounding boxes (\$L0\$) are stored as relative `uint16` offsets scaled inside their parent \$L2\$ index bounds. Floating point floor/ceiling rounding preserves exact boundaries while eliminating false negatives. This cuts \$L0\$ bounding box storage from **\~24.8 GB down to \~10 GB** and doubles AVX2 processing speeds (processing 16 bounds per 256-bit SIMD register).

```
   Full-Planet System Memory Configurations:

   FULL PRECISION IN-RAM (Fits in 128 GB RAM System)
   ┌────────────────────────────────────────────────────────────┐
   │ Vertices: ~48 GB  | Tags: ~14 GB | Index/Boxes: ~11 GB     │ Total: ~78 - 96 GB
   └────────────────────────────────────────────────────────────┘

   LEAN IN-RAM PROFILE (Fits in 64 GB RAM System)
   ┌────────────────────────────────────────────────────────────┐
   │ Vertices (10^-6): ~34 GB | Direct Strings mmap'd           │ Total: ~50 - 61 GB
   └────────────────────────────────────────────────────────────┘
```

* **Full Precision Profile (\~78–96 GB RAM):** Retains full \$10^{-7}\$ degree coordinate resolution, complete tag dictionaries, feature IDs, and spatial indexes entirely in memory. Fits comfortably inside a standard 128 GB workstation.  
* **Lean In-RAM Profile (\~50–61 GB RAM):** Uses \$10^{-6}\$ degree coordinate quantization, drops raw OSM entity IDs, and keeps large text search strings in mmap'd files. Fits within standard 64 GB system RAM.  
* **Build RAM vs. Query RAM:** The ingestion pipeline uses out-of-core range partitioning to cap build-time memory usage at **\<16 GB RAM**. Once assembled, the final columnar dataset can be mmap'd directly into host RAM for high-throughput parallel execution.

---

# **7\. Offline-First Web Application & State-of-the-Art Routing**

The columnar engine acts as an offline build compiler. It converts planet-scale datasets into optimized regional spatial packs (\~10–100 MB) delivered directly to browser runtimes.

```
                  BROWSER SANDBOX OS ENGINE ARCHITECTURE
 ┌────────────────────────────────────────────────────────────────────────┐
 │ MAIN WEB THREAD (UI & Event Loop)                                      │
 │ ┌──────────────────────┐              ┌──────────────────────────────┐ │
 │ │ MapLibre GL JS Engine│◄─────────────┤ Transferable ArrayBuffers    │ │
 │ └──────────────────────┘              └──────────────▲───────────────┘ │
 └──────────────────────────────────────────────────────│─────────────────┘
                                                        │ Zero-Copy Handoff
 ┌──────────────────────────────────────────────────────│─────────────────┐
 │ WEB WORKER THREAD (Background Runtime Engine)       │                  │
 │ ┌──────────────────────┐              ┌──────────────┴──────────────┐ │
 │ │ Wasm CCH Routing Engine◄───────────►│ OPFS Page Cache (16-64 MB)  │ │
 │ └──────────────────────┘              └──────────────▲───────────────┘ │
 │                                                      │ Sync Reads      │
 │                                       ┌──────────────┴──────────────┐ │
 │                                       │ FileSystemSyncAccessHandle  │ │
 └───────────────────────────────────────┴──────────────┬──────────────┴──┘
                                                        │
                                                        ▼
                                         OPFS Storage Sector (Disk)
```

The browser environment is treated as a lightweight operating system sandbox:

* **OPFS (Origin Private File System):** Serves as low-latency NVMe disk storage.  
* **WebAssembly (Wasm) Worker:** Acts as native multi-core CPU compute.  
* **WebGL2 / WebGPU:** Operates as the rendering frame buffer.

## **Offline Map Storage & Columnar Rendering**

* **OPFS Access via Web Workers:** Synchronous file operations are executed within Web Workers using `FileSystemSyncAccessHandle`. This provides fast, zero-Promise read operations across static regional data packs. Storage allocations are pinned using `navigator.storage.persist()`.  
* **MapLibre Tile (MLT) in PMTiles:** Map data is packaged using the MapLibre Tile (MLT) columnar vector schema stored inside PMTiles containers. MLT offers up to **6x higher compression** than standard Mapbox Vector Tiles (MVT) and decodes **2.3x to 3.7x faster** by unrolling feature streams directly into GPU-ready typed array buffers.  
* **Custom Protocol Handler:** PMTiles archives stored within OPFS are served to MapLibre GL JS using a custom `addProtocol` handler, eliminating network requests. Style definitions (`style.json`), Signed Distance Field (SDF) font stacks, and sprite sheets are cached alongside the data files.

## **State-of-the-Art Routing Algorithms in WebAssembly**

Traditional Dijkstra and A\* pathfinding algorithms perform poorly in WebAssembly runtimes over large graphs due to high memory usage and long query latencies.

| Algorithm | Preprocess Time (Planet / Region) | Client Customization Speed | Point-to-Point Query Latency | Client Memory Footprint | Best Architectural Fit |
| :---- | :---- | :---- | :---- | :---- | :---- |
| **Customizable Contraction Hierarchies (CCH)** | \~20 min / \~15 sec | **\~15 – 50 ms** (Instant) | **0.04 – 0.5 ms** | **15 – 45 MB** | **Ideal for Web App** (Fast, flexible profile tweaks). |
| **Classic Contraction Hierarchies (CH)** | \~45 min / \~40 sec | N/A (Requires Full Rebuild) | 0.02 – 0.1 ms | 10 – 30 MB | Static single-profile routing engines. |
| **Multi-Level Dijkstra (MLD / CRP)** | \~10 min / \~8 sec | \~200 – 800 ms | 1.0 – 5.0 ms | 20 – 60 MB | Enterprise multi-modal routing systems. |
| **Hub Labeling / TNR** | \~2 hours / \~3 min | N/A (Huge File Size) | 0.001 – 0.005 ms | 500 MB – 4 GB+ | Ultra low-latency microsecond servers. |
| **RAPTOR / CSA** | \~30 sec / \~2 sec | Instant | 0.5 – 3.0 ms | 5 – 20 MB | Public transit timetable routing. |

```
                       CCH PREPROCESSING & CUSTOMIZATION FLOW
                       
 METRIC-INDEPENDENT GRAPH                        CLIENT-SIDE METRIC CUSTOMIZATION
 ┌──────────────────────────────────┐            ┌──────────────────────────────────┐
 │ InertialFlow Nested Dissection   │            │ Live Parameter Sliders           │
 │ (Generates Elimination Tree)     │            │ (Max Speed, Surface, Elevation)  │
 └────────────────┬─────────────────┘            └────────────────┬─────────────────┘
                  │                                               │
                  ▼                                               ▼
 ┌──────────────────────────────────┐            ┌──────────────────────────────────┐
 │ Columnar Edge Attributes Pack    ├───────────►│ Wasm Triangle-Relaxation Engine  │
 │ (Length, Surface, Grade, Flags)  │            │ Runs in 15–50 ms on Client Load  │
 └──────────────────────────────────┘            └────────────────┬─────────────────┘
                                                                  │
                                                                  ▼
                                                 ┌──────────────────────────────────┐
                                                 │ Fast Upward Elimination Queries  │
                                                 │ (0.04–0.5 ms Query Latency)      │
                                                 └──────────────────────────────────┘
```

### **Why CCH is the Optimal Choice for Offline Web Apps**

1. **Metric-Independent Preprocessing:** Preprocessing runs once on the build server using *InertialFlow Nested Dissection* to calculate fixed node ordering and a nested elimination tree. The browser downloads this topology file without baked-in routing weights.  
2. **Fast Client Customization:** Edge properties (length, surface type, grade, maxspeed, cycleway parameters) are stored in compact columnar vectors. When a user adjusts profile sliders (e.g., favoring bike paths or avoiding steep climbs), a Wasm triangle-relaxation pass recalculates shortcut weights across the graph in **15 to 50 ms**.  
3. **Microsecond Query Latency:** Path queries search upward through the static elimination tree. The algorithm processes only a few hundred candidate junctions (compared to \$\>1,000,000\$ visited nodes in standard Dijkstra search), finding routes in **0.04 to 0.5 ms** without using dynamic priority queues.

## **Making the Browser Sandbox Feel Instant**

```
                             ZERO-COPY INTERFACE FLOW
 ┌──────────────────────┐  OPFS Read   ┌──────────────────────┐ Zero-Copy Handoff ┌──────────────────────┐
 │ OPFS Binary Pack     ├─────────────►│ Wasm Linear Memory   ├─────────────────►│ WebGL2 Renderer      │
 │ (Contiguous Files)   │  (Sync I/O)  │ (16-64 MB LRU Cache) │ (Transferable AB)│ (Frame Buffer)       │
 └──────────────────────┘              └──────────────────────┘                  └──────────────────────┘
```

1. **User-Space Page Cache:** A lightweight **16–64 MB LRU Page Cache** runs inside 32-bit Wasm linear memory. It processes 4–16 KB block reads over OPFS handles, avoiding memory fragmentation and protecting mobile browser tabs from out-of-memory crashes.  
2. **Fast Snap-to-Road Lookups:** Snap-to-road spatial queries use the same static packed Hilbert R-tree layout. The browser fetches local tree nodes over OPFS to resolve nearest-neighbor road segments in microsecond timeframes, supporting smooth 60 FPS marker dragging over map surfaces.  
3. **Zero-Copy Memory Handoffs:** Decoded vector geometries and tile buffers are passed from Wasm memory to the main thread using **Transferable ArrayBuffers** (or shared memory via `SharedArrayBuffer` with COOP/COEP headers enabled). This transfers geometry data directly to the WebGL2/WebGPU buffer contexts with zero copy overhead, keeping the frame rate steady during continuous map movement.

---

# **8\. Chunked Network Delivery: LOD R-Trees & Nested-Dissection CCH**

To support streaming over HTTP Range requests and selective regional offline downloads into OPFS without shipping monolithic archives, both map geometries and routing graphs can be decomposed into independently downloadable binary chunks.

## **8.1 Serving Map Data Directly from LOD-Tiered Packed Hilbert R-Trees**

Serving a static Packed Hilbert R-Tree over HTTP Range requests (as in FlatGeobuf and GeoParquet) avoids the geometry seam-clipping and cross-tile feature duplication inherent to square vector tiles. Because every subtree of a flat Packed Hilbert R-Tree (for example, an L3 or L4 node covering 4,096 to 65,536 features) maps to a contiguous byte range on disk, online viewport fetching and offline OPFS syncing reduce to downloading the upper index tree plus the byte ranges of matching subtrees.

### **Solving the Zoom-Level (LOD) Problem**

A single flat R-Tree containing all full-resolution OSM features breaks down at zoomed-out scales (e.g., viewing an entire country touches nearly every leaf and would pull millions of buildings and dense residential streets just to render motorways and coastlines). To preserve R-Tree simplicity across zoom levels, split features into 3 to 4 importance/zoom tiers, each stored as its own Packed Hilbert R-Tree with pre-simplified geometries:

* **Tier 0 (z0–z6):** Coastlines, national borders, major rivers, motorways, and major cities (tens of MB for the whole planet).  
* **Tier 1 (z7–z10):** Primary and secondary roads, railways, lakes, and towns.  
* **Tier 2 (z11–z13):** Tertiary roads, forests, parks, and residential streets.  
* **Tier 3 (z14+):** Buildings, footways, POIs, and full-resolution vertices.

Because roughly 85% to 90% of OSM vertices reside in Tier 3, storing pre-simplified coarser tiers adds less than 10% total storage overhead while keeping zoomed-out fetches small.

### **LOD-Tiered Packed R-Trees vs. Vector Tiles (MLT inside PMTiles)**

| Dimension | LOD-Tiered Packed R-Trees (HTTP Range) | Vector Tiles (MLT inside PMTiles) |
| :---- | :---- | :---- |
| **Feature integrity** | Intact features (zero seam clipping; clicking or snapping gets the real geometry) | Clipped per tile with buffer margins; cross-tile features fragmented. |
| **Backend simplicity** | Single format for rendering, spatial queries, and offline sync | Separate tile-generation pipeline (clipping, simplification, MVT/MLT packing). |
| **CDN cache hit rate** | Good when clients align requests to fixed subtree chunks (e.g., L3/L4 blocks of 64–256 KB) | Near-100% cache hit rate on fixed (z, x, y) keys. |
| **Client GPU prep** | Client must clip or triangulate huge polygons (e.g., large forests, admin areas) or shatter them on a coarse grid at build time | Pre-clipped to tile bounds; MLT decodes directly into GPU vertex/index buffers. |
| **Best fit** | Interactive apps needing live feature queries, selection, and unified offline storage | Pure high-FPS cartography with heavy styling across arbitrary zoom levels. |

Aligning HTTP Range fetches to fixed L3/L4 subtree boundaries and shattering oversized polygons on a coarse grid at build time gives LOD-tiered R-Trees most of the CDN caching benefits of tiles while maintaining a single unified columnar format.

## **8.2 Splitting a CCH Graph into Downloadable Chunks**

Customizable Contraction Hierarchies (CCH) decompose naturally into independent chunks because of how nested dissection (such as InertialFlow) constructs vertex ranks. A top-level separator S0 splits the road graph into two halves, then SL and SR recursively split those halves down to small leaf cells. Every vertex inside a leaf cell receives a strictly lower rank than every vertex in any separator above it.  
Cutting the separator tree horizontally at a chosen depth d (for example, M \= 256 cells for Europe at \~50k–150k routing nodes per cell, or \~2,048 cells globally) splits the CCH into two components:

* **1\. Independent Cell Chunks (C1 ... CM):** Compact geographic regions naturally bounded by rivers, mountain ridges, and sparse road crossings, each having only \~150–400 boundary vertices (\~3–8 MB compressed per 100k-node cell).  
* **2\. Upper Separator Skeleton (T):** All vertices belonging to separators above the cut plus all upward shortcuts within T (\~10–40 MB per continent, or further split by super-region).

**Core Structural Invariant:** Because the upper separators isolate every cell Ci from every other cell Cj (i ≠ j), no edge in either the original graph or the filled-in CCH graph ever connects a vertex in Ci directly to a vertex in Cj. Every upward edge leaving Ci terminates strictly at Ci's own boundary vertices inside T.

### **Partial-Chunk Queries & Path Unpacking**

When a client has downloaded Skeleton T plus cells CA and CB and routes from s in CA to t in CB:

* **Shortest-path search touches zero undownloaded cells:** Forward elimination-tree traversal climbs strictly inside CA and up through CA's ancestor separators in T; backward traversal climbs strictly inside CB and up through CB's ancestor separators in T.  
* **Unpacking intermediate shortcuts:** Unpacking inside CA and CB is immediate. If an optimal shortcut (u, v) in T crosses an undownloaded intermediate cell CX (identified via a winning\_cell\_id or boundary-cell metadata on T), the client supports two clean modes:  
  * **1\. Online lazy fetch:** Fetch CX (\~4 MB) on demand and unpack full turn-by-turn geometry seamlessly.  
  * **2\. Strict offline / hybrid mode:** Set undownloaded cell contributions to ∞ so routes stay strictly within downloaded territory, or store pre-simplified corridor polylines for major shortcuts in T to display the rough transit path outside downloaded areas.

### **Decomposed Client-Side Customization**

Because no edge connects Ci to Cj, bottom-up CCH triangle relaxation decomposes cleanly per cell:

1. **1\.** Customize each downloaded cell Ci independently by scanning local vertices w in ascending rank order and relaxing upper triangles (w, u, v). This produces all internal shortcut weights inside Ci and Ci's exact weight contribution delta\_Ci(u, v) for every pair of its boundary vertices (u, v) in T.  
2. **2\.** Merge boundary contributions into T: Initialize each edge (u, v) in T as the minimum over fresh delta\_Ci(u, v) from downloaded cells and either ∞ (strict offline mode) or server-precomputed default weights (hybrid mode) for undownloaded cells.  
3. **3\.** Run upper triangle relaxation over T in ascending rank order (takes a few milliseconds in Wasm because T is a small fraction of the graph).

For any route contained within downloaded cells, the resulting customized weights are mathematically identical to running CCH customization over the entire planet.

### **CCH Chunking vs. MLD/CRP Chunking**

Multi-Level Dijkstra (MLD / CRP) shares the same per-cell plus upper-overlay mental model. MLD is slightly simpler to implement for chunking because cell boundary cliques are explicitly separated from upper overlay levels, whereas nested-dissection CCH delivers the same per-cell independence while preserving \~10× faster query latency (0.04–0.5 ms vs. 1–5 ms), which is critical for 60 FPS interactive waypoint dragging.

## **8.3 Global Manifest & Concrete Binary Layout of a CCH Cell Chunk**

A lightweight global manifest file (\~100–300 KB, cached in OPFS) coordinates both subsystems without forcing identical grid boundaries:

* **Map geometry entries:** LOD-tiered Packed Hilbert R-Tree upper headers plus fixed byte-range addresses for L3/L4 subtree chunks.  
* **Routing entries:** Bounding boxes (or simplified hulls) of each CCH Cell Chunk Ci plus the continental Separator Skeleton T.

When a user selects a region for offline use, the client intersects the target polygon against the manifest, fetches the matching R-Tree subtree byte ranges across Tiers 0–3 and the intersecting CCH Cell Chunks (plus T if not already cached), and writes them directly into OPFS.

### **Zero-Copy Binary Format for a CCH Cell Chunk (.cchcell)**

All sections are 64-byte aligned so WebAssembly can map or page-cache them via OPFS FileSystemSyncAccessHandle with zero deserialization and direct SIMD alignment.

| Section | Description & Layout Specification |
| :---- | :---- |
| **Section 0: Header** | 128 bytes: Magic bytes, format version, cell\_id (u32), node\_count (u32), boundary\_node\_count (u16), internal\_edge\_count (u32), boundary\_edge\_count (u32), cell bounding box (4 × i32), section byte offsets, and CRC32 checksum. |
| **Section 1: Boundary Vertex Map** | boundary\_node\_count × 4 bytes: Array mapping local boundary indices \[0 .. B-1\] to global vertex IDs inside Skeleton T (u32). |
| **Section 2: Local Node Coordinates & Elimination Tree** | node\_count × 12 bytes: Delta-relative or i32 (lon, lat) arrays (SoA) plus elimination-tree parent index parent\_rank\[node\_count\] (u32, storing local rank or tagged boundary index into T). |
| **Section 3: Upward CCH Adjacency CSR** | Internal \+ Boundary: head\_offset\[node\_count \+ 1\] (u32), target\_node\[edge\_count\] (u32, using high bit to distinguish internal Ci target vs. boundary T target), and lower-triangle unpack metadata (first\_edge\_id / second\_edge\_id or compact triangle table for fast shortcut unpacking). |
| **Section 4: Original-Edge Columnar Attributes** | SoA, only for base (non-shortcut) edges inside Ci — length\_dm (u16/u32), ascent\_dm (u16), descent\_dm (u16), surface\_class (u8), road\_class\_flags (u8, encoding oneway/bike/foot/car access), maxspeed\_kph (u8), and edge\_geom\_offset (u32) pointing to simplified or full intermediate shape vertices for turn-by-turn rendering. |
| **Section 5: Boundary Pair Contribution Index** | Compact sorted list of (boundary\_u: u16, boundary\_v: u16) pairs updated by Ci's customization pass, enabling a fast linear merge into Skeleton T's edge weight array without hashing. |
| **Section 6: Embedded Local Packed Hilbert R-Tree** | Blocked-SoA R-Tree (conservative relative u16 leaf boxes, 4 KB page-aligned) indexing the base road/trail segments inside Ci for microsecond K-NN snap-to-road lookups. |

*Note on Wasm Runtime Memory:* Static topology sections (Sections 1, 3, 4, 5, 6\) stay read-only in OPFS behind the 16–64 MB Wasm LRU page cache, while only the active customized weight array (forward\_weight\[\] and backward\_weight\[\], \~4 bytes per upward edge — typically 1–3 MB per active cell) lives mutably in Wasm linear memory.  
---

# **9\. Additional Subsystems for a Complete Offline Application**

To turn the columnar engine and chunked delivery design into a full-featured offline map and itinerary web application, four additional subsystems integrate directly with the offline build compiler and OPFS runtime.

## **9.1 Offline Search & Geocoding**

Rendering maps and routing between tapped points must be paired with fast offline lookup of addresses, mountain passes, towns, and POIs.

* **Admin Hierarchy via Build-Time Spatial Join:** Most OSM streets and POIs omit explicit addr:city or addr:postcode tags. Because the backend already builds a Packed Hilbert R-Tree over assembled boundary=administrative multipolygons, a single spatial join during the build assigns every searchable feature its (country, region, city, postcode) tuple cleanly.  
* **Compact Prefix Index (FST \+ Postings):** Normalize and tokenize names (including diacritic folding) into a Finite State Transducer (FST) – typically a few MB per country – mapping prefixes to compressed posting lists of (feature\_id, importance\_rank, cell\_id). Intersecting posting lists inside WebAssembly completes in under a millisecond for instant as-you-type autocomplete.  
* **Two-Tier Search Chunks:** Ship a small global or continental search index (\~10–20 MB) covering cities, peaks, transit stations, and major landmarks so users can jump anywhere on earth, and embed a local street, address, and POI FST inside each regional chunk for complete offline address search.  
* **House-Number Compression:** Avoid indexing every house number as an individual FST entry. Instead, group buildings by (street\_id, postcode) and store sorted (housenumber, delta\_lon, delta\_lat) tuples alongside each street segment.

## **9.2 Routing Realism: Turn Restrictions, Elevation & Guidance**

A bare shortest-path graph over OSM ways omits several practical details required for usable driving, cycling, and hiking itineraries.

* **Selective Junction Expansion for Turn Restrictions:** Naive edge-based routing (modeling every directed edge as a CCH vertex) multiplies graph size by average vertex degree (\~2.5–3×) and inflates separator sizes. Because fewer than 10% of OSM intersections carry type=restriction relations or complex turn penalties, selectively expanding only restricted or signalized junctions while keeping simple intersections node-based preserves exact turn legality at a fraction of the memory cost.  
* **DEM Elevation Processing Without Cliff or Bridge Artifacts:** Sampling a Digital Elevation Model directly along OSM edges produces phantom elevation gain on viaducts, inside tunnels, and along steep hillsides where 25–30 m DEM pixels straddle cliffs. During build time:  
  * Linearly interpolate elevation across bridge=\* and tunnel=\* ways between their ground-level endpoints.  
  * Apply an elevation hysteresis / smoothing filter (e.g., 3–5 m deadband) when computing cumulative ascent\_dm and descent\_dm so DEM noise does not inflate flat valleys into rolling climbs.  
* **Node Barriers & Named Route Relations:** Preserve two OSM constructs before discarding untagged intermediate geometry vertices:  
  * Fold node barriers (barrier=gate, bollard, stile, cycle\_barrier, lift\_gate) onto incident routing edge or vertex access flags during ingestion.  
  * Join named route relations (route=bicycle, route=hiking, EuroVelo, GR trails) onto base edges during Stage 2 via a single semi-join, adding a 1-bit is\_designated\_route attribute to improve cycling and hiking profiles.  
* **Turn-by-Turn Instructions & Alternative Routes:** Store compact outgoing-branch angles and street-name dictionary IDs at non-trivial intersections along the unpacked path to generate accurate guidance (such as roundabout exit counts and lane/branch prompts). For alternative routes (2–3 distinct options), CCH supports fast via-node, plateau, or edge-penalty searches in 1–5 ms directly over the elimination tree.

## **9.3 Cartographic Prep for Raw R-Tree Rendering**

Serving LOD-tiered Packed Hilbert R-Trees instead of pre-baked vector tiles shifts three cartographic responsibilities from a tile server to the offline build compiler and client Web Worker.

* **Build-Time Polygon Triangulation:** Triangulating complex lakes, forests, and multipolygons with holes at runtime in JavaScript or WebAssembly stalls frame rates. Running ear-clipping (Earcut-style) during the offline columnar build and storing a flat u16/u32 triangle index column alongside SoA vertices allows direct upload to WebGL2 with zero runtime tessellation.  
* **Compiled Style Classes:** Evaluating complex MapLibre-style JSON filter expressions against raw OSM tags per frame is costly. Compile styling rules at build time into compact scalar columns – style\_class\_id (u16), z\_order (i8), and min\_zoom (u8) – turning runtime styling into a direct lookup table indexed by class ID.  
* **Label Placement & Collision Avoidance:** Precompute label anchor points during the build (pole of inaccessibility for polygons; smoothed centerline slices for roads and rivers), then run a lightweight 2D spatial-grid collision pass inside a Web Worker on zoom or rotation changes so street, town, and peak labels remain crisp without overlapping or flickering.

## **9.4 Incremental Offline Updates & Stable Partitioning**

OSM data evolves continuously, and offline clients should update downloaded regions incrementally rather than re-downloading hundreds of megabytes on every snapshot.

* **Content-Addressed Manifests & Atomic OPFS Swaps:** Assign every LOD R-Tree subtree chunk and every .cchcell chunk a content hash in the global manifest. On sync, the client diffs its local manifest against the server's, downloads only modified chunks into OPFS, and swaps file handles atomically so interrupted transfers never corrupt offline storage.  
* **Preventing CCH Partition Drift:** Re-running InertialFlow nested dissection from scratch on every monthly OSM snapshot causes small road edits to shift separator boundaries across the map, changing vertex ranks globally and invalidating every .cchcell chunk on the client. To prevent full re-downloads, pin top-level cell partitions (geographic separator assignments) across routine snapshots, assigning newly added nodes to their enclosing cell and scheduling full re-partitioning only periodically (e.g., annually). This keeps 80–90% of unchanged regions byte-stable and confines updates strictly to edited cells plus the compact Separator Skeleton T.