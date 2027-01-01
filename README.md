# osm-ng

An offline-first OpenStreetMap columnar database, vector map renderer (WebGL 2 + WebAssembly), GPU shaded relief & contour engine, and Customizable Contraction Hierarchies (CCH) router.

![Paris street detail — General theme](web/screenshots/paris-detail.webp)

| Outdoor relief & contours (Chamonix) | Interactive routing with elevation |
| :---: | :---: |
| ![Chamonix shaded relief and contour lines](web/screenshots/chamonix-outdoor.webp) | ![Chamonix bike route with elevation and directional chevrons](web/screenshots/chamonix-route.webp) |

| Dark theme (Île de la Cité, Paris) | Cycling theme (Bastille, Paris) |
| :---: | :---: |
| ![Paris dark theme](web/screenshots/paris-dark.webp) | ![Paris cycling theme](web/screenshots/paris-cycling.webp) |

Requirements: OCaml 5.4 with dune, `qcheck-core`, `cmdliner`, `mtime`, and a Rust toolchain (`cargo`) on `PATH`.
The Rust crate has no dependencies, so the build works offline.

## Build

```sh
dune build
```

This also builds the Rust crate `kernels-rs` (release profile, target directory `_build/cargo-target`) and links its static library into the OCaml library `engine_kernels`.
The crates `routing-rs` and `tricodec-rs` are built for the browser: that needs `rustup target add wasm32-unknown-unknown`.

See [the map viewer](web/README.md) for chunked maps and the optional
[shaded relief and contours example](web/README.md#shaded-relief-and-contours-regional-prototype).

## Test

```sh
dune test
```

Runs the differential tests: each Rust kernel against its OCaml reference.

## Bench

From the repository root:

```sh
dune exec bench/main.exe -- -label <label>
```

Prints ns/element for each kernel and implementation and appends the same results to `bench/results.tsv`.
Options: `-n` elements (default 10M), `-runs` timed runs, best kept (default 7), `-o` output file.

## Databases and base tables

```sh
dune exec tools/osmq.exe -- load data/monaco-latest.osm.pbf monaco.db   # PBF -> base tables
dune exec tools/osmq.exe -- tables monaco.db                            # schemas, sizes, bytes/row
dune exec tools/osmq.exe -- show monaco.db base/way_tags --limit 10 --columns way,key
dune exec examples/way_assembly.exe -- data/monaco-latest.osm.pbf      # highway assembly on Monaco
```

A database is a directory: one directory per table (a manifest and one file per column, in row groups of 65,536 rows), plus a dictionary shared by all string columns.
`load` also keeps the file's header (bounding box, source, writing program, replication timestamp and sequence) as the one-row table `base/header`.
`osmq assemble` takes the rectangle of the sea polygons from it; `--pbf FILE` overrides it, and a database loaded before this table existed gets no sea without `--pbf`.
`osmq assemble --drop-intermediate` and `osmq routing-graph --drop-intermediate` drop the tables that only feed later stages (`geometry/way_shapes`, `geometry/ways`, `geometry/areas`; `routing/points`) and print the database size before and after.
With `--memory`, stage summaries give peak anonymous memory (heap and column buffers, what the budget bounds) apart from mapped table pages (reclaimable).
`test/base` checks the base tables of the files in `data/` against `osmium` (skipped when either is missing).
