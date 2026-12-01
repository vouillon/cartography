# osm-ng

Requirements: OCaml 5.4 with dune, `qcheck-core`, `cmdliner`, `mtime`, and a Rust toolchain (`cargo`) on `PATH`.
The Rust crate has no dependencies, so the build works offline.

## Build

```sh
dune build
```

This also builds the Rust crate `kernels-rs` (release profile, target directory `_build/cargo-target`) and links its static library into the OCaml library `engine_kernels`.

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
