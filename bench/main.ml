(* Kernel benchmark: times each implementation and appends one line per
   (kernel, implementation) to a TSV file kept under version control.

   Usage: main.exe [-label LABEL] [-n ELEMENTS] [-runs RUNS] [-o FILE] *)

module B = Engine_buffer
module K = Engine_kernels

let label = ref "dev"
let n = ref 10_000_000
let runs = ref 7
let output = ref "bench/results.tsv"
let header = "date\tlabel\tbench\titem\tmetric\tvalue\n"

(* Best of [runs]: [setup] runs untimed before each timed call of [f]. *)
let time_ns ~setup f =
  let best = ref Float.infinity in
  for _ = 1 to !runs do
    setup ();
    let c = Mtime_clock.counter () in
    f ();
    best := Float.min !best (Mtime.Span.to_float_ns (Mtime_clock.count c))
  done;
  !best

let date () =
  let t = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (t.tm_year + 1900)
    (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec

let () =
  Arg.parse
    [
      ("-label", Arg.Set_string label, "LABEL free-form run label (default dev)");
      ("-n", Arg.Set_int n, "N elements per buffer (default 10M)");
      ("-runs", Arg.Set_int runs, "R timed runs, best kept (default 7)");
      ( "-o",
        Arg.Set_string output,
        "FILE results file (default bench/results.tsv)" );
    ]
    (fun a -> raise (Arg.Bad ("unexpected argument " ^ a)))
    "main.exe [options]";
  let n = !n in
  Random.init 42;
  let i32 = B.init B.int32 n (fun _ -> Random.int32 Int32.max_int) in
  let deltas = B.init B.int64 n (fun _ -> Int64.of_int (Random.int 1000)) in
  let i64 = B.create B.int64 n in
  let reset () = Bigarray.Array1.blit deltas i64 in
  (* Radix sort: random 34-bit keys (node ids of the planet), with row indices. *)
  let keys0 =
    B.init B.int64 n (fun _ -> Int64.of_int (Random.full_int (1 lsl 34)))
  in
  let keys = B.create B.int64 n and idx = B.create B.int32 n in
  let tk = B.create B.int64 n and ti = B.create B.int32 n in
  let reset_sort () =
    Bigarray.Array1.blit keys0 keys;
    for i = 0 to n - 1 do
      Bigarray.Array1.unsafe_set idx i (Int32.of_int i)
    done
  in
  let impls =
    [
      ("ocaml", (module K.Reference : K.Kernel_sig.S)); ("rust", (module K.Rust));
    ]
  in
  let results =
    List.concat_map
      (fun (impl, (module M : K.Kernel_sig.S)) ->
        [
          ( "sum_int32",
            impl,
            time_ns ~setup:ignore (fun () ->
                ignore (Sys.opaque_identity (M.sum_int32 i32 ~pos:0 ~len:n))) );
          ( "delta_decode_int64",
            impl,
            time_ns ~setup:reset (fun () ->
                M.delta_decode_int64 i64 ~pos:0 ~len:n) );
          ( "radix_sort_34bit",
            impl,
            time_ns ~setup:reset_sort (fun () ->
                M.radix_sort keys idx tk ti ~len:n ~bits:34) );
        ])
      impls
  in
  let date = date () in
  let exists = Sys.file_exists !output in
  let oc = open_out_gen [ Open_append; Open_creat ] 0o644 !output in
  if not exists then output_string oc header;
  List.iter
    (fun (kernel, impl, ns) ->
      let per = ns /. float_of_int n in
      Printf.printf "%-20s %-6s %8.3f ns/element\n" kernel impl per;
      Printf.fprintf oc "%s\t%s\tkernel/%s\t%s\tns_per_element@%d\t%.4f\n" date
        !label kernel impl n per)
    results;
  close_out oc
