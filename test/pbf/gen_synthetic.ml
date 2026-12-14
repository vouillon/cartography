(* Writes a deterministic synthetic PBF file (argument 1), for the oracle
   comparisons of run_oracles.sh: plain Nodes and DenseNodes, raw and zlib
   blobs, non-default granularities, negative offsets, metadata to skip,
   several groups per block, negative and large ids. Its elements are not
   sorted. *)

let () =
  let rand = Random.State.make [| 2026; 12; 1 |] in
  let blocks =
    QCheck.Gen.generate ~rand ~n:40 (Pbf_gen.block ~binary:false ())
  in
  Pbf_encoder.write_file Sys.argv.(1) (Pbf_encoder.encode_file blocks)
