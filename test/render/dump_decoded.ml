(* The reference of the Rust decoder's differential test (tricodec-rs): the indices the
   OCaml decoder (Map_format.Tri_codec) gives for every chunk of a map that has coded
   triangles.

     dump_decoded MAP.map OUT.bin

   OUT.bin: per such chunk, little-endian u32: the chunk's index in the manifest, its
   byte offset in the data file, its byte length, the number of indices n, then the n
   indices (u32). *)

open Map_format

let () =
  match Sys.argv with
  | [| _; map; out |] ->
      let read f = In_channel.with_open_bin f In_channel.input_all in
      let m = Map_manifest.read (Container.source_of_string (read map)) in
      let data = read (Filename.concat (Filename.dirname map) m.data) in
      let src = Container.source_of_string data in
      let b = Buffer.create (1 lsl 20) in
      let u32 v = Buffer.add_int32_le b (Int32.of_int v) in
      let n = ref 0 in
      Array.iteri
        (fun i (e : Map_manifest.chunk) ->
          let pos = int_of_float e.offset in
          let c = Map_chunk.read (Container.sub_source src ~pos ~len:e.length) in
          if Map_chunk.has_coded c then begin
            incr n;
            let ind = Tri_codec.decode c in
            let k = match ind with U16 a -> Bigarray.Array1.dim a | U32 a -> Bigarray.Array1.dim a | No_indices -> 0 in
            List.iter u32 [ i; pos; e.length; k ];
            for j = 0 to k - 1 do
              u32 (match ind with U16 a -> a.{j} | U32 a -> Int32.to_int a.{j} | No_indices -> 0)
            done
          end)
        m.chunks;
      Out_channel.with_open_bin out (fun oc -> Buffer.output_buffer oc b);
      Printf.printf "%s: %d chunks with coded triangles, %d bytes\n" out !n (Buffer.length b)
  | _ ->
      prerr_endline "usage: dump_decoded MAP.map OUT.bin";
      exit 2
