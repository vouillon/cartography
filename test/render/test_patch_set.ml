(* The index of the patches where integers have 31 bits, as in the browser: patches of
   some 3 GB, in parts, found again where they are. Built for wasm_of_ocaml and
   js_of_ocaml too, to be run by hand with node:

     test_patch_set.{exe,bc.js,bc.wasm.js} [ITEMS]

   With the number of items (the planet's routing: 7,000,000), also the size of the
   index, and the time that a page takes to read its head and a block. *)

open Map_format
module Set = Patch_set

let () =
  let items =
    if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 20_000
  in
  let max_bytes = 480 * 1024 * 1024 in
  let old_identity = String.make 16 'a' and new_identity = String.make 16 'b' in
  (* Of 3 GB in all (a third of the items have none), never the same twice in a row. *)
  let mean = int_of_float (4.5e9 /. float items) in
  let length i = 1 + (mean / 2) + (i mod 1000 * 7919 mod (mean + 1)) in
  let w = Set.writer ~max_bytes () in
  let part = ref 0 and offset = ref 0 and wrong = ref 0 in
  let places = Hashtbl.create 1000 in
  for i = 0 to items - 1 do
    if i mod 3 = 2 then ignore (Set.add w (Same (i - 1)) : int)
    else begin
      let n = length i in
      if !offset + n > max_bytes then begin
        incr part;
        offset := 0
      end;
      if
        Set.add w (Patched { length = n; references = [ i; i + 1; i + 5 ] })
        <> !part
      then incr wrong;
      if i mod 1009 = 0 then Hashtbl.replace places i (!part, !offset, n);
      offset := !offset + n
    end
  done;
  let runs = [ (Chunk_unpack.Routing, items) ] in
  let s =
    Set.finish w ~old_identity ~new_identity ~old_runs:runs ~new_runs:runs
  in
  let head = Set.fixed + Set.head_length s in
  let time f =
    let t = Sys.time () in
    let r = f () in
    (r, 1000. *. (Sys.time () -. t))
  in
  let start = String.sub s 0 head in
  let t, ms = time (fun () -> Set.read start) in
  let seen = ref 0 in
  let (), ms' =
    time (fun () ->
        for k = 0 to (items - 1) / Set.block_items do
          match Set.block t k with
          | None -> incr wrong
          | Some (offset, length) ->
              List.iter
                (function
                  | i, Set.Same_as j ->
                      incr seen;
                      if j <> i - 1 || i mod 3 <> 2 then incr wrong
                  | i, Patch p -> (
                      incr seen;
                      if List.exists2 ( <> ) p.references [ i; i + 1; i + 5 ]
                      then incr wrong;
                      match Hashtbl.find_opt places i with
                      | Some (part, offset, n)
                        when p.part <> part || p.offset <> offset
                             || p.length <> n ->
                          incr wrong
                      | _ -> ()))
                (Set.read_block t k (String.sub s offset length))
        done)
  in
  Printf.printf
    "%s: integers of %d bits; %d items, %.0f bytes of patches in %d parts; \
     index %d bytes, its head %d read in %.1f ms, its blocks in %.3f ms each\n"
    (if !wrong = 0 && !seen = items then "ok  " else "FAIL")
    Sys.int_size items (Set.patches_length t)
    (1 + Array.length (Set.parts t))
    (String.length s) head ms
    (ms' /. float (1 + ((items - 1) / Set.block_items)));
  if !wrong > 0 || !seen <> items || !part < 5 then exit 1
