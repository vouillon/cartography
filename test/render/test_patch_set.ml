(* The index of the patches and the plan of an update where integers have 31 bits, as in the
   browser: patches of some 3 GB, in parts, found again where they are. Built for wasm_of_ocaml and
   js_of_ocaml too, to be run by hand with node:

     test_patch_set.{exe,bc.js,bc.wasm.js} [ITEMS]

   With the number of items (the planet's routing: 7,000,000), also the size of the
   index, and the time that a page takes to read its head, a page of its directory and a
   block. *)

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
  let blocks = 1 + ((items - 1) / Set.block_items) in
  let pages = 1 + Set.page_of (blocks - 1) in
  let directory, ms_page =
    time (fun () ->
        Array.init pages (fun k ->
            let offset, length = Option.get (Set.page t k) in
            Set.read_page t k (String.sub s offset length)))
  in
  let (), ms_block =
    time (fun () ->
        for k = 0 to blocks - 1 do
          let page = directory.(Set.page_of k) in
          match Set.block page k with
          | None -> incr wrong
          | Some (offset, length) ->
              List.iter
                (function
                  | _, Set.Unchanged _ -> incr wrong
                  | i, Same_as j ->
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
                (Set.read_block t page k (String.sub s offset length))
        done)
  in
  Printf.printf
    "%s: integers of %d bits; %d items, %.0f bytes of patches in %d parts; \
     index %d bytes, its head %d read in %.1f ms, the %d pages of its \
     directory in %.2f ms each, its blocks in %.3f ms each\n"
    (if !wrong = 0 && !seen = items then "ok  " else "FAIL")
    Sys.int_size items (Set.patches_length t)
    (1 + Array.length (Set.parts t))
    (String.length s) head ms pages
    (ms_page /. float pages)
    (ms_block /. float blocks);
  if !wrong > 0 || !seen <> items || !part < 5 then exit 1

(* The plan of an update through three steps of a few items: item [i] of each version made
   from [i] and [i + 1] of the one before. *)
let () =
  let module Plan = Map_format.Patch_plan in
  let steps = 3 and items = 1000 in
  let said i =
    match i mod 4 with
    | 0 -> Some (Set.Unchanged i)
    | 1 when i > 4 -> Some (Set.Same_as (i - 2))
    | _ ->
        Some
          (Patch
             {
               part = i / 500;
               offset = i * 1000;
               length = 900;
               references = [ i; i + 1 ];
             })
  in
  let plan = Plan.create ~steps (List.init items Fun.id) in
  let rec ask n =
    match Plan.next plan with
    | None -> n
    | Some (s, _) ->
        Plan.give plan s said;
        ask (n + 1)
  in
  let asked = ask 0 in
  let old = Plan.old_items plan in
  let chosen =
    Plan.finish plan ~held:(fun i -> i mod 10 > 0) ~whole:(fun _ -> 20_000)
  in
  let windows =
    Plan.windows ~window:100_000 ~kept:50_000 ~max_length:(512 * 1024)
      ~max_gap:4096 chosen
  in
  let ok =
    (not (List.is_empty old))
    && List.concat_map (fun (w : Plan.window) -> w.items) windows = chosen
    && List.length chosen > items / 2
  in
  Printf.printf
    "%s: an update through %d steps: %d questions, %d items made, %.0f bytes \
     in %d windows\n"
    (if ok then "ok  " else "FAIL")
    steps asked (List.length chosen) (Plan.bytes windows) (List.length windows);
  if not ok then exit 1

(* Exercise 31-bit/32-bit Wasm/JS hot paths: Zlib_deflate + Zlib_inflate,
   Rice32.encode/decode (all k ranges including k=0, 1..22, >22), Bp32.get_uleb_int,
   and Chunk_patch.apply. *)
let () =
  let ok = ref true in
  (* Zlib_deflate + Zlib_inflate across empty, stored, fixed, and dynamic blocks. *)
  let inputs =
    [
      "";
      "a";
      String.make 500 'x';
      String.init 12000 (fun i -> Char.chr (((i * 73) + (i / 17)) land 255));
      String.init 40000 (fun i ->
          Char.chr (97 + (((i * 13) + (i lsr 4)) mod 26)));
    ]
  in
  List.iter
    (fun s ->
      let z = Zlib_deflate.raw s in
      let got = Zlib_inflate.raw ~length:(String.length s) z in
      if got <> s then ok := false)
    inputs;
  (* Rice32 encode/decode across k=0, small, medium, and large (>22) values. *)
  let arrays =
    [
      Array.make 100 0;
      Array.init 500 (fun i -> i * 17 mod 251);
      Array.init 500 (fun i -> i * 9973 mod 1_000_000);
      Array.init 100 (fun i -> i * 10_000_003 land 0x1fff_ffff);
    ]
  in
  List.iter
    (fun a ->
      let enc = Rice32.encode a in
      let dec = Rice32.decode enc ~count:(Array.length a) in
      if dec <> a then ok := false;
      let signed = Array.mapi (fun i v -> if i land 1 = 0 then v else -v) a in
      let enc_z = Rice32.encode_zigzag signed in
      let dec_z = Rice32.decode_zigzag enc_z ~count:(Array.length signed) in
      if dec_z <> signed then ok := false)
    arrays;
  (* Bp32.get_uleb_int across 1..5 byte encodings. *)
  let vals =
    [
      0;
      1;
      127;
      128;
      16383;
      16384;
      (1 lsl 21) - 1;
      1 lsl 21;
      (1 lsl 28) - 1;
      1 lsl 28;
      (1 lsl 30) - 1;
    ]
  in
  let b = Buffer.create 64 in
  List.iter (Bp32.put_uleb_int b) vals;
  let enc = Buffer.contents b in
  let pos = ref 0 in
  List.iter (fun v -> if Bp32.get_uleb_int enc ~pos <> v then ok := false) vals;
  if !pos <> String.length enc then ok := false;
  (* Chunk_patch single-reference round trip via Zlib_deflate + Zlib_inflate. *)
  let ref_s = String.init 8192 (fun i -> Char.chr (i land 255)) in
  let ops = Buffer.create 32 in
  Bp32.put_uleb_int ops 4;
  Bp32.put_uleb_int ops (Bp32.zigzag32 100);
  Bp32.put_uleb_int ops 4000;
  Bp32.put_uleb_int ops 3;
  let patch =
    Chunk_patch.to_string ~size:4007 ~ops:(Buffer.contents ops)
      ~literals:"ABCDxyz" ~deflate:Zlib_deflate.raw
  in
  let h = Chunk_patch.header patch in
  let payload = Zlib_inflate.raw ~pos:h.pos ~length:h.payload patch in
  let out = Chunk_patch.apply h ~references:[ ref_s ] ~payload in
  if out <> "ABCD" ^ String.sub ref_s 100 4000 ^ "xyz" then ok := false;
  Printf.printf
    "%s: codecs (Zlib_deflate/inflate, Rice32, Bp32, Chunk_patch) on %d-bit ints\n"
    (if !ok then "ok  " else "FAIL")
    Sys.int_size;
  if not !ok then exit 1
