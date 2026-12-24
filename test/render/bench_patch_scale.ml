(* What `osmq map-patch` does with the whole of two builds, on made-up ones of any size:
   the search of the nearest boxes (Box_index), against the comparison with every box;
   the search of the chunks of a map that meet a box (Map_manifest); and the tables, the
   index and the files (Patch_build), with chunks of a few bytes, which leaves out what
   each chunk costs (reading, unpacking, the patch), the same at any size.

     bench_patch_scale search N [QUERIES]
     bench_patch_scale map N MAP.map
     bench_patch_scale write N [DOMAINS]   (in the current directory) *)

open Map_format
open Osm_render
module M = Map_manifest

let rnd = Random.State.make [| 20261223 |]
let uniform a b = a +. Random.State.float rnd (b -. a)
let int n = Random.State.int rnd n

(* CPU time of the only domain that works, except for [write]. *)
let time name f =
  let t = Unix.gettimeofday () in
  let r = f () in
  let s = Unix.gettimeofday () -. t in
  Printf.printf "  %-44s %8.2f s\n%!" name s;
  (r, s)

let peak () =
  In_channel.with_open_bin "/proc/self/status" In_channel.input_all
  |> String.split_on_char '\n'
  |> List.find (String.starts_with ~prefix:"VmHWM")
  |> print_endline

(* [n] boxes in the order of a k-d tree, as cells and their geometry are numbered: a
   square cut again and again, the boxes shared unequally between the halves, hence towns
   and deserts; each a little larger than its part, so that they overlap. 0.63 as many are
   copies of others, as in the pack of Luxembourg (600 geometry chunks, 368 distinct). *)
let boxes n =
  let distinct = n * 100 / 163 in
  let out = Array.make n Box_index.nothing and next = ref 0 in
  let rec cut n x0 y0 x1 y1 =
    if n = 1 then begin
      let w = uniform 0. 0.3 *. (x1 -. x0)
      and h = uniform 0. 0.3 *. (y1 -. y0) in
      out.(!next) <-
        {
          x0 = Float.to_int (x0 -. w);
          y0 = Float.to_int (y0 -. h);
          x1 = Float.to_int (x1 +. w);
          y1 = Float.to_int (y1 +. h);
        };
      incr next
    end
    else
      let first =
        max 1 (min (n - 1) (Float.to_int (float n *. uniform 0.2 0.8)))
      in
      let at = uniform 0.3 0.7 in
      if x1 -. x0 > y1 -. y0 then begin
        let x = x0 +. (at *. (x1 -. x0)) in
        cut first x0 y0 x y1;
        cut (n - first) x y0 x1 y1
      end
      else begin
        let y = y0 +. (at *. (y1 -. y0)) in
        cut first x0 y0 x1 y;
        cut (n - first) x0 y x1 y1
      end
  in
  (* Tenths of a metre, the whole planet. *)
  cut distinct (-2e8) (-2e8) 2e8 2e8;
  for i = distinct to n - 1 do
    out.(i) <- out.((i - distinct) * distinct / (n - distinct))
  done;
  out

(* Those of the next build: a tenth of them with a side or two moved. *)
let next_build b =
  Array.map
    (fun (b : Box_index.box) ->
      if int 10 > 0 then b
      else { b with x0 = b.x0 - int 2000; y1 = b.y1 + int 2000 })
    b

let search n queries =
  let old = boxes n in
  let map = next_build old in
  Printf.printf "%d boxes\n%!" n;
  let t, _ =
    time "index made" (fun () -> Box_index.create old (Array.init n Fun.id))
  in
  let queries = min n queries in
  (* Runs of neighbours, as in a task, all over the pack. *)
  let query k = ((k / 32 * (n / ((queries / 32) + 1))) + (k mod 32)) mod n in
  let sum = ref 0 in
  let (), s =
    time (Printf.sprintf "%d searches of the 32 nearest" queries) (fun () ->
        for k = 0 to queries - 1 do
          List.iter
            (fun i -> sum := !sum + i)
            (Box_index.nearest t 32 map.(query k))
        done)
  in
  Printf.printf "  %.2f us each; all %d: %.0f s of one domain\n%!"
    (1e6 *. s /. float queries)
    n
    (s /. float queries *. float n);
  let few = max 4 (min 200 (20_000_000 / n)) in
  let all = Array.init n Fun.id in
  let differ = ref 0 in
  let (), s =
    time (Printf.sprintf "%d by comparing all the boxes" few) (fun () ->
        for k = 0 to few - 1 do
          let q = map.(query (k * (queries / few))) in
          let l = Array.map (fun i -> (Box_index.distance old.(i) q, i)) all in
          (* (Only to compare: the time of the comparison is taken below.) *)
          let bound =
            List.fold_left
              (fun m i -> max m (Box_index.distance old.(i) q))
              0 (Box_index.nearest t 32 q)
          in
          let near =
            Array.to_list l
            |> List.filter (fun (d, _) -> d <= bound)
            |> List.sort compare
            |> List.filteri (fun k _ -> k < 32)
            |> List.map snd
          in
          if near <> Box_index.nearest t 32 q then incr differ
        done)
  in
  ignore (s : float);
  Printf.printf "  %d of these differ\n" !differ;
  let sum = ref 0 in
  let (), s =
    time (Printf.sprintf "%d scans of all the boxes" few) (fun () ->
        for k = 0 to few - 1 do
          let q = map.(query (k * (queries / few))) in
          for i = 0 to n - 1 do
            sum := min !sum (Box_index.distance old.(i) q)
          done
        done)
  in
  Printf.printf "  %.3f ms each; all %d: %.0f s of one domain\n"
    (1e3 *. s /. float few)
    n
    (s /. float few *. float n);
  peak ()

(* A tier of [n] chunks, in the tree of the manifest. *)
let map_search n file =
  let m =
    M.read
      (Container.source_of_string
         (In_channel.with_open_bin file In_channel.input_all))
  in
  let chunk = m.chunks.(0) in
  let of_box (b : Box_index.box) : Map_chunk.box =
    {
      min_x = float b.x0;
      min_y = float b.y0;
      max_x = float b.x1;
      max_y = float b.y1;
    }
  in
  let old = Array.map of_box (boxes n) in
  Printf.printf "a tier of %d chunks\n%!" n;
  let m =
    {
      m with
      chunks = Array.map (fun box -> { chunk with box }) old;
      tiers = [| { m.tiers.(0) with chunk_first = 0; chunk_count = n } |];
      nodes = [| M.levels ~fanout:m.fanout old |];
    }
  in
  let queries = min n 1_000_000 in
  let found = ref 0 in
  let (), s =
    time (Printf.sprintf "%d searches of the chunks that meet one" queries)
      (fun () ->
        for k = 0 to queries - 1 do
          found :=
            !found + List.length (M.search m ~tier:0 old.(k * (n / queries)))
        done)
  in
  Printf.printf "  %.2f us each, %.1f found\n"
    (1e6 *. s /. float queries)
    (float !found /. float queries);
  peak ()

(* Two builds of [n] items, all changed, 0.39 of them copies, with the chunks' records and
   the boxes that a pack keeps in memory. *)
let write n domains =
  Engine_pool.Pool.set_domains domains;
  let sha = Map_digest.digest M.Sha256_128 in
  let distinct = n * 100 / 163 in
  let text name i =
    (* 200 bytes, but for the first the same in the two builds. *)
    let i = if i < distinct then i else i - distinct in
    let b = Bytes.create 200 and x = ref (i + 1) in
    for k = 0 to 24 do
      x := !x * 0x2545f4914f6cdd1d;
      x := !x lxor (!x lsr 29);
      Bytes.set_int64_le b (8 * k) (Int64.of_int !x)
    done;
    Bytes.set b 0 name.[0];
    Bytes.to_string b
  in
  let build name =
    let chunks =
      Array.init n (fun i ->
          Some
            {
              Route_pack.ck_kind = 0;
              ck_arg0 = i;
              ck_arg1 = 0;
              ck_offset = float i *. 64.;
              ck_length = 200;
              ck_hash = sha (text name i);
            })
    in
    let boxes = boxes n in
    let get i = Option.get chunks.(i) in
    ( {
        Patch_build.file = name;
        identity = sha name;
        data = "/dev/null";
        parts = [||];
        items = n;
        kind = (fun _ -> Chunk_unpack.Raw);
        hash = (fun i -> (get i).ck_hash);
        length = (fun i -> (get i).ck_length);
        bytes = (fun _ i -> text name i);
      },
      boxes )
  in
  Printf.printf "%d items, %d domains\n%!" n domains;
  let ((old, old_boxes), (map, map_boxes)), _ =
    time "(the two builds made up)" (fun () -> (build "a", build "b"))
  in
  Gc.full_major ();
  Printf.printf "  live: %d MB\n%!" ((Gc.stat ()).live_words * 8 / 1_000_000);
  peak ();
  let (r : Patch_build.result), _ =
    time "Patch_build.write" (fun () ->
        Patch_build.write ~old map ~name:"bench.data"
          ~chain_name:"bench.patchchain" ~dir:"." ~task_items:32
          ~classes:[ "all" ]
          ~class_of:(fun _ -> 0)
          ~once:true
          ~references:(fun ~old:_ _ item ->
            [ [ item; min (n - 1) (item + 1) ] ])
          ())
  in
  let t = Patch_build.total r in
  let head =
    In_channel.with_open_bin r.index_file (fun ic ->
        Patch_set.head_length
          (Option.get (In_channel.really_input_string ic 64)))
  in
  Printf.printf "  %d patches, %d bytes in %d parts; index %d bytes, head %d\n"
    t.patches t.patch_bytes r.parts r.index_bytes head;
  peak ();
  for p = 0 to r.parts - 1 do
    Sys.remove (Parts.part_url r.patches_file p)
  done;
  Sys.remove r.index_file;
  ignore (Sys.opaque_identity (old_boxes, map_boxes))

let () =
  let num = int_of_string in
  match Array.to_list Sys.argv with
  | [ _; "search"; n ] -> search (num n) 1_000_000
  | [ _; "search"; n; queries ] -> search (num n) (num queries)
  | [ _; "map"; n; file ] -> map_search (num n) file
  | [ _; "write"; n ] -> write (num n) 4
  | [ _; "write"; n; domains ] -> write (num n) (num domains)
  | _ ->
      prerr_endline "bench_patch_scale search|map|write N ...";
      exit 2
