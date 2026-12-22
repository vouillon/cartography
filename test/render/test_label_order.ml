(* The order of the client's label candidates kept from one set of label chunks to the
   next (Label_place.rank, December 15, 2026): always exactly [Label_place.sorted] of the
   concatenation of the chunks' candidates, ties (equal candidates) by chunk position
   then row.
   - Random chunks with many equal keys (and equal candidates in several chunks), lists
     growing, shrinking, reordered, a chunk decoded again (another array), merged a step
     at a time.
   - The label chunks of real maps (arguments; missing: SKIP), in the sets the loader
     would pass along a pan and a zoom: the same tier selection, label tiers, margin and
     index searches; each chunk decoded once while it stays, as the client does. A chain
     given the merged order places as one that sorts itself.
     test_label_order.exe [MAP.map ...] *)

open Map_format
module P = Label_place

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let same_order (a : int array) (b : int array) =
  Array.length a = Array.length b
  && Array.for_all2 (fun (x : int) y -> x = y) a b

(* The merged order, stepped one merge at a time, against a full sort. *)
let ranked ?prev chunks =
  let w = P.rank ?prev chunks in
  let kept = P.rank_kept w in
  let steps = ref 0 in
  while not (P.rank_step w) do
    incr steps
  done;
  (P.ranked w, kept)

let exact r chunks =
  let all =
    Array.concat (List.map (fun (c : P.ranked_chunk) -> c.cands) chunks)
  in
  Array.length all = Array.length (P.ranking_cands r)
  && Array.for_all2 ( == ) all (P.ranking_cands r)
  && same_order (P.ranking_order r) (P.sorted all)

(* ---- Random chunks ---- *)

let random_chunk st id =
  let n = if Random.State.int st 8 = 0 then 0 else Random.State.int st 60 in
  let cands =
    Array.init n (fun _ ->
        {
          P.priority = Random.State.int st 4;
          osm_type = Random.State.int st 3;
          id = float (Random.State.int st 4);
          piece = Random.State.int st 2;
          cls = Random.State.int st 3;
          text = [| ""; "a"; "b" |].(Random.State.int st 3);
          line = false;
          width = 0.;
          height = 0.;
          padding = 0.;
          repeat = 0.;
          max_angle = 0.;
          icon = 0.;
          offset = 0.;
          shield = false;
          corners = [||];
          note = "";
          xs = [| 0. |];
          ys = [| 0. |];
        })
  in
  { P.chunk = id; cands; order = P.sorted cands }

let test_random () =
  let st = Random.State.make [| 15; 12; 2026 |] in
  let pool = 40 in
  let sequences = 1500 and length = 25 in
  let lists = ref 0 and bad = ref 0 and incremental = ref 0 and kept = ref 0 in
  for _ = 1 to sequences do
    let decoded = Array.init pool (random_chunk st) in
    let current = ref [] and prev = ref None in
    for _ = 1 to length do
      (* A change as the loader's: chunks arriving (anywhere in the list), leaving, the
         list reordered (rarely), a chunk decoded again. *)
      let l = !current in
      let l =
        List.filter (fun _ -> Random.State.int st 6 <> 0) l |> fun l ->
        if Random.State.int st 10 = 0 then List.rev l else l
      in
      let l =
        List.fold_left
          (fun acc _ ->
            let c = Random.State.int st pool in
            if List.exists (fun (x : P.ranked_chunk) -> x.chunk = c) acc then
              acc
            else
              let at = Random.State.int st (List.length acc + 1) in
              List.filteri (fun i _ -> i < at) acc
              @ (decoded.(c) :: List.filteri (fun i _ -> i >= at) acc))
          l
          (List.init (Random.State.int st 4) Fun.id)
      in
      let l =
        if Random.State.int st 12 = 0 && not (List.is_empty l) then begin
          let k = Random.State.int st (List.length l) in
          List.mapi
            (fun i (c : P.ranked_chunk) ->
              if i = k then begin
                let cands = Array.copy c.cands in
                let d = { c with cands; order = P.sorted cands } in
                decoded.(c.chunk) <- d;
                d
              end
              else c)
            l
        end
        else l
      in
      let r, k = ranked ?prev:!prev l in
      incr lists;
      if k > 0 then incr incremental;
      kept := !kept + k;
      if not (exact r l) then incr bad;
      current := l;
      prev := Some r
    done
  done;
  check
    (Printf.sprintf
       "random chunks: merged order = full sort (%d lists, %d with an order \
        kept, %d candidates kept)"
       !lists !incremental !kept)
    (!bad = 0 && !incremental > !lists / 2)
    (Printf.sprintf "%d lists differ" !bad);
  (* Duplicate keys within and across chunks: ties by chunk position, then row. *)
  let c x =
    {
      P.priority = x;
      osm_type = 0;
      id = 1.;
      piece = 0;
      cls = 0;
      text = "a";
      line = false;
      width = 0.;
      height = 0.;
      padding = 0.;
      repeat = 0.;
      max_angle = 0.;
      icon = 0.;
      offset = 0.;
      shield = false;
      corners = [||];
      note = "";
      xs = [| 0. |];
      ys = [| 0. |];
    }
  in
  let a = [| c 1; c 1; c 2 |] and b = [| c 1; c 2 |] in
  let ch i cands = { P.chunk = i; cands; order = P.sorted cands } in
  let ab = [ ch 0 a; ch 1 b ] and ba = [ ch 1 b; ch 0 a ] in
  let r1 = P.rank_all ab in
  let r2 = P.rank_all ~prev:r1 ba in
  check "ties by chunk position then row"
    (same_order (P.ranking_order r1) [| 2; 4; 0; 1; 3 |]
    && same_order (P.ranking_order r2) [| 1; 4; 0; 2; 3 |]
    && exact r2 ba)
    ""

(* ---- Real label chunks ---- *)

let read_file f = In_channel.with_open_bin f In_channel.input_all

let test_map map =
  if not (Sys.file_exists map) then Printf.printf "SKIP %s: absent\n%!" map
  else begin
    let m = Map_manifest.read (Container.source_of_string (read_file map)) in
    let dir = Filename.dirname map in
    if m.paging.index <> "" then
      Map_manifest.load_index ~digest:Osm_render.Map_digest.digest m
        (Container.source_of_string
           (read_file (Filename.concat dir m.paging.index)));
    let data =
      Container.source_of_string (read_file (Filename.concat dir m.data))
    in
    let ntiers = Array.length m.tiers in
    (* Decoded once while in the set, as the client (the same array while it stays). *)
    let cache = Hashtbl.create 512 in
    let decode i =
      let c = m.chunks.(i) in
      let l =
        Map_labels.read_any
          ?icons:(Map_manifest.icons_of_classes m)
          ~inflate:Osm_render.Deflate.inflate_raw
          (Container.sub_source data ~pos:(int_of_float c.offset) ~len:c.length)
      in
      let pass =
        if Map_manifest.label_tier_of_chunk m i < ntiers then 0 else 1
      in
      let out = ref [] in
      Array.iter
        (fun (b : Map_labels.label) ->
          if Map_manifest.class_pass m b.cls = pass then begin
            let st = m.label_classes.(b.cls) in
            let line = st.placement = Map_labels.Line && b.point_count >= 2 in
            let n = if line then b.point_count else 1 in
            out :=
              ( {
                  P.priority = b.priority;
                  osm_type = b.osm_type;
                  id = b.id;
                  piece = b.piece;
                  cls = b.cls;
                  text = b.text;
                  line;
                  width = 0.;
                  height = 0.;
                  padding = st.padding_px;
                  repeat = st.repeat_px;
                  max_angle = st.max_angle;
                  icon = 0.;
                  offset = st.offset_px;
                  shield = Option.is_some st.shield;
                  corners = [||];
                  note = "";
                  xs =
                    Array.init n (fun q ->
                        l.origin_x +. l.points.{2 * (b.point_first + q)});
                  ys =
                    Array.init n (fun q ->
                        l.origin_y +. l.points.{(2 * (b.point_first + q)) + 1});
                },
                (b.min_zoom, b.max_zoom) )
              :: !out
          end)
        l.labels;
      let a = Array.of_list (List.rev !out) in
      let cands = Array.map fst a in
      ({ P.chunk = i; cands; order = P.sorted cands }, Array.map snd a)
    in
    let get i =
      match Hashtbl.find_opt cache i with
      | Some c -> c
      | None ->
          let c = decode i in
          Hashtbl.replace cache i c;
          c
    in
    (* The loader's set at a view: its tier (with hysteresis), the label tiers of that
       tier on from their zoom, the label chunks in the view grown by 10% each side. *)
    let tier = ref None and label_tiers = ref [] in
    let set_at (lon, lat, zoom) =
      let k =
        Chunk_policy.choose_tier m.tiers ~current:!tier ~hysteresis:0.3 ~zoom
      in
      tier := Some k;
      label_tiers :=
        List.filter
          (fun j ->
            let z = Map_manifest.label_tier_min_zoom m j in
            z <= 0. || zoom >= z
            || (List.exists (Int.equal j) !label_tiers && zoom >= z -. 0.3))
          (Map_manifest.label_tiers_of m ~tier:k);
      let f = m.frame in
      let cx = Mercator.x_of_lon lon -. f.origin_x
      and cy = Mercator.y_of_lat lat -. f.origin_y in
      let s = Mercator.pixels_per_unit ~zoom in
      let hw = 1280. /. 2. /. s *. 1.2 and hh = 800. /. 2. /. s *. 1.2 in
      let box =
        {
          Map_chunk.min_x = cx -. hw;
          min_y = cy -. hh;
          max_x = cx +. hw;
          max_y = cy +. hh;
        }
      in
      List.concat_map
        (fun j -> Map_manifest.search_labels m ~tier:j box)
        !label_tiers
    in
    let f = m.frame in
    let lon x = Mercator.lon_of_x (x +. f.origin_x)
    and lat y = Mercator.lat_of_y (y +. f.origin_y) in
    let cx = (f.min_x +. f.max_x) /. 2. and cy = (f.min_y +. f.max_y) /. 2. in
    let w = f.max_x -. f.min_x in
    (* A zoom in at the centre, a pan across at zoom 14 and 16, a zoom out. *)
    let path =
      List.init 40 (fun i -> (lon cx, lat cy, 8. +. (float i *. 0.25)))
      @ List.concat_map
          (fun z ->
            List.init 60 (fun i ->
                (lon (cx -. (w /. 8.) +. (float i /. 59. *. w /. 4.)), lat cy, z)))
          [ 14.; 16. ]
      @ List.init 40 (fun i -> (lon cx, lat cy, 18. -. (float i *. 0.25)))
    in
    let sets = ref 0
    and bad = ref 0
    and kept = ref 0
    and total = ref 0
    and chains = ref 0
    and chains_bad = ref 0 in
    let prev = [| None; None |] and last = ref [] in
    List.iter
      (fun v ->
        let s = set_at v in
        if not (List.equal Int.equal s !last) then begin
          last := s;
          incr sets;
          (* Chunks no longer in the set are decoded again if they come back. *)
          Hashtbl.filter_map_inplace
            (fun i c -> if List.exists (Int.equal i) s then Some c else None)
            cache;
          let own, poi =
            List.partition
              (fun i -> Map_manifest.label_tier_of_chunk m i < ntiers)
              s
          in
          List.iteri
            (fun pass ids ->
              let chunks = List.map (fun i -> fst (get i)) ids in
              let r, k = ranked ?prev:prev.(pass) chunks in
              prev.(pass) <- Some r;
              kept := !kept + k;
              total := !total + Array.length (P.ranking_cands r);
              if not (exact r chunks) then incr bad;
              (* Every 8th set: a chain given the order, against one sorting. *)
              if !sets mod 8 = 0 && Array.length (P.ranking_cands r) > 0 then begin
                incr chains;
                let zooms =
                  Array.concat (List.map (fun i -> snd (get i)) ids)
                in
                let base = m.tiers.(Option.get !tier).min_zoom -. 0.5 in
                let cands = P.ranking_cands r in
                let a = P.chain ~base ~order:(P.ranking_order r) cands zooms
                and b = P.chain ~base cands zooms in
                let level = P.level ~base (match v with _, _, z -> z) in
                for k = 0 to level do
                  let pa = P.advance a k ~continue:(fun () -> true)
                  and pb = P.advance b k ~continue:(fun () -> true) in
                  if pa <> pb then incr chains_bad
                done
              end)
            [ own; poi ]
        end)
      path;
    check
      (Printf.sprintf
         "%s: merged order = full sort along a zoom and pans (%d sets, %d \
          candidates ranked, %d of them kept from the set before)"
         map !sets !total !kept)
      (!bad = 0 && !sets > 20 && !kept > 0)
      (Printf.sprintf "%d differ" !bad);
    check
      (Printf.sprintf
         "%s: a chain given the merged order places as one sorting (%d chains)"
         map !chains)
      (!chains_bad = 0 && !chains > 0)
      (Printf.sprintf "%d steps differ" !chains_bad)
  end

let () =
  test_random ();
  List.iter test_map (List.tl (Array.to_list Sys.argv));
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
