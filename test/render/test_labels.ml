(* M9 labels, pure parts: placement (Label_place, the code the client runs), the label
   chunk format (Map_labels) and the label classes and texts (Label_style). The labels
   of built maps are checked by test_chunks (check_labels). *)

open Map_format
module P = Label_place

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

(* ---- Placement ---- *)

let cand ?(priority = 0) ?(osm_type = 0) ?(piece = 0) ?(cls = 0) ?(line = false) ?(width = 60.) ?(height = 16.)
    ?(padding = 2.) ?(repeat = 0.) ?(max_angle = 45.) ~id ?(text = "t" ^ string_of_int id) xs ys =
  {
    P.priority;
    osm_type;
    id = float id;
    piece;
    cls;
    text;
    line;
    width;
    height;
    padding;
    repeat;
    max_angle;
    xs = Array.of_list xs;
    ys = Array.of_list ys;
  }

let overlap (a0, b0, a1, b1) (x0, y0, x1, y1) = a0 < x1 && x0 < a1 && b0 < y1 && y0 < b1

let no_overlaps (placed : P.placed array) =
  let ok = ref true in
  Array.iteri
    (fun i (p : P.placed) ->
      Array.iteri
        (fun j (q : P.placed) ->
          if i < j then List.iter (fun a -> List.iter (fun b -> if overlap a b then ok := false) q.boxes) p.boxes)
        placed)
    placed;
  !ok

(* The placement as a set: (osm type, id, piece, rounded position). *)
let signature cands (placed : P.placed array) =
  Array.to_list placed
  |> List.map (fun (p : P.placed) ->
      let c = cands.(p.cand) in
      (c.P.osm_type, c.id, c.piece, Float.round (p.x *. 1000.), Float.round (p.y *. 1000.), p.reversed))
  |> List.sort compare

let shuffle rnd a =
  let a = Array.copy a in
  for i = Array.length a - 1 downto 1 do
    let j = Random.State.int rnd (i + 1) in
    let t = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- t
  done;
  a

let random_cands rnd n =
  Array.init n (fun i ->
      let line = Random.State.bool rnd in
      let x = Random.State.float rnd 2000. and y = Random.State.float rnd 2000. in
      let priority = Random.State.int rnd 5 in
      if line then
        let k = 2 + Random.State.int rnd 5 in
        let xs = ref [ x ] and ys = ref [ y ] in
        for _ = 2 to k do
          xs := (List.hd !xs +. Random.State.float rnd 300.) :: !xs;
          ys := (List.hd !ys +. Random.State.float rnd 200. -. 100.) :: !ys
        done;
        cand ~priority ~osm_type:1 ~id:i ~cls:1 ~line:true ~repeat:250. ~width:(40. +. Random.State.float rnd 80.)
          ~text:(Printf.sprintf "road %d" (i mod 7))
          (List.rev !xs) (List.rev !ys)
      else cand ~priority ~id:i ~width:(20. +. Random.State.float rnd 80.) [ x ] [ y ])

let test_placement () =
  let ppu = 1. in
  (* Determinism: the placement does not depend on the order of the candidates. *)
  let rnd = Random.State.make [| 7 |] in
  let cands = random_cands rnd 400 in
  let base = signature cands (P.place ~ppu cands) in
  let same = ref true in
  for _ = 1 to 20 do
    let s = shuffle rnd cands in
    if signature s (P.place ~ppu s) <> base then same := false
  done;
  check (Printf.sprintf "placement independent of candidate order (400 candidates, %d placed, 20 shuffles)" (List.length base))
    !same "";
  check "placed boxes never overlap" (no_overlaps (P.place ~ppu cands)) "";
  check "some point and some line labels placed"
    (let p = P.place ~ppu cands in
     Array.exists (fun (q : P.placed) -> cands.(q.cand).line) p && Array.exists (fun (q : P.placed) -> not cands.(q.cand).line) p)
    "";
  (* Priority: of two colliding labels, the higher priority wins; equal priorities: the
     lower id. *)
  let a = cand ~id:2 ~priority:5 [ 0. ] [ 0. ] and b = cand ~id:1 ~priority:3 [ 10. ] [ 0. ] in
  let p = P.place ~ppu [| b; a |] in
  check "higher priority wins a collision" (Array.length p = 1 && p.(0).cand = 1) "";
  let a = cand ~id:2 [ 0. ] [ 0. ] and b = cand ~id:1 [ 10. ] [ 0. ] in
  let p = P.place ~ppu [| a; b |] in
  check "equal priority: lower id wins" (Array.length p = 1 && p.(0).cand = 1) "";
  let a = cand ~id:2 [ 0. ] [ 0. ] and b = cand ~id:1 [ 100. ] [ 0. ] in
  check "distant labels both placed" (Array.length (P.place ~ppu [| a; b |]) = 2) "";
  (* Zoom: collisions are in pixels, so labels that collide at one zoom do not at a higher. *)
  let a = cand ~id:1 [ 0. ] [ 0. ] and b = cand ~id:2 [ 40. ] [ 0. ] in
  check "colliding at ppu 1, apart at ppu 4"
    (Array.length (P.place ~ppu:1. [| a; b |]) = 1 && Array.length (P.place ~ppu:4. [| a; b |]) = 2)
    "";
  (* Lines: upright, along the path. *)
  let right = cand ~id:1 ~line:true [ 0.; 200. ] [ 0.; 0. ] in
  let left = cand ~id:2 ~line:true [ 200.; 0. ] [ 50.; 50. ] in
  let p = P.place ~ppu [| right; left |] in
  check "line running rightwards: not reversed; leftwards: reversed"
    (Array.length p = 2
    && List.for_all (fun (q : P.placed) -> q.reversed = (q.cand = 1)) (Array.to_list p))
    "";
  check "line label centred on its path"
    (Array.exists (fun (q : P.placed) -> q.cand = 0 && Float.abs (q.x -. 100.) < 1e-6 && Float.abs q.y < 1e-6) p)
    "";
  (* Ribbon: from left to right across the text, on the path. *)
  let q = Array.find_opt (fun (q : P.placed) -> q.cand = 1) p |> Option.get in
  let r = P.ribbon ~ppu left q ~step:5. in
  check "ribbon of a reversed label reads left to right, on the path"
    (Array.length r > 2
    && r.(0).px < r.(Array.length r - 1).px
    && Array.for_all (fun (s : P.strip) -> Float.abs (s.py -. 50.) < 1e-6 && s.ny > 0.99) r
    && r.(0).u = 0. && r.(Array.length r - 1).u = 1.)
    "";
  (* Too short, too bent. *)
  let short = cand ~id:1 ~line:true ~width:100. [ 0.; 80. ] [ 0.; 0. ] in
  check "line shorter than its text: skipped" (P.place ~ppu [| short |] = [||]) "";
  let zigzag =
    cand ~id:1 ~line:true ~width:100.
      (List.init 21 (fun i -> float (i * 10)))
      (List.init 21 (fun i -> if i mod 2 = 0 then 0. else 10.))
  in
  check "zigzag path (90 degree turns every 10 px): skipped" (P.place ~ppu [| zigzag |] = [||]) "";
  let gentle =
    cand ~id:1 ~line:true ~width:100. ~height:16.
      (List.init 21 (fun i -> 300. *. Float.cos (float i *. 0.05)))
      (List.init 21 (fun i -> 300. *. Float.sin (float i *. 0.05)))
  in
  check "gentle curve (3 degrees per 15 px): placed" (Array.length (P.place ~ppu [| gentle |]) = 1) "";
  (* Repeat: along a long road, every [repeat] pixels; same texts kept apart. *)
  let long = cand ~id:1 ~line:true ~width:80. ~repeat:300. [ 0.; 2000. ] [ 0.; 0. ] in
  let p = P.place ~ppu [| long |] in
  let xs = Array.map (fun (q : P.placed) -> q.x) p |> Array.to_list |> List.sort compare in
  check
    (Printf.sprintf "long road: label repeated (%d times, 300 px apart)" (List.length xs))
    (List.length xs >= 5
    && List.for_all2 (fun a b -> Float.abs (b -. a -. 300.) < 1e-6) (List.rev (List.tl (List.rev xs))) (List.tl xs))
    "";
  let twin = cand ~id:2 ~line:true ~width:80. ~repeat:300. ~text:"t1" [ 0.; 2000. ] [ 40.; 40. ] in
  let p = P.place ~ppu [| long; twin |] in
  check "a parallel road of the same name: no copy within the repeat distance"
    (Array.for_all (fun (q : P.placed) -> q.cand = 0) p)
    "";
  let other = { twin with text = "other" } in
  let p = P.place ~ppu [| long; other |] in
  check "a parallel road of another name 40 px away: placed too" (Array.exists (fun (q : P.placed) -> q.cand = 1) p) "";
  (* Path turns. *)
  let turns = P.path_turns [| 0.; 10.; 10. |] [| 0.; 0.; 10. |] in
  check "path_turns: a right angle" (match turns with [ (10., a) ] -> Float.abs (a -. 90.) < 1e-9 | _ -> false) "";
  (* Degenerate candidates are skipped, not fatal. *)
  let bad =
    [|
      cand ~id:1 [] []; cand ~id:2 ~width:0. [ 0. ] [ 0. ]; cand ~id:3 ~line:true [ 0. ] [ 0. ];
      cand ~id:4 ~line:true [ 0.; 0. ] [ 0.; 0. ];
    |]
  in
  check "degenerate candidates: no crash" (Array.length (P.place ~ppu bad) <= 1) ""

(* ---- The label chunk format ---- *)

let style : Map_labels.style =
  {
    name = "x";
    placement = Point;
    size_px = 12.;
    bold = false;
    italic = false;
    colour = { r = 0.; g = 0.; b = 0.; a = 1. };
    halo = { r = 1.; g = 1.; b = 1.; a = 0.9 };
    halo_px = 1.5;
    repeat_px = 0.;
    max_angle = 45.;
    padding_px = 2.;
  }

let chunk () : Map_labels.t =
  let texts = [ "Luxembourg"; "Москва"; "القاهرة"; "東京"; "Øresund"; "Ελλάδα" ] in
  let labels =
    List.mapi
      (fun i text ->
        {
          Map_labels.cls = i mod 2;
          priority = 1000 - i;
          min_zoom = float i;
          max_zoom = (if i = 0 then infinity else float i +. 3.5);
          text;
          osm_type = i mod 3;
          id = float (1_000_000_007 * (i + 1));
          piece = i;
          point_first = 2 * i;
          point_count = (if i mod 2 = 0 then 1 else 2);
        })
      texts
    |> Array.of_list
  in
  let points = Bigarray.Array1.init Bigarray.float32 Bigarray.c_layout 24 (fun k -> float k *. 0.5) in
  { tier = 2; origin_x = 1000.; origin_y = -2000.; box = { min_x = 1000.; min_y = -2000.; max_x = 1006.; max_y = -1994. }; labels; points }

let read_string s = Map_labels.read (Container.source_of_string s)

let raises f = match f () with _ -> false | exception Container.Format_error _ -> true

let test_format () =
  let c = chunk () in
  let s = Bytes.to_string (Map_labels.to_bytes c) in
  let r = read_string s in
  check "label chunk round trip (Latin, Cyrillic, Arabic, CJK, Greek; zooms; ids above 2^31)"
    (r.labels = c.labels && r.tier = c.tier && r.origin_x = c.origin_x && r.box = c.box && r.points = c.points)
    "";
  check "label chunk to_bytes deterministic" (Bytes.to_string (Map_labels.to_bytes r) = s) "";
  check "style floats round trip"
    (Map_labels.style_of_floats ~name:"x" (Array.get (Map_labels.style_floats style)) = style)
    "";
  let bad name t = check ("label chunk rejected: " ^ name) (raises (fun () -> read_string (Bytes.to_string (Map_labels.to_bytes t)))) "" in
  let set i f = { c with labels = Array.mapi (fun j l -> if i = j then f l else l) c.labels } in
  bad "empty text" (set 0 (fun l -> { l with text = "" }));
  bad "invalid UTF-8" (set 1 (fun l -> { l with text = "\xff\xfe" }));
  bad "truncated UTF-8 sequence" (set 1 (fun l -> { l with text = String.sub "Москва" 0 3 }));
  bad "points out of range" (set 2 (fun l -> { l with point_first = 11; point_count = 2 }));
  bad "no point" (set 2 (fun l -> { l with point_count = 0 }));
  bad "zooms out of order" (set 2 (fun l -> { l with min_zoom = 5.; max_zoom = 4. }));
  bad "negative class" (set 2 (fun l -> { l with cls = -1 }));
  bad "non-finite point"
    { c with points = Bigarray.Array1.init Bigarray.float32 Bigarray.c_layout 24 (fun k -> if k = 5 then nan else 0.) };
  check "class beyond the manifest's: rejected with ~classes" (raises (fun () -> Map_labels.check ~classes:1 c)) "";
  check "classes within the manifest's: accepted" (not (raises (fun () -> Map_labels.check ~classes:2 c))) "";
  (* Truncated files and flipped bytes: an error, never a crash. *)
  let trunc_ok = ref true in
  for n = 0 to String.length s - 1 do
    match read_string (String.sub s 0 n) with
    | _ -> trunc_ok := false
    | exception Container.Format_error _ -> ()
    | exception e ->
        trunc_ok := false;
        Printf.printf "     truncated at %d: %s\n" n (Printexc.to_string e)
  done;
  check (Printf.sprintf "every truncation (%d) rejected with Format_error" (String.length s)) !trunc_ok "";
  let rnd = Random.State.make [| 3 |] in
  let crashes = ref 0 in
  for _ = 1 to 2000 do
    let b = Bytes.of_string s in
    for _ = 1 to 1 + Random.State.int rnd 4 do
      Bytes.set b (Random.State.int rnd (Bytes.length b)) (Char.chr (Random.State.int rnd 256))
    done;
    match read_string (Bytes.to_string b) with
    | t -> if not (Array.for_all (fun (l : Map_labels.label) -> String.is_valid_utf_8 l.text && l.text <> "") t.labels) then incr crashes
    | exception Container.Format_error _ -> ()
    | exception e ->
        incr crashes;
        Printf.printf "     %s\n" (Printexc.to_string e)
  done;
  check "2000 corrupted chunks: valid or Format_error" (!crashes = 0) (string_of_int !crashes);
  check "wrong magic rejected" (raises (fun () -> read_string ("OSMCHUNK" ^ String.sub s 8 (String.length s - 8)))) ""

(* ---- Label classes and texts ---- *)

let test_style () =
  let open Osm_render in
  let major = Label_style.index "road_major" and city = Label_style.index "city" in
  let text cls tags = Label_style.text ~cls tags in
  check "motorway: ref first"
    (text major [ ("highway", "motorway"); ("ref", "A 1"); ("name", "Autoroute du Soleil") ] = Some "A 1")
    "";
  check "motorway with several refs: the first" (text major [ ("highway", "motorway"); ("ref", "A 6;E 15") ] = Some "A 6") "";
  check "trunk: name first, else ref"
    (text major [ ("highway", "trunk"); ("ref", "N 7"); ("name", "Route Nationale") ] = Some "Route Nationale"
    && text major [ ("highway", "trunk"); ("ref", "N 7") ] = Some "N 7")
    "";
  check "name trimmed; blank or invalid UTF-8: none"
    (text city [ ("name", "  Paris ") ] = Some "Paris"
    && text city [ ("name", "   ") ] = None
    && text city [ ("name", "\xc3") ] = None
    && text city [] = None)
    "";
  check "name used as is (no name:xx)"
    (text city [ ("name", "Lëtzebuerg"); ("name:fr", "Luxembourg") ] = Some "Lëtzebuerg")
    "";
  check "place classes"
    (Label_style.place_class [ ("place", "city") ] = Some city
    && Label_style.place_class [ ("place", "quarter") ] = Some (Label_style.index "suburb")
    && Label_style.place_class [ ("place", "farm") ] = None)
    "";
  let p pop = Label_style.place_priority ~cls:city [ ("population", pop) ] in
  check "larger population, higher priority; capitals higher" (p "100000" > p "1000" && p "x" = p "0"
    && Label_style.place_priority ~cls:city [ ("capital", "yes") ] > p "0")
    "";
  check "capital cities from zoom 4"
    (Label_style.place_min_zoom ~cls:city [ ("capital", "yes") ] = 4.
    && Label_style.place_min_zoom ~cls:city [] = Label_style.classes.(city).min_zoom)
    "";
  let water = Label_style.index "water" in
  check "larger areas from lower zooms"
    (Label_style.area_min_zoom ~cls:water ~area_m2:1e10 < Label_style.area_min_zoom ~cls:water ~area_m2:1e5)
    "";
  check "styles: one per class, names unique"
    (let s = Label_style.styles () in
     Array.length s = Label_style.count
     && List.length (List.sort_uniq compare (Array.to_list (Array.map (fun (s : Map_labels.style) -> s.name) s))) = Array.length s)
    ""

(* Density: isolation zooms of places. *)
let test_isolation () =
  let open Osm_render in
  let p ?(priority = 100) ?(floor = 9.) ?(latest = 12.) ?(until = infinity) id x y =
    { Labels.id; priority; floor; latest; until; x; y }
  in
  (* Metres per pixel at zoom 0 and the distance of [isolation_px] at a zoom. *)
  let px0 = 2. *. Float.pi *. Mercator.radius /. 256. in
  let at z = Labels.isolation_px *. px0 /. (2. ** z) in
  let towns = [ p ~priority:500 ~floor:7. ~latest:9. 1 0. 0. ] in
  (* A village alone (100 km away): its floor. A village next to the town, at the distance
     of isolation_px at zoom 10.5: from 10.5. A village on the town: its latest zoom. A
     second village near the first (lower priority): after it. *)
  let ps =
    Array.of_list
      (towns
      @ [
          p ~priority:200 2 100_000. 0.; p ~priority:200 3 (at 10.5) 0.; p ~priority:200 4 0. 1.;
          p ~priority:150 5 (at 10.5 +. (at 11.2 *. 0.99)) 0.;
        ])
  in
  let z = Labels.isolate ps in
  let ok = z.(0) = 7. && z.(1) = 9. && z.(2) = 10.5 && z.(3) = 12. && z.(4) > 11.2 && z.(4) <= 11.25 in
  check "isolation: floor when alone, from the zoom of separation near a place shown, latest at most" ok
    (String.concat " " (Array.to_list (Array.map string_of_float z)));
  (* A neighbour of higher priority shown only from zoom 11 does not hold back a place
     separated from it by zoom 10. *)
  let late = Labels.isolate [| p ~priority:500 ~floor:11. ~latest:11. 1 0. 0.; p 2 (at 10.) 0. |] in
  check "isolation: a neighbour shown later does not count" (late.(1) = 9.) (string_of_float late.(1));
  (* A neighbour gone (max_zoom 10) holds a place back until then only. *)
  let gone = Labels.isolate [| p ~priority:500 ~floor:7. ~latest:7. ~until:10. 1 0. 0.; p 2 (at 11.) 0. |] in
  check "isolation: a neighbour hidden from its max_zoom holds back until then" (gone.(1) = 10.) (string_of_float gone.(1));
  (* Independent of the order of the input. *)
  let rnd = Random.State.make [| 3 |] in
  let many =
    Array.init 300 (fun i ->
        p ~priority:(Random.State.int rnd 5) ~floor:9. ~latest:12. i (Random.State.float rnd 50_000.) (Random.State.float rnd 50_000.))
  in
  let base = Labels.isolate many in
  let ok = ref true in
  for _ = 1 to 10 do
    let perm = Array.init 300 Fun.id in
    Array.sort (fun _ _ -> Random.State.int rnd 3 - 1) perm;
    let shuffled = Array.map (fun i -> many.(i)) perm in
    let z = Labels.isolate shuffled in
    Array.iteri (fun k i -> if z.(k) <> base.(i) then ok := false) perm
  done;
  check "isolation: independent of the order of the places" !ok ""


(* ---- The placement chain (hysteresis) ---- *)

let test_chain () =
  let rnd = Random.State.make [| 11 |] in
  let n = 600 in
  (* Candidates over 2 km (frame metres), zoom ranges from 13 to 17. *)
  let cands = random_cands rnd n in
  let zooms =
    Array.init n (fun _ ->
        let lo = 13. +. (0.05 *. float (Random.State.int rnd 60)) in
        (lo, if Random.State.int rnd 10 = 0 then lo +. 1.5 else infinity))
  in
  let base = 13. and top = 16 in
  let all c = Option.get (P.advance c top ~continue:(fun () -> true)) in
  let reference = P.chain ~base cands zooms in
  ignore (all reference : P.placed array);
  let steps c = List.init (top + 1) (fun k -> signature cands (Option.get (P.advance c k ~continue:(fun () -> false)))) in
  let ref_steps = steps reference in
  (* The work cut anywhere: [continue] false every [m] calls. *)
  let cut m =
    let c = P.chain ~base cands zooms and calls = ref 0 and stops = ref 0 in
    let rec loop () =
      match
        P.advance c top ~continue:(fun () ->
            incr calls;
            if !calls mod m = 0 then (incr stops; false) else true)
      with
      | Some _ -> ()
      | None -> loop ()
    in
    loop ();
    (steps c, !stops)
  in
  List.iter
    (fun m ->
      let s, stops = cut m in
      check (Printf.sprintf "chain: cut every %d checks (%d cuts), same steps" m stops) (s = ref_steps) "")
    [ 1; 2; 7; 50 ];
  (* Past its deadline, a call finishes at most one step (the slices stay short). *)
  let c = P.chain ~base cands zooms and calls = ref 0 and bounded = ref true in
  let rec loop () =
    let before = P.computed c in
    incr calls;
    match P.advance c top ~continue:(fun () -> false) with
    | Some _ -> ()
    | None ->
        if P.computed c > before + 1 then bounded := false;
        loop ()
  in
  loop ();
  check
    (Printf.sprintf "chain: past the deadline, at most one step per call (%d calls for %d steps)" !calls (top + 1))
    (!bounded && !calls > top) "";
  (* Order of the candidates: a shuffled array gives the same labels at every step. *)
  let ok = ref true in
  for _ = 1 to 5 do
    let perm = shuffle rnd (Array.init n Fun.id) in
    let c = P.chain ~base (Array.map (fun i -> cands.(i)) perm) (Array.map (fun i -> zooms.(i)) perm) in
    ignore (all c : P.placed array);
    for k = 0 to top do
      let s =
        Array.to_list (Option.get (P.advance c k ~continue:(fun () -> false)))
        |> List.map (fun (p : P.placed) -> { p with cand = perm.(p.cand) })
        |> Array.of_list |> signature cands
      in
      if s <> List.nth ref_steps k then ok := false
    done
  done;
  check "chain: independent of the order of the candidates (5 shuffles, 17 steps)" !ok "";
  (* The zooms visited: asking step 9 first, then 3, then 16, gives the same steps. *)
  let c = P.chain ~base cands zooms in
  let visit k = signature cands (Option.get (P.advance c k ~continue:(fun () -> true))) in
  check "chain: independent of the zooms visited before" (visit 9 = List.nth ref_steps 9 && visit 3 = List.nth ref_steps 3 && visit 16 = List.nth ref_steps 16) "";
  (* Hysteresis: a point label placed at step k and eligible at k + 1 stays. *)
  let kept = ref true and grew = ref 0 in
  for k = 0 to top - 1 do
    let ids p = Array.to_list p |> List.map (fun (q : P.placed) -> q.cand) in
    let a = ids (Option.get (P.advance reference k ~continue:(fun () -> false)))
    and b = ids (Option.get (P.advance reference (k + 1) ~continue:(fun () -> false))) in
    if List.length b > List.length a then incr grew;
    List.iter
      (fun i ->
        let _, hi = zooms.(i) in
        if (not cands.(i).P.line) && hi > P.step_zoom ~base (k + 1) && not (List.mem i b) then kept := false)
      a
  done;
  check (Printf.sprintf "chain: point labels never removed by zooming in (%d of %d steps add labels)" !grew top) !kept "";
  (* Line labels: once per candidate when it does not repeat, and most of those kept
     from a step to the next stay where they were (same arc length). *)
  let once = ref true and kept_lines = ref 0 and moved_lines = ref 0 in
  for k = 0 to top do
    let p = Option.get (P.advance reference k ~continue:(fun () -> false)) in
    let seen = Hashtbl.create 64 in
    Array.iter
      (fun (q : P.placed) ->
        let c = cands.(q.cand) in
        if c.P.line && c.repeat <= 0. && Hashtbl.mem seen q.cand then once := false;
        Hashtbl.replace seen q.cand ())
      p;
    if k > 0 then begin
      let prev = Option.get (P.advance reference (k - 1) ~continue:(fun () -> false)) in
      Array.iter
        (fun (q : P.placed) ->
          if cands.(q.cand).P.line then
            if Array.exists (fun (o : P.placed) -> o.cand = q.cand && Float.abs (o.s -. q.s) < 1e-6) p then incr kept_lines
            else if Array.exists (fun (o : P.placed) -> o.cand = q.cand) p then incr moved_lines)
        prev
    end
  done;
  check
    (Printf.sprintf "chain: line labels kept in place from step to step (%d kept, %d moved)" !kept_lines !moved_lines)
    (!kept_lines > 10 * !moved_lines) "";
  let lone = cand ~id:9000 ~line:true ~width:40. ~text:"lone" [ 0.; 400.; 800. ] [ 0.; 0.; 0. ] in
  let lc = P.chain ~base:13. [| lone |] [| (13., infinity) |] in
  let all_once = ref true in
  for k = 0 to 12 do
    if Array.length (Option.get (P.advance lc k ~continue:(fun () -> true))) > 1 then all_once := false
  done;
  check "chain: a line label without repeat placed once at every step" (!once && !all_once) "";
  (* Step 0 is the plain placement of what is eligible at the base zoom. *)
  let elig = List.filter (fun i -> fst zooms.(i) < base +. P.step && snd zooms.(i) > base) (List.init n Fun.id) in
  let sub = Array.of_list (List.map (fun i -> cands.(i)) elig) in
  let p0 = P.place ~ppu:(Mercator.pixels_per_unit ~zoom:base) sub in
  let s0 =
    Array.to_list p0 |> List.map (fun (p : P.placed) -> { p with cand = List.nth elig p.cand; boxes = [] }) |> Array.of_list
    |> signature cands
  in
  check "chain: step 0 is the placement at the base zoom" (s0 = List.hd ref_steps) "";
  check "chain: level" (P.level ~base 13. = 0 && P.level ~base 12.5 = 0 && P.level ~base 13.74 = 2 && P.level ~base 13.75 = 3) ""

let () =
  test_placement ();
  test_chain ();
  test_format ();
  test_style ();
  test_isolation ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
