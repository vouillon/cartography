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

let cand ?(priority = 0) ?(osm_type = 0) ?(piece = 0) ?(cls = 0) ?(line = false)
    ?(width = 60.) ?(height = 16.) ?(padding = 2.) ?(repeat = 0.)
    ?(max_angle = 45.) ?(icon = 0.) ?(offset = 0.) ?(shield = false) ~id
    ?(text = "t" ^ string_of_int id) xs ys =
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
    icon;
    offset;
    shield;
    corners = [||];
    note = "";
    xs = Array.of_list xs;
    ys = Array.of_list ys;
  }

let overlap (a0, b0, a1, b1) (x0, y0, x1, y1) =
  a0 < x1 && x0 < a1 && b0 < y1 && y0 < b1

let no_overlaps (placed : P.placed array) =
  let ok = ref true in
  Array.iteri
    (fun i (p : P.placed) ->
      Array.iteri
        (fun j (q : P.placed) ->
          if i < j then
            List.iter
              (fun a ->
                List.iter (fun b -> if overlap a b then ok := false) q.boxes)
              p.boxes)
        placed)
    placed;
  !ok

(* The placement as a set: (osm type, id, piece, rounded position). *)
let signature cands (placed : P.placed array) =
  Array.to_list placed
  |> List.map (fun (p : P.placed) ->
      let c = cands.(p.cand) in
      ( c.P.osm_type,
        c.id,
        c.piece,
        Float.round (p.x *. 1000.),
        Float.round (p.y *. 1000.),
        p.reversed ))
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
      let x = Random.State.float rnd 2000.
      and y = Random.State.float rnd 2000. in
      let priority = Random.State.int rnd 5 in
      if line then (
        let k = 2 + Random.State.int rnd 5 in
        let xs = ref [ x ] and ys = ref [ y ] in
        for _ = 2 to k do
          xs := (List.hd !xs +. Random.State.float rnd 300.) :: !xs;
          ys := (List.hd !ys +. Random.State.float rnd 200. -. 100.) :: !ys
        done;
        cand ~priority ~osm_type:1 ~id:i ~cls:1 ~line:true ~repeat:250.
          ~width:(40. +. Random.State.float rnd 80.)
          ~text:(Printf.sprintf "road %d" (i mod 7))
          (List.rev !xs) (List.rev !ys))
      else
        cand ~priority ~id:i
          ~width:(20. +. Random.State.float rnd 80.)
          [ x ] [ y ])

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
  check
    (Printf.sprintf
       "placement independent of candidate order (400 candidates, %d placed, \
        20 shuffles)"
       (List.length base))
    !same "";
  check "placed boxes never overlap" (no_overlaps (P.place ~ppu cands)) "";
  check "some point and some line labels placed"
    (let p = P.place ~ppu cands in
     Array.exists (fun (q : P.placed) -> cands.(q.cand).line) p
     && Array.exists (fun (q : P.placed) -> not cands.(q.cand).line) p)
    "";
  (* Priority: of two colliding labels, the higher priority wins; equal priorities: the
     lower id. *)
  let a = cand ~id:2 ~priority:5 [ 0. ] [ 0. ]
  and b = cand ~id:1 ~priority:3 [ 10. ] [ 0. ] in
  let p = P.place ~ppu [| b; a |] in
  check "higher priority wins a collision"
    (Array.length p = 1 && p.(0).cand = 1)
    "";
  let a = cand ~id:2 [ 0. ] [ 0. ] and b = cand ~id:1 [ 10. ] [ 0. ] in
  let p = P.place ~ppu [| a; b |] in
  check "equal priority: lower id wins"
    (Array.length p = 1 && p.(0).cand = 1)
    "";
  let a = cand ~id:2 [ 0. ] [ 0. ] and b = cand ~id:1 [ 100. ] [ 0. ] in
  check "distant labels both placed"
    (Array.length (P.place ~ppu [| a; b |]) = 2)
    "";
  (* Zoom: collisions are in pixels, so labels that collide at one zoom do not at a higher. *)
  let a = cand ~id:1 [ 0. ] [ 0. ] and b = cand ~id:2 [ 40. ] [ 0. ] in
  check "colliding at ppu 1, apart at ppu 4"
    (Array.length (P.place ~ppu:1. [| a; b |]) = 1
    && Array.length (P.place ~ppu:4. [| a; b |]) = 2)
    "";
  (* Lines: upright, along the path. *)
  let right = cand ~id:1 ~line:true [ 0.; 200. ] [ 0.; 0. ] in
  let left = cand ~id:2 ~line:true [ 200.; 0. ] [ 50.; 50. ] in
  let p = P.place ~ppu [| right; left |] in
  check "line running rightwards: not reversed; leftwards: reversed"
    (Array.length p = 2
    && List.for_all
         (fun (q : P.placed) -> q.reversed = (q.cand = 1))
         (Array.to_list p))
    "";
  check "line label centred on its path"
    (Array.exists
       (fun (q : P.placed) ->
         q.cand = 0 && Float.abs (q.x -. 100.) < 1e-6 && Float.abs q.y < 1e-6)
       p)
    "";
  (* Ribbon: from left to right across the text, on the path. *)
  let q = Array.find_opt (fun (q : P.placed) -> q.cand = 1) p |> Option.get in
  let r = P.ribbon ~ppu left q ~step:5. in
  check "ribbon of a reversed label reads left to right, on the path"
    (Array.length r > 2
    && r.(0).px < r.(Array.length r - 1).px
    && Array.for_all
         (fun (s : P.strip) -> Float.abs (s.py -. 50.) < 1e-6 && s.ny > 0.99)
         r
    && r.(0).u = 0.
    && r.(Array.length r - 1).u = 1.)
    "";
  (* Too short, too bent. *)
  let short = cand ~id:1 ~line:true ~width:100. [ 0.; 80. ] [ 0.; 0. ] in
  check "line shorter than its text: skipped"
    (P.place ~ppu [| short |] = [||])
    "";
  let zigzag =
    cand ~id:1 ~line:true ~width:100.
      (List.init 21 (fun i -> float (i * 10)))
      (List.init 21 (fun i -> if i mod 2 = 0 then 0. else 10.))
  in
  check "zigzag path (90 degree turns every 10 px): skipped"
    (P.place ~ppu [| zigzag |] = [||])
    "";
  let gentle =
    cand ~id:1 ~line:true ~width:100. ~height:16.
      (List.init 21 (fun i -> 300. *. Float.cos (float i *. 0.05)))
      (List.init 21 (fun i -> 300. *. Float.sin (float i *. 0.05)))
  in
  check "gentle curve (3 degrees per 15 px): placed"
    (Array.length (P.place ~ppu [| gentle |]) = 1)
    "";
  (* Repeat: along a long road, every [repeat] pixels; same texts kept apart. *)
  let long =
    cand ~id:1 ~line:true ~width:80. ~repeat:300. [ 0.; 2000. ] [ 0.; 0. ]
  in
  let p = P.place ~ppu [| long |] in
  let xs =
    Array.map (fun (q : P.placed) -> q.x) p
    |> Array.to_list |> List.sort compare
  in
  check
    (Printf.sprintf "long road: label repeated (%d times, 300 px apart)"
       (List.length xs))
    (List.length xs >= 5
    && List.for_all2
         (fun a b -> Float.abs (b -. a -. 300.) < 1e-6)
         (List.rev (List.tl (List.rev xs)))
         (List.tl xs))
    "";
  let twin =
    cand ~id:2 ~line:true ~width:80. ~repeat:300. ~text:"t1" [ 0.; 2000. ]
      [ 40.; 40. ]
  in
  let p = P.place ~ppu [| long; twin |] in
  check "a parallel road of the same name: no copy within the repeat distance"
    (Array.for_all (fun (q : P.placed) -> q.cand = 0) p)
    "";
  let twin_other_cls = { twin with cls = 7 } in
  let p = P.place ~ppu [| long; twin_other_cls |] in
  check
    "a parallel road of another class and the same name: no copy within the \
     repeat distance"
    (Array.for_all (fun (q : P.placed) -> q.cand = 0) p)
    "";
  let pt_same_name =
    cand ~id:3 ~cls:5 ~width:40. ~repeat:300. ~text:"t1" [ 1000. ] [ 40. ]
  in
  let p = P.place ~ppu [| long; pt_same_name |] in
  check "a point label with the same name as a road: not deduplicated by road"
    (Array.exists (fun (q : P.placed) -> q.cand = 1) p)
    "";
  let other = { twin with text = "other" } in
  let p = P.place ~ppu [| long; other |] in
  check "a parallel road of another name 40 px away: placed too"
    (Array.exists (fun (q : P.placed) -> q.cand = 1) p)
    "";
  (* Path turns. *)
  let turns = P.path_turns [| 0.; 10.; 10. |] [| 0.; 0.; 10. |] in
  check "path_turns: a right angle"
    (match turns with
    | [ (10., a) ] -> Float.abs (a -. 90.) < 1e-9
    | _ -> false)
    "";
  (* Degenerate candidates are skipped, not fatal. *)
  let bad =
    [|
      cand ~id:1 [] [];
      cand ~id:2 ~width:0. [ 0. ] [ 0. ];
      cand ~id:3 ~line:true [ 0. ] [ 0. ];
      cand ~id:4 ~line:true [ 0.; 0. ] [ 0.; 0. ];
    |]
  in
  check "degenerate candidates: no crash"
    (Array.length (P.place ~ppu bad) <= 1)
    ""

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
    uppercase = false;
    tracking_px = 0.;
    wrap_chars = 0;
    offset_px = 0.;
    shield = None;
  }

let chunk () : Map_labels.t =
  let texts =
    [ "Luxembourg"; "Москва"; "القاهرة"; "東京"; "Øresund"; "Ελλάδα" ]
  in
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
  let points =
    Bigarray.Array1.init Bigarray.float32 Bigarray.c_layout 24 (fun k ->
        float k *. 0.5)
  in
  {
    tier = 2;
    origin_x = 1000.;
    origin_y = -2000.;
    box = { min_x = 1000.; min_y = -2000.; max_x = 1006.; max_y = -1994. };
    labels;
    points;
  }

let read_string s = Map_labels.read (Container.source_of_string s)

let raises f =
  match f () with _ -> false | exception Container.Format_error _ -> true

let test_format () =
  let c = chunk () in
  let s = Bytes.to_string (Map_labels.to_bytes c) in
  let r = read_string s in
  check
    "label chunk round trip (Latin, Cyrillic, Arabic, CJK, Greek; zooms; ids \
     above 2^31)"
    (r.labels = c.labels && r.tier = c.tier && r.origin_x = c.origin_x
   && r.box = c.box && r.points = c.points)
    "";
  check "label chunk to_bytes deterministic"
    (Bytes.to_string (Map_labels.to_bytes r) = s)
    "";
  check "style floats round trip"
    (Map_labels.style_of_floats ~name:"x"
       (Array.get (Map_labels.style_floats style))
    = style)
    "";
  let bad name t =
    check
      ("label chunk rejected: " ^ name)
      (raises (fun () -> read_string (Bytes.to_string (Map_labels.to_bytes t))))
      ""
  in
  let set i f =
    {
      c with
      labels = Array.mapi (fun j l -> if i = j then f l else l) c.labels;
    }
  in
  bad "empty text" (set 0 (fun l -> { l with text = "" }));
  bad "invalid UTF-8" (set 1 (fun l -> { l with text = "\xff\xfe" }));
  bad "truncated UTF-8 sequence"
    (set 1 (fun l -> { l with text = String.sub "Москва" 0 3 }));
  bad "points out of range"
    (set 2 (fun l -> { l with point_first = 11; point_count = 2 }));
  bad "no point" (set 2 (fun l -> { l with point_count = 0 }));
  bad "zooms out of order"
    (set 2 (fun l -> { l with min_zoom = 5.; max_zoom = 4. }));
  bad "negative class" (set 2 (fun l -> { l with cls = -1 }));
  bad "non-finite point"
    {
      c with
      points =
        Bigarray.Array1.init Bigarray.float32 Bigarray.c_layout 24 (fun k ->
            if k = 5 then nan else 0.);
    };
  check "class beyond the manifest's: rejected with ~classes"
    (raises (fun () -> Map_labels.check ~classes:1 c))
    "";
  check "classes within the manifest's: accepted"
    (not (raises (fun () -> Map_labels.check ~classes:2 c)))
    "";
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
  check
    (Printf.sprintf "every truncation (%d) rejected with Format_error"
       (String.length s))
    !trunc_ok "";
  let rnd = Random.State.make [| 3 |] in
  let crashes = ref 0 in
  for _ = 1 to 2000 do
    let b = Bytes.of_string s in
    for _ = 1 to 1 + Random.State.int rnd 4 do
      Bytes.set b
        (Random.State.int rnd (Bytes.length b))
        (Char.chr (Random.State.int rnd 256))
    done;
    match read_string (Bytes.to_string b) with
    | t ->
        if
          not
            (Array.for_all
               (fun (l : Map_labels.label) ->
                 String.is_valid_utf_8 l.text && l.text <> "")
               t.labels)
        then incr crashes
    | exception Container.Format_error _ -> ()
    | exception e ->
        incr crashes;
        Printf.printf "     %s\n" (Printexc.to_string e)
  done;
  check "2000 corrupted chunks: valid or Format_error" (!crashes = 0)
    (string_of_int !crashes);
  check "wrong magic rejected"
    (raises (fun () ->
         read_string ("OSMCHUNK" ^ String.sub s 8 (String.length s - 8))))
    ""

(* ---- Format 2 ---- *)

(* A body of format 2 written field by field, whatever the values (Map_labels.body_v2
   refuses invalid ones): for malformed bodies. *)
let raw_body ?(tier = 2) ?(quantum = 1.) ?(ox = 0) ?(oy = 0) ?n ~cls ~prio ~minz
    ~maxz ~tlen ~pc ~tp ~ids ~anchors ~deltas text =
  let b = Buffer.create 256 in
  let u = Map_format.Bp32.put_uleb_int b in
  Buffer.add_char b (Char.chr tier);
  let f = Bytes.create 8 in
  Bytes.set_int64_le f 0 (Int64.bits_of_float quantum);
  Buffer.add_bytes b f;
  u (Map_labels.zigzag ox);
  u (Map_labels.zigzag oy);
  u (Option.value n ~default:(List.length cls));
  List.iter (fun c -> Buffer.add_char b (Char.chr c)) cls;
  List.iter (List.iter u) [ prio; minz; maxz; tlen; pc; tp ];
  List.iter (fun v -> Map_format.Bp32.put_uleb128 b v) ids;
  List.iter
    (fun v ->
      let s =
        Map_format.Rice32.encode (Array.of_list (List.map Map_labels.zigzag v))
      in
      u (String.length s);
      Buffer.add_string b s)
    [ anchors; deltas ];
  Buffer.add_string b text;
  Buffer.contents b

let inflate = Osm_render.Deflate.inflate_raw

let test_format_v2 () =
  let c = chunk () in
  let q = 0.1 in
  (* Grid points: negative, large (near 2^28) and jumping by up to 2^29 - 2. *)
  let lim = (1 lsl 28) - 1 in
  let gx = [| 0; -5; 12; lim; -lim; 7; 3; -1; 100; 200; 1 lsl 20; -(1 lsl 20) |]
  and gy = [| 1; 2; -3; -lim; lim; 0; 0; 9; -100; 50; 3; 4 |] in
  (* Points one after the other (1 or 3 per label), the last id 2^53. *)
  let next = ref 0 in
  let labels =
    Array.map
      (fun (l : Map_labels.label) ->
        let n = if l.piece mod 2 = 0 then 1 else 3 in
        let l =
          {
            l with
            id = (if l.piece = 5 then 0x1p53 else l.id);
            point_first = !next;
            point_count = n;
          }
        in
        next := !next + n;
        l)
      c.labels
  in
  let body = Map_labels.body_v2 ~tier:3 ~quantum:q labels ~xs:gx ~ys:gy in
  let r = Map_labels.read_body_v2 body in
  let ox =
    (Array.fold_left min max_int gx + Array.fold_left max min_int gx) asr 1
  and oy =
    (Array.fold_left min max_int gy + Array.fold_left max min_int gy) asr 1
  in
  let pts_ok = ref true in
  Array.iteri
    (fun i x ->
      let f v = Int32.float_of_bits (Int32.bits_of_float v) in
      if
        r.points.{2 * i} <> f (float (x - ox) *. q)
        || r.points.{(2 * i) + 1} <> f (float (gy.(i) - oy) *. q)
      then pts_ok := false)
    gx;
  check
    "label chunk v2: body round trip (fields, texts, ids up to 2^53; grid \
     points to +-2^28, deltas to 2^29)"
    (r.labels = labels && r.tier = 3
    && r.origin_x = float ox *. q
    && r.origin_y = float oy *. q
    && !pts_ok)
    "";
  check "label chunk v2: body deterministic (its labels read, written again)"
    (Map_labels.body_v2 ~tier:3 ~quantum:q r.labels ~xs:gx ~ys:gy = body)
    "";
  let box_ok =
    let b = r.box in
    let ok = ref true in
    for i = 0 to 11 do
      let x = r.origin_x +. r.points.{2 * i}
      and y = r.origin_y +. r.points.{(2 * i) + 1} in
      if x < b.min_x || x > b.max_x || y < b.min_y || y > b.max_y then
        ok := false
    done;
    !ok && b.min_x = r.origin_x +. r.points.{2 * 4}
  in
  check "label chunk v2: box of the points as read" box_ok "";
  (* With 31-bit ints (wasm_of_ocaml): the same values. *)
  let saved = !Map_format.Rice32.For_testing.int_bits in
  Map_format.Rice32.For_testing.int_bits := 31;
  let r31 = Map_labels.read_body_v2 body in
  Map_format.Rice32.For_testing.int_bits := saved;
  check "label chunk v2: read with 31-bit Rice values" (r31.labels = r.labels)
    "";
  let refused f =
    match f () with _ -> false | exception Invalid_argument _ -> true
  in
  check
    "label chunk v2: writer refuses a coordinate of 2^28, a negative id, \
     points out of order"
    (refused (fun () ->
         Map_labels.body_v2 ~tier:3 ~quantum:q labels
           ~xs:(Array.map (fun v -> if v = lim then lim + 1 else v) gx)
           ~ys:gy)
    && refused (fun () ->
        Map_labels.body_v2 ~tier:3 ~quantum:q
          (Array.map (fun (l : Map_labels.label) -> { l with id = -1. }) labels)
          ~xs:gx ~ys:gy)
    && refused (fun () ->
        Map_labels.body_v2 ~tier:3 ~quantum:q
          (Array.map
             (fun (l : Map_labels.label) -> { l with point_first = 0 })
             labels)
          ~xs:gx ~ys:gy))
    "";
  (* Points of interest: an empty text only for a class with an icon. *)
  let icons = [| -1; 0 |] in
  let empty =
    Array.map
      (fun (l : Map_labels.label) ->
        if l.cls = 1 then { l with text = "" } else l)
      labels
  in
  let eb = Map_labels.body_v2 ~icons ~tier:3 ~quantum:q empty ~xs:gx ~ys:gy in
  let er = Map_labels.read_body_v2 ~icons eb in
  check
    "label chunk v2: empty texts of a class with an icon written and read back"
    (er.labels = empty
    && raises (fun () -> Map_labels.read_body_v2 eb)
    && raises (fun () -> Map_labels.read_body_v2 ~icons:[| 0; -1 |] eb)
    && refused (fun () ->
        Map_labels.body_v2 ~tier:3 ~quantum:q empty ~xs:gx ~ys:gy)
    && raises (fun () -> Map_labels.check ~icons:[| -1 |] er))
    "";
  (* Stored: the header, then the body deflated. *)
  let stored =
    Map_labels.stored_v2 ~body
      ~deflated:(Osm_render.Deflate.deflate_raw ~level:6 body)
  in
  let src s = Container.source_of_string s in
  check
    "label chunk v2: stored round trip (deflate, inflate), read_any of both \
     versions"
    (Map_labels.stored_version (src stored) = 2
    && (Map_labels.read_v2 ~inflate (src stored)).labels = labels
    && (Map_labels.read_any ~inflate (src stored)).labels = labels
    && (Map_labels.read_any (src (Bytes.to_string (Map_labels.to_bytes c))))
         .labels = c.labels)
    "";
  check "label chunk v2: read_any without inflate refused"
    (raises (fun () -> Map_labels.read_any (src stored)))
    "";
  (* Malformed bodies. *)
  let one ?tier ?quantum ?ox ?oy ?n ?(cls = [ 0 ]) ?(prio = [ 5 ])
      ?(minz = [ 100 ]) ?(maxz = [ 10000 ]) ?(tlen = [ 1 ]) ?(pc = [ 2 ])
      ?(tp = [ 4 ]) ?(ids = [ 7L ]) ?(anchors = [ 1; 2 ]) ?(deltas = [ 3; -4 ])
      ?(text = "A") () =
    raw_body ?tier ?quantum ?ox ?oy ?n ~cls ~prio ~minz ~maxz ~tlen ~pc ~tp ~ids
      ~anchors ~deltas text
  in
  check "label chunk v2: a hand-written body reads"
    (match Map_labels.read_body_v2 (one ()) with
    | t ->
        Array.length t.labels = 1
        && t.labels.(0).piece = 1
        && t.labels.(0).max_zoom = infinity
        && t.labels.(0).point_count = 2
    | exception _ -> false)
    "";
  let bad name s =
    check
      ("label chunk v2 rejected: " ^ name)
      (raises (fun () -> Map_labels.read_body_v2 s))
      ""
  in
  bad "quantum 0" (one ~quantum:0. ());
  bad "quantum NaN" (one ~quantum:nan ());
  bad "negative quantum" (one ~quantum:(-1.) ());
  bad "origin beyond 2^28" (one ~ox:(1 lsl 28) ());
  bad "a point beyond 2^28" (one ~ox:((1 lsl 28) - 1) ~anchors:[ 1; 0 ] ());
  bad "more labels than the bytes hold" (one ~n:1000 ());
  bad "zero labels with bytes left" (one ~n:0 ());
  bad "min zoom code 10000" (one ~minz:[ 10000 ] ());
  bad "max zoom code over 10000" (one ~maxz:[ 10001 ] ());
  bad "zooms out of order" (one ~minz:[ 500 ] ~maxz:[ 400 ] ());
  bad "OSM type 3" (one ~tp:[ 3 ] ());
  bad "empty text" (one ~tlen:[ 0 ] ~text:"" ());
  bad "text longer than the body" (one ~tlen:[ 2 ] ());
  bad "a byte after the texts" (one ~text:"AB" ());
  bad "invalid UTF-8" (one ~text:"\xff" ());
  bad "no point" (one ~pc:[ 0 ] ~deltas:[] ());
  bad "more points than the deltas" (one ~pc:[ 3 ] ());
  bad "fewer points than the deltas" (one ~pc:[ 1 ] ());
  bad "id of 2^53 + 1" (one ~ids:[ Int64.add 0x20000000000000L 1L ] ());
  bad "id over 2^63" (one ~ids:[ -1L ] ());
  bad "a point count beyond the bytes" (one ~pc:[ 1 lsl 40 ] ());
  (* Every truncation and 2000 corruptions of a body: an error, never a crash. *)
  let total f s =
    match f s with
    | _ -> true
    | exception Container.Format_error _ -> true
    | exception e ->
        Printf.printf "     %s\n" (Printexc.to_string e);
        false
  in
  let trunc_ok = ref true in
  for k = 0 to String.length body - 1 do
    if not (raises (fun () -> Map_labels.read_body_v2 (String.sub body 0 k)))
    then trunc_ok := false
  done;
  check
    (Printf.sprintf
       "label chunk v2: every truncation of the body (%d) rejected with \
        Format_error"
       (String.length body))
    !trunc_ok "";
  let rnd = Random.State.make [| 7 |] in
  let corrupt s =
    let b = Bytes.of_string s in
    for _ = 1 to 1 + Random.State.int rnd 4 do
      Bytes.set b
        (Random.State.int rnd (Bytes.length b))
        (Char.chr (Random.State.int rnd 256))
    done;
    Bytes.to_string b
  in
  let ok = ref 0 in
  for _ = 1 to 2000 do
    if total Map_labels.read_body_v2 (corrupt body) then incr ok
  done;
  check "label chunk v2: 2000 corrupted bodies: valid or Format_error"
    (!ok = 2000)
    (string_of_int (2000 - !ok));
  (* The stored chunk: header, length and deflate stream. *)
  let read s = Map_labels.read_v2 ~inflate (src s) in
  let trunc_ok = ref true in
  for k = 0 to String.length stored - 1 do
    if not (raises (fun () -> read (String.sub stored 0 k))) then
      trunc_ok := false
  done;
  check
    (Printf.sprintf
       "label chunk v2: every truncation of the stored chunk (%d) rejected"
       (String.length stored))
    !trunc_ok "";
  let with_length n =
    let b = Buffer.create 16 in
    Map_format.Bp32.put_uleb_int b n;
    let pos = ref 12 in
    ignore (Map_format.Bp32.get_uleb_int stored ~pos);
    String.sub stored 0 12 ^ Buffer.contents b
    ^ String.sub stored !pos (String.length stored - !pos)
  in
  let z =
    String.length stored - 12
    - String.length
        (let b = Buffer.create 4 in
         Map_format.Bp32.put_uleb_int b (String.length body);
         Buffer.contents b)
  in
  check
    "label chunk v2 rejected: inflated length one more, one less, over 1032 \
     times the stream"
    (raises (fun () -> read (with_length (String.length body + 1)))
    && raises (fun () -> read (with_length (String.length body - 1)))
    && raises (fun () ->
        Map_labels.deflated_v2 (src (with_length ((1032 * z) + 1))))
    && not
         (raises (fun () ->
              Map_labels.deflated_v2 (src (with_length (1032 * z))))))
    "";
  check "label chunk v2 rejected: a byte after the deflate stream"
    (raises (fun () -> read (stored ^ "\000")))
    "";
  check "label chunk v2 rejected: version 3, magic"
    (raises (fun () ->
         read
           (String.sub stored 0 8 ^ "\003"
           ^ String.sub stored 9 (String.length stored - 9)))
    && raises (fun () ->
        read ("OSMCHUNK" ^ String.sub stored 8 (String.length stored - 8))))
    "";
  let ok = ref 0 in
  for _ = 1 to 2000 do
    if total read (corrupt stored) then incr ok
  done;
  check "label chunk v2: 2000 corrupted stored chunks: valid or Format_error"
    (!ok = 2000)
    (string_of_int (2000 - !ok))

(* ---- Label classes and texts ---- *)

let test_style () =
  let open Osm_render in
  let major = Label_style.index "road_major"
  and city = Label_style.index "city" in
  let text cls tags = Label_style.text ~cls tags in
  check "motorway: ref first"
    (text major
       [
         ("highway", "motorway"); ("ref", "A 1"); ("name", "Autoroute du Soleil");
       ]
    = Some "A 1")
    "";
  check "motorway with several refs: the first"
    (text major [ ("highway", "motorway"); ("ref", "A 6;E 15") ] = Some "A 6")
    "";
  check "trunk: name first, else ref"
    (text major
       [ ("highway", "trunk"); ("ref", "N 7"); ("name", "Route Nationale") ]
     = Some "Route Nationale"
    && text major [ ("highway", "trunk"); ("ref", "N 7") ] = Some "N 7")
    "";
  check "name trimmed; blank or invalid UTF-8: none"
    (text city [ ("name", "  Paris ") ] = Some "Paris"
    && text city [ ("name", "   ") ] = None
    && text city [ ("name", "\xc3") ] = None
    && text city [] = None)
    "";
  check "name used as is (no name:xx)"
    (text city [ ("name", "Lëtzebuerg"); ("name:fr", "Luxembourg") ]
    = Some "Lëtzebuerg")
    "";
  check "place classes"
    (Label_style.place_class [ ("place", "city") ] = Some city
    && Label_style.place_class [ ("place", "quarter") ]
       = Some (Label_style.index "suburb")
    && Label_style.place_class [ ("place", "region") ] = None
    && Label_style.place_class
         [ ("natural", "mountain_range"); ("place", "region") ]
       = Some (Label_style.index "mountain_range")
    && Label_style.place_class [ ("place", "farm") ]
       = Some (Label_style.index "hamlet"))
    "";
  let road = Label_style.line_label_class in
  check "roads in tunnels: the label class of the road outside a tunnel"
    (road [ ("highway", "primary"); ("tunnel", "yes") ]
     = Some (Label_style.index "road_primary")
    && road [ ("highway", "secondary"); ("tunnel", "building_passage") ]
       = Some (Label_style.index "road_secondary")
    && road [ ("highway", "motorway"); ("tunnel", "yes") ] = Some major
    && road [ ("highway", "residential"); ("tunnel", "yes") ]
       = Some (Label_style.index "road_minor")
    && road [ ("highway", "primary") ] = Some (Label_style.index "road_primary")
    && road [ ("waterway", "river") ] = Some (Label_style.index "river")
    && road [ ("tunnel", "yes"); ("waterway", "canal") ]
       = Some (Label_style.index "stream")
    && road [ ("man_made", "tunnel"); ("tunnel", "yes"); ("waterway", "canal") ]
       = None)
    "";
  let p pop = Label_style.place_priority ~cls:city [ ("population", pop) ] in
  check "larger population, higher priority; capitals higher"
    (p "100000" > p "1000"
    && p "x" = p "0"
    && Label_style.place_priority ~cls:city [ ("capital", "yes") ] > p "0"
    && Label_style.place_priority ~cls:city [ ("population", "100000") ]
       > Label_style.place_priority
           ~cls:(Label_style.index "state")
           [ ("population", "12000000") ])
    "";
  check "capital cities from zoom 4"
    (Label_style.place_min_zoom ~cls:city [ ("capital", "yes") ] = 4.
    && Label_style.place_min_zoom ~cls:city []
       = Label_style.classes.(city).min_zoom)
    "";
  List.iter
    (fun (natural, name) ->
      let cls = Style.classify Area [ ("natural", natural) ] in
      check
        ("terrain class and landuse label: " ^ natural)
        (cls >= 0
        && Style.name cls = name
        && Style.has_fill cls
        && Label_style.area_class cls = Some (Label_style.index "landuse"))
        "")
    [ ("bare_rock", "rock"); ("scree", "scree"); ("shingle", "shingle") ];
  let water = Label_style.index "water" in
  check "larger areas from lower zooms"
    (Label_style.area_min_zoom ~cls:water ~area_m2:1e10
    < Label_style.area_min_zoom ~cls:water ~area_m2:1e5)
    "";
  check "styles: one per class, names unique but for the signs of main routes"
    (let s = Label_style.styles () in
     let names =
       Array.to_list (Array.map (fun (s : Map_labels.style) -> s.name) s)
     in
     let twice =
       List.filter
         (fun n -> List.length (List.filter (String.equal n) names) > 1)
         (List.sort_uniq compare names)
     in
     Array.length s = Label_style.count
     && twice = List.sort compare Route_sign.[ cycling_major; hiking_major ]
     && List.length names = List.length (List.sort_uniq compare names) + 2)
    "";
  check "road ref shields: class, first-ref extraction and style"
    (let styles = Label_style.styles () in
     let rm = Label_style.index "ref_motorway"
     and rt = Label_style.index "ref_trunk"
     and rp = Label_style.index "ref_primary"
     and rs = Label_style.index "ref_secondary" in
     Label_style.shield_class [ ("highway", "motorway") ] = Some rm
     && Label_style.shield_class [ ("highway", "trunk"); ("tunnel", "yes") ]
        = Some rt
     && Label_style.shield_class [ ("highway", "primary") ] = Some rp
     && Label_style.shield_class [ ("highway", "secondary") ] = Some rs
     && Label_style.shield_class [ ("highway", "residential") ] = None
     && Label_style.shield_text [ ("ref", "A 6;E 15") ] = Some "A 6"
     && Label_style.shield_text [ ("ref", "Very Long Route Name 1234") ] = None
     && Label_style.shield_text [ ("ref", "  ") ] = None
     && Option.is_some styles.(rm).shield
     && Option.is_some styles.(rs).shield
     && styles.(Label_style.index "country").uppercase
     && styles.(Label_style.index "country").tracking_px > 0.
     && styles.(Label_style.index "village").wrap_chars = 14
     && styles.(Label_style.index "road_path").offset_px > 0.)
    ""

(* Density: isolation zooms of places. *)
let test_isolation () =
  let open Osm_render in
  let p ?(priority = 100) ?(floor = 9.) ?(latest = 12.) ?(until = infinity) id x
      y =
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
          p ~priority:200 2 100_000. 0.;
          p ~priority:200 3 (at 10.5) 0.;
          p ~priority:200 4 0. 1.;
          p ~priority:150 5 (at 10.5 +. (at 11.2 *. 0.99)) 0.;
        ])
  in
  let z = Labels.isolate ps in
  let ok =
    z.(0) = 7.
    && z.(1) = 9.
    && z.(2) = 10.5
    && z.(3) = 12.
    && z.(4) > 11.2
    && z.(4) <= 11.25
  in
  check
    "isolation: floor when alone, from the zoom of separation near a place \
     shown, latest at most"
    ok
    (String.concat " " (Array.to_list (Array.map string_of_float z)));
  (* A neighbour of higher priority shown only from zoom 11 does not hold back a place
     separated from it by zoom 10. *)
  let late =
    Labels.isolate
      [| p ~priority:500 ~floor:11. ~latest:11. 1 0. 0.; p 2 (at 10.) 0. |]
  in
  check "isolation: a neighbour shown later does not count"
    (late.(1) = 9.)
    (string_of_float late.(1));
  (* A neighbour gone (max_zoom 10) holds a place back until then only. *)
  let gone =
    Labels.isolate
      [|
        p ~priority:500 ~floor:7. ~latest:7. ~until:10. 1 0. 0.; p 2 (at 11.) 0.;
      |]
  in
  check "isolation: a neighbour hidden from its max_zoom holds back until then"
    (gone.(1) = 10.)
    (string_of_float gone.(1));
  (* Independent of the order of the input. *)
  let rnd = Random.State.make [| 3 |] in
  let many =
    Array.init 300 (fun i ->
        p ~priority:(Random.State.int rnd 5) ~floor:9. ~latest:12. i
          (Random.State.float rnd 50_000.)
          (Random.State.float rnd 50_000.))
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
  check "isolation: independent of the order of the places" !ok "";
  (* Priority inversion: coarse landforms (low floor, low priority) mixed with many
     fine hamlets (high floor, higher priority) and coarse cities. Verify bit-exact
     agreement with the O(n^2) specification. *)
  let rnd2 = Random.State.make [| 42 |] in
  let mixed =
    Array.init 200 (fun i ->
        if i < 15 then
          p
            ~priority:(800 + Random.State.int rnd2 200)
            ~floor:4. ~latest:7. i
            (Random.State.float rnd2 400_000.)
            (Random.State.float rnd2 400_000.)
        else if i < 180 then
          p
            ~priority:(200 + Random.State.int rnd2 200)
            ~floor:(11. +. Random.State.float rnd2 2.)
            ~latest:15. i
            (Random.State.float rnd2 400_000.)
            (Random.State.float rnd2 400_000.)
        else
          p
            ~priority:(50 + Random.State.int rnd2 50)
            ~floor:5. ~latest:10. i
            (Random.State.float rnd2 400_000.)
            (Random.State.float rnd2 400_000.))
  in
  let oracle a =
    let n = Array.length a in
    let idx = Array.init n Fun.id in
    Array.sort
      (fun i j ->
        let c = Int.compare a.(j).Labels.priority a.(i).priority in
        if c <> 0 then c else Int.compare a.(i).id a.(j).id)
      idx;
    let out = Array.make n 0. in
    let c = Float.log (Labels.isolation_px *. px0) /. Float.log 2. in
    let inv_ln2 = 1. /. Float.log 2. in
    for pos = 0 to n - 1 do
      let i = idx.(pos) in
      let pi = a.(i) in
      let need = ref pi.floor in
      for prev = 0 to pos - 1 do
        let j = idx.(prev) in
        let pj = a.(j) in
        let zj = out.(j) in
        let dx = pi.x -. pj.x and dy = pi.y -. pj.y in
        let d2 = (dx *. dx) +. (dy *. dy) in
        let z_sep =
          if d2 <= 0. then infinity else c -. (0.5 *. Float.log d2 *. inv_ln2)
        in
        let block = Float.min z_sep pj.until in
        if block > zj && block > !need then need := block
      done;
      out.(i) <-
        (if pi.floor >= pi.latest then pi.latest
         else Float.min pi.latest (Float.ceil (!need *. 20.) /. 20.))
    done;
    out
  in
  let got_mix = Labels.isolate mixed and want_mix = oracle mixed in
  let mix_ok =
    Array.for_all2 (fun g w -> Float.abs (g -. w) <= 1e-12) got_mix want_mix
  in
  check "isolation: mixed coarse landforms + fine hamlets matches oracle" mix_ok
    "";
  (* Also verify parallel fine-run batching before a late coarse landform matches
     single-domain execution bit-for-bit (n >= 4096 triggers parallel path). *)
  let big_mixed =
    Array.init 4500 (fun i ->
        if i < 20 then
          p ~priority:(900 + i) ~floor:4. ~latest:7. i
            (Random.State.float rnd2 400_000.)
            (Random.State.float rnd2 400_000.)
        else if i < 4480 then
          p
            ~priority:(200 + Random.State.int rnd2 200)
            ~floor:(11. +. Random.State.float rnd2 2.)
            ~latest:15. i
            (Random.State.float rnd2 400_000.)
            (Random.State.float rnd2 400_000.)
        else
          p
            ~priority:(50 + (i mod 30))
            ~floor:5. ~latest:10. i
            (Random.State.float rnd2 400_000.)
            (Random.State.float rnd2 400_000.))
  in
  let seq_big = Labels.isolate big_mixed in
  let par_big =
    Fun.protect
      ~finally:(fun () -> Engine.Config.set_domains 1)
      (fun () ->
        Engine.Config.set_domains 2;
        Labels.isolate big_mixed)
  in
  check "isolation: parallel fine runs before late coarse landform = sequential"
    (Array.for_all2 Float.equal seq_big par_big)
    ""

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
  let steps c =
    List.init (top + 1) (fun k ->
        signature cands (Option.get (P.advance c k ~continue:(fun () -> false))))
  in
  let ref_steps = steps reference in
  (* The work cut anywhere: [continue] false every [m] calls. *)
  let cut m =
    let c = P.chain ~base cands zooms and calls = ref 0 and stops = ref 0 in
    let rec loop () =
      match
        P.advance c top ~continue:(fun () ->
            incr calls;
            if !calls mod m = 0 then (
              incr stops;
              false)
            else true)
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
      check
        (Printf.sprintf "chain: cut every %d checks (%d cuts), same steps" m
           stops)
        (s = ref_steps) "")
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
    (Printf.sprintf
       "chain: past the deadline, at most one step per call (%d calls for %d \
        steps)"
       !calls (top + 1))
    (!bounded && !calls > top)
    "";
  (* Order of the candidates: a shuffled array gives the same labels at every step. *)
  let ok = ref true in
  for _ = 1 to 5 do
    let perm = shuffle rnd (Array.init n Fun.id) in
    let c =
      P.chain ~base
        (Array.map (fun i -> cands.(i)) perm)
        (Array.map (fun i -> zooms.(i)) perm)
    in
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
  check
    "chain: independent of the order of the candidates (5 shuffles, 17 steps)"
    !ok "";
  (* The zooms visited: asking step 9 first, then 3, then 16, gives the same steps. *)
  let c = P.chain ~base cands zooms in
  let visit k =
    signature cands (Option.get (P.advance c k ~continue:(fun () -> true)))
  in
  check "chain: independent of the zooms visited before"
    (visit 9 = List.nth ref_steps 9
    && visit 3 = List.nth ref_steps 3
    && visit 16 = List.nth ref_steps 16)
    "";
  (* Hysteresis: a point label placed at step k and eligible at k + 1 stays. *)
  let kept = ref true and grew = ref 0 in
  for k = 0 to top - 1 do
    let ids p = Array.to_list p |> List.map (fun (q : P.placed) -> q.cand) in
    let a = ids (Option.get (P.advance reference k ~continue:(fun () -> false)))
    and b =
      ids (Option.get (P.advance reference (k + 1) ~continue:(fun () -> false)))
    in
    if List.length b > List.length a then incr grew;
    List.iter
      (fun i ->
        let _, hi = zooms.(i) in
        if
          (not cands.(i).P.line)
          && hi > P.step_zoom ~base (k + 1)
          && not (List.mem i b)
        then kept := false)
      a
  done;
  check
    (Printf.sprintf
       "chain: point labels never removed by zooming in (%d of %d steps add \
        labels)"
       !grew top)
    !kept "";
  (* Line labels: once per candidate when it does not repeat, and most of those kept
     from a step to the next stay where they were (same arc length). *)
  let once = ref true and kept_lines = ref 0 and moved_lines = ref 0 in
  for k = 0 to top do
    let p = Option.get (P.advance reference k ~continue:(fun () -> false)) in
    let seen = Hashtbl.create 64 in
    Array.iter
      (fun (q : P.placed) ->
        let c = cands.(q.cand) in
        if c.P.line && c.repeat <= 0. && Hashtbl.mem seen q.cand then
          once := false;
        Hashtbl.replace seen q.cand ())
      p;
    if k > 0 then begin
      let prev =
        Option.get (P.advance reference (k - 1) ~continue:(fun () -> false))
      in
      Array.iter
        (fun (q : P.placed) ->
          if cands.(q.cand).P.line then
            if
              Array.exists
                (fun (o : P.placed) ->
                  o.cand = q.cand && Float.abs (o.s -. q.s) < 1e-6)
                p
            then incr kept_lines
            else if Array.exists (fun (o : P.placed) -> o.cand = q.cand) p then
              incr moved_lines)
        prev
    end
  done;
  check
    (Printf.sprintf
       "chain: line labels kept in place from step to step (%d kept, %d moved)"
       !kept_lines !moved_lines)
    (!kept_lines > 10 * !moved_lines)
    "";
  let lone =
    cand ~id:9000 ~line:true ~width:40. ~text:"lone" [ 0.; 400.; 800. ]
      [ 0.; 0.; 0. ]
  in
  let lc = P.chain ~base:13. [| lone |] [| (13., infinity) |] in
  let all_once = ref true in
  for k = 0 to 12 do
    if Array.length (Option.get (P.advance lc k ~continue:(fun () -> true))) > 1
    then all_once := false
  done;
  check "chain: a line label without repeat placed once at every step"
    (!once && !all_once) "";
  (* Step 0 is the plain placement of what is eligible at the base zoom. *)
  let elig =
    List.filter
      (fun i -> fst zooms.(i) < base +. P.step && snd zooms.(i) > base)
      (List.init n Fun.id)
  in
  let sub = Array.of_list (List.map (fun i -> cands.(i)) elig) in
  let p0 = P.place ~ppu:(Mercator.pixels_per_unit ~zoom:base) sub in
  let s0 =
    Array.to_list p0
    |> List.map (fun (p : P.placed) ->
        { p with cand = List.nth elig p.cand; boxes = [] })
    |> Array.of_list |> signature cands
  in
  check "chain: step 0 is the placement at the base zoom"
    (s0 = List.hd ref_steps)
    "";
  check "chain: level"
    (P.level ~base 13. = 0
    && P.level ~base 12.5 = 0
    && P.level ~base 13.74 = 2
    && P.level ~base 13.75 = 3)
    ""

(* The second pass (points of interest, December 12, 2026): a chain [under] another. The
   labels of the first chain are exactly those it places alone, at every step, however
   the work is cut; the second chain's boxes meet none of the first's nor each other;
   it does not depend on the order of its candidates; measuring lazily (when first
   tried) places as measuring everything first, and measures only what was eligible. *)
let test_two_pass () =
  let rnd = Random.State.make [| 23 |] in
  let n = 600 and np = 900 in
  let cands = random_cands rnd n in
  let zooms =
    Array.init n (fun _ ->
        let lo = 13. +. (0.05 *. float (Random.State.int rnd 60)) in
        (lo, if Random.State.int rnd 10 = 0 then lo +. 1.5 else infinity))
  in
  let pois =
    Array.init np (fun i ->
        let x = Random.State.float rnd 2000.
        and y = Random.State.float rnd 2000. in
        let named = Random.State.int rnd 4 > 0 in
        cand
          ~priority:(Random.State.int rnd 1000)
          ~osm_type:(Random.State.int rnd 2) ~id:(10_000 + i)
          ~cls:(2 + Random.State.int rnd 4)
          ~padding:1. ~icon:15.
          ~width:(if named then 20. +. Random.State.float rnd 80. else 0.)
          ~height:(if named then 21.5 else 0.)
          ~text:(if named then Printf.sprintf "poi %d" i else "")
          [ x ] [ y ])
  in
  let poi_zooms =
    Array.init np (fun _ ->
        ([| 13.5; 14.5; 15.5 |].(Random.State.int rnd 3), infinity))
  in
  let base = 13. and top = 16 in
  let step c k = Option.get (P.advance c k ~continue:(fun () -> true)) in
  let reference = P.chain ~base cands zooms in
  let ref_steps = List.init (top + 1) (step reference) in
  (* Both chains, the second's work cut every [m] checks. *)
  let two m =
    let c = P.chain ~base cands zooms in
    let pc = P.chain ~under:c ~base pois poi_zooms in
    let calls = ref 0 in
    let rec loop () =
      match
        P.advance pc top ~continue:(fun () ->
            incr calls;
            m = 0 || !calls mod m <> 0)
      with
      | Some _ -> ()
      | None -> loop ()
    in
    loop ();
    (c, pc)
  in
  List.iter
    (fun m ->
      let c, _ = two m in
      check
        (Printf.sprintf
           "two passes (cut every %d checks): the first chain's labels as \
            alone, at every step"
           m)
        (List.init (top + 1) (step c) = ref_steps)
        "")
    [ 0; 1; 7 ];
  let c, pc = two 0 in
  let overlaps = ref 0
  and placed = ref 0
  and icons_alone = ref 0
  and evicted = ref 0 in
  for k = 0 to top do
    let b = step c k and p = step pc k in
    placed := !placed + Array.length p;
    Array.iter
      (fun (q : P.placed) -> if pois.(q.cand).text = "" then incr icons_alone)
      p;
    let boxes a =
      List.concat_map (fun (q : P.placed) -> q.boxes) (Array.to_list a)
    in
    List.iter
      (fun x ->
        List.iter (fun y -> if overlap x y then incr overlaps) (boxes b))
      (boxes p);
    if not (no_overlaps p) then incr overlaps;
    if k < top then
      let next = step pc (k + 1) in
      Array.iter
        (fun (q : P.placed) ->
          if not (Array.exists (fun (o : P.placed) -> o.cand = q.cand) next)
          then incr evicted)
        p
  done;
  check
    (Printf.sprintf
       "two passes: no box of the second over the first's or another (%d \
        placed over %d steps, %d icons alone)"
       !placed (top + 1) !icons_alone)
    (!overlaps = 0 && !placed > 0 && !icons_alone > 0)
    (Printf.sprintf "%d overlaps" !overlaps);
  Printf.printf
    "     two passes: %d points of interest placed at a step and not at the \
     next (room taken by a label of the first pass)\n"
    !evicted;
  let ok = ref true in
  for _ = 1 to 3 do
    let perm = shuffle rnd (Array.init np Fun.id) in
    let c' = P.chain ~base cands zooms in
    let pc' =
      P.chain ~under:c' ~base
        (Array.map (fun i -> pois.(i)) perm)
        (Array.map (fun i -> poi_zooms.(i)) perm)
    in
    for k = 0 to top do
      let s =
        step pc' k
        |> Array.map (fun (q : P.placed) -> { q with cand = perm.(q.cand) })
        |> signature pois
      in
      if s <> signature pois (step pc k) then ok := false
    done
  done;
  check
    "two passes: the second independent of the order of its candidates (3 \
     shuffles)"
    !ok "";
  (* Lazy measuring: sizes of 0 until measured. *)
  let blank =
    Array.map (fun (c : P.candidate) -> { c with width = 0.; height = 0. })
  in
  let measured = ref [] in
  let measure_base i (_ : P.candidate) =
    measured := i :: !measured;
    cands.(i)
  in
  let lazy_c = P.chain ~measure:measure_base ~base (blank cands) zooms in
  ignore (step lazy_c 0 : P.placed array);
  let early =
    List.for_all
      (fun i -> fst zooms.(i) < base +. P.step && snd zooms.(i) > base)
      !measured
  in
  let measured0 = List.length !measured in
  let measured_p = ref 0 in
  let lazy_p =
    P.chain ~under:lazy_c
      ~measure:(fun i _ ->
        if pois.(i).text <> "" then incr measured_p;
        pois.(i))
      ~base (blank pois) poi_zooms
  in
  let same = ref true in
  for k = 0 to top do
    if step lazy_p k <> step pc k || step lazy_c k <> List.nth ref_steps k then
      same := false
  done;
  check
    (Printf.sprintf
       "lazy measuring: the same steps as measuring first; step 0 measured \
        only %d eligible candidates of %d"
       measured0 n)
    (!same && early && measured0 > 0 && measured0 < n)
    "";
  (* Points of interest whose icon alone never fitted were never measured. *)
  let named =
    Array.fold_left
      (fun a (c : P.candidate) -> if c.text <> "" then a + 1 else a)
      0 pois
  in
  check
    (Printf.sprintf
       "lazy measuring: %d of %d named points of interest measured over %d \
        steps (the others' icon never fitted)"
       !measured_p named (top + 1))
    (!measured_p > 0 && !measured_p < named)
    "";
  (* Lazy measuring with [min_size]: identical steps, even fewer measurements. *)
  let measured_p_min = ref 0 in
  let min_size_base i _ = (cands.(i).width *. 0.5, cands.(i).height) in
  let min_size_poi i _ = (pois.(i).width *. 0.5, pois.(i).height) in
  let lazy_c2 =
    P.chain
      ~measure:(fun i _ -> cands.(i))
      ~min_size:min_size_base ~base (blank cands) zooms
  in
  let lazy_p2 =
    P.chain ~under:lazy_c2
      ~measure:(fun i _ ->
        if pois.(i).text <> "" then incr measured_p_min;
        pois.(i))
      ~min_size:min_size_poi ~base (blank pois) poi_zooms
  in
  let same2 = ref true in
  for k = 0 to top do
    if step lazy_p2 k <> step pc k || step lazy_c2 k <> List.nth ref_steps k
    then same2 := false
  done;
  check
    (Printf.sprintf
       "lazy measuring with min_size: identical steps (%d vs %d named POIs \
        measured)"
       !measured_p_min !measured_p)
    (!same2 && !measured_p_min <= !measured_p)
    "";
  (* Empty early steps (all POIs eligible only from step 8 onward) with [under] and deadline cuts. *)
  let late_zooms = Array.make np (base +. (8. *. P.step), infinity) in
  let late_c = P.chain ~base cands zooms in
  let late_p = P.chain ~under:late_c ~base pois late_zooms in
  let late_bounded = ref true in
  let rec drain () =
    let before = P.computed late_p in
    match P.advance late_p top ~continue:(fun () -> false) with
    | Some _ -> ()
    | None ->
        if P.computed late_p > before + 1 then late_bounded := false;
        drain ()
  in
  drain ();
  let early_empty =
    List.init 8 (fun k -> Array.length (step late_p k) = 0)
    |> List.for_all Fun.id
  in
  check
    "two passes with empty early steps: bounded per call, empty before \
     min_step, base unchanged"
    (!late_bounded && early_empty
    && List.init (top + 1) (step late_c) = ref_steps)
    "";
  (* The boxes of a label with an icon: the icon centred on the anchor, the text centred
     below it (December 17, 2026), each with the padding. *)
  let c =
    cand ~id:1 ~padding:1. ~icon:15. ~width:50. ~height:20. [ 0. ] [ 0. ]
  in
  let top = 7.5 +. P.icon_gap in
  check "icon box"
    (P.poi_boxes c 0. 0.
     = [ (-8.5, -8.5, 8.5, 8.5); (-26., top -. 1., 26., top +. 21.) ]
    && P.icon_box c 0. 0. = (-26., -8.5, 26., top +. 21.)
    && P.poi_boxes { c with text = "" } 0. 0. = [ (-8.5, -8.5, 8.5, 8.5) ]
    && P.icon_box { c with text = "" } 0. 0. = (-8.5, -8.5, 8.5, 8.5))
    ""

(* A house number kept against a point of interest (December 15, 2026; the Carrefour
   Market of 37 rue de Lyon, Paris, hidden by "37" from zoom 17.25 up). At step 0 a label
   of the first chain (eligible at that step only) covers the icon of a point of
   interest, which is not placed; a house number at the same spot (on its text), of lower
   priority, is placed. At step 1 the label is gone: the point of interest is tried
   before the house number kept (labels with an icon are a band of their own, tried
   first), placed; the house number no longer fits. In a single chain (no [under]), a
   house number kept after a point of interest is tried, not placed blindly. *)
let test_kept_band () =
  let base = 17. in
  let ppu = Mercator.pixels_per_unit ~zoom:base in
  let m px = px /. ppu in
  let blocker =
    cand ~id:1 ~priority:450_000 ~width:20. ~height:12. ~padding:1.
      [ m (-15.) ]
      [ 0. ]
  in
  let poi =
    cand ~id:2 ~cls:1 ~priority:689_500 ~padding:1. ~icon:15. ~width:100.
      ~height:21.5 ~text:"Carrefour Market" [ 0. ] [ 0. ]
  and hn =
    cand ~id:3 ~cls:2 ~priority:100_000 ~width:14. ~height:16. ~padding:1.
      ~text:"37"
      [ m 40. ]
      [ 0. ]
  in
  let step c k = Option.get (P.advance c k ~continue:(fun () -> true)) in
  let has c (a : P.placed array) id =
    Array.exists
      (fun (q : P.placed) ->
        Float.equal (P.candidates c).(q.cand).id (float id))
      a
  in
  (* Two chains: the blocker in the first; the point of interest and the house number
     in the second (in both orders of the array). *)
  let two second =
    let c = P.chain ~base [| blocker |] [| (base, base +. P.step) |] in
    let pc =
      P.chain ~under:c ~base second
        (Array.map (fun _ -> (base, infinity)) second)
    in
    let s0 = step pc 0 and s1 = step pc 1 and s2 = step pc 2 in
    Array.length (step c 0) = 1
    && Array.length (step c 1) = 0
    && (not (has pc s0 2))
    && has pc s0 3 && has pc s1 2
    && (not (has pc s1 3))
    && has pc s2 2
    && not (has pc s2 3)
  in
  check
    "a house number kept does not keep the room of a point of interest from \
     the step below (two chains)"
    (two [| poi; hn |] && two [| hn; poi |])
    "";
  (* One chain (no [under]): the labels with an icon are tried first even at step 0, so
     the point of interest is eligible from step 1 only. Its band is tried before the
     house numbers kept: the one at its place is tried, not placed blindly as a kept
     label (it no longer fits); another one, elsewhere, stays. *)
  let one =
    let far =
      cand ~id:4 ~cls:2 ~priority:100_000 ~width:14. ~height:16. ~padding:1.
        ~text:"39"
        [ m 400. ]
        [ 0. ]
    in
    let all = [| hn; poi; far |] in
    let c =
      P.chain ~base all
        [| (base, infinity); (base +. P.step, infinity); (base, infinity) |]
    in
    let s0 = step c 0 and s1 = step c 1 in
    has c s0 3 && has c s0 4
    && (not (has c s0 2))
    && has c s1 2
    && (not (has c s1 3))
    && has c s1 4 && no_overlaps s1
  in
  check
    "a house number kept does not keep the room of a point of interest from \
     the step below (one chain)"
    one ""

(* A high summit goes after a village and before a park, each at its place in one band;
   below 980 m, without a name or without an elevation, it is a point of interest. *)
let test_summits () =
  let module S = Osm_render.Poi_style in
  let styles = Osm_render.Label_style.styles () in
  let peak = { styles.(0) with name = "poi_peak" }
  and other = { styles.(0) with name = "poi_saddle" } in
  let styles = [| peak; { peak with name = "poi_volcano" }; other |] in
  let priority ?(named = true) name ele =
    let cat = S.index name in
    S.priority ~cat ~group:1 ~named ~ground_m2:0.
    + S.detail ~cat
        (match ele with None -> [] | Some e -> [ ("ele", string_of_float e) ])
  in
  let high ?named ?(text = "a") cls name ele =
    Map_format.Summits.is_high styles ~cls ~priority:(priority ?named name ele)
      ~text
  in
  check "high summits: named peaks and volcanoes from 980 m"
    (high 0 "peak" (Some 1000.)
    && high 1 "volcano" (Some 3715.)
    && high 0 "peak" (Some 8848.)
    && (not (high 0 "peak" (Some 960.)))
    && (not (high 0 "peak" None))
    && (not (high ~named:false 0 "peak" (Some 3000.)))
    && (not (high ~text:"" 0 "peak" (Some 3000.)))
    && not (high 2 "saddle" (Some 3000.)))
    "";
  let base = 13. in
  let m px = px /. Mercator.pixels_per_unit ~zoom:base in
  let at id priority x =
    cand ~id ~cls:0 ~priority ~width:60. ~height:14. ~padding:1.
      ~text:(string_of_int id)
      [ m x ]
      [ 0. ]
  in
  let summit =
    let priority =
      Map_format.Summits.priority (priority "volcano" (Some 3715.))
    in
    { (at 1 priority 0.) with P.icon = 16. }
  in
  let shown one_band other =
    let c =
      P.chain ~one_band ~base [| summit; other |]
        [| (base, infinity); (base, infinity) |]
    in
    let s = Option.get (P.advance c 0 ~continue:(fun () -> true)) in
    let has id =
      Array.exists
        (fun (p : P.placed) -> (P.candidates c).(p.cand).P.id = float id)
        s
    in
    (has 1, has 2)
  in
  let park = at 2 406_000 10. and suburb = at 2 450_000 10. in
  check "a high summit: before a park, after a suburb"
    (shown true park = (true, false)
    && shown true suburb = (false, true)
    && shown false suburb = (true, false))
    ""

let test_trees () =
  let points l =
    Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout
      (Array.of_list (List.concat_map (fun (x, y) -> [ x; y ]) l))
  in
  let pairs a =
    List.init (Array.length a / 2) (fun i -> (a.(2 * i), a.((2 * i) + 1)))
  in
  let near l m =
    List.length l = List.length m
    && List.for_all2
         (fun (a, b) (c, d) -> Float.hypot (a -. c) (b -. d) < 1e-3)
         l m
  in
  let along ?(first = 0) l ~count =
    pairs (Trees.along (points l) ~first ~count ~spacing:8.)
  in
  let brk = (1e30, 1e30) in
  check "trees: at both ends of a line, equally spaced around a corner"
    (near
       (along [ (0., 0.); (10., 0.); (10., 6.) ] ~count:3)
       [ (0., 0.); (8., 0.); (10., 6.) ])
    "";
  check "trees: each line on its own, one with a single point left out"
    (near
       (along ~first:1
          [
            (9., 9.); (0., 0.); (16., 0.); brk; (5., 5.); brk; (0., 9.); (1., 9.);
          ]
          ~count:7)
       [ (0., 0.); (8., 0.); (16., 0.); (0., 9.); (1., 9.) ])
    "";
  check "trees: a closed line does not have its first tree twice"
    (List.length
       (along [ (0., 0.); (16., 0.); (16., 16.); (0., 16.); (0., 0.) ] ~count:5)
    = 8)
    "";
  check "trees: a tree of a line near one mapped alone is left out"
    (Trees.merge ~near:5.
       ~trees:[ [| 7.; 1.; 4. |]; [| -30.; -30.; 0. |] ]
       ~rows:[ [| 0.; 0.; 2.; 8.; 0.; 2.; 16.; 0.; 2. |]; [||] ]
    = [| 7.; 1.; 4.; -30.; -30.; 0.; 0.; 0.; 2.; 16.; 0.; 2. |])
    "";
  let kind ?leaf_type ?genus ?species () =
    Trees.kind ~leaf_type ~genus ~species
  in
  check
    "trees: broadleaved or conifer, by the leaves, else the genus or species"
    (kind ~leaf_type:"needleleaved" () = Conifer
    && kind ~leaf_type:"broadleaved" ~genus:"Pinus" () = Broadleaved
    && kind ~genus:"Cedrus" () = Conifer
    && kind ~species:"Pinus nigra" () = Conifer
    && kind ~species:"Acer campestre" () = Broadleaved
    && kind () = Unknown
    && kind ~species:"" () = Unknown)
    "";
  let crown ?crown ?circumference ?trunk ?height ?(conifer = false) () =
    Trees.crown ~crown ~circumference ~trunk ~height ~conifer
  in
  let is v = function Some w -> Float.abs (v -. w) < 0.05 | None -> false in
  check "trees: a tree with a name is placed before the last points of interest"
    (let module P = Osm_render.Poi_style in
     let styles = P.styles () in
     let priority ?(text = "") name =
       let cls = P.index name in
       let priority =
         P.priority ~cat:cls ~group:P.categories.(cls).group ~named:(text <> "")
           ~ground_m2:0.
       in
       ( priority,
         Trees.label_priority styles
           {
             Map_labels.cls;
             priority;
             min_zoom = 17.;
             max_zoom = infinity;
             text;
             osm_type = 0;
             id = 1.;
             piece = 0;
             point_first = 0;
             point_count = 1;
           } )
     in
     let _, tree = priority ~text:"Robinier" "tree" in
     let same (a, b) = a = b in
     same (priority "tree")
     && Array.for_all Fun.id
          (Array.map
             (fun (c : P.category) ->
               let ((_, p) as q) = priority ~text:"A" c.name in
               c.name = "tree"
               || (same q && if c.group = 3 then p < tree else p > tree))
             P.categories))
    "";
  check "trees: a remarkable tree is a tree, not an attraction"
    (let tags = [ ("natural", "tree"); ("tourism", "attraction") ] in
     let module P = Osm_render.Poi_style in
     P.classify ~named:true tags = P.index "tree"
     && P.classify ~named:false (List.rev tags) = P.index "tree"
     && P.classify ~named:true [ ("tourism", "attraction") ]
        = P.index "attraction")
    "";
  check "trees: the crown as measured, else from the trunk and the height"
    (is 7.5 (crown ~crown:"7,5 m" ~height:"30" ())
    && is 4. (crown ~height:"10" ())
    && is 2.5 (crown ~height:"10" ~conifer:true ())
    && is 4.6 (crown ~circumference:"1" ())
    && is 4.6 (crown ~circumference:"100 cm" ())
    && is 4.6 (crown ~circumference:"100" ())
    && is 4.3 (crown ~circumference:"1" ~height:"10" ())
    && is 4.4 (crown ~trunk:"30" ())
    && crown ~height:"0" () = None
    && crown ~height:"30+" () = None
    && crown ~circumference:"" () = None
    && crown () = None)
    "";
  check "trees: what is known of a tree, kept in its number"
    (List.for_all
       (fun k ->
         Trees.decode (Trees.code k None) = (k, None)
         && Trees.decode (Trees.code k (Some 0.3)) = (k, Some 1.5)
         && Trees.decode (Trees.code k (Some 90.)) = (k, Some 20.)
         && List.for_all
              (fun i ->
                let d = float i /. 2. in
                let c = Trees.code k (Some d) in
                c < 500 && Trees.decode c = (k, Some d))
              (List.init 38 (fun i -> i + 3)))
       [ Trees.Unknown; Broadleaved; Conifer ])
    ""

(* On a turned map: as the candidates themselves turned the other way are placed on a map
   north up, with the same boxes, and the texts warped the same; and a text that would be
   upside down is reversed. *)
let test_rotation () =
  let ppu = 0.8 in
  let turned bearing (c : P.candidate) =
    let a = bearing *. Float.pi /. 180. in
    let cos = Float.cos a and sin = Float.sin a in
    {
      c with
      xs = Array.map2 (fun x y -> (x *. cos) -. (y *. sin)) c.xs c.ys;
      ys = Array.map2 (fun x y -> (x *. sin) +. (y *. cos)) c.xs c.ys;
    }
  in
  let near a b = Float.abs (a -. b) < 1e-3 in
  let same_boxes a b =
    List.length a = List.length b
    && List.for_all2
         (fun (a, b, c, d) (e, f, g, h) ->
           near a e && near b f && near c g && near d h)
         a b
  in
  List.iter
    (fun bearing ->
      let a = bearing *. Float.pi /. 180. in
      let cos = Float.cos a and sin = Float.sin a in
      let rotation = (cos, sin) in
      let cands = random_cands (Random.State.make [| 11 |]) 400 in
      let there = Array.map (turned bearing) cands in
      let p = P.place ~rotation ~ppu cands and q = P.place ~ppu there in
      let same (p : P.placed) (q : P.placed) =
        p.cand = q.cand
        && Bool.equal p.reversed q.reversed
        && near ((p.x *. cos) -. (p.y *. sin)) q.x
        && near ((p.x *. sin) +. (p.y *. cos)) q.y
        && near p.s q.s && same_boxes p.boxes q.boxes
        && ((not cands.(p.cand).line)
           ||
           let r = P.ribbon ~rotation ~ppu cands.(p.cand) p ~step:4.
           and t = P.ribbon ~ppu there.(q.cand) q ~step:4. in
           Array.length r = Array.length t
           && Array.for_all2
                (fun (r : P.strip) (t : P.strip) ->
                  near ((r.px *. cos) -. (r.py *. sin)) t.px
                  && near ((r.px *. sin) +. (r.py *. cos)) t.py
                  && near r.nx t.nx && near r.ny t.ny)
                r t)
      in
      check
        (Printf.sprintf "placed on a map turned by %g degrees" bearing)
        (Array.length p > 50
        && Array.length p = Array.length q
        && Array.for_all2 same p q)
        (Printf.sprintf "%d and %d placed" (Array.length p) (Array.length q)))
    [ 30.; 135.; 200.; 300. ];
  let road = cand ~id:1 ~line:true ~width:80. [ 0.; 400. ] [ 0.; 0. ] in
  let reversed bearing =
    let a = bearing *. Float.pi /. 180. in
    (P.place ~rotation:(Float.cos a, Float.sin a) ~ppu:1. [| road |]).(0)
      .reversed
  in
  check "a street's name turned upside down is reversed"
    ((not (reversed 0.)) && (not (reversed 60.)) && reversed 180.)
    ""

(* Kept by class (December 15, 2026): among the labels with an icon, one kept from the
   step below is tried ahead of the labels of its class (category) not kept only: just
   before the best of them when it outranks it; the others by priority. A café kept
   (class 1) and a museum (class 2, of higher priority) eligible from step 1 at its
   place: the museum is placed at step 1, the café no longer. Two of a class: the one
   kept stays. Classes whose priorities interleave: a label kept is tried ahead of one
   of another class of higher priority only when a label of its class not kept outranks
   that one. The result does not depend on the order of the candidates. In one chain (no
   [under]), a label kept tried after another is tested, not placed blindly (no
   overlaps). *)
let test_kept_class () =
  let base = 17. in
  let ppu = Mercator.pixels_per_unit ~zoom:base in
  let m px = px /. ppu in
  let poi ~id ~cls ~priority x =
    cand ~id ~cls ~priority ~padding:1. ~icon:15. ~width:100. ~height:20.
      [ m x ]
      [ 0. ]
  in
  let step c k = Option.get (P.advance c k ~continue:(fun () -> true)) in
  let has c (a : P.placed array) id =
    Array.exists
      (fun (q : P.placed) ->
        Float.equal (P.candidates c).(q.cand).id (float id))
      a
  in
  let from0 = (base, infinity) and from1 = (base +. P.step, infinity) in
  (* The second chain under a first one with nothing in the way, or one chain alone. *)
  let chains ~two cands zooms =
    if two then
      let c = P.chain ~base [||] [||] in
      P.chain ~under:c ~base cands zooms
    else P.chain ~base cands zooms
  in
  (* [placed0] and [placed1]: the ids placed at steps 0 and 1, in each of the two
     configurations and orders of the input (reversed). *)
  let expect cands zooms ~placed0 ~placed1 =
    let ids = Array.to_list (Array.map (fun c -> int_of_float c.P.id) cands) in
    List.for_all
      (fun (two, rev) ->
        let cands, zooms =
          if rev then
            ( Array.of_list (List.rev (Array.to_list cands)),
              Array.of_list (List.rev (Array.to_list zooms)) )
          else (cands, zooms)
        in
        let c = chains ~two cands zooms in
        let s0 = step c 0 and s1 = step c 1 in
        List.for_all
          (fun id ->
            has c s0 id = List.mem id placed0
            && has c s1 id = List.mem id placed1)
          ids
        && no_overlaps s0 && no_overlaps s1)
      [ (true, false); (true, true); (false, false); (false, true) ]
  in
  let cafe = poi ~id:1 ~cls:1 ~priority:600_000 0.
  and museum = poi ~id:2 ~cls:2 ~priority:790_000 30.
  and bigger_cafe = poi ~id:3 ~cls:1 ~priority:600_400 30. in
  check
    "kept by class: a point of interest kept does not keep the room of one of \
     another class and higher priority"
    (expect [| cafe; museum |] [| from0; from1 |] ~placed0:[ 1 ] ~placed1:[ 2 ])
    "";
  check "kept by class: a point of interest kept stays against one of its class"
    (expect [| cafe; bigger_cafe |] [| from0; from1 |] ~placed0:[ 1 ]
       ~placed1:[ 1 ])
    "";
  (* Interleaved: class 1 has 800,000 (far away, kept) and 300,000 (kept); class 2 has
     500,000 at the place of the second, eligible from step 1. No label of class 1 not
     kept: 300,000 is tried at its place, after 500,000, and gives it its room (the
     800,000 kept does not lift it). With a label of class 1 not kept of 850,000 (far
     away, eligible from step 1), 300,000 is tried just before it, ahead of 500,000:
     kept. The same when 800,000 is not eligible at step 1. *)
  let c1_hi = poi ~id:11 ~cls:1 ~priority:800_000 1000.
  and c1_lo = poi ~id:12 ~cls:1 ~priority:300_000 0.
  and c1_new = poi ~id:13 ~cls:1 ~priority:850_000 2000.
  and c2_mid = poi ~id:21 ~cls:2 ~priority:500_000 30. in
  check
    "kept by class, interleaved priorities: none of its class not kept above, \
     a kept label tried at its place"
    (expect [| c1_hi; c1_lo; c2_mid |] [| from0; from0; from1 |]
       ~placed0:[ 11; 12 ] ~placed1:[ 11; 21 ])
    "";
  check
    "kept by class, interleaved priorities: one of its class not kept above, a \
     kept label tried just before it"
    (expect
       [| c1_hi; c1_lo; c1_new; c2_mid |]
       [| from0; from0; from1; from1 |]
       ~placed0:[ 11; 12 ] ~placed1:[ 11; 12; 13 ]
    && expect
         [| c1_hi; c1_lo; c1_new; c2_mid |]
         [| (base, base +. P.step); from0; from1; from1 |]
         ~placed0:[ 11; 12 ] ~placed1:[ 12; 13 ])
    "";
  (* Random: 120 points of interest in a small area, five classes (in bands of
     priority, or interleaved), eligible from steps 0 to 3; the placements at steps 0
     to 7, the same in any order of the input; with classes in bands, no point of
     interest refused with only labels kept of another class and lower priority in its
     way (its box meets no other). *)
  let rnd = Random.State.make [| 15; 12; 2026 |] in
  let random ~interleaved =
    Array.init 120 (fun i ->
        let cls = 1 + Random.State.int rnd 5 in
        let priority =
          if interleaved then 100_000 + Random.State.int rnd 500_000
          else (cls * 100_000) + Random.State.int rnd 1000
        in
        cand ~id:(i + 1) ~cls ~priority ~padding:1. ~icon:15.
          ~width:(float (20 + Random.State.int rnd 80))
          ~height:16.
          [ m (Random.State.float rnd 400.) ]
          [ m (Random.State.float rnd 300.) ])
  in
  let same = ref true
  and refused = ref 0
  and own = ref 0
  and kept = ref 0
  and overlaps = ref false in
  List.iter
    (fun (interleaved, two) ->
      for _ = 1 to 5 do
        let cands = random ~interleaved in
        let zooms =
          Array.map
            (fun _ ->
              (base +. (float (Random.State.int rnd 4) *. P.step), infinity))
            cands
        in
        let run (cands, zooms) =
          let c = chains ~two cands zooms in
          Array.init 8 (fun k ->
              let a = step c k in
              if not (no_overlaps a) then overlaps := true;
              signature (P.candidates c) a)
        in
        let reference = run (cands, zooms) in
        for _ = 1 to 6 do
          let perm = shuffle rnd (Array.init (Array.length cands) Fun.id) in
          let s =
            run
              ( Array.map (fun i -> cands.(i)) perm,
                Array.map (fun i -> zooms.(i)) perm )
          in
          if s <> reference then same := false
        done;
        if not interleaved then begin
          let c = chains ~two cands zooms in
          let prev = ref [||] in
          for k = 0 to 7 do
            let z = P.step_zoom ~base k in
            let ppu = Mercator.pixels_per_unit ~zoom:z in
            let a = step c k in
            let on = Array.make (Array.length cands) false
            and before = Array.make (Array.length cands) false in
            Array.iter (fun (q : P.placed) -> on.(q.cand) <- true) a;
            Array.iter (fun (q : P.placed) -> before.(q.cand) <- true) !prev;
            Array.iter
              (fun (q : P.placed) -> if before.(q.cand) then incr kept)
              a;
            Array.iteri
              (fun i (x : P.candidate) ->
                let lo, _ = zooms.(i) in
                if (not on.(i)) && lo < z +. P.step then begin
                  let bs =
                    P.poi_boxes ~icon_only:true x
                      (x.xs.(0) *. ppu)
                      (-.x.ys.(0) *. ppu)
                  in
                  let meet =
                    List.filter
                      (fun (q : P.placed) ->
                        List.exists
                          (fun b -> List.exists (overlap b) q.boxes)
                          bs)
                      (Array.to_list a)
                  in
                  let kept_lower (q : P.placed) =
                    before.(q.cand) && cands.(q.cand).priority < x.priority
                  in
                  if meet <> [] && List.for_all kept_lower meet then
                    if
                      List.for_all
                        (fun (q : P.placed) -> cands.(q.cand).cls = x.cls)
                        meet
                    then incr own
                    else if
                      List.for_all
                        (fun (q : P.placed) -> cands.(q.cand).cls <> x.cls)
                        meet
                    then incr refused
                end)
              cands;
            prev := a
          done
        end
      done)
    [ (false, true); (false, false); (true, true); (true, false) ];
  check
    (Printf.sprintf
       "kept by class, random: the same placements in any order of the input, \
        no overlaps; in bands, none refused with only kept labels of another \
        class and lower priority in its way (%d labels kept, %d refused by \
        kept ones of its class)"
       !kept !own)
    (!same && (not !overlaps) && !refused = 0 && !kept > 0 && !own > 0)
    (Printf.sprintf "same %b, overlaps %b, %d refused" !same !overlaps !refused)

(* Instances (December 15, 2026): a long street's name repeated along it, from zoom 18.5
   to 21.75 (the client keeps fades by instance). At every step its instances have
   distinct values; one kept in place from a step to the next keeps its value, as does
   the same candidate in another set. The client's former key (the position rounded to
   32 slots of the path) gave one to several instances. *)
let test_instances () =
  let street =
    cand ~id:1_234_567_890 ~osm_type:1 ~piece:2 ~cls:3 ~line:true ~width:120.
      ~height:14. ~repeat:300. ~text:"Rue de Rivoli" [ 0.; 2000.; 4000. ]
      [ 0.; 0.; 0. ]
  in
  let other =
    cand ~id:7 ~line:true ~width:60. ~text:"other" [ 0.; 0. ] [ 300.; 900. ]
  in
  let base = 18.5 in
  let steps c =
    Array.init 14 (fun k ->
        Option.get (P.advance c k ~continue:(fun () -> true)))
  in
  let alone = steps (P.chain ~base [| street |] [| (0., infinity) |]) in
  let in_set =
    steps
      (P.chain ~base [| other; street |] [| (0., infinity); (0., infinity) |])
  in
  let distinct = ref true and shared_slots = ref 0 and most = ref 0 in
  Array.iter
    (fun (placed : P.placed array) ->
      let v = Array.map P.instance placed in
      Array.sort Int.compare v;
      for i = 1 to Array.length v - 1 do
        if v.(i) = v.(i - 1) then distinct := false
      done;
      let slots =
        Array.map
          (fun (p : P.placed) ->
            int_of_float (Float.round (p.s /. 4000. *. 32.)))
          placed
      in
      Array.sort Int.compare slots;
      for i = 1 to Array.length slots - 1 do
        if slots.(i) = slots.(i - 1) then incr shared_slots
      done;
      most := max !most (Array.length placed))
    alone;
  check
    (Printf.sprintf
       "instances: distinct at every step (up to %d of one street; the former \
        32 slots shared by %d)"
       !most !shared_slots)
    (!distinct && !most > 32 && !shared_slots > 0)
    "";
  let kept = ref 0 and same = ref true in
  for k = 1 to Array.length alone - 1 do
    Array.iter
      (fun (q : P.placed) ->
        Array.iter
          (fun (p : P.placed) ->
            if Float.abs (p.s -. q.s) < 1e-6 then begin
              incr kept;
              if P.instance p <> P.instance q then same := false
            end)
          alone.(k - 1))
      alone.(k)
  done;
  check
    (Printf.sprintf "instances: kept from a step to the next, the same (%d)"
       !kept)
    (!same && !kept >= 13)
    "";
  let set_same = ref true in
  Array.iteri
    (fun k (placed : P.placed array) ->
      let mine =
        Array.of_list
          (List.filter_map
             (fun (p : P.placed) ->
               if p.cand = 1 then Some (P.instance p) else None)
             (Array.to_list in_set.(k)))
      and alone = Array.map P.instance placed in
      Array.sort Int.compare mine;
      Array.sort Int.compare alone;
      if
        not
          (Array.length mine = Array.length alone
          && Array.for_all2 Int.equal mine alone)
      then set_same := false)
    alone;
  check "instances: the same street in another set, the same" !set_same "";
  let renamed = { street with priority = 9; text = "x"; xs = [| 1. |] } in
  let ids = List.init 5000 (fun i -> { street with id = 1.2e10 +. float i }) in
  let buckets = Array.make 4096 0 in
  List.iter
    (fun c ->
      let h = P.label_hash c in
      buckets.(h land 4095) <- buckets.(h land 4095) + 1)
    ids;
  let fullest = Array.fold_left max 0 buckets in
  check
    (Printf.sprintf
       "same label: by object, piece and class; hash spread (5,000 ids from \
        1.2e10: at most %d in one of 4,096 buckets)"
       fullest)
    (P.same_label street renamed
    && P.label_hash street = P.label_hash renamed
    && (not (P.same_label street { street with piece = 1 }))
    && (not (P.same_label street { street with cls = 4 }))
    && (not (P.same_label street { street with id = street.id +. 1. }))
    && List.for_all (fun c -> P.label_hash c >= 0) ids
    && fullest <= 8)
    ""

(* The names of points of interest wrapped (December 17, 2026): at 12 code points a line
   (accents count one), at spaces and after hyphens, never within a word, at most three
   lines (wider ones when needed), the text unchanged but for the breaks. *)
let test_wrap () =
  let w = P.wrap ~chars:12 in
  let cases =
    [
      ("Pharmacie", "Pharmacie");
      ("Opéra Garnier", "Opéra\nGarnier");
      ("Cathédrale Notre-Dame de Paris", "Cathédrale\nNotre-Dame\nde Paris");
      ("Musée de la Mer", "Musée de\nla Mer");
      ("Palais de Justice de Paris", "Palais de\nJustice\nde Paris");
      ("Saint-Germain-des-Prés", "Saint-\nGermain-\ndes-Prés");
      (* Equally balanced breaks favour the fuller first line. *)
      ("Grande rue Royale", "Grande rue\nRoyale");
      ("Supercalifragilistic", "Supercalifragilistic");
      ("Hôtel Supercalifragilistic", "Hôtel\nSupercalifragilistic");
      ( "Institut Supérieur du Management Public et Politique",
        "Institut Supérieur\ndu Management\nPublic et Politique" );
      ("", "");
      (* A word ending with a hyphen, longer than a line, then another word; a name
         ending with a hyphen. *)
      ( "Informations- und Beratungsstelle",
        "Informations-\nund\nBeratungsstelle" );
      ("Supercalifragilistic-", "Supercalifragilistic-");
      ("Auberge Bistro-", "Auberge\nBistro-");
    ]
  in
  let bad =
    List.filter_map
      (fun (t, e) ->
        let r = w t in
        if String.equal r e then None else Some (Printf.sprintf "%S: %S" t r))
      cases
  in
  let unwrapped r =
    String.concat ""
      (List.mapi
         (fun k l ->
           if k = 0 then l
           else if
             let prev = List.nth (String.split_on_char '\n' r) (k - 1) in
             String.length prev > 0
             && Char.equal prev.[String.length prev - 1] '-'
           then l
           else " " ^ l)
         (String.split_on_char '\n' r))
  in
  let names =
    [
      "Théâtre national de l'Opéra Comique";
      "Bibliothèque nationale de France, Richelieu";
      "Église Saint-Louis-en-l'Île";
      "Musée d'Art et d'Histoire du Judaïsme";
    ]
  in
  check "points of interest: names wrapped at 12 characters, at most 3 lines"
    (bad = []
    && List.for_all
         (fun t ->
           let r = w t in
           P.line_count r <= 3 && String.equal (unwrapped r) t)
         names
    && String.equal (P.wrap ~chars:0 "Opéra Garnier") "Opéra Garnier"
    && P.line_count "a\nb\nc" = 3)
    (String.concat "; " bad);
  check "balanced breaks respect the requested line limit and word boundaries"
    (let name = "Musée de la Mer" in
     String.equal (P.wrap ~chars:5 ~lines:1 name) name
     && String.equal (P.wrap ~chars:5 ~lines:2 name) "Musée de\nla Mer"
     && String.equal (P.wrap ~chars:5 ~lines:0 name) "Musée\nde la\nMer"
     && String.equal (P.wrap ~chars:10 "Nord- Est Paris") "Nord- Est\nParis")
    "";
  check "area labels wrapped at 14 characters; non-area point/road unchanged"
    (String.equal
       (P.label_text ~icon:0. ~cls_name:"park" "Jardin du Luxembourg")
       "Jardin du\nLuxembourg"
    && String.equal
         (P.label_text ~icon:0. ~cls_name:"water" "Lac de la Haute-Sûre")
         "Lac de la\nHaute-Sûre"
    && String.equal
         (P.label_text ~icon:0. ~cls_name:"city" "Saint-Maur-des-Fossés")
         "Saint-Maur-des-Fossés"
    && String.equal
         (P.label_text ~icon:0. ~cls_name:"road_primary"
            "Avenue des Champs-Élysées")
         "Avenue des Champs-Élysées"
    && P.reach ~icon:0. ~width:30. ~height:50. = 25.)
    ""

let test_poi_icon_fallback () =
  let base = 17. in
  let ppu = Mercator.pixels_per_unit ~zoom:base in
  let m px = px /. ppu in
  (* Blocker sits below the POI's icon (y down: [10, 26] in world px = [-26, -10]
     in frame px): hits the text box below the icon, misses the icon itself. *)
  let blocker =
    cand ~id:1 ~priority:900_000 ~width:60. ~height:16. ~padding:1. [ 0. ]
      [ m (-18.) ]
  in
  let poi =
    cand ~id:2 ~cls:1 ~priority:700_000 ~padding:1. ~icon:15. ~width:80.
      ~height:18. ~text:"Gare du Nord" [ 0. ] [ 0. ]
  in
  let p = P.place ~ppu [| blocker; poi |] in
  let q = Array.find_opt (fun (q : P.placed) -> q.cand = 1) p in
  check "POI falls back to icon-only when text collides but icon is clear"
    (match q with
    | Some q -> q.icon_only && List.length q.boxes = 1 && no_overlaps p
    | None -> false)
    "";
  (* When the blocker covers the icon itself, the POI is not placed at all. *)
  let icon_blocker =
    cand ~id:1 ~priority:900_000 ~width:20. ~height:16. ~padding:1. [ 0. ]
      [ 0. ]
  in
  let p2 = P.place ~ppu [| icon_blocker; poi |] in
  check "POI not placed when icon itself collides"
    (Array.length p2 = 1 && p2.(0).cand = 0)
    "";
  (* Hysteresis & upgrade: blocker in first chain covers POI's text at step 0 ->
     icon-only fallback; at step 1 blocker is gone -> upgrades to icon+text; lazy
     measure matches eager measure and skips measuring when min_size text already
     collides. *)
  let step c k = Option.get (P.advance c k ~continue:(fun () -> true)) in
  let first = P.chain ~base [| blocker |] [| (base, base +. P.step) |] in
  let eager = P.chain ~under:first ~base [| poi |] [| (base, infinity) |] in
  let measured_poi = ref 0 in
  let lazy_c =
    P.chain ~under:first ~base
      ~measure:(fun i c ->
        if i = 0 then incr measured_poi;
        if i = 0 then { c with width = 80.; height = 18. } else c)
      ~min_size:(fun i c -> if i = 0 then (20., 18.) else (c.width, c.height))
      [| { poi with width = 0.; height = 0. } |]
      [| (base, infinity) |]
  in
  let e0 = step eager 0 and l0 = step lazy_c 0 in
  let m0 = !measured_poi in
  let e1 = step eager 1 and l1 = step lazy_c 1 in
  let m1 = !measured_poi in
  let poi_of a = Array.find_opt (fun (q : P.placed) -> q.cand = 0) a in
  check
    "POI fallback upgrades to icon+text when room opens; lazy measure skips \
     blocked text"
    (e0 = l0 && e1 = l1 && m0 = 0 && m1 = 1
    && (match poi_of e0 with Some q -> q.icon_only | None -> false)
    && (match poi_of e1 with Some q -> not q.icon_only | None -> false)
    && no_overlaps (Array.append (step first 0) e0)
    && no_overlaps (Array.append (step first 1) e1))
    ""

let test_primitives () =
  let ppu = 1. in
  (* 1. Manifest-driven wrap_chars overrides cls_name fallback. *)
  check "label_text honours manifest wrap_chars"
    (String.equal
       (P.label_text ~wrap_chars:14 ~icon:0. ~cls_name:"village"
          "Saint-Rémy-en-Bouzemont")
       "Saint-Rémy-\nen-Bouzemont"
    && String.equal
         (P.label_text ~wrap_chars:10 ~icon:0. ~cls_name:"city" "New York City")
         "New York\nCity")
    "";
  (* 2. Road ref shields: placed upright even on a sharp zigzag where a regular
     curved line label is rejected, and deduplicated in 2D across parallel paths. *)
  let zig_xs = List.init 21 (fun i -> float (i * 10))
  and zig_ys = List.init 21 (fun i -> if i mod 2 = 0 then 0. else 10.) in
  let shield =
    cand ~id:1 ~cls:10 ~line:true ~shield:true ~width:34. ~height:18.
      ~repeat:280. ~text:"A 6" zig_xs zig_ys
  in
  let ps = P.place ~ppu [| shield |] in
  check "shield placed upright on zigzag path with single box"
    (Array.length ps >= 1
    && Array.for_all
         (fun (q : P.placed) -> (not q.reversed) && List.length q.boxes = 1)
         ps)
    "";
  (* The signs of a route (with a note) go beside a name that has their place, on a short
     path and on a long one; a road's ref does not. *)
  let beside len =
    let name =
      cand ~id:3 ~cls:1 ~line:true ~width:60. ~height:12. ~text:"Path"
        [ (len /. 2.) -. 40.; (len /. 2.) +. 40. ]
        [ 0.; 0. ]
    and sign =
      {
        (cand ~id:4 ~cls:11 ~line:true ~shield:true ~width:20. ~height:18.
           ~repeat:260. ~text:"white" [ 0.; len ] [ 0.; 0. ])
        with
        note = "\t1GR 1";
      }
    in
    let signs c =
      Array.to_list (P.place ~ppu [| name; c |])
      |> List.filter (fun (q : P.placed) -> q.cand = 1)
    in
    (signs sign, signs { sign with note = "" })
  in
  let short, short_ref = beside 300. and long, _ = beside 560. in
  let xs =
    List.sort Float.compare (List.map (fun (q : P.placed) -> q.x) long)
  in
  check "signs of a route placed beside the name of its path"
    (List.length short = 1
    && List.is_empty short_ref
    && List.length xs >= 1
    && fst
         (List.fold_left
            (fun (ok, prev) x -> (ok && x -. prev >= 260., x))
            (true, neg_infinity) xs))
    "";
  let parallel =
    cand ~id:2 ~cls:10 ~line:true ~shield:true ~width:34. ~height:18.
      ~repeat:280. ~text:"A 6" [ 0.; 500. ] [ 25.; 25. ]
  and straight =
    cand ~id:1 ~cls:10 ~line:true ~shield:true ~width:34. ~height:18.
      ~repeat:280. ~text:"A 6" [ 0.; 500. ] [ 0.; 0. ]
  in
  let ps2 = P.place ~ppu [| straight; parallel |] in
  check "parallel highway shields deduplicated within repeat distance"
    (Array.length ps2 >= 1
    && Array.for_all (fun (q : P.placed) -> q.cand = 0) ps2)
    "";
  (* 3. Offset line labels: collision boxes and ribbon both shift above the
     horizontal path (screen -y, world +y) regardless of path direction. *)
  let off = 10. in
  let r_cand =
    cand ~id:1 ~line:true ~width:60. ~height:12. ~offset:off [ 0.; 200. ]
      [ 0.; 0. ]
  and l_cand =
    cand ~id:2 ~line:true ~width:60. ~height:12. ~offset:off [ 200.; 0. ]
      [ 100.; 100. ]
  in
  let po = P.place ~ppu [| r_cand; l_cand |] in
  let pr = Array.find_opt (fun (q : P.placed) -> q.cand = 0) po
  and pl = Array.find_opt (fun (q : P.placed) -> q.cand = 1) po in
  let ok_offset c (q : P.placed) y0 =
    let r = P.ribbon ~ppu c q ~step:10. in
    Float.abs (q.y -. (y0 +. off)) < 1e-6
    && List.for_all
         (fun (_, sy0, _, sy1) ->
           let cy = 0.5 *. (sy0 +. sy1) in
           Float.abs (cy -. (-.y0 -. off)) < 1e-6)
         q.boxes
    && Array.length r > 2
    && Array.for_all
         (fun (s : P.strip) -> Float.abs (s.py -. (y0 +. off)) < 1e-6)
         r
  in
  check
    "offset line label shifts collision boxes and ribbon equally for LTR & \
     reversed"
    (match (pr, pl) with
    | Some pr, Some pl -> ok_offset r_cand pr 0. && ok_offset l_cand pl 100.
    | _ -> false)
    "";
  (* A blocker sitting directly on the un-offset path does not collide with the
     offset label if the offset clears it. *)
  let on_path =
    cand ~id:3 ~priority:10 ~width:40. ~height:6. ~padding:0. [ 100. ] [ 0. ]
  in
  let r_off =
    cand ~id:4 ~line:true ~width:60. ~height:8. ~padding:0. ~offset:10.
      [ 0.; 200. ] [ 0.; 0. ]
  in
  let po2 = P.place ~ppu [| on_path; r_off |] in
  check "offset line label clears blocker seated on the path itself"
    (Array.length po2 = 2 && no_overlaps po2)
    "";
  (* 4. Priority-capped hysteresis: a kept non-capital city does not block a
     capital city (+56k priority) once a temporary blocker clears, while a
     comparable neighbour (+3k) and a newly eligible higher-priority road line
     still respect kept points. *)
  let base = 7. in
  let ppu7 = Mercator.pixels_per_unit ~zoom:base in
  let m px = px /. ppu7 in
  let step c k = Option.get (P.advance c k ~continue:(fun () -> true)) in
  let has a idx = Array.exists (fun (q : P.placed) -> q.cand = idx) a in
  let blocker =
    cand ~id:1 ~cls:2 ~priority:935_000 ~width:80. ~height:24. [ 0. ] [ 0. ]
  and capital =
    cand ~id:2 ~cls:4 ~priority:881_000 ~width:50. ~height:24. [ m 20. ] [ 0. ]
  and suburb_city =
    cand ~id:3 ~cls:4 ~priority:825_000 ~width:90. ~height:24.
      [ m 55. ]
      [ m 28. ]
  in
  let ch =
    P.chain ~base
      [| blocker; capital; suburb_city |]
      [| (base, base +. P.step); (base, infinity); (base, infinity) |]
  in
  let s0 = step ch 0 and s1 = step ch 1 in
  (* At step 0: blocker wins over capital; suburb_city clears blocker and is kept.
     At step 1: blocker is gone; capital (+56k) overtakes kept suburb_city. *)
  let near_city =
    cand ~id:4 ~cls:4 ~priority:828_000 ~width:60. ~height:24.
      [ m 55. ]
      [ m 28. ]
  in
  let ch2 =
    P.chain ~base
      [| suburb_city; near_city |]
      [| (base, infinity); (base +. P.step, infinity) |]
  in
  let t0 = step ch2 0 and t1 = step ch2 1 in
  let village =
    cand ~id:5 ~cls:6 ~priority:500_000 ~width:60. ~height:16. [ 0. ] [ 0. ]
  and road =
    cand ~id:6 ~cls:20 ~line:true ~priority:560_000 ~width:60. ~height:14.
      [ m (-80.); m 80. ]
      [ 0.; 0. ]
  in
  let ch3 =
    P.chain ~base [| village; road |]
      [| (base, infinity); (base +. P.step, infinity) |]
  in
  let u0 = step ch3 0 and u1 = step ch3 1 in
  check
    "priority-capped hysteresis: capital overtakes kept minor city, close \
     neighbour and new road do not displace kept points"
    (has s0 0
    && (not (has s0 1))
    && has s0 2 && has s1 1 && no_overlaps s1 && has t0 0 && has t1 0
    && (not (has t1 1))
    && has u0 0 && has u1 0 && no_overlaps u1)
    ""

(* The last tier draws exact roads up to z22: its label paths must keep a bend of
   about 1 m, below a pixel of its detail zoom. *)
let test_tier_paths () =
  let cls = Osm_render.Label_style.index "road_minor" in
  let lons = [| 0; 10_000; 20_000 |] and lats = [| 0; 90; 0 |] in
  let points tr =
    match Osm_render.Labels.tier_pieces tr ~cls ~text:"A" lons lats with
    | [ (xs, _) ] -> Array.length xs
    | _ -> -1
  in
  let tiers = Osm_render.Tiers.defaults in
  let last = tiers.(Array.length tiers - 1) in
  check "exact label path in the last tier" (points last = 3) "";
  check "simplified label path in the other tiers"
    (points { last with Osm_render.Tiers.tolerance_px = 0.5 } = 2)
    ""

(* The curves of the lines drawn: points given by the decoder (tricodec.wasm,
   td_smooth_line, four decimals). *)
let test_smooth () =
  let split a =
    let n = Array.length a / 2 in
    (Array.init n (fun i -> a.(2 * i)), Array.init n (fun i -> a.((2 * i) + 1)))
  in
  let same name src expected =
    let xs, ys = split src and ex, ey = split expected in
    let sx, sy, corners = Line_smooth.path xs ys in
    let close = Array.for_all2 (fun a b -> Float.abs (a -. b) < 1e-3) in
    check name
      (Array.length sx = Array.length ex
      && close sx ex && close sy ey
      && (corners = [||]
         || Array.map (fun i -> sx.(i)) corners = xs
            && Array.map (fun i -> sy.(i)) corners = ys))
      (Printf.sprintf "%d points" (Array.length sx))
  in
  same "smoothed bends"
    [| 0.; 0.; 10.; 0.; 25.; 6.; 40.; 20.; 60.; 24. |]
    [|
      0.;
      0.;
      4.8513;
      -0.3897;
      7.3699;
      -0.341;
      10.;
      0.;
      13.607;
      0.8862;
      17.4391;
      2.2028;
      21.3017;
      3.9179;
      25.;
      6.;
      28.9156;
      8.8708;
      32.6892;
      12.2809;
      40.;
      20.;
      60.;
      24.;
    |];
  same "smoothed loop"
    [| 0.; 0.; 10.; 2.; 10.; 20.; -10.; 20.; -10.; 2.; 0.; 0. |]
    [|
      0.;
      0.;
      2.5;
      0.1719;
      5.;
      0.625;
      7.5;
      1.2656;
      10.;
      2.;
      10.;
      20.;
      -10.;
      20.;
      -10.;
      2.;
      -7.5;
      1.2656;
      -5.;
      0.625;
      -2.5;
      0.1719;
      0.;
      0.;
    |];
  same "smoothed up to a corner"
    [| 0.; 0.; 30.; 2.; 60.; 10.; 60.; 40. |]
    [|
      0.;
      0.;
      15.0445;
      0.4539;
      22.5389;
      1.0221;
      30.;
      2.;
      37.5402;
      3.5065;
      45.0459;
      5.436;
      60.;
      10.;
      60.;
      40.;
    |];
  (* Bends of 25 degrees left and right, 50 in all, under a text allowed 50.1:
     the curve overshoots, yet the label must stay. *)
  let xs = [| 0.; 20.; 26.04; 46.04 |] and ys = [| 0.; 0.; 2.816; 2.816 |] in
  let placed corners xs ys =
    let c =
      cand ~id:1 ~line:true ~width:100. ~max_angle:25.05 (Array.to_list xs)
        (Array.to_list ys)
    in
    Array.length (P.place ~ppu:3. [| { c with P.corners } |])
  in
  let sx, sy, corners = Line_smooth.path xs ys in
  let a = placed [||] xs ys
  and b = placed [||] sx sy
  and c = placed corners sx sy in
  check "smoothing hides no label"
    (Array.length sx > 4 && a = 1 && b = 0 && c = 1)
    (Printf.sprintf "%d points, placed %d %d %d" (Array.length sx) a b c);
  let straight = [| 0.; 0.; 10.; 0.; 20.; 0. |] in
  same "straight line unchanged" straight straight

let test_route_sign () =
  let module S = Route_sign in
  let osmc (s, want) =
    let got = Option.map S.to_string (S.of_osmc s) in
    check ("route sign: " ^ s) (got = want) (Option.value got ~default:"none")
  in
  List.iter osmc
    [
      ("red:white:red_bar", Some "white:red_bar");
      ("yellow::yellow_bar::", Some "white:yellow_bar");
      ("yellow::yellow_bar::black", Some "white:yellow_bar");
      ("red::white_upper:red_lower", Some "white:white_upper:red_lower");
      (":blue:yellow_circle:3:white", Some "blue:yellow_circle:=3:~white");
      ("blue:blue_round::1:white", Some "white:blue_dot:=1:~white");
      ("orange:white::M:orange", Some "white:=M:~orange");
      ("yellow:white:yellow_lower:04:black", Some "white:yellow_lower:=04");
      ("a:white:white_red_bar", Some "white:red_bar");
      ("a::white_dot", Some "gray:white_dot");
      ("blue:blue:shell_modern", Some "blue:yellow_shell");
      ("a:grey:cyan_dot", Some "gray:aqua_dot");
      (* Not understood: no sign rather than a wrong one. *)
      ("yellow::yellow_hiker", None);
      ("a:white:wheel", None);
      ("a:whilte:red_bar", None);
      ("a:white:red_bar:123456789:black", None);
      ("a:white", None);
      ("red", None);
      ("", None);
      ("a:white:red_bar:a|b:black", None);
    ];
  let number g s = Option.map S.to_string (S.number g s) in
  check "route sign: numbers"
    (number (S.Cycle_number S.National) " V50 ; x" = Some "#n:=V50"
    && number S.Hiking_number "" = None
    && number S.Hiking_number "far too long" = None)
    "";
  let text = "white:white_upper:red_lower|#i:=EV6|blue:=1:~white" in
  check "route sign: a label's text, there and back"
    (String.concat "|" (List.map S.to_string (S.signs text)) = text)
    text;
  let route network name = { S.network; name } in
  let gr = route S.National "GR 5 · A: b" and lake = route S.Local "Lake" in
  let label =
    S.label
      [
        ("white:red_bar", gr);
        ("#i:=EV6", route S.International "");
        ("white:red_bar", lake);
        ("white:red_bar", lake);
        ("blue:=1", lake);
        ("blue:=2", lake);
      ]
  in
  let shown, note = S.split label in
  check "route sign: a label's signs, each once, three at most"
    (shown = "white:red_bar|#i:=EV6|blue:=1"
    && List.map S.to_string (S.signs label)
       = List.map S.to_string (S.signs shown))
    (String.escaped label);
  check "route sign: and their routes"
    (S.routes note = [ [ gr; lake ]; [ route S.International "" ]; [ lake ] ]
    && S.routes "" = []
    && S.split "white:red_bar" = ("white:red_bar", ""))
    (String.escaped note);
  let called ?name ?ref ?from ?to_ want =
    let got = S.route_name ?name ?ref ?from ?to_ () in
    check ("route name: " ^ want) (got = want) got
  in
  called ~name:"Sentier du Nord" ~ref:"GR 5" "GR 5 · Sentier du Nord";
  called ~name:"Sentier GR®5 Nord" ~ref:"GR 5" "Sentier GR®5 Nord";
  called ~name:"Circuit 12" ~ref:"1" "1 · Circuit 12";
  called ~name:"Circuit 12" ~ref:"2" "2 · Circuit 12";
  called ~name:" A|B\tC" "A B C";
  called ~ref:"V50" ~from:"A" ~to_:"B" "V50";
  called ~from:"A" ~to_:"B" "A – B";
  called ~from:"A" "";
  check "route name: cut between characters"
    (S.route_name ~name:(String.concat "" (List.init 150 (fun _ -> "é"))) ()
    = String.concat "" (List.init 100 (fun _ -> "é")) ^ "…")
    "";
  let style =
    Osm_render.Label_style.classes.(Osm_render.Label_style.index S.hiking).style
  in
  let measure = String.fold_left (fun a _ -> a +. (0.6 *. style.size_px)) 0. in
  List.iter
    (fun t ->
      check
        ("route sign: widths of " ^ t)
        (S.least_width style t <= S.total_width style measure t
        && S.total_width style measure t <= S.guess_width style t)
        "")
    [ "white:red_bar"; "#i:=EV6"; text ];
  check "route sign: the one at a place"
    (List.map (S.index_at style measure text) [ -100.; -1.; 100. ] = [ 0; 1; 2 ]
    && S.index_at style measure "white:red_bar" 9. = 0)
    "";
  check "route sign: shown with its routes"
    (Map_theme.shows_label (true, false) S.cycling
    && (not (Map_theme.shows_label (true, false) S.hiking_major))
    && Map_theme.shows_label (false, false) "city")
    ""

(* The summits, passes, stations and airports shown before the other points of interest
   ({!Pois.landmarks}). *)
let test_landmarks () =
  let module S = Osm_render.Poi_style in
  let summit ele = [ ("natural", "peak"); ("name", "x"); ("ele", ele) ]
  and pass ele = [ ("mountain_pass", "yes"); ("name", "x"); ("ele", ele) ]
  and saddle = [ ("natural", "saddle"); ("name", "x"); ("ele", "3000") ]
  and halt = [ ("railway", "halt"); ("name", "x"); ("wikidata", "Q1") ]
  and station = [ ("railway", "station"); ("name", "x"); ("wikidata", "Q1") ]
  and metro =
    [ ("railway", "station"); ("station", "light_rail"); ("name", "x") ]
  and airfield = [ ("aeroway", "aerodrome"); ("name", "x") ]
  and airport = [ ("aeroway", "aerodrome"); ("name", "x"); ("iata", "XXX") ]
  and terminal = [ ("aeroway", "terminal"); ("name", "x"); ("iata", "XXX") ] in
  let cat tags = S.classify ~named:true tags in
  let detail tags = S.detail ~cat:(cat tags) tags in
  let zooms tags = S.landmark_zooms ~cat:(cat tags) ~detail:(detail tags) in
  let all =
    [
      summit "4806";
      summit "8849";
      summit "120";
      summit "x";
      pass "5800";
      pass "x";
      saddle;
      halt;
      station;
      metro;
      airfield;
      airport;
      terminal;
    ]
  in
  check "landmarks: below 500, no later than their group, from zoom 10"
    (List.for_all
       (fun tags ->
         let c = cat tags in
         let earliest, latest = zooms tags in
         S.is_landmark c
         && detail tags >= 0
         && detail tags < 500
         && earliest <= latest
         && earliest >= S.first_landmark_zoom
         && latest <= S.group_zoom S.categories.(c).group)
       all)
    (String.concat " " (List.map (fun t -> string_of_int (detail t)) all));
  check "landmarks: by elevation, a pass before a saddle; the known ones first"
    (detail (summit "4806") > detail (summit "4748")
    && detail (summit "120") > detail (summit "x")
    && detail (pass "2642") > detail (pass "1000")
    && detail (pass "1000") > detail saddle
    && fst (zooms (summit "x")) = 14.
    && fst (zooms (summit "120")) = 12.5
    && fst (zooms (summit "700")) = 11.5
    && fst (zooms (summit "1000")) = 10.5
    && fst (zooms (pass "300")) = 13.
    && fst (zooms saddle) > fst (zooms (pass "1000"))
    && fst (zooms station) < fst (zooms halt)
    && fst (zooms station) < fst (zooms metro)
    && fst (zooms airport) < fst (zooms airfield)
    && fst (zooms terminal) = 14.)
    "";
  (* Along the equator, metres: a summit of 3,000 m, one of 2,900 m 1 km away, a
     volcano of 3,500 m 60 km away, a pass beside the first. *)
  let rows =
    [|
      (summit "3000", 0.);
      (summit "2900", 1_000.);
      ([ ("natural", "volcano"); ("name", "x"); ("ele", "3500") ], 60_000.);
      (pass "2000", 10.);
      (summit "2000", 60_100.);
    |]
  in
  let get f = Array.map f rows in
  let priority (tags, _) =
    S.priority ~cat:(cat tags) ~group:S.categories.(cat tags).group ~named:true
      ~ground_m2:0.
    + detail tags
  in
  let z =
    Osm_render.Pois.landmark_zooms
      ~cls:(get (fun (t, _) -> Osm_render.Label_style.count + cat t))
      ~priority:(get priority)
      ~earliest:(get (fun (t, _) -> fst (zooms t)))
      ~latest:(get (fun (t, _) -> snd (zooms t)))
      ~osm_type:(get (fun _ -> 0))
      ~osm_id:(Array.init (Array.length rows) succ)
      ~lon:(get (fun (_, x) -> int_of_float (x /. 111_319.5 *. 1e7)))
      ~lat:(get (fun _ -> 0))
  in
  check "landmarks: the highest of the neighbours first, each kind on its own"
    (z.(0) = 10.5 && z.(1) = 14. && z.(2) = 10.5 && z.(3) = 11. && z.(4) = 14.)
    (String.concat " " (Array.to_list (Array.map string_of_float z)))

let () =
  test_landmarks ();
  test_smooth ();
  test_route_sign ();
  test_tier_paths ();
  test_wrap ();
  test_poi_icon_fallback ();
  test_primitives ();
  test_placement ();
  test_chain ();
  test_instances ();
  test_two_pass ();
  test_kept_band ();
  test_summits ();
  test_rotation ();
  test_trees ();
  test_kept_class ();
  test_format ();
  test_format_v2 ();
  test_style ();
  test_isolation ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
