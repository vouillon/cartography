(* How much polygon boundary neighbouring features share point for point (M6c, before
   deciding whether to port the arc sharing of clc_codec): for each zoom tier, over the
   area features of the tier's classes (closed rings), the share of ring edges (count and
   length) that another feature's ring also has, reversed (two neighbours, each with its
   interior on its own side) or in the same direction (a feature inside another touching
   its boundary, e.g. a building on the edge of its landuse), by group of classes of the
   two features.

     shared_edges DB [WORK_DB]

   DB: an assembled database (geometry tables): the features before simplification.
   WORK_DB (optional): a database holding the tier tables render/tier<k> (osmq
   render-chunks --work): the same after simplification and shattering (pieces of one
   feature are not neighbours of each other), which says how much sharing survives the
   per-feature simplification (where it does not, simplified neighbours may show cracks
   or overlaps). *)

open Engine
module Tiers = Osm_render.Tiers
module Style = Osm_render.Style

let group cls =
  match Style.name cls with
  | "building" | "building_major" | "building_light" -> "building"
  | "residential" | "commercial" | "industrial" | "farmland" | "orchard"
  | "vineyard" | "allotments" | "quarry" | "brownfield" | "institution"
  | "power_substation" ->
      "landuse"
  | "wood" | "wood_conifer" | "wood_mixed" | "scrub" | "grass" | "heath"
  | "park" | "cemetery" | "rock" | "sand" | "glacier" | "water"
  | "water_intermittent" | "swimming_pool" | "scree" | "shingle" ->
      "natural"
  | "admin_national" | "admin_boundary" | "admin_local" -> "admin"
  | _ -> "other"

let groups = [| "landuse"; "natural"; "building"; "admin"; "other" |]
let group_index g = Option.get (Array.find_index (( = ) g) groups)

(* Growable int arrays. *)
module G = struct
  type t = { mutable a : int array; mutable n : int }

  let create () = { a = Array.make 4096 0; n = 0 }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) 0 in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    t.a.(t.n) <- x;
    t.n <- t.n + 1
end

type edges = {
  u : G.t;
  v : G.t;
  forward : G.t;
  feature : G.t;
  cls : G.t;
  len : G.t (* centimetres *);
}

let ints = Type.(list int)

(* Points packed into one int: (lon - lon0) * 2^31 + (lat - lat0), with lat - lat0 <
   1.8e9 < 2^31 and lon - lon0 < 2^31 for longitudes within 107 degrees of 0 (63-bit
   ints). *)
let lon0 = -(1 lsl 30)
let lat0 = -900_000_000

let pack x y =
  if x - lon0 < 0 || x - lon0 >= 1 lsl 31 then
    failwith "shared_edges: longitude beyond 107 degrees";
  ((x - lon0) lsl 31) lor (y - lat0)

let metres x0 y0 x1 y1 =
  let lat = float (y0 + y1) /. 2e7 *. Float.pi /. 180. in
  let dx = float (x1 - x0) *. 1e-7 *. 111_320. *. cos lat
  and dy = float (y1 - y0) *. 1e-7 *. 110_574. in
  Float.hypot dx dy

(* The ring edges of the area features of a query (rows with cls, closed, lons, lats,
   parts, and a feature identity). *)
let collect q ~identity =
  let e =
    {
      u = G.create ();
      v = G.create ();
      forward = G.create ();
      feature = G.create ();
      cls = G.create ();
      len = G.create ();
    }
  in
  let ids = Hashtbl.create 65536 in
  Q.iter_rows
    (fun r ->
      let get n ty = Row.get r (col ~ty n) in
      if get "closed" Type.bool then begin
        let cls = get "cls" Type.int in
        let key = identity r in
        let fid =
          match Hashtbl.find_opt ids key with
          | Some i -> i
          | None ->
              let i = Hashtbl.length ids in
              Hashtbl.add ids key i;
              i
        in
        let xs = Array.of_list (get "lons" ints)
        and ys = Array.of_list (get "lats" ints) in
        let parts = Array.of_list (get "parts" ints) in
        for k = 0 to Array.length parts - 2 do
          let a = parts.(k) and n = parts.(k + 1) - parts.(k) in
          for i = 0 to n - 1 do
            let j = if i = n - 1 then a else a + i + 1 in
            let p = pack xs.(a + i) ys.(a + i) and q = pack xs.(j) ys.(j) in
            if p <> q then begin
              G.add e.u (min p q);
              G.add e.v (max p q);
              G.add e.forward (Bool.to_int (p < q));
              G.add e.feature fid;
              G.add e.cls cls;
              G.add e.len
                (int_of_float
                   (100. *. metres xs.(a + i) ys.(a + i) xs.(j) ys.(j)))
            end
          done
        done
      end)
    q;
  e

(* Per group g: [| edges; length; reversed edges; reversed length; same-direction edges;
   same length |], and per (g, other group): shared edges (either way). *)
let analyse e =
  let n = e.u.n in
  let idx = Array.init n Fun.id in
  let u = e.u.a and v = e.v.a in
  Array.stable_sort
    (fun i j ->
      let c = Int.compare u.(i) u.(j) in
      if c <> 0 then c else Int.compare v.(i) v.(j))
    idx;
  let ng = Array.length groups in
  let tot = Array.make_matrix ng 6 0 and pair = Array.make_matrix ng ng 0 in
  let by_class = Hashtbl.create 64 in
  let i = ref 0 in
  while !i < n do
    let j = ref (!i + 1) in
    while
      !j < n && u.(idx.(!j)) = u.(idx.(!i)) && v.(idx.(!j)) = v.(idx.(!i))
    do
      incr j
    done;
    for a = !i to !j - 1 do
      let x = idx.(a) in
      let g = group_index (group e.cls.a.(x)) in
      let l = e.len.a.(x) in
      (* Another feature with this edge: reversed preferred. *)
      let rev = ref (-1) and same = ref (-1) in
      for b = !i to !j - 1 do
        let y = idx.(b) in
        if e.feature.a.(y) <> e.feature.a.(x) then
          if e.forward.a.(y) <> e.forward.a.(x) then (if !rev < 0 then rev := y)
          else if !same < 0 then same := y
      done;
      let t = tot.(g) in
      t.(0) <- t.(0) + 1;
      t.(1) <- t.(1) + l;
      let c = e.cls.a.(x) in
      let cs =
        match Hashtbl.find_opt by_class c with
        | Some s -> s
        | None ->
            let s = Array.make 3 0 in
            Hashtbl.add by_class c s;
            s
      in
      cs.(0) <- cs.(0) + 1;
      if !rev >= 0 then begin
        t.(2) <- t.(2) + 1;
        t.(3) <- t.(3) + l;
        cs.(1) <- cs.(1) + 1
      end
      else if !same >= 0 then begin
        t.(4) <- t.(4) + 1;
        t.(5) <- t.(5) + l;
        cs.(2) <- cs.(2) + 1
      end;
      let o = if !rev >= 0 then !rev else !same in
      if o >= 0 then begin
        let h = group_index (group e.cls.a.(o)) in
        pair.(g).(h) <- pair.(g).(h) + 1
      end
    done;
    i := !j
  done;
  (tot, pair, by_class)

let pct a b =
  if b = 0 then "-" else Printf.sprintf "%.1f%%" (100. *. float a /. float b)

let report title e =
  let tot, pair, by_class = analyse e in
  Printf.printf "\n%s: %d ring edges\n\n" title e.u.n;
  Printf.printf
    "| group | edges | km | reversed (edges) | reversed (length) | same \
     direction (edges) | %s |\n"
    (String.concat " | "
       (Array.to_list (Array.map (fun g -> "with " ^ g) groups)));
  Printf.printf "| :-- | --: | --: | --: | --: | --: |%s\n"
    (String.concat "" (List.init (Array.length groups) (fun _ -> " --: |")));
  Array.iteri
    (fun g name ->
      let t = tot.(g) in
      if t.(0) > 0 then
        Printf.printf "| %s | %d | %.0f | %s | %s | %s | %s |\n" name t.(0)
          (float t.(1) /. 1e5)
          (pct t.(2) t.(0))
          (pct t.(3) t.(1))
          (pct t.(4) t.(0))
          (String.concat " | "
             (Array.to_list (Array.map (fun c -> pct c t.(0)) pair.(g)))))
    groups;
  let all = Array.fold_left (fun a t -> a + t.(0)) 0 tot
  and sh = Array.fold_left (fun a t -> a + t.(2) + t.(4)) 0 tot in
  Printf.printf "| all | %d | %.0f | %s | %s | %s | |\n" all
    (float (Array.fold_left (fun a t -> a + t.(1)) 0 tot) /. 1e5)
    (pct (Array.fold_left (fun a t -> a + t.(2)) 0 tot) all)
    (pct
       (Array.fold_left (fun a t -> a + t.(3)) 0 tot)
       (Array.fold_left (fun a t -> a + t.(1)) 0 tot))
    (pct (Array.fold_left (fun a t -> a + t.(4)) 0 tot) all);
  Printf.printf "\nby class (shared either way): %s (%s of all edges)\n"
    (Hashtbl.fold (fun c s acc -> (s.(0), c, s) :: acc) by_class []
    |> List.sort compare |> List.rev
    |> List.filteri (fun i _ -> i < 10)
    |> List.map (fun (_, c, s) ->
        Printf.sprintf "%s %s rev + %s same of %d" (Style.name c)
          (pct s.(1) s.(0))
          (pct s.(2) s.(0))
          s.(0))
    |> String.concat ", ")
    (pct sh all)

let () =
  match Array.to_list Sys.argv with
  | _ :: db :: rest ->
      let db = Db.open_ db in
      let tables = Osm_render.Build.tables_of_db db in
      let work = match rest with [ w ] -> Some (Db.open_ w) | _ -> None in
      let cls_col = col ~ty:Type.int "cls" in
      Array.iteri
        (fun k (tier : Tiers.tier) ->
          let source =
            Tiers.classified tables
            |> Q.filter
                 (E.func1 "in_tier" Type.int Type.bool (Tiers.in_tier tier)
                    cls_col)
          in
          let identity r =
            ( Row.get r (col ~ty:Type.string "osm_type"),
              Row.get r (col ~ty:Type.int "osm_id") )
          in
          report
            (Printf.sprintf "tier %d (zooms %g-%g), before simplification" k
               tier.min_zoom tier.max_zoom)
            (collect source ~identity);
          Option.iter
            (fun w ->
              let path = Printf.sprintf "render/tier%d" k in
              match Db.table w path ~def:Tiers.Feature.def with
              | t ->
                  report
                    (Printf.sprintf "tier %d, after simplification (%s)" k path)
                    (collect (Q.scan t) ~identity)
              | exception _ ->
                  Printf.printf "\n(no %s in the work database)\n" path)
            work)
        Tiers.defaults
  | _ ->
      prerr_endline "usage: shared_edges DB [WORK_DB]";
      exit 2
