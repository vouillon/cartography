open Js_of_ocaml
module Int_tbl = Hashtbl.Make (Int)

type blend = { parent : int; mask : int; u : float; v : float; scale : float }
(** Coarser payload under a detail tile. Mask bits in order from low to high are
    W, E, N, S, NW, NE, SW, SE, in the detail tile's native grid. The high byte
    uses the same order for short transitions at sparse holes. *)

type tile = {
  z : int;
  x : int;
  y : int;
  level : int;
  index : int;
  blend : blend option;
}

type pack = {
  source : Dem_source.t;
  base : int;
  lookup : int Int_tbl.t array;
  previous : Dem_source.tile list array;
}

type t = {
  retain : bool;
  packs : pack list;
  lo : int;
  hi : int;
  count : int;
  mutable changes : int;
}

let levels t = (t.lo, t.hi)
let count t = t.count
let changes t = t.changes

let stats t =
  List.fold_left
    (fun (pages, requests) p ->
      let n, r = Dem_source.stats p.source in
      (pages + n, requests + r))
    (0, 0) t.packs

(* z <= 15: the packed x,y pair fits a 31-bit OCaml int. *)
let key x y = (y lsl 15) lor x

let add ?(aside = 0) p (v : Dem_source.tile) =
  let index = if v.index < 0 then -1 else p.base + v.index in
  Int_tbl.replace p.lookup.(v.z + (16 * aside)) (key v.x v.y) index

let open_packs ~labels ~store ~urls ~on_ready ~on_tile ~on_failure ~on_error =
  (* Always track inline flat tiles so same-pack ancestor fallback does not fall
     through flat oceans or lakes to coarser zooms. *)
  let include_flat = true in
  let open_one url =
    let ready, resolve, _ = Promise.with_resolvers () in
    (* Bind worker callbacks to the same disjoint range as the directory.
       No decode is requested until all offsets have been assigned. *)
    let base = ref 0 in
    Dem_source.open_pack ~labels ~include_flat ~store ~url
      ~on_ready:(fun source -> resolve (Some (source, base)))
      ~on_tile:(fun d -> on_tile { d with index = !base + d.index })
      ~on_failure:(fun i -> on_failure (!base + i))
      ~on_error:(fun reason ->
        Gl.report ("relief: " ^ reason);
        resolve None);
    ready
  in
  ignore
    (Promise.all (List.map open_one urls)
    |> Promise.map (fun results ->
        let next = ref 0 and lo = ref 15 and hi = ref 0 in
        let mount (source, base) =
          let l, h = Dem_source.levels source in
          lo := min !lo l;
          hi := max !hi h;
          base := !next;
          let n = Dem_source.count source in
          if n > max_int - !next then failwith "too many mounted DEM payloads";
          next := !next + n;
          let p =
            {
              source;
              base = !base;
              lookup = Array.init 48 (fun _ -> Int_tbl.create 16);
              previous = Array.make 48 [];
            }
          in
          Array.iter (add p) (Dem_source.tiles source);
          p
        in
        let packs = List.map mount (List.filter_map Fun.id results) in
        if List.is_empty packs then on_error "could not mount terrain"
        else
          let retain =
            labels
            && List.exists
                 (fun p ->
                   let l, h = Dem_source.levels p.source in
                   l < h || h < !hi)
                 packs
          in
          on_ready
            { retain; packs; lo = !lo; hi = !hi; count = !next; changes = 0 })
    |> Promise.catch (fun _ ->
        on_error "could not mount terrain";
        Promise.resolve ()))

(* Those of the reserve too ({!Relief.coarser}): there once the map is zoomed out. *)
let find t z x y =
  if z < 0 || z >= 16 then None
  else
    let k = key x y in
    List.find_map
      (fun p ->
        match Int_tbl.find_opt p.lookup.(z) k with
        | Some _ as hit -> hit
        | None -> (
            match Int_tbl.find_opt p.lookup.(z + 16) k with
            | Some _ as hit -> hit
            | None -> Int_tbl.find_opt p.lookup.(z + 32) k))
      t.packs

let prepare ~aside t p level left top right bottom ~on_change =
  if not (Dem_source.paged p.source) then true
  else
    match
      Dem_source.window ~aside p.source level left top right bottom ~on_change
    with
    | None -> false
    | Some (hits, _) ->
        let place = level + (16 * aside) in
        if hits != p.previous.(place) then (
          p.previous.(place) <- hits;
          t.changes <- t.changes + 1;
          Int_tbl.clear p.lookup.(place);
          List.iter (add ~aside p) hits);
        true

(* Candidates are sorted by descending native zoom, then URL order. *)
let lookup ~aside candidates z x y =
  List.find_map
    (fun (level, p) ->
      let dz = z - level in
      if dz < 0 then None
      else
        let slot =
          if Dem_source.paged p.source then level + (16 * aside) else level
        in
        Option.map
          (fun index -> (level, index, p.source))
          (Int_tbl.find_opt p.lookup.(slot) (key (x lsr dz) (y lsr dz))))
    candidates

(* Use native neighbours, even if the tile is drawn as several subquads.
   A diagonal-only contact rounds the inside corner of an L-shaped extract.
   Missing coverage and inline constants are not surfaces to blend with. *)
let transition ~aside candidates source level x y =
  if level = 0 then None
  else
    match lookup ~aside candidates (level - 1) (x lsr 1) (y lsr 1) with
    | Some (zoom, parent, _) when parent >= 0 ->
        let n = 1 lsl level in
        let bit flag dx dy =
          let x = x + dx and y = y + dy in
          if x < 0 || y < 0 || x >= n || y >= n then 0
          else
            match lookup ~aside candidates level x y with
            | Some (z, i, _) when z = zoom && i >= 0 ->
                (* The source-distance fade is already in the heights around
                   sparse holes. Match only the last two texels to the base. *)
                if Dem_source.inside_footprint source level x y then flag lsl 8
                else flag
            | _ -> 0
        in
        let mask =
          bit 1 (-1) 0 lor bit 2 1 0 lor bit 4 0 (-1) lor bit 8 0 1
          lor bit 16 (-1) (-1) lor bit 32 1 (-1) lor bit 64 (-1) 1
          lor bit 128 1 1
        in
        if mask = 0 then None
        else
          let n = 1 lsl (level - zoom) in
          let offset i = float (i mod n) /. float n in
          Some
            { parent; mask; u = offset x; v = offset y; scale = 1. /. float n }
    | _ -> None

type window = Pending | Too_many | Ready of tile list

let window ?(aside = 0) t z left top right bottom ~capacity ~on_change =
  if z < 0 || z >= 16 || left >= right || top >= bottom then Ready []
  else if float (right - left) *. float (bottom - top) >. 1024. then Too_many
  else
    let avail =
      List.filter (fun p -> fst (Dem_source.levels p.source) <= z) t.packs
    in
    match avail with
    | [] -> Ready []
    | _ -> (
        let min_lo =
          List.fold_left
            (fun acc p -> min acc (fst (Dem_source.levels p.source)))
            z avail
        in
        let multi_level =
          min_lo < z
          || List.exists (fun p -> snd (Dem_source.levels p.source) < z) avail
        in
        (* One directory cell of context keeps masks stable across pans and
           detects missing neighbours for same-pack or cross-pack fallback. *)
        let halo = if multi_level then 1 else 0 in
        let prepare_level lvl p =
          let dz = z - lvl and n = 1 lsl lvl in
          let down v = max 0 ((v lsr dz) - halo)
          and up v = min n (((v - 1) lsr dz) + 1 + halo) in
          prepare ~aside t p lvl (down left) (down top) (up right) (up bottom)
            ~on_change
        in
        let needs_more candidates =
          let missing = ref false in
          for y = top to bottom - 1 do
            for x = left to right - 1 do
              if not !missing then
                match lookup ~aside candidates z x y with
                | None -> missing := true
                | Some (lvl, index, _) when index >= 0 && lvl > min_lo -> (
                    let dz = z - lvl in
                    let cx = x lsr dz and cy = y lsr dz and n = 1 lsl lvl in
                    let exposed = ref false in
                    for dy = -1 to 1 do
                      for dx = -1 to 1 do
                        if (dx <> 0 || dy <> 0) && not !exposed then
                          let nx = cx + dx and ny = cy + dy in
                          if nx >= 0 && ny >= 0 && nx < n && ny < n then
                            match lookup ~aside candidates lvl nx ny with
                            | Some (nlvl, _, _) when nlvl = lvl -> ()
                            | _ -> exposed := true
                      done
                    done;
                    if !exposed then
                      match
                        lookup ~aside candidates (lvl - 1) (cx lsr 1) (cy lsr 1)
                      with
                      | Some _ -> ()
                      | None -> missing := true)
                | Some _ -> ()
            done
          done;
          !missing
        in
        (* Prepare levels top-down on demand: stop as soon as every visible cell
           and any boundary tile's blend parent are covered. *)
        let rec gather lvl acc =
          if lvl < min_lo then Some (List.rev acc)
          else
            let at_lvl =
              List.filter
                (fun p ->
                  let lo, hi = Dem_source.levels p.source in
                  lo <= lvl && lvl <= hi)
                avail
            in
            if List.is_empty at_lvl then gather (lvl - 1) acc
            else
              let ready =
                List.fold_left
                  (fun ok p ->
                    let r = prepare_level lvl p in
                    ok && r)
                  true at_lvl
              in
              if not ready then None
              else
                let acc =
                  List.fold_left (fun a p -> (lvl, p) :: a) acc at_lvl
                in
                let candidates = List.rev acc in
                if lvl > min_lo && needs_more candidates then
                  gather (lvl - 1) acc
                else Some candidates
        in
        match gather z [] with
        | None -> Pending
        | Some candidates ->
            let mixed =
              match candidates with
              | [] -> false
              | (first, _) :: rest ->
                  List.exists (fun (lvl, _) -> lvl <> first) rest
            in
            let hits = ref [] and distinct = Int_tbl.create 16 in
            let add_hit level x y index blend =
              if index >= 0 then (
                Int_tbl.replace distinct index ();
                Option.iter
                  (fun b -> Int_tbl.replace distinct b.parent ())
                  blend;
                hits := { z; x; y; level; index; blend } :: !hits)
            in
            for y = top to bottom - 1 do
              for x = left to right - 1 do
                match lookup ~aside candidates z x y with
                | Some (level, index, source) when index >= 0 ->
                    let dz = z - level in
                    let blend =
                      if mixed then
                        transition ~aside candidates source level (x lsr dz)
                          (y lsr dz)
                      else None
                    in
                    add_hit level x y index blend
                | _ -> ()
              done
            done;
            if Int_tbl.length distinct > capacity then Too_many else Ready !hits
        )

let request t ~wanted indices =
  List.iter
    (fun p ->
      let ids =
        List.filter_map
          (fun i ->
            let j = i - p.base in
            if j >= 0 && j < Dem_source.count p.source then Some j else None)
          indices
      in
      if not (List.is_empty ids) then
        Dem_source.request p.source ~retain:t.retain
          ~wanted:(fun i -> wanted (i + p.base))
          ids)
    t.packs

let blended_labels t index b ~detail ~parent ~width =
  let p =
    List.find
      (fun p -> index >= p.base && index - p.base < Dem_source.count p.source)
      t.packs
  in
  Dem_source.blended_labels p.source ~detail ~parent ~width ~x:b.u ~y:b.v
    ~scale:b.scale ~mask:b.mask

let region t frame bounds =
  let halo =
    List.exists
      (fun p ->
        let l, h = Dem_source.levels p.source in
        l < h || h < t.hi)
      t.packs
  in
  Promise.all
    (List.map (fun p -> Dem_source.region p.source ~halo frame bounds) t.packs)
  |> Promise.map List.concat
