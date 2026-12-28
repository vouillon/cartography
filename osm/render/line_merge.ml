open Engine
module F = Osm_geometry.Feature_tables
module Rules = Osm_geometry.Rules

let min (a : int) (b : int) = if a <= b then a else b
let max (a : int) (b : int) = if a >= b then a else b

(* ---- Pairing the ends at a node ---- *)

type end_ = { way : int; last : bool; dx : float; dy : float }

let compare_end a b =
  let c = Int.compare a.way b.way in
  if c <> 0 then c else Bool.compare a.last b.last

(* The cosine of the angle between two directions out of the node: -1 for a straight
   continuation, 1 for a U-turn. A direction of length 0 (a way whose vertices all lie on
   the node) scores 2, after every other pair. *)
let score a b =
  let na = Float.hypot a.dx a.dy and nb = Float.hypot b.dx b.dy in
  if na =. 0. || nb =. 0. then 2.
  else ((a.dx *. b.dx) +. (a.dy *. b.dy)) /. (na *. nb)

let pair ?(directed = false) ends =
  let ends = Array.copy ends in
  Array.sort compare_end ends;
  let n = Array.length ends in
  let candidates = ref [] in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      (* Directed (one-way) lines join head to tail only: the last node of one, the first
         of the other. *)
      if
        ends.(i).way <> ends.(j).way
        && ((not directed) || not (Bool.equal ends.(i).last ends.(j).last))
      then
        let s = if n = 2 then 0. else score ends.(i) ends.(j) in
        let s = if Float.is_nan s then 2. else s in
        candidates := (s, i, j) :: !candidates
    done
  done;
  (* Ties: by the ends' order (way, then first before last), as the pairs are generated. *)
  let candidates =
    List.sort
      (fun (s1, i1, j1) (s2, i2, j2) ->
        let c = Float.compare s1 s2 in
        if c <> 0 then c
        else
          let c = Int.compare i1 i2 in
          if c <> 0 then c else Int.compare j1 j2)
      !candidates
  in
  let used = Array.make n false in
  List.filter_map
    (fun (_, i, j) ->
      if used.(i) || used.(j) then None
      else begin
        used.(i) <- true;
        used.(j) <- true;
        Some (ends.(i), ends.(j))
      end)
    candidates

(* ---- Chains ---- *)

type place = { member : int; chain : int; seq : int; reversed : bool }

(* An end as one integer: [2 * way + last]. *)
let code way last = (2 * way) + Bool.to_int last
let way_of e = e asr 1
let is_last e = e land 1 = 1

(* On int arrays: France's largest group (every residential road of the country, a
   few million links) went through hash tables, boxed lists and polymorphic sorts. The
   ways linked are numbered densely in increasing order (end [2 * i + last] of way [i]),
   so that the output, one place per way, comes out in member order. *)
let chains_with_cycles ?(directed = false) links =
  let nl = Array.length links in
  let ways =
    let a = Array.make (2 * nl) 0 in
    Array.iteri
      (fun i (w, _, v, _) ->
        a.(2 * i) <- w;
        a.((2 * i) + 1) <- v)
      links;
    Int_sort.sort a;
    (* Distinct. *)
    let k = ref 0 in
    Array.iteri
      (fun i w ->
        if i = 0 || w <> a.(!k - 1) then begin
          a.(!k) <- w;
          incr k
        end)
      a;
    Array.sub a 0 !k
  in
  let k = Array.length ways in
  let index w =
    let lo = ref 0 and hi = ref (k - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if ways.(mid) < w then lo := mid + 1 else hi := mid
    done;
    !lo
  in
  let partner = Array.make (2 * k) (-1) in
  let link e f =
    let g = partner.(e) in
    if g >= 0 && g <> f then
      invalid_arg "Line_merge.chains: an end with two partners"
    else partner.(e) <- f
  in
  (* In the links' order, so that the first faulty link raises. *)
  Array.iter
    (fun (w, l, v, m) ->
      if w = v then invalid_arg "Line_merge.chains: a way linked to itself";
      let e = (2 * index w) + Bool.to_int l
      and f = (2 * index v) + Bool.to_int m in
      link e f;
      link f e)
    links;
  let visited = Array.make k false in
  let out =
    Array.make k ({ member = 0; chain = 0; seq = 0; reversed = false }, false)
  in
  let members = ref [||] and count = ref 0 in
  let add i rev =
    if !count = Array.length !members then begin
      let a = Array.make (max 16 (2 * !count)) (0, false) in
      Array.blit !members 0 a 0 !count;
      members := a
    end;
    !members.(!count) <- (i, rev);
    incr count
  in
  (* Walks from way [i], traversed backwards if [rev], until a free end or [i] again. *)
  let walk ~cycle i rev =
    count := 0;
    let i = ref i and rev = ref rev and go = ref true in
    while !go do
      visited.(!i) <- true;
      add !i !rev;
      let exit = (2 * !i) + Bool.to_int (not !rev) in
      let e = partner.(exit) in
      if e < 0 then go := false
      else begin
        let v = e lsr 1 in
        if visited.(v) then go := false
        else begin
          i := v;
          rev := e land 1 = 1
        end
      end
    done;
    (* The chain's id: its smallest way (ways are numbered in increasing order). *)
    let first = ref max_int in
    for s = 0 to !count - 1 do
      first := min !first (fst !members.(s))
    done;
    let chain = ways.(!first) in
    for seq = 0 to !count - 1 do
      let j, reversed = !members.(seq) in
      out.(j) <- ({ member = ways.(j); chain; seq; reversed }, cycle)
    done
  in
  (* Open chains, from their terminal of smaller id (directed: from the terminal whose
     first node is free, the chain's start, so that no member is reversed); then
     cycles, from their smallest way (unvisited ways are visited in increasing order). *)
  for i = 0 to k - 1 do
    if not visited.(i) then begin
      let first_free = partner.(2 * i) < 0
      and last_free = partner.((2 * i) + 1) < 0 in
      if first_free then walk ~cycle:false i false
      else if last_free && not directed then walk ~cycle:false i true
    end
  done;
  for i = 0 to k - 1 do
    if not visited.(i) then walk ~cycle:true i false
  done;
  out

(* Flat-array variant of [chains_with_cycles] taking packed end codes [2 * way + last],
   returning [(member, chain, seq, reversed_01, cycle_01)] directly with zero tuple or
   record allocations per link or way. *)
let chains_flat ?(directed = false) (raw_a : int array) (raw_b : int array) =
  let nl = Array.length raw_a in
  let ways =
    let a = Array.make (2 * nl) 0 in
    for i = 0 to nl - 1 do
      Array.unsafe_set a (2 * i) (way_of (Array.unsafe_get raw_a i));
      Array.unsafe_set a ((2 * i) + 1) (way_of (Array.unsafe_get raw_b i))
    done;
    Int_sort.sort a;
    let k = ref 0 in
    for i = 0 to (2 * nl) - 1 do
      let w = Array.unsafe_get a i in
      if i = 0 || w <> Array.unsafe_get a (!k - 1) then begin
        Array.unsafe_set a !k w;
        incr k
      end
    done;
    Array.sub a 0 !k
  in
  let k = Array.length ways in
  let index w =
    let lo = ref 0 and hi = ref (k - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi) lsr 1 in
      if Array.unsafe_get ways mid < w then lo := mid + 1 else hi := mid
    done;
    !lo
  in
  let partner = Array.make (2 * k) (-1) in
  let link e f =
    let g = Array.unsafe_get partner e in
    if g >= 0 && g <> f then
      invalid_arg "Line_merge.chains: an end with two partners"
    else Array.unsafe_set partner e f
  in
  for i = 0 to nl - 1 do
    let ea = Array.unsafe_get raw_a i and eb = Array.unsafe_get raw_b i in
    let w = way_of ea and v = way_of eb in
    if w = v then invalid_arg "Line_merge.chains: a way linked to itself";
    let e = (2 * index w) + (ea land 1) and f = (2 * index v) + (eb land 1) in
    link e f;
    link f e
  done;
  let visited = Array.make k false in
  let out_ch = Array.make k 0
  and out_sq = Array.make k 0
  and out_rv = Array.make k 0
  and out_cy = Array.make k 0 in
  let mem_idx = ref (Array.make 16 0)
  and mem_rev = ref (Array.make 16 0)
  and count = ref 0 in
  let add i rev =
    let c = !count in
    if c = Array.length !mem_idx then begin
      let cap = max 16 (2 * c) in
      let a = Array.make cap 0 and b = Array.make cap 0 in
      Array.blit !mem_idx 0 a 0 c;
      Array.blit !mem_rev 0 b 0 c;
      mem_idx := a;
      mem_rev := b
    end;
    Array.unsafe_set !mem_idx c i;
    Array.unsafe_set !mem_rev c rev;
    count := c + 1
  in
  let walk ~cycle i rev =
    count := 0;
    let i = ref i and rev = ref rev and go = ref true in
    while !go do
      Array.unsafe_set visited !i true;
      add !i !rev;
      let exit = (2 * !i) + (1 - !rev) in
      let e = Array.unsafe_get partner exit in
      if e < 0 then go := false
      else begin
        let v = e lsr 1 in
        if Array.unsafe_get visited v then go := false
        else begin
          i := v;
          rev := e land 1
        end
      end
    done;
    let mi = !mem_idx and mr = !mem_rev and n = !count in
    let first = ref max_int in
    for s = 0 to n - 1 do
      let j = Array.unsafe_get mi s in
      if j < !first then first := j
    done;
    let chain = Array.unsafe_get ways !first in
    for seq = 0 to n - 1 do
      let j = Array.unsafe_get mi seq in
      Array.unsafe_set out_ch j chain;
      Array.unsafe_set out_sq j seq;
      Array.unsafe_set out_rv j (Array.unsafe_get mr seq);
      Array.unsafe_set out_cy j cycle
    done
  in
  for i = 0 to k - 1 do
    if not (Array.unsafe_get visited i) then begin
      let first_free = Array.unsafe_get partner (2 * i) < 0
      and last_free = Array.unsafe_get partner ((2 * i) + 1) < 0 in
      if first_free then walk ~cycle:0 i 0
      else if last_free && not directed then walk ~cycle:0 i 1
    end
  done;
  for i = 0 to k - 1 do
    if not (Array.unsafe_get visited i) then walk ~cycle:1 i 0
  done;
  (ways, out_ch, out_sq, out_rv, out_cy)

let chains ?directed links = Array.map fst (chains_with_cycles ?directed links)

let concat members =
  match members with
  | [] -> ([||], [||])
  | _ ->
      let total = ref 0 and k = ref 0 in
      List.iter
        (fun (lons, lats, _) ->
          let n = Array.length lons in
          if Array.length lats <> n || n = 0 then
            invalid_arg "Line_merge.concat";
          total := !total + if !k = 0 then n else n - 1;
          incr k)
        members;
      let xs = Array.make !total 0 and ys = Array.make !total 0 in
      let pos = ref 0 in
      List.iteri
        (fun idx (lons, lats, reversed) ->
          let n = Array.length lons in
          let first_x = Array.unsafe_get lons (if reversed then n - 1 else 0)
          and first_y = Array.unsafe_get lats (if reversed then n - 1 else 0) in
          if idx > 0 then begin
            let p = !pos - 1 in
            if
              first_x <> Array.unsafe_get xs p
              || first_y <> Array.unsafe_get ys p
            then
              invalid_arg
                "Line_merge.concat: members do not share their junction vertex"
          end;
          let start = if idx = 0 then 0 else 1 in
          let p = ref !pos in
          if reversed then
            for i = start to n - 1 do
              let j = n - 1 - i in
              Array.unsafe_set xs !p (Array.unsafe_get lons j);
              Array.unsafe_set ys !p (Array.unsafe_get lats j);
              incr p
            done
          else
            for i = start to n - 1 do
              Array.unsafe_set xs !p (Array.unsafe_get lons i);
              Array.unsafe_set ys !p (Array.unsafe_get lats i);
              incr p
            done;
          pos := !p)
        members;
      (xs, ys)

(* ---- Runs: a joined line cut at its members' junctions ---- *)

(* Mercator metres per 1e-7 degree of longitude. *)
let unit_m = 2. *. Float.pi *. Map_format.Mercator.radius /. 360e7

let runs ~max_extent lons lats starts =
  let n = Array.length lons and k = Array.length starts in
  if n <> Array.length lats || k = 0 || starts.(0) <> 0 then
    invalid_arg "Line_merge.runs";
  let last_vertex i = if i + 1 < k then starts.(i + 1) else n - 1 in
  (* The box of member [i], in Mercator metres. Both [x] and [Mercator.y_of_lat] are
     strictly monotonic, so taking integer min/max first avoids per-vertex [tan]/[log]. *)
  let box i =
    let a = Array.unsafe_get starts i and b = last_vertex i in
    let lx0 = ref (Array.unsafe_get lons a)
    and lx1 = ref (Array.unsafe_get lons a) in
    let ly0 = ref (Array.unsafe_get lats a)
    and ly1 = ref (Array.unsafe_get lats a) in
    for v = a + 1 to b do
      let x = Array.unsafe_get lons v and y = Array.unsafe_get lats v in
      if x < !lx0 then lx0 := x;
      if x > !lx1 then lx1 := x;
      if y < !ly0 then ly0 := y;
      if y > !ly1 then ly1 := y
    done;
    ( float !lx0 *. unit_m,
      Map_format.Mercator.y_of_lat (float !ly0 *. 1e-7),
      float !lx1 *. unit_m,
      Map_format.Mercator.y_of_lat (float !ly1 *. 1e-7) )
  in
  let union (a0, b0, a1, b1) (c0, d0, c1, d1) =
    (Float.min a0 c0, Float.min b0 d0, Float.max a1 c1, Float.max b1 d1)
  in
  let fits (x0, y0, x1, y1) =
    x1 -. x0 <=. max_extent && y1 -. y0 <=. max_extent
  in
  if k = 1 || max_extent =. infinity then [ (0, k - 1) ]
  else begin
    let out = ref [] in
    let first = ref 0 and acc = ref (box 0) in
    for i = 1 to k - 1 do
      let b = box i in
      let u = union !acc b in
      if fits u then acc := u
      else begin
        out := (!first, i - 1) :: !out;
        first := i;
        acc := b
      end
    done;
    List.rev ((!first, k - 1) :: !out)
  end

let split_routes flags ways runs =
  List.concat_map
    (fun (a, b) ->
      let first = ref a and prev = ref (flags ways.(a)) and rev = ref [] in
      for i = a + 1 to b do
        let bits = flags ways.(i) in
        if bits <> !prev then begin
          rev := (!first, i - 1) :: !rev;
          first := i;
          prev := bits
        end
      done;
      List.rev ((!first, b) :: !rev))
    runs

(* ---- Tags ---- *)

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let state tags =
  let layer =
    match Option.bind (assoc_str "layer" tags) int_of_string_opt with
    | Some l -> max (-100) (min 100 l)
    | None -> 0
  in
  let flag k =
    match assoc_str k tags with
    | Some v -> not (String.equal v "no")
    | None -> false
  in
  ((layer + 100) * 4)
  + (2 * Bool.to_int (flag "bridge"))
  + Bool.to_int (flag "tunnel")

(* ---- Direction ---- *)

let reverse_if_backward ~cls tags l =
  if Layering.oneway cls tags < 0 then List.rev l else l

let oriented name cls (keys : string list E.t) values (l : int list E.t) =
  E.func name
    Type.(list int)
    [
      (Type.int, cls);
      (Type.(list string), keys);
      (Type.(list string), values);
      (Type.(list int), l);
    ]
    (fun c k v l -> reverse_if_backward ~cls:c (Rules.zip k v) l)

let directed_bucket ~cls b =
  b land Layering.oneway_bit <> 0 || Layering.sided cls

(* ---- The queries ---- *)

module Line = struct
  let def = Table.define "render_line"
  let osm_id = Table.int def "osm_id"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
  let state = Table.int def "state"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let complete = Table.bool def "complete"
end

let rev_in_place a =
  let n = Array.length a in
  for i = 0 to (n / 2) - 1 do
    let j = n - 1 - i in
    let tmp = Array.unsafe_get a i in
    Array.unsafe_set a i (Array.unsafe_get a j);
    Array.unsafe_set a j tmp
  done

(* The routes' lines have the ids of their ways plus 2^48 and 2^49. *)
let track_id way = way + (3 lsl 48)
let long_river_id way = way + (4 lsl 48)
let low_tunnel_id way = way + (5 lsl 48)

let classified_gen ~directed ~only_directed_classes (t : Build.tables) =
  let route_flags =
    if only_directed_classes then fun _ -> 0 else Build.route_networks t
  and long_river =
    if only_directed_classes then fun _ -> -1 else Build.long_river_class t
  in
  let source ~with_routes (module M : F.LINES) table =
    Q.scan table
    |> Q.flat_map_batch ~at_most_one:only_directed_classes "classify_line"
         Line.def
         [
           M.osm_id;
           M.tag_keys;
           M.tag_values;
           M.lons;
           M.lats;
           M.first_node;
           M.last_node;
           M.complete;
         ] (fun b out ->
           let osm_id_v = Slice.Int.of_slice (Batch.column b M.osm_id) in
           let kc =
             Slice.String_list_codes.of_slice (Batch.column b M.tag_keys)
           in
           let vc =
             Slice.String_list_codes.of_slice (Batch.column b M.tag_values)
           in
           let lons_c = Batch.column b M.lons in
           let lats_c = Batch.column b M.lats in
           let first_v = Slice.Int.of_slice (Batch.column b M.first_node) in
           let last_v = Slice.Int.of_slice (Batch.column b M.last_node) in
           let complete_v = Slice.Bool.of_slice (Batch.column b M.complete) in
           let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
           let track_class = Style.compile_track_class ~keys:kc ~values:vc in
           let low_tunnel = Style.compile_low_tunnel ~keys:kc ~values:vc in
           let lay = Layering.compile ~keys:kc ~values:vc in
           let line_meta = lay.line_meta_row in
           fun row ->
             let c = classify row in
             if
               c >= 0
               && ((not only_directed_classes)
                  || Layering.directed c || Layering.sided c)
             then begin
               let oid = Slice.Int.get osm_id_v row in
               let packed = line_meta ~directed c row in
               let ow = (packed land 3) - 1 in
               let b = (packed lsr 2) land 15 in
               let st = packed lsr 6 in
               let back = ow < 0 in
               let f = Slice.Int.get first_v row
               and l = Slice.Int.get last_v row in
               let comp = Slice.Bool.get complete_v row in
               if back then begin
                 let lons = Slice.get_int_array lons_c row
                 and lats = Slice.get_int_array lats_c row in
                 rev_in_place lons;
                 rev_in_place lats;
                 let o = Rows.record out in
                 Record.set_int o Line.osm_id oid;
                 Record.set_int o Line.cls c;
                 Record.set_int o Line.bucket b;
                 Record.set_int o Line.state st;
                 Record.set_int_array o Line.lons lons;
                 Record.set_int_array o Line.lats lats;
                 Record.set_int o Line.first_node l;
                 Record.set_int o Line.last_node f;
                 Record.set_bool o Line.complete comp;
                 Rows.commit out
               end
               else begin
                 let o = Rows.record out in
                 Record.set_int o Line.osm_id oid;
                 Record.set_int o Line.cls c;
                 Record.set_int o Line.bucket b;
                 Record.set_int o Line.state st;
                 Record.copy_from o Line.lons lons_c row;
                 Record.copy_from o Line.lats lats_c row;
                 Record.set_int o Line.first_node f;
                 Record.set_int o Line.last_node l;
                 Record.set_bool o Line.complete comp;
                 Rows.commit out
               end;
               (if not only_directed_classes then
                  let tc = track_class row c in
                  if tc >= 0 then begin
                    let packed = line_meta ~directed tc row in
                    let o = Rows.record out in
                    Record.set_int o Line.osm_id (track_id oid);
                    Record.set_int o Line.cls tc;
                    Record.set_int o Line.bucket ((packed lsr 2) land 15);
                    Record.set_int o Line.state (packed lsr 6);
                    Record.copy_from o Line.lons lons_c row;
                    Record.copy_from o Line.lats lats_c row;
                    Record.set_int o Line.first_node f;
                    Record.set_int o Line.last_node l;
                    Record.set_bool o Line.complete comp;
                    Rows.commit out
                  end);
               if with_routes then
                 let rf = route_flags oid and river = long_river oid in
                 let tunnel = low_tunnel row c in
                 if rf <> 0 || river >= 0 || tunnel >= 0 then begin
                   let emit rc id =
                     if rc >= 0 then begin
                       let o = Rows.record out in
                       Record.set_int o Line.osm_id id;
                       Record.set_int o Line.cls rc;
                       Record.set_int o Line.bucket 0;
                       Record.set_int o Line.state 0;
                       Record.copy_from o Line.lons lons_c row;
                       Record.copy_from o Line.lats lats_c row;
                       Record.set_int o Line.first_node f;
                       Record.set_int o Line.last_node l;
                       Record.set_bool o Line.complete comp;
                       Rows.commit out
                     end
                   in
                   emit (Build.route_class rf ~cycle:true) (oid + (1 lsl 48));
                   emit (Build.route_class rf ~cycle:false) (oid + (2 lsl 48));
                   emit river (long_river_id oid);
                   emit tunnel (low_tunnel_id oid)
                 end
             end)
    |> Q.select
         [
           Line.osm_id;
           Line.cls;
           Line.bucket;
           Line.state;
           Line.lons;
           Line.lats;
           Line.first_node;
           Line.last_node;
           Line.complete;
         ]
  in
  let sources =
    if only_directed_classes then
      [ source ~with_routes:false (module F.Lines) t.lines ]
    else
      [
        source ~with_routes:true (module F.Lines) t.lines;
        source ~with_routes:false (module F.Coastlines) t.coastlines;
      ]
  in
  Q.union sources |> Q.bind Line.def

let classified ?(directed = true) t =
  classified_gen ~directed ~only_directed_classes:false t

module Int_tbl = Hashtbl.Make (Int)

module End = struct
  let def = Table.define "line_end"
  let node = Table.int def "node"
  let code = Table.int def "end"
  let dx = Table.float def "dx"
  let dy = Table.float def "dy"
  let cell = Table.int def "cell"
  let bridge = Table.int def "bridge"
end

module Link = struct
  let def = Table.define "line_link"
  let a = Table.list def Type.int "a"
  let b = Table.list def Type.int "b"
  let bridge = Table.list def Type.int "bridge"
  let cell = Table.int def "link_cell"
end

module Pass1 = struct
  let def = Table.define "line_pass1"
  let f_member = Table.list def Type.int "f_member"
  let f_chain = Table.list def Type.int "f_chain"
  let f_seq = Table.list def Type.int "f_seq"
  let f_reversed = Table.list def Type.int "f_reversed"
  let f_cycle = Table.list def Type.int "f_cycle"
  let d_a = Table.list def Type.int "d_a"
  let d_b = Table.list def Type.int "d_b"
  let d_br = Table.list def Type.int "d_br"
end

module Pass2_in = struct
  let def = Table.define "line_pass2_in"
  let key = Table.int def "pass2_key"
  let f_member = Table.list def Type.int "p2_member"
  let f_chain = Table.list def Type.int "p2_chain"
  let f_seq = Table.list def Type.int "p2_seq"
  let f_reversed = Table.list def Type.int "p2_reversed"
  let f_cycle = Table.list def Type.int "p2_cycle"
  let d_a = Table.list def Type.int "p2_a"
  let d_b = Table.list def Type.int "p2_b"
  let d_br = Table.list def Type.int "p2_br"
end

module Pass2 = struct
  let def = Table.define "line_pass2"
  let f_member = Table.list def Type.int "s2_member"
  let f_chain = Table.list def Type.int "s2_chain"
  let f_seq = Table.list def Type.int "s2_seq"
  let f_reversed = Table.list def Type.int "s2_reversed"
  let f_cycle = Table.list def Type.int "s2_cycle"
  let d_a = Table.list def Type.int "s2_a"
  let d_b = Table.list def Type.int "s2_b"
end

module Pass3_in = struct
  let def = Table.define "line_pass3_in"
  let key = Table.int def "pass3_key"
  let f_member = Table.list def Type.int "p3_member"
  let f_chain = Table.list def Type.int "p3_chain"
  let f_seq = Table.list def Type.int "p3_seq"
  let f_reversed = Table.list def Type.int "p3_reversed"
  let f_cycle = Table.list def Type.int "p3_cycle"
  let d_a = Table.list def Type.int "p3_a"
  let d_b = Table.list def Type.int "p3_b"
end

module Chain = struct
  let def = Table.define "line_chain"
  let member = Table.list def Type.int "member"
  let chain = Table.list def Type.int "chain"
  let seq = Table.list def Type.int "seq"
  let reversed = Table.list def Type.int "reversed"
  let cycle = Table.list def Type.int "cycle"
end

module Place = struct
  let def = Table.define "line_place"
  let way = Table.int def "way"
  let chain = Table.int def "chain"
  let seq = Table.int def "seq"
  let reversed = Table.bool def "reversed"
  let cycle = Table.bool def "cycle"
end

(* 3-level spatial hierarchy for exact line chaining:
   Pass 1 (0.5-deg cells, ~55 km) finalizes >95% of chains in parallel;
   Pass 2 (4-deg super-cells, 8x8 cells, ~440 km) finalizes ~90% of cell-crossing
   chains in parallel across super-cells;
   Pass 3 (global key = -1) stitches only the tiny fraction crossing 4-deg boundaries. *)
let cell_step = 5_000_000

let cell_of x y =
  let cx = max 0 ((x + 2_000_000_000) / cell_step) in
  let cy = max 0 ((y + 2_000_000_000) / cell_step) in
  (cx lsl 16) lor (cy land 0xffff) land 0x3fff_ffff

let super_of cell =
  let cx = (cell lsr 16) lsr 3 in
  let cy = (cell land 0xffff) lsr 3 in
  (cx lsl 13) lor cy

let direction_view xs ys lo hi i step =
  let xi = Slice.Int_list.elem xs i and yi = Slice.Int_list.elem ys i in
  let rec go j =
    if j < lo || j >= hi then (0., 0.)
    else
      let xj = Slice.Int_list.elem xs j and yj = Slice.Int_list.elem ys j in
      if xj = xi && yj = yi then go (j + step)
      else
        let c = cos (float yi *. 1e-7 *. Float.pi /. 180.) in
        (float (xj - xi) *. c, float (yj - yi))
  in
  go (i + step)

let ends lines =
  lines
  |> Q.filter E.(Line.complete && Line.first_node <> Line.last_node)
  |> Q.flat_map_batch "line_ends" End.def
       [ Line.osm_id; Line.lons; Line.lats; Line.first_node; Line.last_node ]
       (fun b out ->
         let osm_id_v = Slice.Int.of_slice (Batch.column b Line.osm_id) in
         let xs = Slice.Int_list.of_slice (Batch.column b Line.lons) in
         let ys = Slice.Int_list.of_slice (Batch.column b Line.lats) in
         let first_v = Slice.Int.of_slice (Batch.column b Line.first_node) in
         let last_v = Slice.Int.of_slice (Batch.column b Line.last_node) in
         fun row ->
           let lo = Slice.Int_list.row_start xs row
           and hi = Slice.Int_list.row_end xs row in
           if hi - lo >= 2 then begin
             let way = Slice.Int.get osm_id_v row in
             let c0 =
               cell_of (Slice.Int_list.elem xs lo) (Slice.Int_list.elem ys lo)
             in
             let c1 =
               cell_of
                 (Slice.Int_list.elem xs (hi - 1))
                 (Slice.Int_list.elem ys (hi - 1))
             in
             let bridge =
               if c0 = c1 then 0 else if super_of c0 = super_of c1 then 1 else 2
             in
             let dx0, dy0 = direction_view xs ys lo hi lo 1 in
             let o = Rows.record out in
             Record.set_int o End.node (Slice.Int.get first_v row);
             Record.set_int o End.code (code way false);
             Record.set_float o End.dx dx0;
             Record.set_float o End.dy dy0;
             Record.set_int o End.cell c0;
             Record.set_int o End.bridge bridge;
             Rows.commit out;
             let dx1, dy1 = direction_view xs ys lo hi (hi - 1) (-1) in
             let o = Rows.record out in
             Record.set_int o End.node (Slice.Int.get last_v row);
             Record.set_int o End.code (code way true);
             Record.set_float o End.dx dx1;
             Record.set_float o End.dy dy1;
             Record.set_int o End.cell c1;
             Record.set_int o End.bridge bridge;
             Rows.commit out
           end)

let empty_ints : int array = [||]
let pair_one_key = Domain.DLS.new_key (fun () -> ([| 0 |], [| 0 |], [| 0 |]))

let links lines =
  let pair_udf =
    Agg.udf_record "pair" Link.def
      [ End.code; End.dx; End.dy; End.cell; End.bridge; Line.cls; Line.bucket ]
      (fun g o ->
        let ng = Group.length g in
        if ng < 2 then begin
          Record.set_int_array o Link.a empty_ints;
          Record.set_int_array o Link.b empty_ints;
          Record.set_int_array o Link.bridge empty_ints;
          Record.set_int o Link.cell 0
        end
        else if ng = 2 then begin
          let cells = Slice.Int.of_slice (Group.column g End.cell) in
          let cell0 = Slice.Int.get cells 0 in
          let codes = Slice.Int.of_slice (Group.column g End.code)
          and bridges = Slice.Int.of_slice (Group.column g End.bridge) in
          let directed =
            directed_bucket
              ~cls:
                (Slice.Int.get (Slice.Int.of_slice (Group.column g Line.cls)) 0)
              (Slice.Int.get
                 (Slice.Int.of_slice (Group.column g Line.bucket))
                 0)
          in
          let e0 = Slice.Int.get codes 0 and e1 = Slice.Int.get codes 1 in
          let w0 = way_of e0 and w1 = way_of e1 in
          if w0 <> w1 && ((not directed) || e0 land 1 <> e1 land 1) then begin
            let b0 = Slice.Int.get bridges 0 and b1 = Slice.Int.get bridges 1 in
            let ce, cf, be, bf =
              if e0 <= e1 then (e0, e1, b0, b1) else (e1, e0, b1, b0)
            in
            let flags =
              let c1 = Slice.Int.get cells 1 in
              if cell0 <> c1 then
                if super_of cell0 <> super_of c1 then 15 else 3
              else
                (if be >= 1 then 1 else 0)
                lor (if bf >= 1 then 2 else 0)
                lor (if be >= 2 then 4 else 0)
                lor if bf >= 2 then 8 else 0
            in
            let a1, b1, br1 = Domain.DLS.get pair_one_key in
            Array.unsafe_set a1 0 ce;
            Array.unsafe_set b1 0 cf;
            Array.unsafe_set br1 0 flags;
            Record.set_int_array o Link.a a1;
            Record.set_int_array o Link.b b1;
            Record.set_int_array o Link.bridge br1;
            Record.set_int o Link.cell cell0
          end
          else begin
            Record.set_int_array o Link.a empty_ints;
            Record.set_int_array o Link.b empty_ints;
            Record.set_int_array o Link.bridge empty_ints;
            Record.set_int o Link.cell cell0
          end
        end
        else begin
          let cells = Slice.Int.of_slice (Group.column g End.cell) in
          let cell0 = Slice.Int.get cells 0 in
          let codes = Slice.Int.of_slice (Group.column g End.code)
          and dx = Slice.Float.of_slice (Group.column g End.dx)
          and dy = Slice.Float.of_slice (Group.column g End.dy)
          and bridges = Slice.Int.of_slice (Group.column g End.bridge) in
          let directed =
            directed_bucket
              ~cls:
                (Slice.Int.get (Slice.Int.of_slice (Group.column g Line.cls)) 0)
              (Slice.Int.get
                 (Slice.Int.of_slice (Group.column g Line.bucket))
                 0)
          in
          let cell_mismatch = ref 0 in
          let super0 = super_of cell0 in
          let ends =
            Array.init ng (fun i ->
                let ci = Slice.Int.get cells i in
                if ci <> cell0 then
                  begin if super_of ci <> super0 then cell_mismatch := 2
                  else if !cell_mismatch = 0 then cell_mismatch := 1
                  end;
                let e = Slice.Int.get codes i in
                {
                  way = way_of e;
                  last = is_last e;
                  dx = Slice.Float.get dx i;
                  dy = Slice.Float.get dy i;
                })
          in
          let pairs = pair ~directed ends in
          let np = List.length pairs in
          let aa = Array.make np 0
          and bb = Array.make np 0
          and br = Array.make np 0 in
          let end_bridge c =
            let rec go i =
              if i = ng then 0
              else if Slice.Int.get codes i = c then Slice.Int.get bridges i
              else go (i + 1)
            in
            go 0
          in
          let mismatch = !cell_mismatch in
          List.iteri
            (fun idx (e, f) ->
              let ce = code e.way e.last and cf = code f.way f.last in
              Array.unsafe_set aa idx ce;
              Array.unsafe_set bb idx cf;
              let flags =
                if mismatch = 2 then 15
                else if mismatch = 1 then
                  let be = end_bridge ce and bf = end_bridge cf in
                  3 lor (if be >= 2 then 4 else 0) lor if bf >= 2 then 8 else 0
                else
                  let be = end_bridge ce and bf = end_bridge cf in
                  (if be >= 1 then 1 else 0)
                  lor (if bf >= 1 then 2 else 0)
                  lor (if be >= 2 then 4 else 0)
                  lor if bf >= 2 then 8 else 0
              in
              Array.unsafe_set br idx flags)
            pairs;
          Record.set_int_array o Link.a aa;
          Record.set_int_array o Link.b bb;
          Record.set_int_array o Link.bridge br;
          Record.set_int o Link.cell cell0
        end)
  in
  ends lines
  |> Q.group_by [ Line.cls; Line.bucket; Line.state; End.node ] [ pair_udf ]
  |> Q.unnest [ Link.a; Link.b; Link.bridge ]

let places lines =
  let a = col ~ty:Type.int "a"
  and b = col ~ty:Type.int "b"
  and br = col ~ty:Type.int "bridge" in
  let cell_chains_udf =
    Agg.udf_record "cell_chains" Pass1.def [ a; b; br; Line.cls; Line.bucket ]
      (fun g o ->
        let ng = Group.length g in
        let directed =
          ng > 0
          && directed_bucket
               ~cls:
                 (Slice.Int.get
                    (Slice.Int.of_slice (Group.column g Line.cls))
                    0)
               (Slice.Int.get
                  (Slice.Int.of_slice (Group.column g Line.bucket))
                  0)
        in
        let a_c = Slice.Int.of_slice (Group.column g a)
        and b_c = Slice.Int.of_slice (Group.column g b)
        and br_c = Slice.Int.of_slice (Group.column g br) in
        let bridge_ways = Int_tbl.create 16 in
        let raw_a = Array.make ng 0
        and raw_b = Array.make ng 0
        and raw_br = Array.make ng 0 in
        for i = 0 to ng - 1 do
          let e = Slice.Int.get a_c i
          and f = Slice.Int.get b_c i
          and fl = Slice.Int.get br_c i in
          Array.unsafe_set raw_a i e;
          Array.unsafe_set raw_b i f;
          Array.unsafe_set raw_br i (fl lsr 2);
          if fl land 1 <> 0 then Int_tbl.replace bridge_ways (way_of e) ();
          if fl land 2 <> 0 then Int_tbl.replace bridge_ways (way_of f) ()
        done;
        let all_mem, all_ch, all_sq, all_rv, all_cy =
          chains_flat ~directed raw_a raw_b
        in
        if Int_tbl.length bridge_ways = 0 then begin
          Record.set_int_array o Pass1.f_member all_mem;
          Record.set_int_array o Pass1.f_chain all_ch;
          Record.set_int_array o Pass1.f_seq all_sq;
          Record.set_int_array o Pass1.f_reversed all_rv;
          Record.set_int_array o Pass1.f_cycle all_cy;
          Record.set_int_array o Pass1.d_a [||];
          Record.set_int_array o Pass1.d_b [||];
          Record.set_int_array o Pass1.d_br [||]
        end
        else begin
          let nw = Array.length all_mem in
          let bridge_chains = Int_tbl.create (Int_tbl.length bridge_ways) in
          for i = 0 to nw - 1 do
            if Int_tbl.mem bridge_ways (Array.unsafe_get all_mem i) then
              Int_tbl.replace bridge_chains (Array.unsafe_get all_ch i) ()
          done;
          let bridge_members =
            Int_tbl.create (Int_tbl.length bridge_ways * 4)
          in
          let nf = ref 0 in
          for i = 0 to nw - 1 do
            if Int_tbl.mem bridge_chains (Array.unsafe_get all_ch i) then
              Int_tbl.replace bridge_members (Array.unsafe_get all_mem i) ()
            else incr nf
          done;
          let nf = !nf in
          let mem = Array.make nf 0
          and ch = Array.make nf 0
          and sq = Array.make nf 0
          and rv = Array.make nf 0
          and cy = Array.make nf 0 in
          let wf = ref 0 in
          for i = 0 to nw - 1 do
            let c = Array.unsafe_get all_ch i in
            if not (Int_tbl.mem bridge_chains c) then begin
              let k = !wf in
              Array.unsafe_set mem k (Array.unsafe_get all_mem i);
              Array.unsafe_set ch k c;
              Array.unsafe_set sq k (Array.unsafe_get all_sq i);
              Array.unsafe_set rv k (Array.unsafe_get all_rv i);
              Array.unsafe_set cy k (Array.unsafe_get all_cy i);
              wf := k + 1
            end
          done;
          Record.set_int_array o Pass1.f_member mem;
          Record.set_int_array o Pass1.f_chain ch;
          Record.set_int_array o Pass1.f_seq sq;
          Record.set_int_array o Pass1.f_reversed rv;
          Record.set_int_array o Pass1.f_cycle cy;
          let nd = ref 0 in
          for i = 0 to ng - 1 do
            if Int_tbl.mem bridge_members (way_of (Array.unsafe_get raw_a i))
            then incr nd
          done;
          let nd = !nd in
          let da = Array.make nd 0
          and db = Array.make nd 0
          and dbr = Array.make nd 0 in
          let wd = ref 0 in
          for i = 0 to ng - 1 do
            let ea = Array.unsafe_get raw_a i in
            if Int_tbl.mem bridge_members (way_of ea) then begin
              let k = !wd in
              Array.unsafe_set da k ea;
              Array.unsafe_set db k (Array.unsafe_get raw_b i);
              Array.unsafe_set dbr k (Array.unsafe_get raw_br i);
              wd := k + 1
            end
          done;
          Record.set_int_array o Pass1.d_a da;
          Record.set_int_array o Pass1.d_b db;
          Record.set_int_array o Pass1.d_br dbr
        end)
  in
  let super_chains_udf =
    Agg.udf_record "super_chains" Pass2.def
      [
        Pass2_in.key;
        Pass2_in.f_member;
        Pass2_in.f_chain;
        Pass2_in.f_seq;
        Pass2_in.f_reversed;
        Pass2_in.f_cycle;
        Pass2_in.d_a;
        Pass2_in.d_b;
        Pass2_in.d_br;
        Line.cls;
        Line.bucket;
      ] (fun g o ->
        let ng = Group.length g in
        if ng = 0 then begin
          Record.set_int_array o Pass2.f_member [||];
          Record.set_int_array o Pass2.f_chain [||];
          Record.set_int_array o Pass2.f_seq [||];
          Record.set_int_array o Pass2.f_reversed [||];
          Record.set_int_array o Pass2.f_cycle [||];
          Record.set_int_array o Pass2.d_a [||];
          Record.set_int_array o Pass2.d_b [||]
        end
        else if Slice.get (Group.column g Pass2_in.key) 0 >= 0 then begin
          (* Finalized single-cell component(s): zero-copy passthrough. *)
          Record.copy_from o Pass2.f_member (Group.column g Pass2_in.f_member) 0;
          Record.copy_from o Pass2.f_chain (Group.column g Pass2_in.f_chain) 0;
          Record.copy_from o Pass2.f_seq (Group.column g Pass2_in.f_seq) 0;
          Record.copy_from o Pass2.f_reversed
            (Group.column g Pass2_in.f_reversed)
            0;
          Record.copy_from o Pass2.f_cycle (Group.column g Pass2_in.f_cycle) 0;
          Record.set_int_array o Pass2.d_a [||];
          Record.set_int_array o Pass2.d_b [||]
        end
        else begin
          (* Deferred cell-crossing links within one 4-deg super-cell: stitch locally
             and defer only components touching a super-cell boundary to Pass 3. *)
          let directed =
            directed_bucket
              ~cls:(Slice.get (Group.column g Line.cls) 0)
              (Slice.get (Group.column g Line.bucket) 0)
          in
          let da_v = Slice.Int_list.of_slice (Group.column g Pass2_in.d_a) in
          let db_v = Slice.Int_list.of_slice (Group.column g Pass2_in.d_b) in
          let dbr_v = Slice.Int_list.of_slice (Group.column g Pass2_in.d_br) in
          let total = ref 0 in
          for r = 0 to ng - 1 do
            total :=
              !total
              + (Slice.Int_list.row_end da_v r - Slice.Int_list.row_start da_v r)
          done;
          let nlinks = !total in
          let raw_a = Array.make nlinks 0 and raw_b = Array.make nlinks 0 in
          let bridge_ways = Int_tbl.create 16 in
          let pos = ref 0 in
          for r = 0 to ng - 1 do
            let a0 = Slice.Int_list.row_start da_v r
            and a1 = Slice.Int_list.row_end da_v r in
            let b0 = Slice.Int_list.row_start db_v r in
            let br0 = Slice.Int_list.row_start dbr_v r in
            for j = 0 to a1 - a0 - 1 do
              let e = Slice.Int_list.elem da_v (a0 + j)
              and f = Slice.Int_list.elem db_v (b0 + j)
              and fl = Slice.Int_list.elem dbr_v (br0 + j) in
              Array.unsafe_set raw_a !pos e;
              Array.unsafe_set raw_b !pos f;
              if fl land 1 <> 0 then Int_tbl.replace bridge_ways (way_of e) ();
              if fl land 2 <> 0 then Int_tbl.replace bridge_ways (way_of f) ();
              incr pos
            done
          done;
          let all_mem, all_ch, all_sq, all_rv, all_cy =
            chains_flat ~directed raw_a raw_b
          in
          if Int_tbl.length bridge_ways = 0 then begin
            Record.set_int_array o Pass2.f_member all_mem;
            Record.set_int_array o Pass2.f_chain all_ch;
            Record.set_int_array o Pass2.f_seq all_sq;
            Record.set_int_array o Pass2.f_reversed all_rv;
            Record.set_int_array o Pass2.f_cycle all_cy;
            Record.set_int_array o Pass2.d_a [||];
            Record.set_int_array o Pass2.d_b [||]
          end
          else begin
            let nw = Array.length all_mem in
            let bridge_chains = Int_tbl.create (Int_tbl.length bridge_ways) in
            for i = 0 to nw - 1 do
              if Int_tbl.mem bridge_ways (Array.unsafe_get all_mem i) then
                Int_tbl.replace bridge_chains (Array.unsafe_get all_ch i) ()
            done;
            let bridge_members =
              Int_tbl.create (Int_tbl.length bridge_ways * 4)
            in
            let nf = ref 0 in
            for i = 0 to nw - 1 do
              if Int_tbl.mem bridge_chains (Array.unsafe_get all_ch i) then
                Int_tbl.replace bridge_members (Array.unsafe_get all_mem i) ()
              else incr nf
            done;
            let nf = !nf in
            let mem = Array.make nf 0
            and ch = Array.make nf 0
            and sq = Array.make nf 0
            and rv = Array.make nf 0
            and cy = Array.make nf 0 in
            let wf = ref 0 in
            for i = 0 to nw - 1 do
              let c = Array.unsafe_get all_ch i in
              if not (Int_tbl.mem bridge_chains c) then begin
                let k = !wf in
                Array.unsafe_set mem k (Array.unsafe_get all_mem i);
                Array.unsafe_set ch k c;
                Array.unsafe_set sq k (Array.unsafe_get all_sq i);
                Array.unsafe_set rv k (Array.unsafe_get all_rv i);
                Array.unsafe_set cy k (Array.unsafe_get all_cy i);
                wf := k + 1
              end
            done;
            Record.set_int_array o Pass2.f_member mem;
            Record.set_int_array o Pass2.f_chain ch;
            Record.set_int_array o Pass2.f_seq sq;
            Record.set_int_array o Pass2.f_reversed rv;
            Record.set_int_array o Pass2.f_cycle cy;
            let nd = ref 0 in
            for i = 0 to nlinks - 1 do
              if Int_tbl.mem bridge_members (way_of (Array.unsafe_get raw_a i))
              then incr nd
            done;
            let nd = !nd in
            let da = Array.make nd 0 and db = Array.make nd 0 in
            let wd = ref 0 in
            for i = 0 to nlinks - 1 do
              let ea = Array.unsafe_get raw_a i in
              if Int_tbl.mem bridge_members (way_of ea) then begin
                let k = !wd in
                Array.unsafe_set da k ea;
                Array.unsafe_set db k (Array.unsafe_get raw_b i);
                wd := k + 1
              end
            done;
            Record.set_int_array o Pass2.d_a da;
            Record.set_int_array o Pass2.d_b db
          end
        end)
  in
  let finish_udf =
    Agg.udf_record "chains_finish" Chain.def
      [
        Pass3_in.key;
        Pass3_in.f_member;
        Pass3_in.f_chain;
        Pass3_in.f_seq;
        Pass3_in.f_reversed;
        Pass3_in.f_cycle;
        Pass3_in.d_a;
        Pass3_in.d_b;
        Line.cls;
        Line.bucket;
      ] (fun g o ->
        let ng = Group.length g in
        if ng = 0 then begin
          Record.set_int_array o Chain.member [||];
          Record.set_int_array o Chain.chain [||];
          Record.set_int_array o Chain.seq [||];
          Record.set_int_array o Chain.reversed [||];
          Record.set_int_array o Chain.cycle [||]
        end
        else if Slice.get (Group.column g Pass3_in.key) 0 <> -1 then begin
          (* Finalized cell or super-cell component(s): zero-copy passthrough. *)
          Record.copy_from o Chain.member (Group.column g Pass3_in.f_member) 0;
          Record.copy_from o Chain.chain (Group.column g Pass3_in.f_chain) 0;
          Record.copy_from o Chain.seq (Group.column g Pass3_in.f_seq) 0;
          Record.copy_from o Chain.reversed
            (Group.column g Pass3_in.f_reversed)
            0;
          Record.copy_from o Chain.cycle (Group.column g Pass3_in.f_cycle) 0
        end
        else begin
          (* Deferred super-cell-crossing links: global stitch. *)
          let directed =
            directed_bucket
              ~cls:(Slice.get (Group.column g Line.cls) 0)
              (Slice.get (Group.column g Line.bucket) 0)
          in
          let da_v = Slice.Int_list.of_slice (Group.column g Pass3_in.d_a) in
          let db_v = Slice.Int_list.of_slice (Group.column g Pass3_in.d_b) in
          let total = ref 0 in
          for r = 0 to ng - 1 do
            total :=
              !total
              + (Slice.Int_list.row_end da_v r - Slice.Int_list.row_start da_v r)
          done;
          let raw_a = Array.make !total 0 and raw_b = Array.make !total 0 in
          let pos = ref 0 in
          for r = 0 to ng - 1 do
            let a0 = Slice.Int_list.row_start da_v r
            and a1 = Slice.Int_list.row_end da_v r in
            let b0 = Slice.Int_list.row_start db_v r in
            for j = 0 to a1 - a0 - 1 do
              Array.unsafe_set raw_a !pos (Slice.Int_list.elem da_v (a0 + j));
              Array.unsafe_set raw_b !pos (Slice.Int_list.elem db_v (b0 + j));
              incr pos
            done
          done;
          let mem, ch, sq, rv, cy = chains_flat ~directed raw_a raw_b in
          Record.set_int_array o Chain.member mem;
          Record.set_int_array o Chain.chain ch;
          Record.set_int_array o Chain.seq sq;
          Record.set_int_array o Chain.reversed rv;
          Record.set_int_array o Chain.cycle cy
        end)
  in
  let icol name = col ~ty:Type.int name in
  links lines
  |> Q.group_by
       [ Line.cls; Line.bucket; Line.state; Link.cell ]
       [ cell_chains_udf ]
  |> Q.flat_map_batch "line_split_pass2" Pass2_in.def
       [
         Link.cell;
         Pass1.f_member;
         Pass1.f_chain;
         Pass1.f_seq;
         Pass1.f_reversed;
         Pass1.f_cycle;
         Pass1.d_a;
         Pass1.d_b;
         Pass1.d_br;
       ] (fun b out ->
         let cell_v = Slice.Int.of_slice (Batch.column b Link.cell) in
         let fm_c = Batch.column b Pass1.f_member
         and fc_c = Batch.column b Pass1.f_chain
         and fs_c = Batch.column b Pass1.f_seq
         and fr_c = Batch.column b Pass1.f_reversed
         and fy_c = Batch.column b Pass1.f_cycle
         and da_c = Batch.column b Pass1.d_a
         and db_c = Batch.column b Pass1.d_b
         and dbr_c = Batch.column b Pass1.d_br in
         fun row ->
           if Slice.list_length fm_c row > 0 then begin
             let o = Rows.record out in
             Record.set_int o Pass2_in.key (Slice.Int.get cell_v row);
             Record.copy_from o Pass2_in.f_member fm_c row;
             Record.copy_from o Pass2_in.f_chain fc_c row;
             Record.copy_from o Pass2_in.f_seq fs_c row;
             Record.copy_from o Pass2_in.f_reversed fr_c row;
             Record.copy_from o Pass2_in.f_cycle fy_c row;
             Record.set_int_array o Pass2_in.d_a [||];
             Record.set_int_array o Pass2_in.d_b [||];
             Record.set_int_array o Pass2_in.d_br [||];
             Rows.commit out
           end;
           if Slice.list_length da_c row > 0 then begin
             let o = Rows.record out in
             Record.set_int o Pass2_in.key
               (-super_of (Slice.Int.get cell_v row) - 2);
             Record.set_int_array o Pass2_in.f_member [||];
             Record.set_int_array o Pass2_in.f_chain [||];
             Record.set_int_array o Pass2_in.f_seq [||];
             Record.set_int_array o Pass2_in.f_reversed [||];
             Record.set_int_array o Pass2_in.f_cycle [||];
             Record.copy_from o Pass2_in.d_a da_c row;
             Record.copy_from o Pass2_in.d_b db_c row;
             Record.copy_from o Pass2_in.d_br dbr_c row;
             Rows.commit out
           end)
  |> Q.group_by
       [ Line.cls; Line.bucket; Line.state; Pass2_in.key ]
       [ super_chains_udf ]
  |> Q.flat_map_batch "line_split_pass3" Pass3_in.def
       [
         Pass2_in.key;
         Pass2.f_member;
         Pass2.f_chain;
         Pass2.f_seq;
         Pass2.f_reversed;
         Pass2.f_cycle;
         Pass2.d_a;
         Pass2.d_b;
       ] (fun b out ->
         let key_v = Slice.Int.of_slice (Batch.column b Pass2_in.key) in
         let fm_c = Batch.column b Pass2.f_member
         and fc_c = Batch.column b Pass2.f_chain
         and fs_c = Batch.column b Pass2.f_seq
         and fr_c = Batch.column b Pass2.f_reversed
         and fy_c = Batch.column b Pass2.f_cycle
         and da_c = Batch.column b Pass2.d_a
         and db_c = Batch.column b Pass2.d_b in
         fun row ->
           if Slice.list_length fm_c row > 0 then begin
             let o = Rows.record out in
             Record.set_int o Pass3_in.key (Slice.Int.get key_v row);
             Record.copy_from o Pass3_in.f_member fm_c row;
             Record.copy_from o Pass3_in.f_chain fc_c row;
             Record.copy_from o Pass3_in.f_seq fs_c row;
             Record.copy_from o Pass3_in.f_reversed fr_c row;
             Record.copy_from o Pass3_in.f_cycle fy_c row;
             Record.set_int_array o Pass3_in.d_a [||];
             Record.set_int_array o Pass3_in.d_b [||];
             Rows.commit out
           end;
           if Slice.list_length da_c row > 0 then begin
             let o = Rows.record out in
             Record.set_int o Pass3_in.key (-1);
             Record.set_int_array o Pass3_in.f_member [||];
             Record.set_int_array o Pass3_in.f_chain [||];
             Record.set_int_array o Pass3_in.f_seq [||];
             Record.set_int_array o Pass3_in.f_reversed [||];
             Record.set_int_array o Pass3_in.f_cycle [||];
             Record.copy_from o Pass3_in.d_a da_c row;
             Record.copy_from o Pass3_in.d_b db_c row;
             Rows.commit out
           end)
  |> Q.group_by
       [ Line.cls; Line.bucket; Line.state; Pass3_in.key ]
       [ finish_udf ]
  |> Q.unnest
       [ Chain.member; Chain.chain; Chain.seq; Chain.reversed; Chain.cycle ]
  |> Q.select
       [
         icol "member" |> as_ "way";
         icol "chain";
         icol "seq";
         E.(icol "reversed" = int 1) |> as_ "reversed";
         E.(icol "cycle" = int 1) |> as_ "cycle";
       ]
  |> Q.bind Place.def

module Joined = struct
  let def = Table.define "render_lines"
  let osm_id = Table.int def "osm_id"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let ways = Table.list def Type.int "ways"
  let starts = Table.list def Type.int "starts"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

module Concat = struct
  let def = Table.define "line_concat"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let ways = Table.list def Type.int "ways"
  let starts = Table.list def Type.int "starts"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

module Singleton_meta = struct
  let def = Table.define "line_singleton_meta"
  let ways = Table.list def Type.int "ways"
  let starts = Table.list def Type.int "starts"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

let single_start = [| 0 |]

let joined_unsorted lines places =
  let concat_udf =
    Agg.udf_record "concat" Concat.def
      [ Place.seq; Place.reversed; Line.osm_id; Line.lons; Line.lats ]
      (fun g o ->
        let ng = Group.length g in
        let revs = Slice.Bool.of_slice (Group.column g Place.reversed)
        and ids = Slice.Int.of_slice (Group.column g Line.osm_id) in
        let lons = Group.column g Line.lons
        and lats = Group.column g Line.lats in
        if ng = 1 && not (Slice.Bool.get revs 0) then begin
          Record.copy_from o Concat.lons lons 0;
          Record.copy_from o Concat.lats lats 0;
          Record.set_int_array o Concat.ways [| Slice.Int.get ids 0 |];
          Record.set_int_array o Concat.starts single_start;
          match
            ( Slice.int_list_min_max_opt lons 0,
              Slice.int_list_min_max_opt lats 0 )
          with
          | Some (x0, x1), Some (y0, y1) ->
              Record.set_int o Concat.min_lon x0;
              Record.set_int o Concat.min_lat y0;
              Record.set_int o Concat.max_lon x1;
              Record.set_int o Concat.max_lat y1;
              Record.set_int o Concat.hilbert
                (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2))
          | _ -> ()
        end
        else begin
          let xs, ys, ways, starts =
            if ng = 1 then begin
              let xs = Slice.get_int_array lons 0
              and ys = Slice.get_int_array lats 0 in
              rev_in_place xs;
              rev_in_place ys;
              (xs, ys, [| Slice.Int.get ids 0 |], single_start)
            end
            else begin
              let seqs = Slice.Int.of_slice (Group.column g Place.seq) in
              let order = Array.init ng Fun.id in
              if ng = 2 then
                begin if Slice.Int.get seqs 0 > Slice.Int.get seqs 1 then begin
                  Array.unsafe_set order 0 1;
                  Array.unsafe_set order 1 0
                end
                end
              else begin
                let keys = Array.init ng (fun i -> Slice.Int.get seqs i) in
                Int_sort.sort_by_key order keys ng
              end;
              let lons_v = Slice.Int_list.of_slice lons
              and lats_v = Slice.Int_list.of_slice lats in
              let starts = Array.make ng 0 and ways = Array.make ng 0 in
              let total = ref 0 in
              for k = 0 to ng - 1 do
                let idx = Array.unsafe_get order k in
                Array.unsafe_set ways k (Slice.Int.get ids idx);
                let lo = Slice.Int_list.row_start lons_v idx
                and hi = Slice.Int_list.row_end lons_v idx in
                let len = hi - lo in
                if
                  len = 0
                  || Slice.Int_list.row_end lats_v idx
                     - Slice.Int_list.row_start lats_v idx
                     <> len
                then invalid_arg "Line_merge.concat";
                Array.unsafe_set starts k !total;
                total := !total + len - 1
              done;
              let nv = !total + 1 in
              let xs = Array.make nv 0 and ys = Array.make nv 0 in
              let pos = ref 0 in
              for k = 0 to ng - 1 do
                let idx = Array.unsafe_get order k in
                let lo_x = Slice.Int_list.row_start lons_v idx
                and hi_x = Slice.Int_list.row_end lons_v idx
                and lo_y = Slice.Int_list.row_start lats_v idx in
                let len = hi_x - lo_x in
                let reversed = Slice.Bool.get revs idx in
                let fx =
                  Slice.Int_list.elem lons_v
                    (if reversed then hi_x - 1 else lo_x)
                and fy =
                  Slice.Int_list.elem lats_v
                    (if reversed then lo_y + len - 1 else lo_y)
                in
                if k > 0 then begin
                  let p = !pos - 1 in
                  if fx <> Array.unsafe_get xs p || fy <> Array.unsafe_get ys p
                  then
                    invalid_arg
                      "Line_merge.concat: members do not share their junction \
                       vertex"
                end;
                let s = if k = 0 then 0 else 1 in
                let p = ref !pos in
                if reversed then
                  for i = s to len - 1 do
                    let j = len - 1 - i in
                    Array.unsafe_set xs !p
                      (Slice.Int_list.elem lons_v (lo_x + j));
                    Array.unsafe_set ys !p
                      (Slice.Int_list.elem lats_v (lo_y + j));
                    incr p
                  done
                else
                  for i = s to len - 1 do
                    Array.unsafe_set xs !p
                      (Slice.Int_list.elem lons_v (lo_x + i));
                    Array.unsafe_set ys !p
                      (Slice.Int_list.elem lats_v (lo_y + i));
                    incr p
                  done;
                pos := !p
              done;
              (xs, ys, ways, starts)
            end
          in
          Record.set_int_array o Concat.lons xs;
          Record.set_int_array o Concat.lats ys;
          Record.set_int_array o Concat.ways ways;
          Record.set_int_array o Concat.starts starts;
          let nv = Array.length xs in
          if nv > 0 then begin
            let x0 = ref (Array.unsafe_get xs 0)
            and x1 = ref (Array.unsafe_get xs 0) in
            let y0 = ref (Array.unsafe_get ys 0)
            and y1 = ref (Array.unsafe_get ys 0) in
            for k = 1 to nv - 1 do
              let x = Array.unsafe_get xs k and y = Array.unsafe_get ys k in
              if x < !x0 then x0 := x;
              if x > !x1 then x1 := x;
              if y < !y0 then y0 := y;
              if y > !y1 then y1 := y
            done;
            Record.set o Concat.min_lon !x0;
            Record.set o Concat.min_lat !y0;
            Record.set o Concat.max_lon !x1;
            Record.set o Concat.max_lat !y1;
            Record.set o Concat.hilbert
              (Spatial.Hilbert.of_lon_lat ((!x0 + !x1) / 2) ((!y0 + !y1) / 2))
          end
        end)
  in
  (* Singleton lines (not in [places]) bypass [group_by] and sorting by chain id,
     passing [lons]/[lats] through zero-copy. *)
  let singletons =
    lines
    |> Q.anti_join ~on:[ (Line.osm_id, Place.way) ] (Q.scan places)
    |> Q.flat_map_batch ~at_most_one:true "line_singleton" Singleton_meta.def
         [ Line.osm_id; Line.lons; Line.lats ] (fun b out ->
           let id_v = Slice.Int.of_slice (Batch.column b Line.osm_id)
           and lons_c = Batch.column b Line.lons
           and lats_c = Batch.column b Line.lats in
           let single_way = [| 0 |] in
           fun row ->
             let id = Slice.Int.get id_v row in
             Array.unsafe_set single_way 0 id;
             let o = Rows.record out in
             Record.set_int_array o Singleton_meta.ways single_way;
             Record.set_int_array o Singleton_meta.starts single_start;
             (match
                ( Slice.int_list_min_max_opt lons_c row,
                  Slice.int_list_min_max_opt lats_c row )
              with
             | Some (x0, x1), Some (y0, y1) ->
                 Record.set_int o Singleton_meta.min_lon x0;
                 Record.set_int o Singleton_meta.min_lat y0;
                 Record.set_int o Singleton_meta.max_lon x1;
                 Record.set_int o Singleton_meta.max_lat y1;
                 Record.set_int o Singleton_meta.hilbert
                   (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2))
             | _ -> ());
             Rows.commit out)
    |> Q.select
         [
           Line.osm_id;
           Line.cls;
           Line.bucket;
           Line.lons;
           Line.lats;
           Singleton_meta.ways;
           Singleton_meta.starts;
           Singleton_meta.min_lon;
           Singleton_meta.min_lat;
           Singleton_meta.max_lon;
           Singleton_meta.max_lat;
           Singleton_meta.hilbert;
         ]
  in
  let joined =
    lines
    |> Q.join ~on:[ (Line.osm_id, Place.way) ] (Q.scan places)
    |> Q.group_by [ Place.chain ]
         [
           concat_udf;
           Agg.first Line.cls |> as_ "cls";
           Agg.first Line.bucket |> as_ "bucket";
         ]
    |> Q.select
         [
           Place.chain |> as_ "osm_id";
           col ~ty:Type.int "cls";
           col ~ty:Type.int "bucket";
           Concat.lons;
           Concat.lats;
           Concat.ways;
           Concat.starts;
           Concat.min_lon;
           Concat.min_lat;
           Concat.max_lon;
           Concat.max_lat;
           Concat.hilbert;
         ]
  in
  Q.union [ singletons; joined ] |> Q.bind Joined.def

let joined lines places =
  joined_unsorted lines places |> Q.order_by [ Joined.hilbert; Joined.osm_id ]

type stats = {
  lines : int;
  joined : int;
  chains : int;
  cycles : int;
  rows : int;
}

let chains_path = "render/line_chains"
let lines_path = "render/lines"

(* Signature of the last directed [materialize] call so an immediately following
   undirected [materialize ~directed:false] on the same database and tables can reuse
   every chain that does not touch a one-way road (~85-90% of all lines). *)
type directed_sig = {
  db_path : string;
  lines_tbl : Table.t;
  coast_tbl : Table.t;
}

let last_directed : directed_sig option Atomic.t = Atomic.make None

module Ow_node = struct
  let def = Table.define "ow_node"
  let gkey = Table.int def "ow_gkey"
  let node = Table.int def "ow_node"
end

module Tw_end = struct
  let def = Table.define "tw_end"
  let way = Table.int def "tw_way"
  let gkey = Table.int def "tw_gkey"
  let node = Table.int def "tw_node"
end

module Dirty_id = struct
  let def = Table.define "dirty_id"
  let id = Table.int def "dirty_id"
end

let compute_stats table places =
  let n_lines = ref 0 in
  Q.scan table |> Q.select [ Joined.ways ]
  |> Q.iter_batches (fun b ->
      let w = Batch.column b Joined.ways in
      for i = 0 to Batch.length b - 1 do
        n_lines := !n_lines + Slice.list_length w i
      done);
  let chains = ref 0 and cycles = ref 0 in
  Q.scan places
  |> Q.filter E.(Place.seq = int 0)
  |> Q.iter_batches (fun b ->
      let cy = Batch.column b Place.cycle in
      let n = Batch.length b in
      chains := !chains + n;
      for i = 0 to n - 1 do
        if Slice.get cy i then incr cycles
      done);
  ( table,
    {
      lines = !n_lines;
      joined = Table.length places;
      chains = !chains;
      cycles = !cycles;
      rows = Table.length table;
    } )

(* Undirected merge reusing the just-built directed [render/lines] and
   [render/line_chains]: only one-way ways and two-way chains sharing a node with a
   one-way way of the same [(cls, level, state)] can change; every other chain (all
   non-directed classes and all clean two-way chains) is bit-for-bit identical.
   When [dir_tbl] is passed in (from [materialize_both]), reuses the already
   classified directed table directly instead of re-scanning [geometry/lines].
   When [drop_intermediate] is true, skips [render/line_chains_undirected], skips
   the redundant Hilbert sort of [render/lines_undirected], and (if [coarse_keep]
   is given) keeps only classes needed by undirected tiers. *)
let materialize_undirected_from_directed ?(drop_intermediate = false)
    ?coarse_keep ?dir_tbl db tables =
  let out_chains_path = chains_path ^ "_undirected" in
  let out_lines_path = lines_path ^ "_undirected" in
  let dir_tmp_path = "render/line_dir_tmp" in
  let dirty_chains_path = "render/line_dirty_chains_tmp" in
  let dirty_lines_path = "render/line_dirty_lines_tmp" in
  let dirty_places_path = "render/line_dirty_places_tmp" in
  let drop_if p = if Db.mem db p then Db.drop db p in
  let own_dir_tbl = Option.is_none dir_tbl in
  let cleanup () =
    if own_dir_tbl then drop_if dir_tmp_path;
    drop_if dirty_chains_path;
    drop_if dirty_lines_path;
    drop_if dirty_places_path
  in
  Fun.protect ~finally:cleanup (fun () ->
      let prev_chains = Db.table db chains_path ~def:Place.def in
      let prev_lines = Db.table db lines_path ~def:Joined.def in
      let dir_tbl =
        match dir_tbl with
        | Some t -> t
        | None ->
            (* Classify only the directed and sided classes, preserving the one-way and
               sided bits in [Line.bucket]. *)
            Db.materialize db dir_tmp_path
              (classified_gen ~directed:true ~only_directed_classes:true tables);
            Db.table db dir_tmp_path ~def:Line.def
      in
      let is_directed_cls =
        E.func1 "is_directed_cls" Type.int Type.bool Layering.directed Line.cls
      in
      let filter_coarse_line q =
        match (drop_intermediate, coarse_keep) with
        | true, Some keep ->
            Q.filter
              (E.func1 "coarse_line_cls" Type.int Type.bool keep Line.cls)
              q
        | _ -> q
      in
      let filter_coarse_joined q =
        match (drop_intermediate, coarse_keep) with
        | true, Some keep ->
            Q.filter
              (E.func1 "coarse_joined_cls" Type.int Type.bool keep Joined.cls)
              q
        | _ -> q
      in
      let pack_gkey cls bucket state =
        (cls lsl 12) lor ((bucket land 3) lsl 10) lor state
      in
      let ow_nodes =
        Q.scan dir_tbl |> filter_coarse_line
        |> Q.filter
             E.(
               Line.bucket >= int 4
               && Line.complete
               && Line.first_node <> Line.last_node)
        |> Q.flat_map_batch "ow_nodes" Ow_node.def
             [
               Line.cls;
               Line.bucket;
               Line.state;
               Line.first_node;
               Line.last_node;
             ] (fun b out ->
               let cls_v = Slice.Int.of_slice (Batch.column b Line.cls)
               and b_v = Slice.Int.of_slice (Batch.column b Line.bucket)
               and st_v = Slice.Int.of_slice (Batch.column b Line.state)
               and f_v = Slice.Int.of_slice (Batch.column b Line.first_node)
               and l_v = Slice.Int.of_slice (Batch.column b Line.last_node) in
               fun row ->
                 let gk =
                   pack_gkey (Slice.Int.get cls_v row) (Slice.Int.get b_v row)
                     (Slice.Int.get st_v row)
                 in
                 let o = Rows.record out in
                 Record.set_int o Ow_node.gkey gk;
                 Record.set_int o Ow_node.node (Slice.Int.get f_v row);
                 Rows.commit out;
                 let o = Rows.record out in
                 Record.set_int o Ow_node.gkey gk;
                 Record.set_int o Ow_node.node (Slice.Int.get l_v row);
                 Rows.commit out)
        |> Q.select [ Ow_node.gkey; Ow_node.node ]
        |> Q.distinct
      in
      let tw_dirty =
        Q.scan dir_tbl |> filter_coarse_line
        |> Q.filter
             E.(
               is_directed_cls
               && Line.bucket < int 4
               && Line.complete
               && Line.first_node <> Line.last_node)
        |> Q.flat_map_batch "tw_ends" Tw_end.def
             [
               Line.osm_id;
               Line.cls;
               Line.bucket;
               Line.state;
               Line.first_node;
               Line.last_node;
             ] (fun b out ->
               let id_v = Slice.Int.of_slice (Batch.column b Line.osm_id)
               and cls_v = Slice.Int.of_slice (Batch.column b Line.cls)
               and b_v = Slice.Int.of_slice (Batch.column b Line.bucket)
               and st_v = Slice.Int.of_slice (Batch.column b Line.state)
               and f_v = Slice.Int.of_slice (Batch.column b Line.first_node)
               and l_v = Slice.Int.of_slice (Batch.column b Line.last_node) in
               fun row ->
                 let id = Slice.Int.get id_v row in
                 let gk =
                   pack_gkey (Slice.Int.get cls_v row) (Slice.Int.get b_v row)
                     (Slice.Int.get st_v row)
                 in
                 let o = Rows.record out in
                 Record.set_int o Tw_end.way id;
                 Record.set_int o Tw_end.gkey gk;
                 Record.set_int o Tw_end.node (Slice.Int.get f_v row);
                 Rows.commit out;
                 let o = Rows.record out in
                 Record.set_int o Tw_end.way id;
                 Record.set_int o Tw_end.gkey gk;
                 Record.set_int o Tw_end.node (Slice.Int.get l_v row);
                 Rows.commit out)
        |> Q.semi_join
             ~on:[ (Tw_end.gkey, Ow_node.gkey); (Tw_end.node, Ow_node.node) ]
             ow_nodes
        |> Q.select [ Tw_end.way |> as_ "dirty_id" ]
      in
      let direct_dirty =
        Q.union
          [
            Q.scan dir_tbl |> filter_coarse_line
            |> Q.filter E.(Line.bucket >= int 4)
            |> Q.select [ Line.osm_id |> as_ "dirty_id" ];
            tw_dirty;
          ]
        |> Q.distinct |> Q.bind Dirty_id.def
      in
      Db.materialize db dirty_chains_path
        (direct_dirty
        |> Q.left_join ~on:[ (Dirty_id.id, Place.way) ] (Q.scan prev_chains)
        |> Q.select [ E.coalesce Place.chain Dirty_id.id |> as_ "dirty_id" ]
        |> Q.distinct |> Q.bind Dirty_id.def);
      let dirty_chains_tbl = Db.table db dirty_chains_path ~def:Dirty_id.def in
      let dirty_ways =
        Q.union
          [
            Q.scan prev_chains
            |> Q.semi_join
                 ~on:[ (Place.chain, Dirty_id.id) ]
                 (Q.scan dirty_chains_tbl)
            |> Q.select [ Place.way |> as_ "dirty_id" ];
            Q.scan dirty_chains_tbl |> Q.select [ Dirty_id.id ];
          ]
        |> Q.distinct |> Q.bind Dirty_id.def
      in
      Db.materialize db dirty_lines_path
        (Q.scan dir_tbl |> filter_coarse_line |> Q.filter is_directed_cls
        |> Q.semi_join ~on:[ (Line.osm_id, Dirty_id.id) ] dirty_ways
        |> Q.select
             [
               Line.osm_id;
               Line.cls;
               (* Without the one-way and contraflow bits (level kept). *)
               E.(Line.bucket mod int 4) |> as_ "bucket";
               Line.state;
               Line.lons;
               Line.lats;
               Line.first_node;
               Line.last_node;
               Line.complete;
             ]
        |> Q.bind Line.def);
      let dirty_lines = Q.scan (Db.table db dirty_lines_path ~def:Line.def) in
      Db.materialize ~unique:[ Place.way ] db dirty_places_path
        (places dirty_lines |> Q.order_by [ Place.way ]);
      let dirty_places_tbl = Db.table db dirty_places_path ~def:Place.def in
      let clean_lines =
        Q.scan prev_lines |> filter_coarse_joined
        |> Q.anti_join
             ~on:[ (Joined.osm_id, Dirty_id.id) ]
             (Q.scan dirty_chains_tbl)
      in
      let dirty_joined = joined_unsorted dirty_lines dirty_places_tbl in
      if drop_intermediate then begin
        let n_lines = ref 0 and joined_ways = ref 0 and chains = ref 0 in
        let w = Db.Writer.create db out_lines_path Joined.def in
        let ok = ref false in
        Fun.protect
          ~finally:(fun () -> if not !ok then Db.Writer.abort w)
          (fun () ->
            Q.union [ clean_lines; dirty_joined ]
            |> Q.bind Joined.def
            |> Q.iter_batches (fun b ->
                if Batch.length b > 0 then begin
                  let ws = Batch.column b Joined.ways in
                  for i = 0 to Batch.length b - 1 do
                    let k = Slice.list_length ws i in
                    n_lines := !n_lines + k;
                    if k >= 2 then begin
                      joined_ways := !joined_ways + k;
                      incr chains
                    end
                  done;
                  Db.Writer.add_batch w b
                end);
            Db.Writer.commit w;
            ok := true);
        let table = Db.table db out_lines_path ~def:Joined.def in
        ( table,
          {
            lines = !n_lines;
            joined = !joined_ways;
            chains = !chains;
            cycles = 0;
            rows = Table.length table;
          } )
      end
      else begin
        let clean_chains =
          Q.scan prev_chains
          |> Q.anti_join
               ~on:[ (Place.chain, Dirty_id.id) ]
               (Q.scan dirty_chains_tbl)
        in
        Db.materialize ~unique:[ Place.way ] db out_chains_path
          (Q.union [ clean_chains; Q.scan dirty_places_tbl ]
          |> Q.bind Place.def |> Q.order_by [ Place.way ]);
        let out_places = Db.table db out_chains_path ~def:Place.def in
        Db.materialize db out_lines_path
          (Q.union [ clean_lines; dirty_joined ]
          |> Q.bind Joined.def
          |> Q.order_by [ Joined.hilbert; Joined.osm_id ]);
        let table = Db.table db out_lines_path ~def:Joined.def in
        compute_stats table out_places
      end)

let materialize ?(sort = true) ?(directed = true) db (tables : Build.tables) =
  let can_reuse =
    (not directed)
    &&
    match Atomic.get last_directed with
    | Some s ->
        String.equal s.db_path (Db.path db)
        && s.lines_tbl == tables.lines
        && s.coast_tbl == tables.coastlines
        && Db.mem db lines_path && Db.mem db chains_path
    | None -> false
  in
  if can_reuse then materialize_undirected_from_directed db tables
  else begin
    let suffix = if directed then "" else "_undirected" in
    let chains_path = chains_path ^ suffix
    and lines_path = lines_path ^ suffix in
    let tmp_path = "render/line_classified_tmp" ^ suffix in
    Db.materialize db tmp_path (classified ~directed tables);
    let tmp_tbl = Db.table db tmp_path ~def:Line.def in
    Fun.protect
      ~finally:(fun () ->
        Table.release tmp_tbl;
        Db.drop db tmp_path)
      (fun () ->
        let lines = Q.scan tmp_tbl in
        Db.materialize ~unique:[ Place.way ] db chains_path
          (places lines |> Q.order_by [ Place.way ]);
        let places = Db.table db chains_path ~def:Place.def in
        let joined_q =
          if sort then joined lines places else joined_unsorted lines places
        in
        Db.materialize db lines_path joined_q;
        let table = Db.table db lines_path ~def:Joined.def in
        if directed then
          Atomic.set last_directed
            (Some
               {
                 db_path = Db.path db;
                 lines_tbl = tables.lines;
                 coast_tbl = tables.coastlines;
               });
        compute_stats table places)
  end

let materialize_both ?(drop_intermediate = false) ?coarse_keep db
    (tables : Build.tables) =
  let tmp_path = "render/line_classified_tmp" in
  Db.materialize db tmp_path (classified ~directed:true tables);
  let tmp_tbl = Db.table db tmp_path ~def:Line.def in
  Fun.protect
    ~finally:(fun () ->
      Table.release tmp_tbl;
      Db.drop db tmp_path)
    (fun () ->
      let lines = Q.scan tmp_tbl in
      let chains_n = ref 0 and cycles_n = ref 0 in
      let w_ch =
        Db.Writer.create ~sorted_by:[ Place.way ] ~unique:[ Place.way ]
          ~trusted_order:true db chains_path Place.def
      in
      let ch_ok = ref false in
      Fun.protect
        ~finally:(fun () -> if not !ch_ok then Db.Writer.abort w_ch)
        (fun () ->
          places lines |> Q.order_by [ Place.way ]
          |> Q.iter_batches (fun b ->
              let n = Batch.length b in
              if n > 0 then begin
                let seq_v = Slice.Int.of_slice (Batch.column b Place.seq)
                and cy_v = Slice.Bool.of_slice (Batch.column b Place.cycle) in
                for i = 0 to n - 1 do
                  if Slice.Int.get seq_v i = 0 then begin
                    incr chains_n;
                    if Slice.Bool.get cy_v i then incr cycles_n
                  end
                done;
                Db.Writer.add_batch w_ch b
              end);
          Db.Writer.commit w_ch;
          ch_ok := true);
      let places_tbl = Db.table db chains_path ~def:Place.def in
      let joined_q =
        if drop_intermediate then joined_unsorted lines places_tbl
        else joined lines places_tbl
      in
      let n_lines = ref 0 in
      let sorted_by : Exprs.t option =
        if drop_intermediate then None
        else Some [ Joined.hilbert; Joined.osm_id ]
      in
      let w_ln =
        Db.Writer.create ?sorted_by ~trusted_order:(not drop_intermediate) db
          lines_path Joined.def
      in
      let ln_ok = ref false in
      Fun.protect
        ~finally:(fun () -> if not !ln_ok then Db.Writer.abort w_ln)
        (fun () ->
          Q.iter_batches
            (fun b ->
              let n = Batch.length b in
              if n > 0 then begin
                let ws = Batch.column b Joined.ways in
                for i = 0 to n - 1 do
                  n_lines := !n_lines + Slice.list_length ws i
                done;
                Db.Writer.add_batch w_ln b
              end)
            joined_q;
          Db.Writer.commit w_ln;
          ln_ok := true);
      let dir_table = Db.table db lines_path ~def:Joined.def in
      let dir_res =
        ( dir_table,
          {
            lines = !n_lines;
            joined = Table.length places_tbl;
            chains = !chains_n;
            cycles = !cycles_n;
            rows = Table.length dir_table;
          } )
      in
      Atomic.set last_directed
        (Some
           {
             db_path = Db.path db;
             lines_tbl = tables.lines;
             coast_tbl = tables.coastlines;
           });
      let undir_res =
        materialize_undirected_from_directed ~drop_intermediate ?coarse_keep
          ~dir_tbl:tmp_tbl db tables
      in
      if drop_intermediate then begin
        Table.release places_tbl;
        if Db.mem db chains_path then Db.drop db chains_path
      end;
      (dir_res, undir_res))
