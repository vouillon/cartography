open Engine
module F = Osm_geometry.Feature_tables
module Rules = Osm_geometry.Rules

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
  if na = 0. || nb = 0. then 2. else ((a.dx *. b.dx) +. (a.dy *. b.dy)) /. (na *. nb)

let pair ?(directed = false) ends =
  let ends = Array.copy ends in
  Array.sort compare_end ends;
  let n = Array.length ends in
  let candidates = ref [] in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      (* Directed (one-way) lines join head to tail only: the last node of one, the first
         of the other. *)
      if ends.(i).way <> ends.(j).way && ((not directed) || ends.(i).last <> ends.(j).last) then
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
    Array.sort Int.compare a;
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
    if g >= 0 && g <> f then invalid_arg "Line_merge.chains: an end with two partners"
    else partner.(e) <- f
  in
  (* In the links' order, so that the first faulty link raises. *)
  Array.iter
    (fun (w, l, v, m) ->
      if w = v then invalid_arg "Line_merge.chains: a way linked to itself";
      let e = (2 * index w) + Bool.to_int l and f = (2 * index v) + Bool.to_int m in
      link e f;
      link f e)
    links;
  let visited = Array.make k false in
  let out = Array.make k ({ member = 0; chain = 0; seq = 0; reversed = false }, false) in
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
      let first_free = partner.(2 * i) < 0 and last_free = partner.((2 * i) + 1) < 0 in
      if first_free then walk ~cycle:false i false
      else if last_free && not directed then walk ~cycle:false i true
    end
  done;
  for i = 0 to k - 1 do
    if not visited.(i) then walk ~cycle:true i false
  done;
  out

let chains ?directed links = Array.map fst (chains_with_cycles ?directed links)

let concat members =
  let xs = ref [] and ys = ref [] in
  List.iteri
    (fun k (lons, lats, reversed) ->
      let n = Array.length lons in
      if Array.length lats <> n || n = 0 then invalid_arg "Line_merge.concat";
      let at i = if reversed then n - 1 - i else i in
      if k > 0 && (lons.(at 0) <> List.hd !xs || lats.(at 0) <> List.hd !ys) then
        invalid_arg "Line_merge.concat: members do not share their junction vertex";
      for i = (if k = 0 then 0 else 1) to n - 1 do
        xs := lons.(at i) :: !xs;
        ys := lats.(at i) :: !ys
      done)
    members;
  (Array.of_list (List.rev !xs), Array.of_list (List.rev !ys))

(* ---- Runs: a joined line cut at its members' junctions ---- *)

(* Mercator metres per 1e-7 degree of longitude. *)
let unit_m = 2. *. Float.pi *. Map_format.Mercator.radius /. 360e7

let runs ~max_extent lons lats starts =
  let n = Array.length lons and k = Array.length starts in
  if n <> Array.length lats || k = 0 || starts.(0) <> 0 then invalid_arg "Line_merge.runs";
  let last_vertex i = if i + 1 < k then starts.(i + 1) else n - 1 in
  (* The box of member [i], in Mercator metres. *)
  let box i =
    let x0 = ref infinity and x1 = ref neg_infinity and y0 = ref infinity and y1 = ref neg_infinity in
    for v = starts.(i) to last_vertex i do
      let x = float lons.(v) *. unit_m and y = Map_format.Mercator.y_of_lat (float lats.(v) *. 1e-7) in
      x0 := Float.min !x0 x;
      x1 := Float.max !x1 x;
      y0 := Float.min !y0 y;
      y1 := Float.max !y1 y
    done;
    (!x0, !y0, !x1, !y1)
  in
  let union (a0, b0, a1, b1) (c0, d0, c1, d1) = (Float.min a0 c0, Float.min b0 d0, Float.max a1 c1, Float.max b1 d1) in
  let fits (x0, y0, x1, y1) = x1 -. x0 <= max_extent && y1 -. y0 <= max_extent in
  if k = 1 || max_extent = infinity then [ (0, k - 1) ]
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

(* ---- Tags ---- *)

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let state tags =
  let layer = match Option.bind (assoc_str "layer" tags) int_of_string_opt with Some l -> max (-100) (min 100 l) | None -> 0 in
  let flag k = match assoc_str k tags with Some v -> not (String.equal v "no") | None -> false in
  ((layer + 100) * 4) + (2 * Bool.to_int (flag "bridge")) + Bool.to_int (flag "tunnel")

(* ---- Direction ---- *)

let reverse_if_backward ~cls tags l = if Layering.oneway cls tags < 0 then List.rev l else l

let oriented name cls (keys : string list E.t) values (l : int list E.t) =
  E.func name Type.(list int)
    [ (Type.int, cls); (Type.(list string), keys); (Type.(list string), values); (Type.(list int), l) ]
    (fun c k v l -> reverse_if_backward ~cls:c (Rules.zip k v) l)

let directed_bucket b = b land Layering.oneway_bit <> 0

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

let compile_state ~keys:kc ~values:vc =
  let module C = Slice.String_list_codes in
  let k_layer = C.find_code kc "layer" in
  let k_bridge = C.find_code kc "bridge" in
  let k_tunnel = C.find_code kc "tunnel" in
  let v_no = C.find_code vc "no" in
  let assoc_code k0 v0 len kcode =
    if kcode < 0 then -1
    else
      let rec go j =
        if j = len then -1
        else if C.code kc (k0 + j) = kcode then C.code vc (v0 + j)
        else go (j + 1)
      in
      go 0
  in
  fun row ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let len = k1 - k0 in
    let lv = assoc_code k0 v0 len k_layer in
    let layer =
      if lv < 0 then 0
      else
        match int_of_string_opt (C.get_string vc lv) with
        | Some l -> max (-100) (min 100 l)
        | None -> 0
    in
    let bv = assoc_code k0 v0 len k_bridge in
    let bridge = bv >= 0 && bv <> v_no in
    let tv = assoc_code k0 v0 len k_tunnel in
    let tunnel = tv >= 0 && tv <> v_no in
    ((layer + 100) * 4) + (2 * Bool.to_int bridge) + Bool.to_int tunnel

let classified ?(directed = true) (t : Build.tables) =
  let source (module M : F.LINES) table =
    Q.scan table
    |> Q.flat_map_batch ~at_most_one:true "classify_line" Line.def
         [ M.osm_id; M.tag_keys; M.tag_values; M.lons; M.lats; M.first_node; M.last_node; M.complete ]
         (fun b ->
           let osm_id_c = Batch.column b M.osm_id in
           let kc = Slice.String_list_codes.of_slice (Batch.column b M.tag_keys) in
           let vc = Slice.String_list_codes.of_slice (Batch.column b M.tag_values) in
           let lons_c = Batch.column b M.lons in
           let lats_c = Batch.column b M.lats in
           let first_c = Batch.column b M.first_node in
           let last_c = Batch.column b M.last_node in
           let complete_c = Batch.column b M.complete in
           let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
           let lay = Layering.compile ~keys:kc ~values:vc in
           let state_row = compile_state ~keys:kc ~values:vc in
           fun row out ->
             let c = classify row in
             if c >= 0 then begin
               let b = if directed then lay.bucket_row c row else lay.level_row c row in
               let st = state_row row in
               let back = lay.oneway_row c row < 0 in
               let f = Slice.get first_c row and l = Slice.get last_c row in
               if back then begin
                 let lons = Slice.get_int_array lons_c row and lats = Slice.get_int_array lats_c row in
                 rev_in_place lons;
                 rev_in_place lats;
                 Rows.add out (fun o ->
                     Record.set o Line.osm_id (Slice.get osm_id_c row);
                     Record.set o Line.cls c;
                     Record.set o Line.bucket b;
                     Record.set o Line.state st;
                     Record.set_int_array o Line.lons lons;
                     Record.set_int_array o Line.lats lats;
                     Record.set o Line.first_node l;
                     Record.set o Line.last_node f;
                     Record.set o Line.complete (Slice.get complete_c row))
               end
               else
                 Rows.add out (fun o ->
                     Record.set o Line.osm_id (Slice.get osm_id_c row);
                     Record.set o Line.cls c;
                     Record.set o Line.bucket b;
                     Record.set o Line.state st;
                     Record.copy_from o Line.lons lons_c row;
                     Record.copy_from o Line.lats lats_c row;
                     Record.set o Line.first_node f;
                     Record.set o Line.last_node l;
                     Record.set o Line.complete (Slice.get complete_c row))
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
  Q.union [ source (module F.Lines) t.lines; source (module F.Coastlines) t.coastlines ] |> Q.bind Line.def

module End = struct
  let def = Table.define "line_end"
  let node = Table.int def "node"
  let code = Table.int def "end"
  let dx = Table.float def "dx"
  let dy = Table.float def "dy"
end

module Link = struct
  let def = Table.define "line_link"
  let a = Table.list def Type.int "a"
  let b = Table.list def Type.int "b"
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
  |> Q.flat_map_batch "line_ends" End.def [ Line.osm_id; Line.lons; Line.lats; Line.first_node; Line.last_node ]
       (fun b ->
         let osm_id_c = Batch.column b Line.osm_id in
         let xs = Slice.Int_list.of_slice (Batch.column b Line.lons) in
         let ys = Slice.Int_list.of_slice (Batch.column b Line.lats) in
         let first_c = Batch.column b Line.first_node in
         let last_c = Batch.column b Line.last_node in
         fun row out ->
           let lo = Slice.Int_list.row_start xs row and hi = Slice.Int_list.row_end xs row in
           if hi - lo >= 2 then begin
             let way = Slice.get osm_id_c row in
             let dx0, dy0 = direction_view xs ys lo hi lo 1 in
             Rows.add out (fun o ->
                 Record.set o End.node (Slice.get first_c row);
                 Record.set o End.code (code way false);
                 Record.set o End.dx dx0;
                 Record.set o End.dy dy0);
             let dx1, dy1 = direction_view xs ys lo hi (hi - 1) (-1) in
             Rows.add out (fun o ->
                 Record.set o End.node (Slice.get last_c row);
                 Record.set o End.code (code way true);
                 Record.set o End.dx dx1;
                 Record.set o End.dy dy1)
           end)

let links lines =
  let pair_udf =
    Agg.udf_record "pair" Link.def [ End.code; End.dx; End.dy; Line.bucket ] (fun g o ->
        let codes = Group.column g End.code and dx = Group.column g End.dx and dy = Group.column g End.dy in
        let directed = Group.length g > 0 && directed_bucket (Slice.get (Group.column g Line.bucket) 0) in
        let ends =
          Array.init (Group.length g) (fun i ->
              let e = Slice.get codes i in
              { way = way_of e; last = is_last e; dx = Slice.get dx i; dy = Slice.get dy i })
        in
        let pairs = if Array.length ends < 2 then [] else pair ~directed ends in
        let np = List.length pairs in
        let aa = Array.make np 0 and bb = Array.make np 0 in
        List.iteri
          (fun idx (e, f) ->
            Array.unsafe_set aa idx (code e.way e.last);
            Array.unsafe_set bb idx (code f.way f.last))
          pairs;
        Record.set_int_array o Link.a aa;
        Record.set_int_array o Link.b bb)
  in
  ends lines
  |> Q.group_by [ Line.cls; Line.bucket; Line.state; End.node ] [ pair_udf ]
  |> Q.unnest [ Link.a; Link.b ]

let places lines =
  let a = col ~ty:Type.int "a" and b = col ~ty:Type.int "b" in
  let chains_udf =
    Agg.udf_record "chains" Chain.def [ a; b; Line.bucket ] (fun g o ->
        let directed = Group.length g > 0 && directed_bucket (Slice.get (Group.column g Line.bucket) 0) in
        let a = Group.column g a and b = Group.column g b in
        let links =
          Array.init (Group.length g) (fun i ->
              let e = Slice.get a i and f = Slice.get b i in
              (way_of e, is_last e, way_of f, is_last f))
        in
        let places = chains_with_cycles ~directed links in
        let np = Array.length places in
        let mem = Array.make np 0
        and ch = Array.make np 0
        and sq = Array.make np 0
        and rv = Array.make np 0
        and cy = Array.make np 0 in
        for i = 0 to np - 1 do
          let p, c = Array.unsafe_get places i in
          Array.unsafe_set mem i p.member;
          Array.unsafe_set ch i p.chain;
          Array.unsafe_set sq i p.seq;
          Array.unsafe_set rv i (Bool.to_int p.reversed);
          Array.unsafe_set cy i (Bool.to_int c)
        done;
        Record.set_int_array o Chain.member mem;
        Record.set_int_array o Chain.chain ch;
        Record.set_int_array o Chain.seq sq;
        Record.set_int_array o Chain.reversed rv;
        Record.set_int_array o Chain.cycle cy)
  in
  let icol name = col ~ty:Type.int name in
  links lines
  |> Q.group_by [ Line.cls; Line.bucket; Line.state ] [ chains_udf ]
  |> Q.unnest [ Chain.member; Chain.chain; Chain.seq; Chain.reversed; Chain.cycle ]
  |> Q.group_by [ icol "member" ]
       [
         Agg.first (icol "chain") |> as_ "chain";
         Agg.first (icol "seq") |> as_ "seq";
         Agg.first E.(icol "reversed" = int 1) |> as_ "reversed";
         Agg.first E.(icol "cycle" = int 1) |> as_ "cycle";
       ]
  |> Q.select [ icol "member" |> as_ "way"; icol "chain"; icol "seq"; col ~ty:Type.bool "reversed"; col ~ty:Type.bool "cycle" ]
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

let joined lines places =
  let chain = col ~ty:Type.int "chain_id" and seq = col ~ty:Type.int "member_seq" in
  let rev = col ~ty:Type.bool "member_reversed" in
  let concat_udf =
    Agg.udf_record "concat" Concat.def [ seq; rev; Line.osm_id; Line.lons; Line.lats ] (fun g o ->
        let ng = Group.length g in
        let revs = Group.column g rev and ids = Group.column g Line.osm_id in
        let lons = Group.column g Line.lons and lats = Group.column g Line.lats in
        if ng = 1 && not (Slice.get revs 0) then begin
          Record.copy_from o Concat.lons lons 0;
          Record.copy_from o Concat.lats lats 0;
          Record.set_int_array o Concat.ways [| Slice.get ids 0 |];
          Record.set_int_array o Concat.starts [| 0 |];
          match (Slice.int_list_min_max_opt lons 0, Slice.int_list_min_max_opt lats 0) with
          | Some (x0, x1), Some (y0, y1) ->
              Record.set o Concat.min_lon x0;
              Record.set o Concat.min_lat y0;
              Record.set o Concat.max_lon x1;
              Record.set o Concat.max_lat y1;
              Record.set o Concat.hilbert
                (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2))
          | _ -> ()
        end
        else begin
          let xs, ys, ways, starts =
            if ng = 1 then begin
              let xs = Slice.get_int_array lons 0 and ys = Slice.get_int_array lats 0 in
              rev_in_place xs;
              rev_in_place ys;
              (xs, ys, [| Slice.get ids 0 |], [| 0 |])
            end
            else begin
              let seqs = Group.column g seq in
              let order = Array.init ng Fun.id in
              Array.sort (fun i j -> Int.compare (Slice.get seqs i) (Slice.get seqs j)) order;
              let members =
                Array.to_list order
                |> List.map (fun i -> (Slice.get_int_array lons i, Slice.get_int_array lats i, Slice.get revs i))
              in
              let xs, ys = concat members in
              (* Member [k] starts at the last vertex of member [k - 1] (shared). *)
              let starts = Array.make ng 0 in
              let at = ref 0 in
              List.iteri
                (fun k (l, _, _) ->
                  Array.unsafe_set starts k !at;
                  at := !at + Array.length l - 1)
                members;
              (xs, ys, Array.map (Slice.get ids) order, starts)
            end
          in
          Record.set_int_array o Concat.lons xs;
          Record.set_int_array o Concat.lats ys;
          Record.set_int_array o Concat.ways ways;
          Record.set_int_array o Concat.starts starts;
          let nv = Array.length xs in
          if nv > 0 then begin
            let x0 = ref (Array.unsafe_get xs 0) and x1 = ref (Array.unsafe_get xs 0) in
            let y0 = ref (Array.unsafe_get ys 0) and y1 = ref (Array.unsafe_get ys 0) in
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
  lines
  |> Q.left_join ~on:[ (Line.osm_id, Place.way) ] (Q.scan places)
  |> Q.with_column "chain_id" (E.coalesce Place.chain Line.osm_id)
  |> Q.with_column "member_seq" (E.coalesce Place.seq (E.int 0))
  |> Q.with_column "member_reversed" (E.coalesce Place.reversed (E.bool false))
  |> Q.group_by [ chain ] [ concat_udf; Agg.first Line.cls |> as_ "cls"; Agg.first Line.bucket |> as_ "bucket" ]
  |> Q.select
       [
         chain |> as_ "osm_id";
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
  |> Q.bind Joined.def
  |> Q.order_by [ Joined.hilbert; Joined.osm_id ]

type stats = { lines : int; joined : int; chains : int; cycles : int; rows : int }

let chains_path = "render/line_chains"
let lines_path = "render/lines"

let materialize ?(directed = true) db tables =
  let suffix = if directed then "" else "_undirected" in
  let chains_path = chains_path ^ suffix and lines_path = lines_path ^ suffix in
  let tmp_path = "render/line_classified_tmp" ^ suffix in
  Db.materialize db tmp_path (classified ~directed tables);
  Fun.protect
    ~finally:(fun () -> Db.drop db tmp_path)
    (fun () ->
      let lines = Q.scan (Db.table db tmp_path ~def:Line.def) in
      Db.materialize db chains_path (places lines |> Q.order_by [ Place.way ]);
      let places = Db.table db chains_path ~def:Place.def in
      Db.materialize db lines_path (joined lines places);
      let table = Db.table db lines_path ~def:Joined.def in
      let n_lines = ref 0 in
      Q.scan table
      |> Q.select [ Joined.ways ]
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
      (table, { lines = !n_lines; joined = Table.length places; chains = !chains; cycles = !cycles; rows = Table.length table }))
