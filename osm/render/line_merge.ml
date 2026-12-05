open Engine
module F = Osm_geometry.Feature_tables
module Rules = Osm_geometry.Rules

(* ---- Pairing the ends at a node ---- *)

type end_ = { way : int; last : bool; dx : float; dy : float }

let compare_end a b = compare (a.way, a.last) (b.way, b.last)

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
  let candidates = List.sort compare !candidates in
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

let state tags =
  let layer = match Option.bind (List.assoc_opt "layer" tags) int_of_string_opt with Some l -> max (-100) (min 100 l) | None -> 0 in
  let flag k = match List.assoc_opt k tags with Some v -> v <> "no" | None -> false in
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

let tags_func name f (keys : string list E.t) values =
  E.func2 name Type.(list string) Type.(list string) Type.int (fun k v -> f (Rules.zip k v)) keys values

(* The first (or last) node of a way in its direction of travel. *)
let end_node name ~last cls (keys : string list E.t) values first_node last_node =
  E.func (name ^ "_node") Type.int
    [ (Type.int, cls); (Type.(list string), keys); (Type.(list string), values); (Type.int, first_node); (Type.int, last_node) ]
    (fun c k v f l -> if (Layering.oneway c (Rules.zip k v) < 0) <> last then l else f)

let classified ?(directed = true) (t : Build.tables) =
  let source (module M : F.LINES) table =
    let cls = col ~ty:Type.int "cls" in
    let bucket =
      E.func "bucket" Type.int
        [ (Type.int, cls); (Type.(list string), M.tag_keys); (Type.(list string), M.tag_values) ]
        (fun c keys values ->
          let tags = Rules.zip keys values in
          if directed then Layering.bucket c tags else Layering.level c tags)
    in
    Q.scan table
    |> Q.with_column "cls" (Build.style_class Line M.tag_keys M.tag_values)
    |> Q.filter E.(cls >= int 0)
    |> Q.select
         [
           M.osm_id |> as_ "osm_id";
           cls |> as_ "cls";
           bucket |> as_ "bucket";
           tags_func "state" state M.tag_keys M.tag_values |> as_ "state";
           oriented "oriented_lons" cls M.tag_keys M.tag_values M.lons |> as_ "lons";
           oriented "oriented_lats" cls M.tag_keys M.tag_values M.lats |> as_ "lats";
           end_node "first" ~last:false cls M.tag_keys M.tag_values M.first_node M.last_node |> as_ "first_node";
           end_node "last" ~last:true cls M.tag_keys M.tag_values M.first_node M.last_node |> as_ "last_node";
           M.complete |> as_ "complete";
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

(* The direction out of the end vertex [i] of a line, towards [i + step], ... *)
let direction xs ys i step =
  let n = Array.length xs in
  let rec go j =
    if j < 0 || j >= n then (0., 0.)
    else if xs.(j) = xs.(i) && ys.(j) = ys.(i) then go (j + step)
    else
      let c = cos (float ys.(i) *. 1e-7 *. Float.pi /. 180.) in
      (float (xs.(j) - xs.(i)) *. c, float (ys.(j) - ys.(i)))
  in
  go (i + step)

let ends lines =
  lines
  |> Q.filter E.(Line.complete && Line.first_node <> Line.last_node)
  |> Q.flat_map "line_ends" End.def [ Line.osm_id; Line.lons; Line.lats; Line.first_node; Line.last_node ] (fun r out ->
      let way = Row.get r Line.osm_id in
      let xs = Array.of_list (Row.get r Line.lons) and ys = Array.of_list (Row.get r Line.lats) in
      let n = Array.length xs in
      let emit last node i step =
        let dx, dy = direction xs ys i step in
        Rows.add out (fun o ->
            Record.set o End.node node;
            Record.set o End.code (code way last);
            Record.set o End.dx dx;
            Record.set o End.dy dy)
      in
      if n >= 2 then begin
        emit false (Row.get r Line.first_node) 0 1;
        emit true (Row.get r Line.last_node) (n - 1) (-1)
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
        Record.set o Link.a (List.map (fun (e, _) -> code e.way e.last) pairs);
        Record.set o Link.b (List.map (fun (_, f) -> code f.way f.last) pairs))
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
        let places = chains_with_cycles ~directed links |> Array.to_list in
        let set c f = Record.set o c (List.map f places) in
        set Chain.member (fun (p, _) -> p.member);
        set Chain.chain (fun (p, _) -> p.chain);
        set Chain.seq (fun (p, _) -> p.seq);
        set Chain.reversed (fun (p, _) -> Bool.to_int p.reversed);
        set Chain.cycle (fun (_, c) -> Bool.to_int c))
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
end

let joined lines places =
  let chain = col ~ty:Type.int "chain_id" and seq = col ~ty:Type.int "member_seq" in
  let rev = col ~ty:Type.bool "member_reversed" in
  let concat_udf =
    Agg.udf_record "concat" Concat.def [ seq; rev; Line.osm_id; Line.lons; Line.lats ] (fun g o ->
        let seqs = Group.column g seq and revs = Group.column g rev and ids = Group.column g Line.osm_id in
        let lons = Group.column g Line.lons and lats = Group.column g Line.lats in
        let order = Array.init (Group.length g) Fun.id in
        Array.sort (fun i j -> compare (Slice.get seqs i) (Slice.get seqs j)) order;
        let members =
          Array.to_list order
          |> List.map (fun i -> (Array.of_list (Slice.get lons i), Array.of_list (Slice.get lats i), Slice.get revs i))
        in
        let xs, ys = concat members in
        (* Member [k] starts at the last vertex of member [k - 1] (shared). *)
        let starts =
          List.fold_left (fun (acc, at) (l, _, _) -> (at :: acc, at + Array.length l - 1)) ([], 0) members
          |> fst |> List.rev
        in
        Record.set o Concat.lons (Array.to_list xs);
        Record.set o Concat.lats (Array.to_list ys);
        Record.set o Concat.ways (Array.to_list (Array.map (Slice.get ids) order));
        Record.set o Concat.starts starts)
  in
  let min_lon = col ~ty:Type.int "min_lon" and max_lon = col ~ty:Type.int "max_lon" in
  let min_lat = col ~ty:Type.int "min_lat" and max_lat = col ~ty:Type.int "max_lat" in
  lines
  |> Q.left_join ~on:[ (Line.osm_id, Place.way) ] (Q.scan places)
  |> Q.with_column "chain_id" (E.coalesce Place.chain Line.osm_id)
  |> Q.with_column "member_seq" (E.coalesce Place.seq (E.int 0))
  |> Q.with_column "member_reversed" (E.coalesce Place.reversed (E.bool false))
  |> Q.group_by [ chain ] [ concat_udf; Agg.first Line.cls |> as_ "cls"; Agg.first Line.bucket |> as_ "bucket" ]
  |> Q.with_column "min_lon" (E.list_min Concat.lons)
  |> Q.with_column "min_lat" (E.list_min Concat.lats)
  |> Q.with_column "max_lon" (E.list_max Concat.lons)
  |> Q.with_column "max_lat" (E.list_max Concat.lats)
  |> Q.with_column "hilbert" (Spatial.Hilbert.expr E.((min_lon + max_lon) / int 2) E.((min_lat + max_lat) / int 2))
  |> Q.select
       [
         chain |> as_ "osm_id";
         col ~ty:Type.int "cls";
         col ~ty:Type.int "bucket";
         Concat.lons;
         Concat.lats;
         Concat.ways;
         Concat.starts;
         min_lon;
         min_lat;
         max_lon;
         max_lat;
         col ~ty:Type.int "hilbert";
       ]
  |> Q.bind Joined.def
  |> Q.order_by [ Joined.hilbert; Joined.osm_id ]

type stats = { lines : int; joined : int; chains : int; cycles : int; rows : int }

let chains_path = "render/line_chains"
let lines_path = "render/lines"

let materialize ?(directed = true) db tables =
  let suffix = if directed then "" else "_undirected" in
  let chains_path = chains_path ^ suffix and lines_path = lines_path ^ suffix in
  let lines = classified ~directed tables in
  Db.materialize db chains_path (places lines |> Q.order_by [ Place.way ]);
  let places = Db.table db chains_path ~def:Place.def in
  Db.materialize db lines_path (joined lines places);
  let table = Db.table db lines_path ~def:Joined.def in
  let n_lines = ref 0 in
  Q.scan table |> Q.select [ E.list_length Joined.ways |> as_ "n" ] |> Q.iter_rows (fun r -> n_lines := !n_lines + Row.get r (col ~ty:Type.int "n"));
  let chains = ref 0 and cycles = ref 0 in
  Q.scan places
  |> Q.filter E.(Place.seq = int 0)
  |> Q.iter_rows (fun r ->
      incr chains;
      if Row.get r Place.cycle then incr cycles);
  (table, { lines = !n_lines; joined = Table.length places; chains = !chains; cycles = !cycles; rows = Table.length table })
