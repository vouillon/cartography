module C = Geom.Coords
module P = Predicates

type role = Outer | Inner | Unknown

let role_equal a b =
  match (a, b) with
  | Outer, Outer | Inner, Inner | Unknown, Unknown -> true
  | _ -> false

let role_of_string = function
  | "outer" -> Outer
  | "inner" -> Inner
  | _ -> Unknown

type member = {
  way_id : int;
  first_node : int;
  last_node : int;
  coords : Geom.Coords.t;
  role : role;
}

type diagnostic =
  | Empty_member of { member : int }
  | Duplicate_member of { member : int; duplicate_of : int }
  | Unclosed_chain of { members : int list; start_node : int; end_node : int }
  | Degenerate_ring of { members : int list }
  | Self_intersecting_ring of { ring : int }
  | Coincident_rings of { ring : int; other : int }
  | Role_mismatch of { ring : int; members : int list; expected : role }

type ring_info = { members : int array; outer : bool }

type result = {
  polygons : Geom.Multi_polygon.t;
  rings : ring_info array;
  diagnostics : diagnostic list;
}

let string_of_role = function
  | Outer -> "outer"
  | Inner -> "inner"
  | Unknown -> "unknown"

let pp_ints ppf l =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_char ppf ',')
    Format.pp_print_int ppf l

let pp_diagnostic ppf = function
  | Empty_member { member } -> Format.fprintf ppf "empty member %d" member
  | Duplicate_member { member; duplicate_of } ->
      Format.fprintf ppf "member %d duplicates member %d" member duplicate_of
  | Unclosed_chain { members; start_node; end_node } ->
      Format.fprintf ppf "unclosed chain [%a] from node %d to node %d" pp_ints
        members start_node end_node
  | Degenerate_ring { members } ->
      Format.fprintf ppf "degenerate ring [%a]" pp_ints members
  | Self_intersecting_ring { ring } ->
      Format.fprintf ppf "self-intersecting ring %d" ring
  | Coincident_rings { ring; other } ->
      Format.fprintf ppf "rings %d and %d coincide" ring other
  | Role_mismatch { ring; members; expected } ->
      Format.fprintf ppf "ring %d is %s but members [%a] say otherwise" ring
        (string_of_role expected) pp_ints members

(* ---------- Stitching ---------- *)

(* A step of a walk: member [m] traversed forward or backward, encoded as
   [2 * m + (if forward then 0 else 1)]. *)
let step m forward = (2 * m) + if forward then 0 else 1
let step_member s = s lsr 1
let step_forward s = s land 1 = 0

module Int_tbl = Hashtbl.Make (Int)

type stitched = {
  closed : int list list (* rings as step lists *);
  chains : (int list * int * int) list;
}

let stitch (members : member array) usable =
  let k = Array.length members in
  if k = 1 then
    if usable.(0) then
      let w = members.(0) in
      if w.first_node = w.last_node then
        { closed = [ [ step 0 true ] ]; chains = [] }
      else
        {
          closed = [];
          chains = [ ([ step 0 true ], w.first_node, w.last_node) ];
        }
    else { closed = []; chains = [] }
  else begin
    let incident : Geom.Ints.t Int_tbl.t = Int_tbl.create (max 8 (2 * k)) in
    let node_order = Geom.Ints.create () in
    let add_incidence node m =
      match Int_tbl.find_opt incident node with
      | Some l -> Geom.Ints.add l m
      | None ->
          let l = Geom.Ints.create ~capacity:2 () in
          Geom.Ints.add l m;
          Int_tbl.add incident node l;
          Geom.Ints.add node_order node
    in
    let closed = ref [] in
    for m = 0 to k - 1 do
      if usable.(m) then begin
        let w = members.(m) in
        if w.first_node = w.last_node then closed := [ step m true ] :: !closed
        else begin
          add_incidence w.first_node m;
          add_incidence w.last_node m
        end
      end
    done;
    let used = Array.make k false in
    let chains = ref [] in
    (* Walk state: the current path as parallel stacks of nodes and steps
     (steps.(i) leads from nodes.(i) to nodes.(i+1)); [on_path] maps a node
     to its position in [nodes]. *)
    let nodes = Geom.Ints.create () and steps = Geom.Ints.create () in
    let on_path : int Int_tbl.t = Int_tbl.create 16 in
    let choose node prefer =
      let l = Int_tbl.find incident node in
      let best = ref (-1) in
      (* Scan from the largest member index down: the last candidate kept is
       the smallest index, among those with the preferred role if any. *)
      for i = Geom.Ints.length l - 1 downto 0 do
        let m = Geom.Ints.get l i in
        if
          (not used.(m))
          && (!best < 0 || role_equal prefer Unknown
             || role_equal members.(m).role prefer
             || not (role_equal members.(!best).role prefer))
        then best := m
      done;
      !best
    in
    let walk start =
      Geom.Ints.clear nodes;
      Geom.Ints.clear steps;
      Int_tbl.reset on_path;
      Geom.Ints.add nodes start;
      Int_tbl.replace on_path start 0;
      let cur = ref start and stuck = ref false in
      while not !stuck do
        let prefer =
          let n = Geom.Ints.length steps in
          if n = 0 then Unknown
          else members.(step_member (Geom.Ints.get steps (n - 1))).role
        in
        let m = choose !cur prefer in
        if m < 0 then stuck := true
        else begin
          used.(m) <- true;
          let w = members.(m) in
          let forward = w.first_node = !cur in
          let next = if forward then w.last_node else w.first_node in
          Geom.Ints.add steps (step m forward);
          match Int_tbl.find_opt on_path next with
          | Some p ->
              (* Cut the loop nodes.(p) -> ... -> next = nodes.(p) off as a ring. *)
              let ring =
                List.init
                  (Geom.Ints.length steps - p)
                  (fun i -> Geom.Ints.get steps (p + i))
              in
              closed := ring :: !closed;
              for i = p + 1 to Geom.Ints.length nodes - 1 do
                Int_tbl.remove on_path (Geom.Ints.get nodes i)
              done;
              Geom.Ints.truncate nodes (p + 1);
              Geom.Ints.truncate steps p;
              cur := next
          | None ->
              Int_tbl.replace on_path next (Geom.Ints.length nodes);
              Geom.Ints.add nodes next;
              cur := next
        end
      done;
      if Geom.Ints.length steps > 0 then
        chains :=
          ( List.init (Geom.Ints.length steps) (fun i -> Geom.Ints.get steps i),
            start,
            Geom.Ints.get nodes (Geom.Ints.length nodes - 1) )
          :: !chains
    in
    let has_unused node =
      let l = Int_tbl.find incident node in
      let r = ref false in
      for i = 0 to Geom.Ints.length l - 1 do
        if not used.(Geom.Ints.get l i) then r := true
      done;
      !r
    in
    let odd node = Geom.Ints.length (Int_tbl.find incident node) land 1 = 1 in
    for pass = 0 to 1 do
      for i = 0 to Geom.Ints.length node_order - 1 do
        let node = Geom.Ints.get node_order i in
        if pass = 1 || odd node then
          while has_unused node do
            walk node
          done
      done
    done;
    { closed = List.rev !closed; chains = List.rev !chains }
  end

(* Ring coordinates from steps: shared vertices once, closing vertex dropped,
   consecutive duplicates removed (cyclically). *)
let ring_coords (members : member array) steps =
  let xs = Geom.Ints.create () and ys = Geom.Ints.create () in
  let push x y =
    let n = Geom.Ints.length xs in
    if n = 0 || Geom.Ints.get xs (n - 1) <> x || Geom.Ints.get ys (n - 1) <> y
    then begin
      Geom.Ints.add xs x;
      Geom.Ints.add ys y
    end
  in
  List.iter
    (fun s ->
      let c = members.(step_member s).coords in
      let n = C.length c in
      if step_forward s then
        for i = 0 to n - 1 do
          push (C.x c i) (C.y c i)
        done
      else
        for i = n - 1 downto 0 do
          push (C.x c i) (C.y c i)
        done)
    steps;
  (* Drop closing vertices equal to the first one. *)
  while
    Geom.Ints.length xs > 1
    && Geom.Ints.get xs 0 = Geom.Ints.get xs (Geom.Ints.length xs - 1)
    && Geom.Ints.get ys 0 = Geom.Ints.get ys (Geom.Ints.length ys - 1)
  do
    Geom.Ints.truncate xs (Geom.Ints.length xs - 1);
    Geom.Ints.truncate ys (Geom.Ints.length ys - 1)
  done;
  C.of_arrays (Geom.Ints.to_array xs) (Geom.Ints.to_array ys)

(* ---------- Nesting ---------- *)

type ring = {
  coords : Geom.Coords.t;
  steps : int list;
  bbox : P.bbox;
  area : float; (* absolute, doubled, approximate: for ordering only *)
  sign : int;
  self_intersects : bool;
  mutable parent : int;
  mutable depth : int;
}

(* Does ring [outer] contain ring [inner]? [`Coincident] if every vertex and
   edge midpoint of [inner] lies on the boundary of [outer]. *)
let contains outer inner =
  let n = C.length inner.coords in
  let rec vertices i =
    if i = n then midpoints 0
    else
      match
        P.point_in_ring outer.coords (C.x inner.coords i) (C.y inner.coords i)
      with
      | P.Inside -> `Yes
      | P.Outside -> `No
      | P.Boundary -> vertices (i + 1)
  and midpoints i =
    if i = n then `Coincident
    else
      let j = if i + 1 = n then 0 else i + 1 in
      match
        P.midpoint_in_ring outer.coords (C.x inner.coords i)
          (C.y inner.coords i) (C.x inner.coords j) (C.y inner.coords j)
      with
      | P.Inside -> `Yes
      | P.Outside -> `No
      | P.Boundary -> midpoints (i + 1)
  in
  vertices 0

let reverse_coords c =
  let n = C.length c in
  C.of_arrays
    (Array.init n (fun i -> C.x c (n - 1 - i)))
    (Array.init n (fun i -> C.y c (n - 1 - i)))

let assemble_single (w : member) =
  let c0 = w.coords in
  let n0 = C.length c0 in
  if n0 < 2 then
    {
      polygons = Geom.Multi_polygon.empty;
      rings = [||];
      diagnostics = [ Empty_member { member = 0 } ];
    }
  else if w.first_node <> w.last_node then
    {
      polygons = Geom.Multi_polygon.empty;
      rings = [||];
      diagnostics =
        [
          Unclosed_chain
            {
              members = [ 0 ];
              start_node = w.first_node;
              end_node = w.last_node;
            };
        ];
    }
  else begin
    (* Fast dedup check: single closed ways almost never have internal duplicate vertices,
       just a closing vertex equal to the first. *)
    let n_trim = ref n0 in
    while
      !n_trim > 1
      && C.x c0 0 = C.x c0 (!n_trim - 1)
      && C.y c0 0 = C.y c0 (!n_trim - 1)
    do
      decr n_trim
    done;
    let has_dup = ref false in
    for i = 1 to !n_trim - 1 do
      if C.x c0 i = C.x c0 (i - 1) && C.y c0 i = C.y c0 (i - 1) then
        has_dup := true
    done;
    let coords =
      if not !has_dup then C.sub c0 ~pos:0 ~len:!n_trim
      else ring_coords [| w |] [ step 0 true ]
    in
    let sign = if C.length coords < 3 then 0 else P.ring_sign coords in
    if sign = 0 then
      {
        polygons = Geom.Multi_polygon.empty;
        rings = [||];
        diagnostics = [ Degenerate_ring { members = [ 0 ] } ];
      }
    else begin
      let self_intersects =
        match P.ring_self_intersects coords with
        | Some true -> true
        | _ -> false
      in
      let oriented = if sign = 1 then coords else reverse_coords coords in
      let diags = ref [] in
      if self_intersects then
        diags := Self_intersecting_ring { ring = 0 } :: !diags;
      if (not (role_equal w.role Unknown)) && not (role_equal w.role Outer) then
        diags :=
          Role_mismatch { ring = 0; members = [ 0 ]; expected = Outer }
          :: !diags;
      {
        polygons =
          {
            Geom.Multi_polygon.coords = oriented;
            rings = [| 0; C.length oriented |];
            polygons = [| 0; 1 |];
          };
        rings = [| { members = [| 0 |]; outer = true } |];
        diagnostics = List.rev !diags;
      }
    end
  end

let assemble (members : member array) =
  let k = Array.length members in
  if k = 1 then assemble_single members.(0)
  else begin
    let diags = ref [] in
    let diag d = diags := d :: !diags in
    let usable = Array.make k true in
    if k > 1 then begin
      let seen = Int_tbl.create (max 16 k) in
      Array.iteri
        (fun m (w : member) ->
          if C.length w.coords < 2 then begin
            usable.(m) <- false;
            diag (Empty_member { member = m })
          end
          else
            match Int_tbl.find_opt seen w.way_id with
            | Some first ->
                usable.(m) <- false;
                diag (Duplicate_member { member = m; duplicate_of = first })
            | None -> Int_tbl.add seen w.way_id m)
        members
    end;
    let { closed; chains } = stitch members usable in
    List.iter
      (fun (steps, start_node, end_node) ->
        diag
          (Unclosed_chain
             { members = List.map step_member steps; start_node; end_node }))
      chains;
    let rings =
      List.filter_map
        (fun steps ->
          let coords = ring_coords members steps in
          let sign = if C.length coords < 3 then 0 else P.ring_sign coords in
          if sign = 0 then begin
            diag (Degenerate_ring { members = List.map step_member steps });
            None
          end
          else
            Some
              {
                coords;
                steps;
                bbox = P.bbox coords;
                area = Float.abs (P.signed_area2_float coords);
                sign;
                self_intersects =
                  (match P.ring_self_intersects coords with
                  | Some true -> true
                  | _ -> false);
                parent = -1;
                depth = 0;
              })
        closed
      |> Array.of_list
    in
    let nr = Array.length rings in
    let order = Array.init nr Fun.id in
    Array.stable_sort
      (fun a b -> Float.compare rings.(b).area rings.(a).area)
      order;
    let coincident = ref [] in
    for i = 0 to nr - 1 do
      let r = rings.(order.(i)) in
      let j = ref (i - 1) in
      while !j >= 0 do
        let cand = order.(!j) in
        let o = rings.(cand) in
        if P.bbox_contains o.bbox r.bbox then (
          match contains o r with
          | `Yes ->
              r.parent <- cand;
              r.depth <- o.depth + 1;
              j := -1
          | `No -> decr j
          | `Coincident ->
              coincident := (order.(i), cand) :: !coincident;
              decr j)
        else decr j
      done
    done;
    (* Output: outer rings by decreasing area, each followed by its holes. *)
    let b = Geom.Builder.create () in
    let infos = ref [] and out_index = Array.make nr (-1) and count = ref 0 in
    let emit idx outer =
      let r = rings.(idx) in
      let want = if outer then 1 else -1 in
      let c = if r.sign = want then r.coords else reverse_coords r.coords in
      for v = 0 to C.length c - 1 do
        Geom.Builder.add b (C.x c v) (C.y c v)
      done;
      Geom.Builder.end_part b;
      let ms = Array.of_list (List.map step_member r.steps) in
      let ms =
        if r.sign = want then ms
        else
          Array.init (Array.length ms) (fun i -> ms.(Array.length ms - 1 - i))
      in
      infos := { members = ms; outer } :: !infos;
      out_index.(idx) <- !count;
      incr count
    in
    Array.iter
      (fun idx ->
        let r = rings.(idx) in
        if r.depth land 1 = 0 then begin
          emit idx true;
          Array.iter
            (fun h ->
              if rings.(h).parent = idx && rings.(h).depth = r.depth + 1 then
                emit h false)
            order;
          Geom.Builder.end_polygon b
        end)
      order;
    let infos = Array.of_list (List.rev !infos) in
    (* Ring-level diagnostics, in output order. *)
    Array.iteri
      (fun idx (r : ring) ->
        let o = out_index.(idx) in
        if r.self_intersects then diag (Self_intersecting_ring { ring = o }))
      rings;
    List.iter
      (fun (a, c) ->
        diag (Coincident_rings { ring = out_index.(a); other = out_index.(c) }))
      (List.rev !coincident);
    Array.iteri
      (fun o info ->
        let expected = if info.outer then Outer else Inner in
        let bad =
          Array.to_list info.members
          |> List.filter (fun m ->
              let role = members.(m).role in
              (not (role_equal role Unknown)) && not (role_equal role expected))
        in
        if not (List.is_empty bad) then
          diag (Role_mismatch { ring = o; members = bad; expected }))
      infos;
    {
      polygons = Geom.Builder.multi_polygon b;
      rings = infos;
      diagnostics = List.rev !diags;
    }
  end
