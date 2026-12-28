type candidate = {
  priority : int;
  osm_type : int;
  id : float;
  piece : int;
  cls : int;
  text : string;
  note : string;
  line : bool;
  width : float;
  height : float;
  padding : float;
  repeat : float;
  max_angle : float;
  offset : float;
  shield : bool;
  icon : float;
  corners : int array;
  xs : float array;
  ys : float array;
}

type placed = {
  cand : int;
  x : float;
  y : float;
  s : float;
  reversed : bool;
  icon_only : bool;
  boxes : (float * float * float * float) list;
}

type strip = { px : float; py : float; nx : float; ny : float; u : float }

let compare_candidates a b =
  let c = Int.compare b.priority a.priority in
  if c <> 0 then c
  else
    let c = Int.compare a.osm_type b.osm_type in
    if c <> 0 then c
    else
      let c = Float.compare a.id b.id in
      if c <> 0 then c
      else
        let c = Int.compare a.piece b.piece in
        if c <> 0 then c
        else
          let c = Int.compare a.cls b.cls in
          if c <> 0 then c else String.compare a.text b.text

(* ---- Paths ---- *)

let rad_to_deg = 180. /. Float.pi

(* Cumulative arc lengths of a path. *)
let cumulative xs ys =
  let n = Array.length xs in
  let c = Array.make n 0. in
  for i = 1 to n - 1 do
    let dx = xs.(i) -. xs.(i - 1) and dy = ys.(i) -. ys.(i - 1) in
    c.(i) <- c.(i - 1) +. Float.sqrt ((dx *. dx) +. (dy *. dy))
  done;
  c

(* The segment holding arc length [d] (clamped to the first and last), and the point
   there: beyond the ends, the end segments extended. *)
let segment cum d =
  let n = Array.length cum in
  (* Largest i in [1, n - 1] with cum.(i - 1) <= d, by bisection. *)
  let lo = ref 1 and hi = ref (n - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if cum.(mid - 1) <=. d then lo := mid else hi := mid - 1
  done;
  !lo

let turns_arrays cum xs ys =
  let n = Array.length xs in
  if n <= 2 then ([||], [||])
  else begin
    let cap = n - 2 in
    let td = Array.make cap 0. and ta = Array.make cap 0. in
    let k = ref 0 in
    for i = 1 to n - 2 do
      let ax = xs.(i) -. xs.(i - 1) and ay = ys.(i) -. ys.(i - 1) in
      let bx = xs.(i + 1) -. xs.(i) and by = ys.(i + 1) -. ys.(i) in
      if (ax <>. 0. || ay <>. 0.) && (bx <>. 0. || by <>. 0.) then begin
        let a =
          Float.atan2 ((ax *. by) -. (ay *. bx)) ((ax *. bx) +. (ay *. by))
        in
        td.(!k) <- cum.(i);
        ta.(!k) <- Float.abs a *. rad_to_deg;
        incr k
      end
    done;
    if !k = cap then (td, ta) else (Array.sub td 0 !k, Array.sub ta 0 !k)
  end

let path_turns xs ys =
  let cum = cumulative xs ys in
  let td, ta = turns_arrays cum xs ys in
  let n = Array.length td in
  let rec build i acc =
    if i < 0 then acc else build (i - 1) ((td.(i), ta.(i)) :: acc)
  in
  build (n - 1) []

(* The geometry of a line candidate in frame metres, computed once and scaled to each
   zoom's pixels (turn angles do not depend on the scale): a placement at another zoom
   costs no path walk. The client measured these walks as the bulk of a placement. *)
type geom = { cum : float array; turn_d : float array; turn_a : float array }

let geom c =
  let cum = cumulative c.xs c.ys in
  let turn_d, turn_a =
    if Array.length c.corners = 0 then turns_arrays cum c.xs c.ys
    else
      let at a = Array.map (fun i -> a.(i)) c.corners in
      turns_arrays (at cum) (at c.xs) (at c.ys)
  in
  { cum; turn_d; turn_a }

(* ---- The collision grid ---- *)

let inv_cell = 1. /. 64.

module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

module Same_tbl = Hashtbl.Make (struct
  type t = int * string

  let equal (c1, s1) (c2, s2) = c1 = c2 && String.equal s1 s2
  let hash (c, s) = c * 31 lxor String.hash s
end)

(* All-float scratch record (unboxed [Double_array_tag]) so [hits_bbox] and [add_bbox]
   never box float arguments at call sites. *)
type bbox = {
  mutable qx0 : float;
  mutable qy0 : float;
  mutable qx1 : float;
  mutable qy1 : float;
}

(* Cache-compact flat collision grid:
   - [boxes]: interleaved [x0, y0, x1, y1] (stride 4, 1 cache line per box)
   - [entries]: interleaved [box_offset, next_entry_offset] (stride 2, -1 = end)
   - [cells]: open-addressed hash table, interleaved [stamp, i, j, head] (stride 4)
   Stamped reset clears the grid in O(1) with zero allocations, allowing a chain to
   alternate two grids across steps without major-heap churn while still sharing the
   previous step's grid read-only with a dependent [~under] chain. *)
module Grid = struct
  type t = {
    mutable boxes : float array;
    mutable n_boxes : int;
    mutable entries : int array;
    mutable n_entries : int;
    mutable cells : int array;
    mutable n_cells : int;
    mutable mask : int;
    mutable stamp : int;
    mutable readers : int;
        (** Active read-only users from a child [~under] run. *)
  }

  let next_pow2 n =
    let rec go p = if p >= n then p else go (p lsl 1) in
    go 64

  let create ?(box_hint = 64) ?(entry_hint = 128) ?(cell_hint = 64) () : t =
    let box_cap = max 64 box_hint in
    let ent_cap = max 128 entry_hint in
    let cap = next_pow2 (max 64 (cell_hint * 2)) in
    {
      boxes = Array.make (box_cap * 4) 0.;
      n_boxes = 0;
      entries = Array.make (ent_cap * 2) (-1);
      n_entries = 0;
      cells = Array.make (cap * 4) 0;
      n_cells = 0;
      mask = cap - 1;
      stamp = 1;
      readers = 0;
    }

  let reset g =
    g.n_boxes <- 0;
    g.n_entries <- 0;
    g.n_cells <- 0;
    let s = g.stamp + 1 in
    if s <= 0 then begin
      (* Stamp wraparound (every ~1e9 resets on 31-bit): clear stamps explicitly. *)
      Array.fill g.cells 0 (Array.length g.cells) 0;
      g.stamp <- 1
    end
    else g.stamp <- s

  (* Odd constants < 2^30 so multiplication stays safe on 31-bit wasm_of_ocaml ints. *)
  let[@inline always] hash_cell i j mask =
    i * 0x27d4eb2d lxor (j * 0x165667b1) land mask

  (* Fast inline floor-to-int avoiding libm [floor] C calls and float boxing. *)
  let[@inline always] floor_int v =
    let i = int_of_float v in
    if float i >. v then i - 1 else i

  let grow_boxes g =
    let old = g.boxes in
    let na = Array.make (Array.length old * 2) 0. in
    Array.blit old 0 na 0 (g.n_boxes * 4);
    g.boxes <- na

  let grow_entries g =
    let old = g.entries in
    let na = Array.make (Array.length old * 2) (-1) in
    Array.blit old 0 na 0 (g.n_entries * 2);
    g.entries <- na

  let grow_table g =
    let old = g.cells in
    let old_cap = Array.length old lsr 2 in
    let new_cap = old_cap * 2 in
    let new_mask = new_cap - 1 in
    let nc = Array.make (new_cap * 4) 0 in
    let st = g.stamp in
    for s = 0 to old_cap - 1 do
      let s4 = s lsl 2 in
      if Array.unsafe_get old s4 = st then begin
        let i = Array.unsafe_get old (s4 + 1) in
        let j = Array.unsafe_get old (s4 + 2) in
        let h = Array.unsafe_get old (s4 + 3) in
        let slot = ref (hash_cell i j new_mask) in
        while Array.unsafe_get nc (!slot lsl 2) = st do
          slot := (!slot + 1) land new_mask
        done;
        let d4 = !slot lsl 2 in
        Array.unsafe_set nc d4 st;
        Array.unsafe_set nc (d4 + 1) i;
        Array.unsafe_set nc (d4 + 2) j;
        Array.unsafe_set nc (d4 + 3) h
      end
    done;
    g.cells <- nc;
    g.mask <- new_mask

  let hits_bbox (g : t) (q : bbox) =
    if g.n_boxes = 0 then false
    else
      let x0 = q.qx0 and y0 = q.qy0 and x1 = q.qx1 and y1 = q.qy1 in
      let i0 = floor_int (x0 *. inv_cell) and i1 = floor_int (x1 *. inv_cell) in
      let j0 = floor_int (y0 *. inv_cell) and j1 = floor_int (y1 *. inv_cell) in
      let cells = g.cells and mask = g.mask and st = g.stamp in
      let entries = g.entries and boxes = g.boxes in
      let hit = ref false in
      let i = ref i0 in
      while !i <= i1 && not !hit do
        let ii = !i in
        let j = ref j0 in
        while !j <= j1 && not !hit do
          let jj = !j in
          let slot = ref (hash_cell ii jj mask) in
          let probing = ref true in
          while !probing do
            let sl = !slot in
            let s4 = sl lsl 2 in
            if Array.unsafe_get cells s4 <> st then probing := false
            else if
              Array.unsafe_get cells (s4 + 1) = ii
              && Array.unsafe_get cells (s4 + 2) = jj
            then begin
              probing := false;
              let cur = ref (Array.unsafe_get cells (s4 + 3)) in
              while !cur >= 0 do
                let e2 = !cur in
                let bo = Array.unsafe_get entries e2 in
                if
                  Array.unsafe_get boxes bo <. x1
                  && x0 <. Array.unsafe_get boxes (bo + 2)
                  && Array.unsafe_get boxes (bo + 1) <. y1
                  && y0 <. Array.unsafe_get boxes (bo + 3)
                then begin
                  hit := true;
                  cur := -1
                end
                else cur := Array.unsafe_get entries (e2 + 1)
              done
            end
            else slot := (sl + 1) land mask
          done;
          incr j
        done;
        incr i
      done;
      !hit

  let add_bbox (g : t) (q : bbox) =
    let x0 = q.qx0 and y0 = q.qy0 and x1 = q.qx1 and y1 = q.qy1 in
    let b = g.n_boxes in
    let bo = b lsl 2 in
    if bo >= Array.length g.boxes then grow_boxes g;
    let boxes = g.boxes in
    Array.unsafe_set boxes bo x0;
    Array.unsafe_set boxes (bo + 1) y0;
    Array.unsafe_set boxes (bo + 2) x1;
    Array.unsafe_set boxes (bo + 3) y1;
    g.n_boxes <- b + 1;
    let i0 = floor_int (x0 *. inv_cell) and i1 = floor_int (x1 *. inv_cell) in
    let j0 = floor_int (y0 *. inv_cell) and j1 = floor_int (y1 *. inv_cell) in
    let st = g.stamp in
    for i = i0 to i1 do
      for j = j0 to j1 do
        if g.n_cells * 2 >= Array.length g.cells lsr 2 then grow_table g;
        let e = g.n_entries in
        let e2 = e lsl 1 in
        if e2 >= Array.length g.entries then grow_entries g;
        let cells = g.cells and entries = g.entries and mask = g.mask in
        let slot = ref (hash_cell i j mask) in
        let done_ins = ref false in
        while not !done_ins do
          let sl = !slot in
          let s4 = sl lsl 2 in
          if Array.unsafe_get cells s4 <> st then begin
            Array.unsafe_set cells s4 st;
            Array.unsafe_set cells (s4 + 1) i;
            Array.unsafe_set cells (s4 + 2) j;
            Array.unsafe_set cells (s4 + 3) e2;
            g.n_cells <- g.n_cells + 1;
            Array.unsafe_set entries e2 bo;
            Array.unsafe_set entries (e2 + 1) (-1);
            g.n_entries <- e + 1;
            done_ins := true
          end
          else if
            Array.unsafe_get cells (s4 + 1) = i
            && Array.unsafe_get cells (s4 + 2) = j
          then begin
            let h = Array.unsafe_get cells (s4 + 3) in
            Array.unsafe_set entries e2 bo;
            Array.unsafe_set entries (e2 + 1) h;
            Array.unsafe_set cells (s4 + 3) e2;
            g.n_entries <- e + 1;
            done_ins := true
          end
          else slot := (sl + 1) land mask
        done
      done
    done
end

(* ---- Same-text spacing table ---- *)

module Same = struct
  type coords = {
    mutable xs : float array;
    mutable ys : float array;
    mutable len : int;
  }

  let cls_slots = 128

  type t = {
    by_cls : coords String_tbl.t option array;
    mutable extra : coords Same_tbl.t option;
    mutable lines : coords String_tbl.t option;
        (** Line labels share a text bucket across classes so dual carriageways
            or class transitions (e.g. primary/secondary) do not duplicate the
            same road name or ref within [repeat] pixels. *)
  }

  let create () =
    { by_cls = Array.make cls_slots None; extra = None; lines = None }

  let[@inline] find_bucket ?(line = false) t cls text =
    if line then
      match t.lines with
      | Some tbl -> String_tbl.find_opt tbl text
      | None -> None
    else if cls >= 0 && cls < cls_slots then
      match t.by_cls.(cls) with
      | Some tbl -> String_tbl.find_opt tbl text
      | None -> None
    else
      match t.extra with
      | Some tbl -> Same_tbl.find_opt tbl (cls, text)
      | None -> None

  let coords_too_close (b : coords) x y repeat =
    let xs = b.xs and ys = b.ys in
    let k = ref (b.len - 1) in
    let hit = ref false in
    while !k >= 0 && not !hit do
      let idx = !k in
      let dx = xs.(idx) -. x in
      if Float.abs dx <. repeat then begin
        let dy = ys.(idx) -. y in
        if
          Float.abs dy <. repeat
          && Float.sqrt ((dx *. dx) +. (dy *. dy)) <. repeat
        then hit := true
      end;
      decr k
    done;
    !hit

  let[@inline] too_close ?(line = false) t cls text x y repeat =
    if repeat <=. 0. then false
    else
      match find_bucket ~line t cls text with
      | None -> false
      | Some b -> coords_too_close b x y repeat

  let push_coord (b : coords) x y =
    let n = b.len in
    if n >= Array.length b.xs then begin
      let nxs = Array.make (n * 2) 0. and nys = Array.make (n * 2) 0. in
      Array.blit b.xs 0 nxs 0 n;
      Array.blit b.ys 0 nys 0 n;
      b.xs <- nxs;
      b.ys <- nys
    end;
    b.xs.(n) <- x;
    b.ys.(n) <- y;
    b.len <- n + 1

  let add ?(line = false) t cls text x y =
    let make () =
      { xs = [| x; 0.; 0.; 0. |]; ys = [| y; 0.; 0.; 0. |]; len = 1 }
    in
    if line then (
      let tbl =
        match t.lines with
        | Some tbl -> tbl
        | None ->
            let tbl = String_tbl.create 32 in
            t.lines <- Some tbl;
            tbl
      in
      match String_tbl.find_opt tbl text with
      | Some b ->
          push_coord b x y;
          b
      | None ->
          let b = make () in
          String_tbl.add tbl text b;
          b)
    else if cls >= 0 && cls < cls_slots then (
      let tbl =
        match t.by_cls.(cls) with
        | Some tbl -> tbl
        | None ->
            let tbl = String_tbl.create 32 in
            t.by_cls.(cls) <- Some tbl;
            tbl
      in
      match String_tbl.find_opt tbl text with
      | Some b ->
          push_coord b x y;
          b
      | None ->
          let b = make () in
          String_tbl.add tbl text b;
          b)
    else
      let tbl =
        match t.extra with
        | Some tbl -> tbl
        | None ->
            let tbl = Same_tbl.create 32 in
            t.extra <- Some tbl;
            tbl
      in
      let k = (cls, text) in
      match Same_tbl.find_opt tbl k with
      | Some b ->
          push_coord b x y;
          b
      | None ->
          let b = make () in
          Same_tbl.add tbl k b;
          b
end

(* ---- Placement ---- *)

(* A placement in progress: candidates are tried one at a time, in [order], so that the
   work can be cut anywhere and resumed (an attempt is never cut). *)
type run = {
  ppu : float;
  cos : float;
  sin : float;  (** Of the bearing. *)
  cands : candidate array;
  measure : (int -> candidate -> candidate) option;
  min_size : (int -> candidate -> float * float) option;
  measured : bool array;  (** Shared with the chain. *)
  geoms : geom option array;  (** Shared with the chain: filled on first use. *)
  order : int array;
  n_kept_points : int;
      (** Prefix of [order] guaranteed to fit (kept point labels when
          [under = None]). *)
  mutable next : int;
  under_grid : Grid.t option;
      (** Read-only grid from [under]'s same step, when available. *)
  grid : Grid.t;
  same : Same.t;
  mutable out : placed list;
  prior : float list ref Int_tbl.t option;
      (** Line labels: the positions (arc length, metres) they had at the step
          below, tried before the others. *)
  q : bbox;
  mutable tmp_bx : float array;
  mutable tmp_by : float array;
}

let start ?(rotation = (1., 0.)) ?prior ?measure ?min_size ?(measured = [||])
    ?under_grid ?grid ?(n_kept_points = 0) ~ppu cands geoms order =
  (match under_grid with
  | Some ug -> ug.Grid.readers <- ug.Grid.readers + 1
  | None -> ());
  let grid = match grid with Some g -> g | None -> Grid.create () in
  {
    ppu;
    cos = fst rotation;
    sin = snd rotation;
    cands;
    measure;
    min_size;
    measured;
    geoms;
    order;
    n_kept_points;
    next = 0;
    under_grid;
    grid;
    same = Same.create ();
    out = [];
    prior;
    q = { qx0 = 0.; qy0 = 0.; qx1 = 0.; qy1 = 0. };
    tmp_bx = Array.make 32 0.;
    tmp_by = Array.make 32 0.;
  }

(* The world pixel of a frame point, on the turned map. *)
let[@inline always] world_x r x y = ((x *. r.cos) -. (y *. r.sin)) *. r.ppu
let[@inline always] world_y r x y = -.((x *. r.sin) +. (y *. r.cos)) *. r.ppu

(* And back. *)
let[@inline always] frame_x r x y = ((x *. r.cos) -. (y *. r.sin)) /. r.ppu
let[@inline always] frame_y r x y = -.((x *. r.sin) +. (y *. r.cos)) /. r.ppu

let[@inline always] set_q (q : bbox) x0 y0 x1 y1 =
  q.qx0 <- x0;
  q.qy0 <- y0;
  q.qx1 <- x1;
  q.qy1 <- y1

let[@inline always] hits_any_q r =
  let q = r.q in
  (match r.under_grid with Some ug -> Grid.hits_bbox ug q | None -> false)
  || Grid.hits_bbox r.grid q

(* A candidate is measured (its text's size) the first time it is tried; returns [true]
   when [measure] was actually invoked. *)
let[@inline] measure_once r i =
  match r.measure with
  | Some f when not r.measured.(i) ->
      r.cands.(i) <- f i r.cands.(i);
      r.measured.(i) <- true;
      true
  | _ -> false

let[@inline] get_geom r i c =
  match r.geoms.(i) with
  | Some g -> (g, false)
  | None ->
      let g = geom c in
      r.geoms.(i) <- Some g;
      (g, true)

let[@inline] take_point_q r i c ~x ~y ~wx ~wy =
  let q = r.q in
  Grid.add_bbox r.grid q;
  if c.repeat >. 0. then
    ignore (Same.add r.same c.cls c.text wx wy : Same.coords);
  r.out <-
    {
      cand = i;
      x;
      y;
      s = 0.;
      reversed = false;
      icon_only = false;
      boxes = [ (q.qx0, q.qy0, q.qx1, q.qy1) ];
    }
    :: r.out

let hits_box r (x0, y0, x1, y1) =
  set_q r.q x0 y0 x1 y1;
  hits_any_q r

(* A point of interest placed with [boxes]. On icon-only fallback of a named POI,
   do not record its text in [Same] since the text was not drawn. *)
let take_poi r i c ~x ~y ~wx ~wy ~icon_only boxes =
  List.iter
    (fun (x0, y0, x1, y1) ->
      set_q r.q x0 y0 x1 y1;
      Grid.add_bbox r.grid r.q)
    boxes;
  if c.repeat >. 0. && ((not icon_only) || String.equal c.text "") then
    ignore (Same.add r.same c.cls c.text wx wy : Same.coords);
  r.out <-
    { cand = i; x; y; s = 0.; reversed = false; icon_only; boxes } :: r.out

(* ---- Points of interest: the name below the icon ---- *)

(* The gap between an icon's bottom and the top of its text's image, CSS pixels. *)
let icon_gap = 0.

(* The lines' spacing of a text of several lines, in font sizes. *)
let line_em = 1.15

(* A point of interest's name: lines of at most [wrap_chars] code points, at most
   [max_lines] lines. Area labels wrap at [area_wrap_chars]. *)
let wrap_chars = 12
let area_wrap_chars = 14
let max_lines = 3

(* The length of a UTF-8 string in code points. *)
let utf8_length s =
  let n = ref 0 in
  String.iter (fun ch -> if Char.code ch land 0xC0 <> 0x80 then incr n) s;
  !n

let line_count text =
  let n = ref 1 in
  String.iter (fun ch -> if Char.equal ch '\n' then incr n) text;
  !n

(* A break is possible before each piece. A space disappears at a break,
   whereas a hyphen stays on the preceding piece. *)
type wrap_piece = { first : int; bytes : int; len : int; space : int }

let wrap_pieces text =
  let pieces = ref [] and first = ref 0 and len = ref 0 in
  let finish stop =
    if stop > !first then begin
      let space =
        if !first > 0 && Char.equal text.[!first - 1] ' ' then 1 else 0
      in
      pieces :=
        { first = !first; bytes = stop - !first; len = !len; space } :: !pieces;
      len := 0
    end
  in
  String.iteri
    (fun i ch ->
      if Char.equal ch ' ' then begin
        finish i;
        first := i + 1
      end
      else begin
        if Char.code ch land 0xC0 <> 0x80 then incr len;
        if Char.equal ch '-' then begin
          finish (i + 1);
          first := i + 1
        end
      end)
    text;
  finish (String.length text);
  Array.of_list (List.rev !pieces)

(* Greedy packing gives the minimum line count for a given width. Widen
   only if needed, without rebuilding the text at every trial width. *)
let wrap_width ~chars ~lines pieces n =
  let fits width =
    let count = ref 1 and used = ref 0 in
    Array.iter
      (fun p ->
        let width' = !used + p.space + p.len in
        if !used = 0 then used := p.len
        else if width' <= width then used := width'
        else begin
          incr count;
          used := p.len
        end)
      pieces;
    !count <= lines
  in
  let rec search lo hi =
    if lo = hi then lo
    else
      let mid = lo + ((hi - lo) / 2) in
      if fits mid then search lo mid else search (mid + 1) hi
  in
  if lines <= 0 || fits chars then chars else search (chars + 1) n

let wrap ?(chars = wrap_chars) ?(lines = max_lines) text =
  if chars <= 0 || lines = 1 then text
  else
    let n = utf8_length text in
    if n <= chars then text
    else begin
      let pieces = wrap_pieces text in
      let width = wrap_width ~chars ~lines pieces n in
      (* For each suffix, prefer the fewest lines, then the least sum of
         squared lengths, including the last line. On a tie fill the earlier
         line more. An oversized piece always fits on its own. *)
      let m = Array.length pieces in
      let count = Array.make (m + 1) 0 and cost = Array.make (m + 1) 0. in
      let next = Array.make m 0 in
      for i = m - 1 downto 0 do
        let rec consider j used =
          if j < m then begin
            let p = pieces.(j) in
            let len = if i = j then p.len else used + p.space + p.len in
            if i = j || len <= width then begin
              let k = j + 1 in
              let lines = 1 + count.(k)
              and score = cost.(k) +. (float len *. float len) in
              if
                i = j
                || lines < count.(i)
                || (lines = count.(i) && score <=. cost.(i))
              then begin
                count.(i) <- lines;
                cost.(i) <- score;
                next.(i) <- k
              end;
              consider k len
            end
          end
        in
        consider i 0
      done;
      let b = Buffer.create (String.length text + 4) and start = ref 0 in
      Array.iteri
        (fun i p ->
          if i = !start then begin
            if i > 0 then Buffer.add_char b '\n';
            start := next.(i)
          end
          else if p.space > 0 then Buffer.add_char b ' ';
          Buffer.add_substring b text p.first p.bytes)
        pieces;
      Buffer.contents b
    end

let is_area_class = function
  | "water" | "protected_area" | "glacier" | "park" | "pedestrian_area"
  | "beach" | "pier" | "landuse" | "building" ->
      true
  | _ -> false

let poi_text ~icon text = if icon >. 0. then wrap text else text

let label_text ?(wrap_chars = 0) ~icon ~cls_name text =
  if wrap_chars > 0 then wrap ~chars:wrap_chars text
  else if icon >. 0. then wrap text
  else if is_area_class cls_name then wrap ~chars:area_wrap_chars text
  else text

(* The boxes of a point label with an icon, world pixels, with its padding: the icon
   centred on the anchor, the text (if any) centred below it. *)
let icon_part c x y =
  let h = (c.icon /. 2.) +. c.padding in
  (x -. h, y -. h, x +. h, y +. h)

let text_part c x y =
  let top = y +. (c.icon /. 2.) +. icon_gap in
  let hw = (c.width /. 2.) +. c.padding in
  (x -. hw, top -. c.padding, x +. hw, top +. c.height +. c.padding)

let union (a0, b0, a1, b1) (c0, d0, c1, d1) =
  (Float.min a0 c0, Float.min b0 d0, Float.max a1 c1, Float.max b1 d1)

let poi_boxes ?(icon_only = false) c x y =
  if icon_only || String.equal c.text "" then [ icon_part c x y ]
  else [ icon_part c x y; text_part c x y ]

let icon_box ?(icon_only = false) c x y =
  if icon_only || String.equal c.text "" then icon_part c x y
  else union (icon_part c x y) (text_part c x y)

let in_region q ~r x y =
  let ok = ref true and i = ref 0 in
  while !ok && !i < Array.length q do
    if (q.(!i) *. x) +. (q.(!i + 1) *. y) +. q.(!i + 2) <. -.r then ok := false;
    i := !i + 3
  done;
  !ok

let reach_placed ~icon_only ~icon ~width ~height =
  if icon >. 0. then
    if icon_only then icon /. 2.
    else Float.max (width /. 2.) ((icon /. 2.) +. icon_gap +. height)
  else Float.max (width /. 2.) (height /. 2.)

let reach ~icon ~width ~height =
  reach_placed ~icon_only:false ~icon ~width ~height

(* Check that turns strictly inside [(a, b)] (world pixels) satisfy the window limit
   (sum over any [height]-pixel window <= [max_angle]) and total limit (<= [2 * max_angle]),
   in O(k) with zero heap allocations. *)
let turns_ok (g : geom) ppu a b height max_angle =
  let td = g.turn_d in
  let nt = Array.length td in
  if nt = 0 then true
  else
    (* Smallest index [lo] in [0, nt] with [td.(lo) *. ppu >. a]. *)
    let lo = ref 0 and hi = ref nt in
    while !lo < !hi do
      let mid = (!lo + !hi) lsr 1 in
      if td.(mid) *. ppu <=. a then lo := mid + 1 else hi := mid
    done;
    let first = !lo in
    if first >= nt || td.(first) *. ppu >=. b then true
    else
      let ta = g.turn_a in
      let max2 = 2. *. max_angle in
      let left = ref first in
      let right = ref first in
      let win_sum = ref 0. in
      let total_turn = ref 0. in
      let ok = ref true in
      let running = ref true in
      while !running do
        let l = !left in
        let lim = (td.(l) *. ppu) +. height in
        let reached_end = ref false in
        let adv = ref true in
        while !adv do
          let ri = !right in
          if ri >= nt then begin
            reached_end := true;
            adv := false
          end
          else
            let e = td.(ri) *. ppu in
            if e >=. b then begin
              reached_end := true;
              adv := false
            end
            else if e <=. lim then begin
              let ang = ta.(ri) in
              win_sum := !win_sum +. ang;
              total_turn := !total_turn +. ang;
              right := ri + 1
            end
            else adv := false
        done;
        if !win_sum >. max_angle || !total_turn >. max2 then begin
          ok := false;
          running := false
        end
        else if !reached_end then running := false
        else begin
          let nl = l + 1 in
          left := nl;
          if nl >= !right then win_sum := 0. else win_sum := !win_sum -. ta.(l)
        end
      done;
      !ok

let ensure_tmp r need =
  if Array.length r.tmp_bx < need then begin
    let cap = max need (Array.length r.tmp_bx * 2) in
    r.tmp_bx <- Array.make cap 0.;
    r.tmp_by <- Array.make cap 0.
  end

(* Interpolate a world-pixel point along [cum]/[xs]/[ys] at arc length [dm] (metres). *)
let[@inline] point_at r cum xs ys dm =
  let si = segment cum dm in
  let l = cum.(si) -. cum.(si - 1) in
  let t = if l >. 0. then (dm -. cum.(si - 1)) /. l else 0. in
  let x = xs.(si - 1) +. (t *. (xs.(si) -. xs.(si - 1)))
  and y = ys.(si - 1) +. (t *. (ys.(si) -. ys.(si - 1))) in
  (world_x r x y, world_y r x y)

(* Try a single anchor [s] (world pixels) for line candidate [i]. *)
let try_line_anchor r i (c : candidate) (g : geom) n ppu total half_w hh single
    has_repeat same_bucket placed s =
  let a = s -. half_w and b = s +. half_w in
  if a >=. 0. && b <=. total && not (single && !placed) then begin
    let cum = g.cum and xs = c.xs and ys = c.ys in
    if c.shield then begin
      (* Upright shield pill centred on the path at [s]: no curvature limit,
         single upright collision box. *)
      let sm = s /. ppu in
      let cx, cy = point_at r cum xs ys sm in
      let too_close =
        match !same_bucket with
        | Some sb -> Same.coords_too_close sb cx cy c.repeat
        | None -> false
      in
      if not too_close then begin
        let bx0 = cx -. half_w
        and by0 = cy -. hh
        and bx1 = cx +. half_w
        and by1 = cy +. hh in
        set_q r.q bx0 by0 bx1 by1;
        if not (hits_any_q r) then begin
          Grid.add_bbox r.grid r.q;
          if has_repeat then
            same_bucket := Some (Same.add ~line:true r.same c.cls c.text cx cy);
          placed := true;
          r.out <-
            {
              cand = i;
              x = frame_x r cx cy;
              y = frame_y r cx cy;
              s = sm;
              reversed = false;
              icon_only = false;
              boxes = [ (bx0, by0, bx1, by1) ];
            }
            :: r.out
        end
      end
    end
    else
      let has_centre = ref false in
      let cx_ref = ref 0. and cy_ref = ref 0. in
      let too_close =
        match !same_bucket with
        | Some sb ->
            let cx, cy = point_at r cum xs ys (s /. ppu) in
            has_centre := true;
            cx_ref := cx;
            cy_ref := cy;
            Same.coords_too_close sb cx cy c.repeat
        | None -> false
      in
      if (not too_close) && turns_ok g ppu a b c.height c.max_angle then begin
        let has_off = c.offset <>. 0. in
        let rev_off =
          if not has_off then false
          else
            let px0, py0 = point_at r cum xs ys (a /. ppu) in
            let px1, py1 = point_at r cum xs ys (b /. ppu) in
            px1 <. px0 || (px1 =. px0 && py1 <. py0)
        in
        (* Boxes: squares of the text's height, every half height along it.
           Stream collision checks linearly along [cum] with cached per-segment slope
           and bail on first hit. *)
        let span = b -. a in
        let m = max 1 (int_of_float (Float.ceil (span /. hh))) in
        ensure_tmp r (m + 1);
        let bx = r.tmp_bx and by = r.tmp_by in
        let fm = float m in
        let seg = ref (segment cum (a /. ppu)) in
        let cur_seg = ref (-1) in
        let c_base = ref 0. in
        let x_base = ref 0. and y_base = ref 0. in
        let dx_pm = ref 0. and dy_pm = ref 0. in
        let off_x = ref 0. and off_y = ref 0. in
        let q = r.q in
        let k = ref 0 in
        let clear = ref true in
        while !k <= m && !clear do
          let kk = !k in
          let dm = (a +. (span *. float kk /. fm)) /. ppu in
          while !seg < n - 1 && cum.(!seg) <=. dm do
            incr seg
          done;
          let si = !seg in
          if si <> !cur_seg then begin
            cur_seg := si;
            let cb = cum.(si - 1) in
            let l = cum.(si) -. cb in
            c_base := cb;
            let bx = xs.(si - 1) and by = ys.(si - 1) in
            x_base := (bx *. r.cos) -. (by *. r.sin);
            y_base := (bx *. r.sin) +. (by *. r.cos);
            if l >. 0. then begin
              let inv_l = 1. /. l in
              let ex = (xs.(si) -. xs.(si - 1)) *. inv_l
              and ey = (ys.(si) -. ys.(si - 1)) *. inv_l in
              let dx = (ex *. r.cos) -. (ey *. r.sin)
              and dy = (ex *. r.sin) +. (ey *. r.cos) in
              dx_pm := dx;
              dy_pm := dy;
              if has_off then begin
                (* Screen-space LTR unit tangent (+y down): (tx, ty);
                   normal (-ty, tx) points below text, so shift by -offset * (nx, ny). *)
                let tx = if rev_off then -.dx else dx
                and ty = if rev_off then dy else -.dy in
                let nx = -.ty and ny = tx in
                off_x := -.nx *. c.offset;
                off_y := -.ny *. c.offset
              end
            end
            else begin
              dx_pm := 0.;
              dy_pm := 0.;
              off_x := 0.;
              off_y := 0.
            end
          end;
          let off = dm -. !c_base in
          let x = ((!x_base +. (off *. !dx_pm)) *. ppu) +. !off_x in
          let y = (-.(!y_base +. (off *. !dy_pm)) *. ppu) +. !off_y in
          set_q q (x -. hh) (y -. hh) (x +. hh) (y +. hh);
          if hits_any_q r then clear := false
          else begin
            bx.(kk) <- x;
            by.(kk) <- y;
            incr k
          end
        done;
        if !clear then begin
          if has_off then begin
            let mid_k = m lsr 1 in
            if m land 1 = 0 then begin
              cx_ref := bx.(mid_k);
              cy_ref := by.(mid_k)
            end
            else begin
              cx_ref := 0.5 *. (bx.(mid_k) +. bx.(mid_k + 1));
              cy_ref := 0.5 *. (by.(mid_k) +. by.(mid_k + 1))
            end
          end
          else if not !has_centre then
            begin if m land 1 = 0 then begin
              let mid_k = m lsr 1 in
              cx_ref := bx.(mid_k);
              cy_ref := by.(mid_k)
            end
            else begin
              let cx, cy = point_at r cum xs ys (s /. ppu) in
              cx_ref := cx;
              cy_ref := cy
            end
            end;
          let cx = !cx_ref and cy = !cy_ref in
          let reversed =
            if has_off then rev_off
            else
              let x0 = bx.(0) and y0 = by.(0) and x1 = bx.(m) and y1 = by.(m) in
              x1 <. x0 || (x1 =. x0 && y1 <. y0)
          in
          let boxes = ref [] in
          for kk = m downto 0 do
            let x = bx.(kk) and y = by.(kk) in
            let bx0 = x -. hh
            and by0 = y -. hh
            and bx1 = x +. hh
            and by1 = y +. hh in
            set_q q bx0 by0 bx1 by1;
            Grid.add_bbox r.grid q;
            boxes := (bx0, by0, bx1, by1) :: !boxes
          done;
          if has_repeat then
            same_bucket := Some (Same.add ~line:true r.same c.cls c.text cx cy);
          placed := true;
          r.out <-
            {
              cand = i;
              x = frame_x r cx cy;
              y = frame_y r cx cy;
              s = s /. ppu;
              reversed;
              icon_only = false;
              boxes = !boxes;
            }
            :: r.out
        end
      end
  end

(* Try to place candidate [i]; returns [true] if [geom] was computed during this attempt. *)
let attempt r i =
  let c = r.cands.(i) and ppu = r.ppu in
  let n = Array.length c.xs in
  if c.icon >. 0. then begin
    (* A point of interest: its icon alone (unnamed, or fallback when its text
       collides / does not fit), or its icon and its text. *)
    if n >= 1 && Array.length c.ys = n then begin
      let x = world_x r c.xs.(0) c.ys.(0) and y = world_y r c.xs.(0) c.ys.(0) in
      let ib = icon_part c x y in
      if not (hits_box r ib) then
        begin if String.equal c.text "" then
          begin if not (Same.too_close r.same c.cls c.text x y c.repeat) then
            take_poi r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y ~icon_only:true
              [ ib ]
          end
        else
          let tb = text_part c x y in
          if
            c.width >. 0. && c.height >. 0.
            && (not (Same.too_close r.same c.cls c.text x y c.repeat))
            && not (hits_box r tb)
          then
            take_poi r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y ~icon_only:false
              [ ib; tb ]
          else
            take_poi r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y ~icon_only:true
              [ ib ]
        end
    end;
    false
  end
  else if
    n = 0 || Array.length c.ys <> n || not (c.width >. 0. && c.height >. 0.)
  then false
  else if (not c.line) || n < 2 then begin
    let x = world_x r c.xs.(0) c.ys.(0) and y = world_y r c.xs.(0) c.ys.(0) in
    let hw = (c.width /. 2.) +. c.padding
    and hh = (c.height /. 2.) +. c.padding in
    set_q r.q (x -. hw) (y -. hh) (x +. hw) (y +. hh);
    if
      (not (hits_any_q r))
      && not (Same.too_close r.same c.cls c.text x y c.repeat)
    then take_point_q r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y;
    false
  end
  else begin
    let g, built_geom = get_geom r i c in
    let total = g.cum.(n - 1) *. ppu in
    let w = c.width +. (2. *. c.padding) in
    if total >=. w then begin
      let mid = total /. 2. in
      let half_w = w /. 2. in
      let hh = (c.height +. (2. *. c.padding)) /. 2. in
      let single = c.repeat <=. 0. || total <. 2. *. c.repeat in
      let has_repeat = c.repeat >. 0. in
      let same_bucket =
        ref
          (if has_repeat then Same.find_bucket ~line:true r.same c.cls c.text
           else None)
      in
      let placed = ref false in
      (match r.prior with
      | Some pr -> (
          match Int_tbl.find_opt pr i with
          | Some l ->
              let rec iter_prior = function
                | [] -> ()
                | s_m :: tl ->
                    if not (single && !placed) then begin
                      try_line_anchor r i c g n ppu total half_w hh single
                        has_repeat same_bucket placed (s_m *. ppu);
                      iter_prior tl
                    end
              in
              iter_prior !l
          | None -> ())
      | None -> ());
      if not (single && !placed) then begin
        let at s =
          try_line_anchor r i c g n ppu total half_w hh single has_repeat
            same_bucket placed s
        in
        (* The signs of a route (the labels with a note) are placed after the names,
             often at the same places of the path: beside them, then. *)
        let at =
          if String.equal c.note "" then at
          else
            let shift =
              (if c.repeat >. 0. then Float.min total c.repeat else total) /. 4.
            in
            fun s ->
              let before = r.out in
              at s;
              if r.out == before then at (s -. shift);
              if r.out == before then at (s +. shift)
        in
        at mid;
        if not single then
          let k = int_of_float (Float.floor ((mid -. half_w) /. c.repeat)) in
          for j = 1 to k do
            let off = float j *. c.repeat in
            at (mid -. off);
            at (mid +. off)
          done
      end
    end;
    built_geom
  end

(* Fast path for the first labels of a step's order when all are point labels kept from
   step [k - 1] (and [under = None]): anchors only move apart as zoom grows while boxes
   and [repeat] stay constant, so they fit again together. *)
let place_kept_point r i =
  let c = r.cands.(i) in
  let x = world_x r c.xs.(0) c.ys.(0) and y = world_y r c.xs.(0) c.ys.(0) in
  if c.icon >. 0. then
    let icon_only = String.equal c.text "" in
    take_poi r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y ~icon_only
      (poi_boxes ~icon_only c x y)
  else begin
    let hw = (c.width /. 2.) +. c.padding
    and hh = (c.height /. 2.) +. c.padding in
    set_q r.q (x -. hw) (y -. hh) (x +. hw) (y +. hh);
    take_point_q r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y
  end

(* Pre-measure rejection:
   - [`Skip]: candidate [i] cannot fit regardless of its measured text size.
   - [`Icon_only]: a named POI whose icon fits but whose minimal text already
     collides (or is too close to a same text) — place icon-only without measuring.
   - [`Try]: measure and call [attempt]. *)
let skip_before_measure r i =
  if Option.is_none r.measure || r.measured.(i) then (`Try, false)
  else
    let c = r.cands.(i) in
    let n = Array.length c.xs in
    if c.icon >. 0. then
      begin if String.equal c.text "" then (`Try, false)
      else if n < 1 || Array.length c.ys <> n then (`Skip, false)
      else
        let x = world_x r c.xs.(0) c.ys.(0)
        and y = world_y r c.xs.(0) c.ys.(0) in
        let ib = icon_part c x y in
        if hits_box r ib then (`Skip, false)
        else if Same.too_close r.same c.cls c.text x y c.repeat then
          (`Icon_only, false)
        else
          let min_w, min_h =
            match r.min_size with Some f -> f i c | None -> (0., 0.)
          in
          let b = { c with width = min_w; height = min_h } in
          if hits_box r (text_part b x y) then (`Icon_only, false)
          else (`Try, false)
      end
    else if n = 0 || Array.length c.ys <> n then (`Skip, false)
    else if (not c.line) || n < 2 then begin
      let x = world_x r c.xs.(0) c.ys.(0) and y = world_y r c.xs.(0) c.ys.(0) in
      if Same.too_close r.same c.cls c.text x y c.repeat then (`Skip, false)
      else
        let min_w, min_h =
          match r.min_size with Some f -> f i c | None -> (0., 0.)
        in
        let hw = (min_w /. 2.) +. c.padding
        and hh = (min_h /. 2.) +. c.padding in
        set_q r.q (x -. hw) (y -. hh) (x +. hw) (y +. hh);
        ((if hits_any_q r then `Skip else `Try), false)
    end
    else begin
      let g, built_geom = get_geom r i c in
      let total = g.cum.(n - 1) *. r.ppu in
      let min_w, _ =
        match r.min_size with Some f -> f i c | None -> (0., 0.)
      in
      let too_short =
        if min_w >. 0. then total <. min_w +. (2. *. c.padding)
        else total <=. 2. *. c.padding
      in
      ((if too_short then `Skip else `Try), built_geom)
    end

let check_stride = 16

(* Runs until done or [continue ()] is false. Checked immediately after any candidate that
   invoked [measure] or built path geometry (keeping frame slices within budget), and
   every [check_stride] fast attempts otherwise (avoiding per-candidate clock FFI calls).
   Returns [true] when done. *)
let resume r ~continue =
  let n = Array.length r.order in
  let steps_since_check = ref 0 in
  let stopped = ref false in
  while r.next < n && not !stopped do
    let i = r.order.(r.next) in
    let slow =
      if r.next < r.n_kept_points then begin
        ignore (measure_once r i : bool);
        place_kept_point r i;
        false
      end
      else
        match skip_before_measure r i with
        | `Skip, built1 -> built1
        | `Icon_only, built1 ->
            let c = r.cands.(i) in
            let x = world_x r c.xs.(0) c.ys.(0)
            and y = world_y r c.xs.(0) c.ys.(0) in
            take_poi r i c ~x:c.xs.(0) ~y:c.ys.(0) ~wx:x ~wy:y ~icon_only:true
              [ icon_part c x y ];
            built1
        | `Try, built1 ->
            let did_measure = measure_once r i in
            let built2 = attempt r i in
            did_measure || built1 || built2
    in
    r.next <- r.next + 1;
    if r.next < n then begin
      let steps = !steps_since_check + 1 in
      if slow || steps >= check_stride then begin
        steps_since_check := 0;
        if not (continue ()) then stopped := true
      end
      else steps_since_check := steps
    end
  done;
  r.next >= n

let finish_run r =
  (match r.under_grid with
  | Some ug -> ug.Grid.readers <- ug.Grid.readers - 1
  | None -> ());
  Array.of_list (List.rev r.out)

let sorted cands =
  let order = Array.init (Array.length cands) Fun.id in
  Array.stable_sort (fun i j -> compare_candidates cands.(i) cands.(j)) order;
  order

let place ?rotation ~ppu cands =
  let r =
    start ?rotation ~ppu cands
      (Array.make (Array.length cands) None)
      (sorted cands)
  in
  ignore (resume r ~continue:(fun () -> true) : bool);
  finish_run r

(* ---- The order of the candidates of a list of chunks ---- *)

(* [sorted] of a concatenation of chunks is the concatenation's indices by
   [compare_candidates], then by index: by chunk (its position in the list), then by row.
   It is kept from one list to the next: the previous order, restricted to the chunks
   kept (in the same relative order, their candidates shifted by their new offsets), is
   still in that order; the chunks arriving, each in its own order ([sorted] of its
   candidates, computed once), are merged into it. A merge is a step: two runs, the two
   shortest. *)

type ranked_chunk = { chunk : int; cands : candidate array; order : int array }

type ranking = {
  rk_chunks : ranked_chunk array;
  rk_offsets : int array;  (** Of each chunk in [rk_all]; and the total. *)
  rk_all : candidate array;
  rk_order : int array;
  rk_slot : int array;  (** Of each candidate: its chunk's position. *)
}

type ranking_work = {
  w_chunks : ranked_chunk array;
  w_offsets : int array;
  w_all : candidate array;
  w_kept : int;  (** Candidates of the chunks kept from the previous list. *)
  mutable w_runs : int array list;  (** By increasing length. *)
}

(* [a] and [b] (disjoint, each in order) merged: each element of the shorter found in the
   longer by an exponential then binary search from where the previous one went, the
   elements between copied by blocks. *)
let merge_runs all a b =
  let cmp g h =
    let c = compare_candidates all.(g) all.(h) in
    if c <> 0 then c else Int.compare g h
  in
  let a, b = if Array.length a >= Array.length b then (a, b) else (b, a) in
  let la = Array.length a and lb = Array.length b in
  let out = Array.make (la + lb) 0 in
  let i = ref 0 and o = ref 0 in
  for j = 0 to lb - 1 do
    let x = b.(j) in
    (* The first [p >= !i] with [a.(p)] after [x] (or [la]). *)
    let p =
      if !i >= la || cmp a.(!i) x > 0 then !i
      else begin
        (* [a.(lo)] before [x], [a.(hi)] after it (or [hi = la]). *)
        let lo = ref !i and step = ref 1 in
        let hi = ref (!i + 1) in
        while !hi < la && cmp a.(!hi) x < 0 do
          lo := !hi;
          step := 2 * !step;
          hi := !lo + !step
        done;
        let hi = ref (min !hi la) in
        while !hi - !lo > 1 do
          let mid = (!lo + !hi) / 2 in
          if cmp a.(mid) x < 0 then lo := mid else hi := mid
        done;
        !hi
      end
    in
    Array.blit a !i out !o (p - !i);
    o := !o + (p - !i);
    i := p;
    out.(!o) <- x;
    incr o
  done;
  Array.blit a !i out !o (la - !i);
  out

let insert_run r runs =
  let rec go = function
    | [] -> [ r ]
    | x :: rest as l ->
        if Array.length r <= Array.length x then r :: l else x :: go rest
  in
  go runs

let rank ?prev chunks =
  let chunks = Array.of_list chunks in
  let k = Array.length chunks in
  let offsets = Array.make (k + 1) 0 in
  Array.iteri
    (fun s c ->
      if Array.length c.order <> Array.length c.cands then
        invalid_arg "Label_place.rank: order";
      offsets.(s + 1) <- offsets.(s) + Array.length c.cands)
    chunks;
  let all =
    Array.concat (Array.to_list (Array.map (fun c -> c.cands) chunks))
  in
  (* The chunks kept: the same chunk with the same candidates (physically), in the same
     relative order as in [prev] (else none is). *)
  let kept = Array.make k false in
  let kept_run =
    match prev with
    | None -> [||]
    | Some p ->
        let pk = Array.length p.rk_chunks in
        let where = Int_tbl.create (2 * pk) in
        Array.iteri (fun ps c -> Int_tbl.replace where c.chunk ps) p.rk_chunks;
        let shift = Array.make pk min_int in
        let last = ref (-1) and ordered = ref true and n = ref 0 in
        Array.iteri
          (fun s c ->
            match Int_tbl.find_opt where c.chunk with
            | Some ps when p.rk_chunks.(ps).cands == c.cands ->
                if ps <= !last then ordered := false;
                last := ps;
                kept.(s) <- true;
                n := !n + Array.length c.cands;
                shift.(ps) <- offsets.(s) - p.rk_offsets.(ps)
            | _ -> ())
          chunks;
        if not !ordered then begin
          Array.fill kept 0 k false;
          [||]
        end
        else begin
          let r = Array.make !n 0 and o = ref 0 in
          Array.iter
            (fun g ->
              let d = shift.(p.rk_slot.(g)) in
              if d <> min_int then begin
                r.(!o) <- g + d;
                incr o
              end)
            p.rk_order;
          r
        end
  in
  let runs = ref [] in
  Array.iteri
    (fun s c ->
      if (not kept.(s)) && Array.length c.order > 0 then
        let off = offsets.(s) in
        runs := Array.map (fun row -> off + row) c.order :: !runs)
    chunks;
  if Array.length kept_run > 0 then runs := kept_run :: !runs;
  {
    w_chunks = chunks;
    w_offsets = offsets;
    w_all = all;
    w_kept = Array.length kept_run;
    w_runs =
      List.stable_sort
        (fun a b -> Int.compare (Array.length a) (Array.length b))
        (List.rev !runs);
  }

let rank_step w =
  match w.w_runs with
  | a :: b :: rest ->
      w.w_runs <- insert_run (merge_runs w.w_all a b) rest;
      List.length w.w_runs <= 1
  | _ -> true

let rank_done w = List.length w.w_runs <= 1
let rank_kept w = w.w_kept

let ranked w =
  while not (rank_step w) do () done;
  let n = Array.length w.w_all in
  let slot = Array.make n 0 in
  Array.iteri
    (fun s c -> Array.fill slot w.w_offsets.(s) (Array.length c.cands) s)
    w.w_chunks;
  {
    rk_chunks = w.w_chunks;
    rk_offsets = w.w_offsets;
    rk_all = w.w_all;
    rk_order = (match w.w_runs with [ r ] -> r | _ -> [||]);
    rk_slot = slot;
  }

let rank_all ?prev chunks = ranked (rank ?prev chunks)
let ranking_cands r = r.rk_all
let ranking_order r = r.rk_order

(* ---- The chain ---- *)

let step = 0.25

type chain = {
  base : float;
  rotation : float * float;
  all : candidate array;
  zooms : (float * float) array;
  by_rank : int array;
  shared : geom option array;
  steps : placed array Int_tbl.t;
      (** Steps [0 .. length - 1], with their boxes. *)
  mutable current : run option;  (** Step [length steps], in progress. *)
  mutable last_grid_step : int;
      (** Step whose final grid is cached in [last_grid]. *)
  mutable last_grid : Grid.t option;
  mutable spare_grid : Grid.t option;
      (** Alternating grid reused across steps in O(1). *)
  under : chain option;
      (** Whose step [k] is placed before this one's (its boxes first in the
          grid). *)
  measure : (int -> candidate -> candidate) option;
  min_size : (int -> candidate -> float * float) option;
  measured : bool array;
  has_lines : bool;
  one_band : bool;
  min_step : int;  (** Earliest step with at least one eligible candidate. *)
  before_buf : int array;
      (** Per candidate: 0 not placed at step [k-1], 1 placed with its full
          boxes, 2 named POI placed as icon-only fallback (may expand at [k]).
      *)
  order_buf : int array;
  rest_buf : int array;
  class_of : int array;
      (** The candidates with an icon: their class, numbered from 0 in the chain
          (-1: no icon); [[||]] without icons. *)
  class_head : int array;
      (** By class: the first label kept not yet tried ([step_order]), -1
          between steps. *)
  kept_next : int array;  (** The next label kept of the same class. *)
}

let step_zoom ~base k = base +. (float k *. step)

let compute_min_step ~base zooms =
  let best = ref max_int in
  for i = 0 to Array.length zooms - 1 do
    let lo, hi = zooms.(i) in
    if lo <. hi then begin
      let k =
        ref (max 0 (int_of_float (Float.floor ((lo -. base) /. step)) - 1))
      in
      while !k < !best && not (lo <. step_zoom ~base !k +. step) do
        incr k
      done;
      if !k < !best && hi >. step_zoom ~base !k then best := !k
    end
  done;
  !best

let chain ?under ?(rotation = (1., 0.)) ?measure ?min_size ?order
    ?(one_band = false) ~base cands zooms =
  if Array.length zooms <> Array.length cands then
    invalid_arg "Label_place.chain";
  (match order with
  | Some o when Array.length o <> Array.length cands ->
      invalid_arg "Label_place.chain: order"
  | _ -> ());
  (match under with
  | Some u when u.base <>. base ->
      invalid_arg "Label_place.chain: under a chain of another base"
  | Some u ->
      let ux, uy = u.rotation and rx, ry = rotation in
      if ux <>. rx || uy <>. ry then
        invalid_arg "Label_place.chain: under a chain of another rotation"
  | _ -> ());
  let cands = if Option.is_some measure then Array.copy cands else cands in
  let n = Array.length cands in
  let has_lines =
    Array.exists (fun (c : candidate) -> c.line && Array.length c.xs >= 2) cands
  in
  let class_of, classes =
    if
      (not one_band) && Array.exists (fun (c : candidate) -> c.icon >. 0.) cands
    then begin
      let ids = Int_tbl.create 64 in
      let class_of =
        Array.map
          (fun (c : candidate) ->
            if c.icon >. 0. then (
              match Int_tbl.find_opt ids c.cls with
              | Some k -> k
              | None ->
                  let k = Int_tbl.length ids in
                  Int_tbl.add ids c.cls k;
                  k)
            else -1)
          cands
      in
      (class_of, Int_tbl.length ids)
    end
    else ([||], 0)
  in
  {
    base;
    rotation;
    all = cands;
    zooms;
    by_rank = (match order with Some o -> o | None -> sorted cands);
    shared = (if has_lines then Array.make n None else [||]);
    steps = Int_tbl.create 16;
    current = None;
    last_grid_step = -1;
    last_grid = None;
    spare_grid = None;
    under;
    measure;
    min_size;
    measured = (if Option.is_some measure then Array.make n false else [||]);
    has_lines;
    one_band;
    min_step = compute_min_step ~base zooms;
    before_buf = Array.make n 0;
    order_buf = Array.make n 0;
    rest_buf = Array.make n 0;
    class_of;
    class_head = Array.make classes (-1);
    kept_next = (if classes > 0 then Array.make n (-1) else [||]);
  }

let candidates c = c.all

(* Centimetres: instances of a candidate are [repeat] pixels apart, metres at any zoom;
   one kept from a step to the next has the arc length [(s * ppu) / ppu], equal up to
   rounding errors far below a centimetre. *)
let instance (p : placed) = int_of_float (Float.round (p.s *. 100.))

let same_label a b =
  a.osm_type = b.osm_type && Float.equal a.id b.id && a.piece = b.piece
  && a.cls = b.cls

(* Integer arithmetic only (no [Int64], no boxed float), within 31 bits (wasm): the id
   (an integer below 2^53) by its low 30 bits and the rest. *)
let label_hash c =
  let lo = int_of_float (Float.rem c.id 1073741824.)
  and hi = int_of_float (c.id /. 1073741824.) in
  let mix h x = h * 16777619 lxor x in
  mix (mix (mix (mix (mix 2166136 c.osm_type) lo) hi) c.piece) c.cls
  land max_int

let level ~base zoom =
  max 0 (int_of_float (Float.floor (((zoom -. base) /. step) +. 1e-9)))

let acquire_grid c =
  match c.spare_grid with
  | Some g when g.Grid.readers = 0 ->
      c.spare_grid <- None;
      Grid.reset g;
      g
  | _ -> Grid.create ()

let cache_grid c d g =
  (match c.last_grid with
  | Some prev when prev.Grid.readers = 0 -> c.spare_grid <- Some prev
  | _ -> ());
  c.last_grid_step <- d;
  c.last_grid <- Some g

(* Step [k]'s candidates, in the order they are tried, by band: the labels with an icon
   (points of interest), then those without.

   Without an icon (the first chain, the house numbers of the second): kept point
   labels stay ahead of line labels and ahead of unkept point labels within
   [kept_boost] priority points (hysteresis between comparable neighbours without
   letting a lower class or non-capital suburb suppress a much higher-priority place
   such as a capital city for several zoom levels after a temporary blocker clears).
   Kept line labels are not ahead of the rest: a place becoming eligible must not
   lose to a road name placed before it was (a village at its latest zoom hidden by
   a street at every step above). A line label tries first the places it had (their
   arc lengths in metres), then the usual ones: zooming in, it stays where it was
   unless a label of higher priority now needs the room.

   With an icon (December 15, 2026, second rule): by priority, but a point label kept
   from step [k - 1] is tried ahead of the labels of its class not kept (one class a
   category of points of interest): at the place of the best of them when it outranks
   it, just before it (the kept labels of the class there by priority), else at its own
   place. A kept café is tried before the other cafés, no longer before a museum or a
   pharmacy that outranks it. The categories have bands of priority of their own (1,000
   a category): there the kept labels of a class come first in its band, and none is
   ahead of a label of another class of higher priority. Were two classes to
   interleave, a kept label goes up only as far as the label of its class it must
   precede: past one of another class of higher priority only when a label of its own
   class not kept outranks that one (no order keeps both kept-first in the class and
   priority across classes then), and the labels not kept keep their order. A total
   order, from the ranks and the set kept only. Rather than at the place of the best of
   its class kept or not: a kept café alone of its class (all the others kept too) would
   otherwise go ahead of a museum because a café far away outranks it, for nothing;
   rather than the classes ordered by their best candidate, each whole: with interleaved
   classes a whole class, unkept labels included, would go ahead of better labels of
   another.

   The bands (December 15, 2026, first rule): the privilege of the labels kept never
   holds against a band before. A house number (no icon, after every point of interest
   in priority) placed while a point of interest was refused (a label of the first chain
   in its way at that step only) otherwise held the room at every step above, tried
   before it (the Carrefour Market of 37 rue de Lyon, Paris, hidden by "37" from zoom
   17.25 up). By icon rather than by a threshold of priority: what makes a point of
   interest is its class (its icon, in the manifest), and the first chain, without
   icons, is one band: its order is as before.

   The labels kept are placed without a test only as the first labels of the order
   (all kept points): placed together at step [k - 1], they fit again together. One
   tried after a label not kept may not fit (that one took its room). In the first
   chain, every kept point label is in that prefix, as before. *)
let kept_boost = 10_000

let step_order c k =
  let n = Array.length c.all in
  let z = step_zoom ~base:c.base k in
  let z_hi = z +. step in
  let before = c.before_buf in
  let prior = if k > 0 && c.has_lines then Some (Int_tbl.create 64) else None in
  let prev = if k > 0 then Int_tbl.find c.steps (k - 1) else [||] in
  if k > 0 then begin
    Array.iter
      (fun (p : placed) ->
        let c_p = c.all.(p.cand) in
        before.(p.cand) <-
          (if p.icon_only && not (String.equal c_p.text "") then 2 else 1);
        match prior with
        | Some pr when c_p.line -> (
            match Int_tbl.find_opt pr p.cand with
            | Some r -> r := p.s :: !r
            | None -> Int_tbl.add pr p.cand (ref [ p.s ]))
        | _ -> ())
      prev;
    match prior with
    | Some pr -> Int_tbl.iter (fun _ r -> r := List.rev !r) pr
    | None -> ()
  end;
  (* One pass: the labels with an icon, kept or not, by priority from the start of
     [order_buf]; the kept non-icon points from the end of [order_buf] (reversed);
     non-icon lines from the start of [rest_buf] and unkept non-icon points from the
     end of [rest_buf] (reversed). The four sets partition the eligible candidates,
     so neither buffer overlaps. *)
  let order_buf = c.order_buf and rest_buf = c.rest_buf in
  let by_rank = c.by_rank and zooms = c.zooms and all = c.all in
  let kept_point i = before.(i) > 0 && not all.(i).line in
  let ni = ref 0 and nk = ref 0 and kp = ref n and nl = ref 0 and ku = ref n in
  for idx = 0 to n - 1 do
    let i = by_rank.(idx) in
    let lo, hi = zooms.(i) in
    if lo <. z_hi && hi >. z then
      begin if all.(i).icon >. 0. && not c.one_band then begin
        order_buf.(!ni) <- i;
        incr ni;
        if kept_point i then incr nk
      end
      else if kept_point i then begin
        decr kp;
        order_buf.(!kp) <- i
      end
      else if all.(i).line then begin
        rest_buf.(!nl) <- i;
        incr nl
      end
      else begin
        decr ku;
        rest_buf.(!ku) <- i
      end
      end
  done;
  let ni = !ni and mp = n - !kp and nl = !nl and mu = n - !ku in
  let total = ni + mp + mu + nl in
  let order =
    if total = 0 then [||]
    else begin
      let a = Array.make total 0 in
      if !nk = 0 then Array.blit order_buf 0 a 0 ni
      else begin
        (* The kept labels of each class not yet tried, by priority (a list linked
           through [kept_next] from [class_head]): one is tried at its place, or, all
           those left of its class, at the first label of its class not kept (then
           none is left). Every kept label is taken off at the latest at its place:
           the heads are -1 again at the end. *)
        let head = c.class_head
        and next = c.kept_next
        and class_of = c.class_of in
        for j = ni - 1 downto 0 do
          let i = order_buf.(j) in
          if kept_point i then begin
            let cl = class_of.(i) in
            next.(i) <- head.(cl);
            head.(cl) <- i
          end
        done;
        let o = ref 0 in
        for j = 0 to ni - 1 do
          let i = order_buf.(j) in
          let cl = class_of.(i) in
          if kept_point i then
            begin if head.(cl) = i then begin
              a.(!o) <- i;
              incr o;
              head.(cl) <- next.(i)
            end
            end
          else begin
            let h = ref head.(cl) in
            while !h >= 0 do
              a.(!o) <- !h;
              incr o;
              h := next.(!h)
            done;
            head.(cl) <- -1;
            a.(!o) <- i;
            incr o
          end
        done
      end;
      let jp = ref 0 and ju = ref 0 and jl = ref 0 and o = ref ni in
      while !jp < mp || !ju < mu || !jl < nl do
        let p, is_kept =
          if !jp < mp && !ju < mu then
            let ip = order_buf.(n - 1 - !jp) and iu = rest_buf.(n - 1 - !ju) in
            if all.(ip).priority + kept_boost >= all.(iu).priority then
              (ip, true)
            else (iu, false)
          else if !jp < mp then (order_buf.(n - 1 - !jp), true)
          else if !ju < mu then (rest_buf.(n - 1 - !ju), false)
          else (-1, false)
        in
        if
          p >= 0
          && (!jl >= nl || is_kept
             || all.(p).priority >= all.(rest_buf.(!jl)).priority)
        then begin
          a.(!o) <- p;
          if is_kept then incr jp else incr ju
        end
        else begin
          a.(!o) <- rest_buf.(!jl);
          incr jl
        end;
        incr o
      done;
      a
    end
  in
  (* The prefix of kept points whose boxes cannot grow: placed at step [k - 1]
     together, they fit again. Stop at any named POI that fell back to icon-only
     at [k - 1] so it is tested via [attempt] and can upgrade to icon+text. *)
  let n_kept = ref 0 in
  while
    !n_kept < total
    && before.(order.(!n_kept)) = 1
    && not all.(order.(!n_kept)).line
  do
    incr n_kept
  done;
  if k > 0 then Array.iter (fun (p : placed) -> before.(p.cand) <- 0) prev;
  (order, !n_kept, prior)

let rec advance c k ~continue =
  (* [continue] is also asked before a step is begun once another was finished by this
     call: otherwise a call past its deadline went on through every step to [k], each
     with its candidates' order to sort out and a candidate tried. *)
  let finished = ref false in
  let rec go () =
    match Int_tbl.find_opt c.steps k with
    | Some p -> Some p
    | None when !finished && Option.is_none c.current && not (continue ()) ->
        None
    | None -> (
        let d = Int_tbl.length c.steps in
        (* The chain under this one first: its step [d] is in the grid before this one's
           labels are tried. *)
        let below =
          match c.under with
          | None -> Some [||]
          | Some u ->
              if Option.is_some c.current then Some [||]
              else advance u d ~continue
        in
        match below with
        | None -> None
        | Some below -> (
            if Option.is_none c.current && d < c.min_step then begin
              Int_tbl.replace c.steps d [||];
              finished := true;
              go ()
            end
            else
              let r_opt =
                match c.current with
                | Some r -> Some r
                | None ->
                    let order, n_kept_points, prior = step_order c d in
                    if Array.length order = 0 then None
                    else begin
                      let ppu =
                        Mercator.pixels_per_unit
                          ~zoom:(step_zoom ~base:c.base d)
                      in
                      let under_grid, need_copy =
                        match c.under with
                        | Some u when u.last_grid_step = d -> (
                            match u.last_grid with
                            | Some ug -> (Some ug, false)
                            | None -> (None, true))
                        | Some _ -> (None, true)
                        | None -> (None, false)
                      in
                      let kept =
                        if Option.is_none c.under then n_kept_points else 0
                      in
                      let grid = acquire_grid c in
                      let r =
                        start ~rotation:c.rotation ?prior ?measure:c.measure
                          ?min_size:c.min_size ~measured:c.measured ?under_grid
                          ~grid ~n_kept_points:kept ~ppu c.all c.shared order
                      in
                      if need_copy then
                        Array.iter
                          (fun (p : placed) ->
                            List.iter
                              (fun (x0, y0, x1, y1) ->
                                set_q r.q x0 y0 x1 y1;
                                Grid.add_bbox r.grid r.q)
                              p.boxes)
                          below;
                      c.current <- Some r;
                      Some r
                    end
              in
              match r_opt with
              | None ->
                  Int_tbl.replace c.steps d [||];
                  finished := true;
                  go ()
              | Some r ->
                  if resume r ~continue then begin
                    Int_tbl.replace c.steps d (finish_run r);
                    cache_grid c d r.grid;
                    c.current <- None;
                    finished := true;
                    go ()
                  end
                  else None))
  in
  if k < 0 then invalid_arg "Label_place.advance" else go ()

let computed c = Int_tbl.length c.steps

(* ---- Layout ---- *)

(* Work directly in frame metres along [c.xs, c.ys] with monotonic segment cursors: avoids
   allocating scaled [wx, wy] arrays, avoids [Float.hypot], and walks [cum] in O(k + n)
   instead of 3 * (k + 1) binary searches. *)
let ribbon ?(rotation = (1., 0.)) ~ppu c p ~step =
  let cos, sin = rotation in
  let xs = c.xs and ys = c.ys in
  let n = Array.length xs in
  let cum = cumulative xs ys in
  let w = c.width and h = c.height in
  let s_m = p.s and w_m = w /. ppu and hh_m = h /. (2. *. ppu) in
  let k = max 1 (int_of_float (Float.ceil (w /. step))) in
  let fk = float k in
  let rev = p.reversed in
  let[@inline always] advance_seg seg dm =
    if rev then begin
      while !seg > 1 && cum.(!seg - 1) >. dm do
        decr seg
      done
    end
    else begin
      while !seg < n - 1 && cum.(!seg) <=. dm do
        incr seg
      done
    end
  in
  let d0 = if rev then s_m +. (w_m /. 2.) else s_m -. (w_m /. 2.) in
  let seg_lo = ref (segment cum (d0 -. hh_m)) in
  let seg_mid = ref (segment cum d0) in
  let seg_hi = ref (segment cum (d0 +. hh_m)) in
  Array.init (k + 1) (fun j ->
      let u = float j /. fk in
      let t_m = w_m *. u in
      let dm =
        if rev then s_m +. (w_m /. 2.) -. t_m else s_m -. (w_m /. 2.) +. t_m
      in
      let dm_lo = dm -. hh_m and dm_hi = dm +. hh_m in
      if j > 0 then begin
        advance_seg seg_lo dm_lo;
        advance_seg seg_mid dm;
        advance_seg seg_hi dm_hi
      end;
      let im = !seg_mid in
      let lm = cum.(im) -. cum.(im - 1) in
      let tm = if lm >. 0. then (dm -. cum.(im - 1)) /. lm else 0. in
      let px = xs.(im - 1) +. (tm *. (xs.(im) -. xs.(im - 1))) in
      let py = ys.(im - 1) +. (tm *. (ys.(im) -. ys.(im - 1))) in
      let il = !seg_lo in
      let ll = cum.(il) -. cum.(il - 1) in
      let tl = if ll >. 0. then (dm_lo -. cum.(il - 1)) /. ll else 0. in
      let x0 = xs.(il - 1) +. (tl *. (xs.(il) -. xs.(il - 1))) in
      let y0 = ys.(il - 1) +. (tl *. (ys.(il) -. ys.(il - 1))) in
      let ih = !seg_hi in
      let lh = cum.(ih) -. cum.(ih - 1) in
      let th = if lh >. 0. then (dm_hi -. cum.(ih - 1)) /. lh else 0. in
      let x1 = xs.(ih - 1) +. (th *. (xs.(ih) -. xs.(ih - 1))) in
      let y1 = ys.(ih - 1) +. (th *. (ys.(ih) -. ys.(ih - 1))) in
      let dx = x1 -. x0 and dy = -.(y1 -. y0) in
      let l = Float.sqrt ((dx *. dx) +. (dy *. dy)) in
      let tx, ty =
        if l >. 0. then (dx /. l, dy /. l)
        else
          let dx = xs.(im) -. xs.(im - 1) and dy = -.(ys.(im) -. ys.(im - 1)) in
          let l =
            Float.max (1e-9 /. ppu) (Float.sqrt ((dx *. dx) +. (dy *. dy)))
          in
          (dx /. l, dy /. l)
      in
      let tx, ty = if rev then (-.tx, -.ty) else (tx, ty) in
      let nx = -.ty and ny = tx in
      (* The offset is in the frame, the normal on the turned map. *)
      let px, py =
        if c.offset <>. 0. then
          let off_m = c.offset /. ppu in
          (px -. (nx *. off_m), py +. (ny *. off_m))
        else (px, py)
      in
      {
        px;
        py;
        nx = (nx *. cos) +. (ny *. sin);
        ny = (ny *. cos) -. (nx *. sin);
        u;
      })
