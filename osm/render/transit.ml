open Engine
module L = Osm_geometry.Feature_tables.Lines
module RT = Osm_base.Rel_tags
module RM = Osm_base.Rel_members
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

type mode = Metro | Light_rail | Tram

type line = {
  mode : mode;
  label : string;
  colour : (int * int * int) option;
  paths : (int * int) array list;
  ends : (int * int) list;
}

let mode_rank = function Metro -> 0 | Light_rail -> 1 | Tram -> 2

let mode_of = function
  | "subway" -> Some Metro
  | "light_rail" -> Some Light_rail
  | "tram" -> Some Tram
  | _ -> None

let parse_colour s =
  let s = String.lowercase_ascii (String.trim s) in
  let hex =
    match s with
    | "black" -> "#000000"
    | "white" -> "#ffffff"
    | "gray" | "grey" -> "#808080"
    | "silver" -> "#c0c0c0"
    | "red" -> "#ff0000"
    | "maroon" -> "#800000"
    | "yellow" -> "#ffff00"
    | "olive" -> "#808000"
    | "lime" -> "#00ff00"
    | "green" -> "#008000"
    | "aqua" | "cyan" -> "#00ffff"
    | "teal" -> "#008080"
    | "blue" -> "#0000ff"
    | "navy" -> "#000080"
    | "fuchsia" | "magenta" -> "#ff00ff"
    | "purple" -> "#800080"
    | "orange" -> "#ffa500"
    | "pink" -> "#ffc0cb"
    | "brown" -> "#a52a2a"
    | s -> s
  in
  let digit i =
    match hex.[i] with
    | '0' .. '9' as c -> Some (Char.code c - 48)
    | 'a' .. 'f' as c -> Some (Char.code c - 87)
    | _ -> None
  in
  let pair i j =
    match (digit i, digit j) with
    | Some a, Some b -> Some ((16 * a) + b)
    | _ -> None
  in
  let rgb a b c =
    match (a, b, c) with Some r, Some g, Some b -> Some (r, g, b) | _ -> None
  in
  if String.length hex = 0 || not (Char.equal hex.[0] '#') then None
  else
    match String.length hex with
    | 7 -> rgb (pair 1 2) (pair 3 4) (pair 5 6)
    | 4 -> rgb (pair 1 1) (pair 2 2) (pair 3 3)
    | _ -> None

(* ---- Relations ---- *)

type relation = {
  id : int;
  r_mode : mode;
  master : bool;
  tags : string String_tbl.t;
  mutable ways : (int * int) list;  (** Sequence number and way. *)
  mutable routes : int list;  (** Of a master. *)
}

let relations db =
  let rels = Int_tbl.create 256 in
  let scan_tags f =
    Q.scan (RT.table db)
    |> Q.select [ RT.rel; RT.key; RT.value ]
    |> Q.iter_batches (fun b ->
        let rel = Slice.Int.of_slice (Batch.column b RT.rel) in
        let kc = Slice.String_codes.of_slice (Batch.column b RT.key)
        and vc = Slice.String_codes.of_slice (Batch.column b RT.value) in
        f ~n:(Batch.length b) ~rel:(Slice.Int.get rel)
          ~is_key:(fun name ->
            let c = Slice.String_codes.find_code kc name in
            fun i -> c >= 0 && Slice.String_codes.code kc i = c)
          ~key:(fun i ->
            Slice.String_codes.get_string kc (Slice.String_codes.code kc i))
          ~value:(fun i ->
            Slice.String_codes.get_string vc (Slice.String_codes.code vc i)))
  in
  scan_tags (fun ~n ~rel ~is_key ~key:_ ~value ->
      let route = is_key "route" and master = is_key "route_master" in
      for i = 0 to n - 1 do
        let is_master = master i in
        if is_master || route i then
          Option.iter
            (fun r_mode ->
              let id = rel i in
              Int_tbl.replace rels id
                {
                  id;
                  r_mode;
                  master = is_master;
                  tags = String_tbl.create 8;
                  ways = [];
                  routes = [];
                })
            (mode_of (value i))
      done);
  if Int_tbl.length rels > 0 then begin
    scan_tags (fun ~n ~rel ~is_key:_ ~key ~value ->
        for i = 0 to n - 1 do
          Option.iter
            (fun r -> String_tbl.replace r.tags (key i) (value i))
            (Int_tbl.find_opt rels (rel i))
        done);
    Q.scan (RM.table db)
    |> Q.select [ RM.rel; RM.seq; RM.member_type; RM.member; RM.role ]
    |> Q.iter_batches (fun b ->
        let int c = Slice.Int.of_slice (Batch.column b c)
        and codes c = Slice.String_codes.of_slice (Batch.column b c) in
        let rel = int RM.rel and seq = int RM.seq and member = int RM.member in
        let types = codes RM.member_type and roles = codes RM.role in
        let way = Slice.String_codes.find_code types "way"
        and relation = Slice.String_codes.find_code types "relation" in
        for i = 0 to Batch.length b - 1 do
          match Int_tbl.find_opt rels (Slice.Int.get rel i) with
          | None -> ()
          | Some r ->
              let ty = Slice.String_codes.code types i in
              if r.master then
                begin if ty = relation then
                  r.routes <- Slice.Int.get member i :: r.routes
                end
              else if ty = way then
                let role =
                  Slice.String_codes.get_string roles
                    (Slice.String_codes.code roles i)
                in
                if
                  not
                    (String.starts_with ~prefix:"platform" role
                    || String.starts_with ~prefix:"stop" role)
                then
                  r.ways <-
                    (Slice.Int.get seq i, Slice.Int.get member i) :: r.ways
        done)
  end;
  rels

let running r =
  let is k v =
    Option.equal String.equal (String_tbl.find_opt r.tags k) (Some v)
  in
  not
    (is "state" "proposed" || is "state" "construction" || is "disused" "yes"
   || is "abandoned" "yes")

(* ---- Geometry ---- *)

let ways (t : Build.tables) wanted =
  let shapes = Int_tbl.create 1024 in
  let n_lines = Table.length t.lines in
  if n_lines > 0 && Int_tbl.length wanted > 0 then begin
    let mask = Engine_buffer.create Engine_buffer.uint8 n_lines in
    let hits = ref 0 and row_idx = ref 0 in
    Q.scan t.lines
    |> Q.select [ L.osm_id ]
    |> Q.iter_batches (fun b ->
        let n = Batch.length b in
        let id = Slice.Int.of_slice (Batch.column b L.osm_id) in
        for row = 0 to n - 1 do
          let keep =
            if Int_tbl.mem wanted (Slice.Int.get id row) then begin
              incr hits;
              1
            end
            else 0
          in
          mask.{!row_idx + row} <- keep
        done;
        row_idx := !row_idx + n);
    if !hits > 0 then
      let tbl, _ =
        Table.with_int8_column t.lines ~name:"transit_way" mask ~decode:Fun.id
          ~keep:(fun v -> v <> 0)
          ()
      in
      Q.scan tbl
      |> Q.select [ L.osm_id; L.lons; L.lats ]
      |> Q.iter_batches (fun b ->
          let id = Slice.Int.of_slice (Batch.column b L.osm_id) in
          for row = 0 to Batch.length b - 1 do
            let id = Slice.Int.get id row in
            let get c = Slice.get_int_array (Batch.column b c) row in
            let xs = get L.lons and ys = get L.lats in
            if Array.length xs >= 2 then
              Int_tbl.replace shapes id (Array.map2 (fun x y -> (x, y)) xs ys)
          done)
  end;
  shapes

let same (a, b) (c, d) = a = c && b = d
let first a = a.(0)
let last a = a.(Array.length a - 1)

let reverse a =
  let n = Array.length a in
  Array.init n (fun i -> a.(n - 1 - i))

(* Consecutive members end to end, turned as needed. *)
let chains shapes =
  let join a b = Array.append a (Array.sub b 1 (Array.length b - 1)) in
  let flush cur out = match cur with None -> out | Some (c, _) -> c :: out in
  (* With the current chain, whether it is one way, which can still be turned. *)
  let rec go cur out = function
    | [] -> List.rev (flush cur out)
    | w :: rest -> (
        match cur with
        | None -> go (Some (w, true)) out rest
        | Some (c, single) ->
            let c =
              if
                single
                && (not (same (last c) (first w) || same (last c) (last w)))
                && (same (first c) (first w) || same (first c) (last w))
              then reverse c
              else c
            in
            if same (last c) (first w) then go (Some (join c w, false)) out rest
            else if same (last c) (last w) then
              go (Some (join c (reverse w), false)) out rest
            else go (Some (w, true)) (c :: out) rest)
  in
  go None [] shapes

let metres (x0, y0) (x1, y1) =
  let k = Float.cos (float y0 *. 1e-7 *. Float.pi /. 180.) in
  Float.hypot (float (x1 - x0) *. k) (float (y1 - y0)) *. 0.0111

let length c =
  let l = ref 0. in
  for i = 1 to Array.length c - 1 do
    l := !l +. metres c.(i - 1) c.(i)
  done;
  !l

(* Douglas-Peucker, within [tolerance] metres. *)
let simplify ~tolerance c =
  let n = Array.length c in
  let keep = Array.make n false in
  let k = Float.cos (float (snd c.(0)) *. 1e-7 *. Float.pi /. 180.) in
  let at i = (float (fst c.(i)) *. k, float (snd c.(i))) in
  let limit = tolerance /. 0.0111 in
  let rec go a b =
    if b - a > 1 then begin
      let ax, ay = at a and bx, by = at b in
      let dx = bx -. ax and dy = by -. ay in
      let d2 = (dx *. dx) +. (dy *. dy) in
      let best = ref a and far = ref limit in
      for i = a + 1 to b - 1 do
        let x, y = at i in
        let q =
          if d2 <=. 0. then 0.
          else
            Float.max 0.
              (Float.min 1. ((((x -. ax) *. dx) +. ((y -. ay) *. dy)) /. d2))
        in
        let d = Float.hypot (x -. ax -. (q *. dx)) (y -. ay -. (q *. dy)) in
        if d >. !far then begin
          far := d;
          best := i
        end
      done;
      if !best > a then begin
        keep.(!best) <- true;
        go a !best;
        go !best b
      end
    end
  in
  keep.(0) <- true;
  keep.(n - 1) <- true;
  go 0 (n - 1);
  let out = ref [] in
  for i = n - 1 downto 0 do
    if keep.(i) then out := c.(i) :: !out
  done;
  Array.of_list !out

(* ---- Lines ---- *)

let extract db t =
  if not (Db.mem db RT.path && Db.mem db RM.path) then []
  else begin
    let rels = relations db in
    let routes =
      Int_tbl.fold
        (fun _ r acc -> if (not r.master) && running r then r :: acc else acc)
        rels []
      |> List.sort (fun a b -> Int.compare a.id b.id)
    in
    let wanted = Int_tbl.create 1024 in
    List.iter
      (fun r -> List.iter (fun (_, w) -> Int_tbl.replace wanted w ()) r.ways)
      routes;
    let shapes = ways t wanted in
    let master_of = Int_tbl.create 64 in
    Int_tbl.iter
      (fun _ m ->
        if m.master then
          List.iter (fun r -> Int_tbl.replace master_of r m) m.routes)
      rels;
    let tag r k =
      let get r =
        match String_tbl.find_opt r.tags k with
        | Some s when not (String.equal (String.trim s) "") ->
            Some (String.trim s)
        | _ -> None
      in
      match get r with
      | Some _ as v -> v
      | None -> Option.bind (Int_tbl.find_opt master_of r.id) get
    in
    (* The directions and variants of a line: those of a master, or else of the same
       reference in the same network. *)
    let groups = String_tbl.create 64 and order = ref [] in
    List.iter
      (fun r ->
        let text k = Option.value (tag r k) ~default:"" in
        let key =
          match Int_tbl.find_opt master_of r.id with
          | Some m -> Printf.sprintf "m%d" m.id
          | None -> (
              match tag r "ref" with
              | Some ref ->
                  Printf.sprintf "r%d:%s:%s:%s" (mode_rank r.r_mode) ref
                    (text "network") (text "operator")
              | None -> Printf.sprintf "i%d" r.id)
        in
        match String_tbl.find_opt groups key with
        | Some l -> String_tbl.replace groups key (r :: l)
        | None ->
            order := key :: !order;
            String_tbl.replace groups key [ r ])
      routes;
    List.rev !order
    |> List.filter_map (fun key ->
        let rs = List.rev (String_tbl.find groups key) in
        let head = List.hd rs in
        let used = Int_tbl.create 64 in
        let per_route =
          List.map
            (fun r ->
              let ids =
                List.sort (fun (a, _) (b, _) -> Int.compare a b) r.ways
                |> List.filter_map (fun (_, w) ->
                    Option.map (fun s -> (w, s)) (Int_tbl.find_opt shapes w))
              in
              let fresh =
                List.filter
                  (fun (w, _) ->
                    (not (Int_tbl.mem used w))
                    && begin
                      Int_tbl.replace used w ();
                      true
                    end)
                  ids
              in
              (chains (List.map snd ids), chains (List.map snd fresh)))
            rs
        in
        let paths = List.concat_map snd per_route in
        let whole = List.map (fun (c, _) -> c) per_route in
        let len cs = List.fold_left (fun a c -> a +. length c) 0. cs in
        let longest =
          List.fold_left (fun m c -> Float.max m (len c)) 0. whole
        in
        let ends =
          List.concat_map
            (fun cs ->
              match cs with
              | c :: _ when len cs >=. 0.7 *. longest ->
                  [ first c; last (List.nth cs (List.length cs - 1)) ]
              | _ -> [])
            whole
          |> List.fold_left
               (fun acc p ->
                 if List.exists (fun q -> metres p q <. 600.) acc then acc
                 else p :: acc)
               []
          |> List.rev
        in
        if List.is_empty paths then None
        else
          Some
            {
              mode = head.r_mode;
              label =
                (match List.find_map (fun r -> tag r "ref") rs with
                | Some s -> s
                | None ->
                    Option.value ~default:""
                      (List.find_map (fun r -> tag r "name") rs));
              colour =
                List.find_map
                  (fun r -> Option.bind (tag r "colour") parse_colour)
                  rs;
              paths = List.map (simplify ~tolerance:1.) paths;
              ends;
            })
  end

let write_json db t path =
  let lines = extract db t in
  let b = Buffer.create 65536 in
  let e5 v = int_of_float (Float.round (float v /. 100.)) in
  let list f l =
    List.iteri
      (fun i x ->
        if i > 0 then Buffer.add_char b ',';
        f x)
      l
  in
  Buffer.add_string b "{\"version\":1,\"lines\":[";
  list
    (fun l ->
      Printf.bprintf b
        "\n{\"mode\":%d,\"ref\":\"%s\",\"colour\":\"%s\",\"ends\":["
        (mode_rank l.mode)
        (Regions.json_escape l.label)
        (match l.colour with
        | Some (r, g, b) -> Printf.sprintf "#%02x%02x%02x" r g b
        | None -> "");
      list (fun (x, y) -> Printf.bprintf b "%d,%d" (e5 x) (e5 y)) l.ends;
      Buffer.add_string b "],\"paths\":[";
      list
        (fun c ->
          Buffer.add_char b '[';
          let px = ref 0 and py = ref 0 in
          list
            (fun (x, y) ->
              let x = e5 x and y = e5 y in
              Printf.bprintf b "%d,%d" (x - !px) (y - !py);
              px := x;
              py := y)
            (Array.to_list c);
          Buffer.add_char b ']')
        l.paths;
      Buffer.add_string b "]}")
    lines;
  Buffer.add_string b "]}\n";
  if List.is_empty lines then (if Sys.file_exists path then Sys.remove path)
  else Out_channel.with_open_bin path (fun oc -> Buffer.output_buffer oc b);
  List.length lines
