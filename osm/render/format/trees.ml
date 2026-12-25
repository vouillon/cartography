let tree_class = "poi_tree"
let row_class = "tree_row"
let conifer_row_class = "tree_row_conifer"

type kind = Unknown | Broadleaved | Conifer

let conifer_genera =
  [
    "Abies"; "Araucaria"; "Calocedrus"; "Cedrus"; "Chamaecyparis";
    "Cryptomeria"; "Cupressocyparis"; "Cupressus"; "Hesperocyparis";
    "Juniperus"; "Larix"; "Metasequoia"; "Picea"; "Pinus"; "Platycladus";
    "Pseudotsuga"; "Sequoia"; "Sequoiadendron"; "Taxodium"; "Taxus"; "Thuja";
    "Thujopsis"; "Tsuga";
  ]
[@@ocamlformat "disable"]

let kind ~leaf_type ~genus ~species =
  match leaf_type with
  | Some "needleleaved" -> Conifer
  | Some "broadleaved" -> Broadleaved
  | _ -> (
      let first s = List.hd (String.split_on_char ' ' (String.trim s)) in
      match
        match genus with Some _ -> genus | None -> Option.map first species
      with
      | Some g when List.exists (String.equal (String.trim g)) conifer_genera ->
          Conifer
      | Some g when not (String.equal (String.trim g) "") -> Broadleaved
      | _ -> Unknown)

(* A length in metres: "12", "12.5 m", "0,8", "80 cm". *)
let metres s =
  let s =
    String.trim (String.map (fun c -> if Char.equal c ',' then '.' else c) s)
  in
  let n = String.length s in
  let rec digits i =
    if i < n then match s.[i] with '0' .. '9' | '.' -> digits (i + 1) | _ -> i
    else i
  in
  let k = digits 0 in
  match
    ( float_of_string_opt (String.sub s 0 k),
      String.trim (String.sub s k (n - k)) )
  with
  | Some v, ("" | "m") -> Some v
  | Some v, "cm" -> Some (v /. 100.)
  | _ -> None

let between lo hi v =
  match v with Some v when v >=. lo && v <=. hi -> Some v | _ -> None

let crown ~crown ~circumference ~trunk ~height ~conifer =
  let get v = Option.bind v metres in
  match between 0.5 40. (get crown) with
  | Some _ as d -> d
  | None -> (
      (* Centimetres without their unit, over the largest trunks there are. *)
      let trunk_of largest v =
        between 0.02 largest
          (Option.map (fun v -> if v >. largest then v /. 100. else v) v)
      in
      let around =
        match trunk_of 12. (get circumference) with
        | Some c -> Some (c /. Float.pi)
        | None -> trunk_of 4. (get trunk)
      in
      (* On the small side: many trees stand a few metres from a building. *)
      let by_trunk =
        Option.map
          (fun d -> if conifer then 1. +. (7.5 *. d) else 1.1 +. (11. *. d))
          around
      and by_height =
        Option.map
          (fun h -> if conifer then 0.25 *. h else 0.4 *. h)
          (between 0.5 60. (get height))
      in
      match (by_trunk, by_height) with
      | Some a, Some b -> Some ((a +. b) /. 2.)
      | (Some _ as a), None | None, a -> a)

(* Diameters by half metres from 1.5 to 20: 3 to 40, 0 when unknown. *)
let code kind diameter =
  let size =
    match diameter with
    | None -> 0
    | Some d -> max 3 (min 40 (int_of_float (Float.round (2. *. d))))
  in
  (3 * size) + match kind with Unknown -> 0 | Broadleaved -> 1 | Conifer -> 2

let decode c =
  let kind =
    match c mod 3 with 1 -> Broadleaved | 2 -> Conifer | _ -> Unknown
  in
  (kind, if c < 3 then None else Some (float (c / 3) /. 2.))

let is_tree (styles : Map_labels.style array) (l : Map_labels.label) =
  l.cls >= 0
  && l.cls < Array.length styles
  && String.equal styles.(l.cls).name tree_class

let is_plain styles (l : Map_labels.label) =
  String.equal l.text "" && is_tree styles l

let no_icon = 0.01

let label_priority styles (l : Map_labels.label) =
  if (not (String.equal l.text "")) && is_tree styles l then
    max l.priority 625_000
  else l.priority

let of_labels styles (ch : Map_labels.t) =
  let n = ref 0 in
  Array.iter (fun l -> if is_tree styles l then incr n) ch.labels;
  let a = Array.make (3 * !n) 0. in
  n := 0;
  Array.iter
    (fun (l : Map_labels.label) ->
      if is_tree styles l then begin
        a.(!n) <- ch.origin_x +. ch.points.{2 * l.point_first};
        a.(!n + 1) <- ch.origin_y +. ch.points.{(2 * l.point_first) + 1};
        (* The priorities of the class start at multiples of 500 ([Poi_style]),
           but that of a tree mapped as an area may count its size. *)
        a.(!n + 2) <-
          (if l.osm_type = 0 then float (l.priority mod 500) else 0.);
        n := !n + 3
      end)
    ch.labels;
  a

let along (xy : Map_pack.float32s) ~first ~count ~spacing =
  let out = ref [] in
  let x i = xy.{2 * i} and y i = xy.{(2 * i) + 1} in
  let step i =
    let dx = x (i + 1) -. x i and dy = y (i + 1) -. y i in
    Float.sqrt ((dx *. dx) +. (dy *. dy))
  in
  let line a b =
    let length = ref 0. in
    for i = a to b - 1 do
      length := !length +. step i
    done;
    if !length >. 0. then begin
      let n = max 1 (int_of_float (Float.round (!length /. spacing))) in
      let d = !length /. float n in
      let closed = x a =. x b && y a =. y b in
      let last = if closed then n - 1 else n in
      (* [i]: the segment of the next tree; [before]: the length up to it. *)
      let i = ref a and before = ref 0. in
      for k = 0 to last do
        let s = float k *. d in
        while !i < b - 1 && !before +. step !i <. s do
          before := !before +. step !i;
          incr i
        done;
        let l = step !i in
        let u =
          if l >. 0. then Float.max 0. (Float.min 1. ((s -. !before) /. l))
          else 0.
        in
        out := (x !i +. (u *. (x (!i + 1) -. x !i))) :: !out;
        out := (y !i +. (u *. (y (!i + 1) -. y !i))) :: !out
      done
    end
  in
  let start = ref first in
  for i = first to first + count - 1 do
    if Map_pack.is_break (x i) then begin
      if i - 1 > !start then line !start (i - 1);
      start := i + 1
    end
  done;
  if first + count - 1 > !start then line !start (first + count - 1);
  Array.of_list (List.rev !out)

module Int_tbl = Hashtbl.Make (Int)

let cell_key cx cy = (cx lsl 15) lxor (cy land 0x7fff)

let merge ~near ~trees ~rows =
  let rows = List.filter (fun a -> Array.length a > 0) rows in
  if List.is_empty rows then Array.concat trees
  else begin
    let cells = Int_tbl.create 1024 in
    let inv_near = 1. /. near and near2 = near *. near in
    let cell v = int_of_float (Float.floor (v *. inv_near)) in
    List.iter
      (fun a ->
        for i = 0 to (Array.length a / 3) - 1 do
          let x = a.(3 * i) and y = a.((3 * i) + 1) in
          let k = cell_key (cell x) (cell y) in
          let prev = Option.value (Int_tbl.find_opt cells k) ~default:[] in
          Int_tbl.replace cells k ((x, y) :: prev)
        done)
      trees;
    let free x y =
      let cx = cell x and cy = cell y in
      let ok = ref true in
      for i = cx - 1 to cx + 1 do
        for j = cy - 1 to cy + 1 do
          if !ok then
            match Int_tbl.find_opt cells (cell_key i j) with
            | None -> ()
            | Some pts ->
                if
                  List.exists
                    (fun (u, v) ->
                      let dx = u -. x and dy = v -. y in
                      (dx *. dx) +. (dy *. dy) <. near2)
                    pts
                then ok := false
        done
      done;
      !ok
    in
    let kept a =
      let l = ref [] in
      for i = 0 to (Array.length a / 3) - 1 do
        let x = a.(3 * i) and y = a.((3 * i) + 1) in
        if free x y then l := a.((3 * i) + 2) :: y :: x :: !l
      done;
      Array.of_list (List.rev !l)
    in
    let rows = List.map kept rows in
    Array.concat (trees @ rows)
  end
