type shape =
  | Bar
  | Stripe
  | Upper
  | Lower
  | Left
  | Right
  | Frame
  | Circle
  | Dot
  | Cross
  | X
  | Slash
  | Backslash
  | Diamond
  | Diamond_line
  | Triangle
  | Triangle_turned
  | Triangle_line
  | Rectangle
  | Rectangle_line
  | Corner
  | Hexagon
  | Pointer
  | Left_pointer
  | Arrow
  | Left_arrow
  | Fork
  | Shell

type network = International | National | Regional | Local
type ground = Colour of string | Cycle_number of network | Hiking_number

type t = {
  ground : ground;
  shapes : (string * shape) list;
  text : string;
  ink : string;
}

let max_signs = 3
let max_text = 8

let network = function
  | None -> Local
  | Some s -> (
      match String.lowercase_ascii (String.trim s) with
      | "icn" | "iwn" -> International
      | "ncn" | "nwn" -> National
      | "rcn" | "rwn" -> Regional
      | _ -> Local)

let rank = function
  | International -> 0
  | National -> 1
  | Regional -> 2
  | Local -> 3

let of_rank = function
  | 0 -> International
  | 1 -> National
  | 2 -> Regional
  | _ -> Local

(* The first name of a shape is the one written. *)
let shapes =
  [
    ("bar", Bar);
    ("stripe", Stripe);
    ("upper", Upper);
    ("lower", Lower);
    ("left", Left);
    ("right", Right);
    ("frame", Frame);
    ("circle", Circle);
    ("ring", Circle);
    ("dot", Dot);
    ("round", Dot);
    ("cross", Cross);
    ("x", X);
    ("slash", Slash);
    ("backslash", Backslash);
    ("diamond", Diamond);
    ("diamond_line", Diamond_line);
    ("triangle", Triangle);
    ("triangle_turned", Triangle_turned);
    ("triangle_line", Triangle_line);
    ("rectangle", Rectangle);
    ("square", Rectangle);
    ("rectangle_line", Rectangle_line);
    ("corner", Corner);
    ("hexagon", Hexagon);
    ("pointer", Pointer);
    ("right_pointer", Pointer);
    ("left_pointer", Left_pointer);
    ("arrow", Arrow);
    ("right_arrow", Arrow);
    ("left_arrow", Left_arrow);
    ("fork", Fork);
    ("shell", Shell);
    ("shell_modern", Shell);
  ]

let colours =
  [
    ("black", 0x1a1a1a);
    ("white", 0xffffff);
    ("red", 0xd8232a);
    ("yellow", 0xffd21c);
    ("green", 0x1f8a3b);
    ("blue", 0x1f5fbf);
    ("orange", 0xf08a1c);
    ("brown", 0x8a5a2b);
    ("purple", 0x8a3fa8);
    ("gray", 0x8c8c8c);
    ("pink", 0xf08cb4);
    ("aqua", 0x2fb8c6);
  ]

let colour_name s =
  let s =
    match s with
    | "grey" -> "gray"
    | "cyan" -> "aqua"
    | "violet" -> "purple"
    | s -> s
  in
  if List.exists (fun (n, _) -> String.equal n s) colours then Some s else None

let hex c =
  let f k = float ((c lsr k) land 0xff) /. 255. in
  { Map_pack.r = f 16; g = f 8; b = f 0; a = 1. }

let colour name =
  hex
    (List.fold_left
       (fun acc (n, c) -> if String.equal n name then c else acc)
       0x1a1a1a colours)

let ground_colours t =
  let white = hex 0xffffff in
  match t.ground with
  | Colour n -> (colour n, { (hex 0x333333) with a = 0.75 })
  | Cycle_number International -> (hex 0x1d4f9e, white)
  | Cycle_number National -> (hex 0xb3261e, white)
  | Cycle_number Regional -> (hex 0x7b3fa0, white)
  | Cycle_number Local -> (hex 0x4f6b78, white)
  (* The edge the colour of the line of the hiking routes. *)
  | Hiking_number -> (white, hex 0xd9381e)

let shape_name s =
  match List.find_opt (fun (_, x) -> x == s) shapes with
  | Some (n, _) -> n
  | None -> assert false

let shape_of_name n =
  List.find_map (fun (m, s) -> if String.equal m n then Some s else None) shapes

(* [COLOUR_SHAPE]; a colour said twice ([white_red_bar]) is the last. *)
let rec coloured s =
  match String.index_opt s '_' with
  | None -> None
  | Some i -> (
      let rest = String.sub s (i + 1) (String.length s - i - 1) in
      match colour_name (String.sub s 0 i) with
      | None -> None
      | Some c -> (
          match shape_of_name rest with
          | Some sh -> Some (c, sh)
          | None -> coloured rest))

let utf8_length s =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xc0 <> 0x80 then incr n) s;
  !n

let text_ok s =
  String.is_valid_utf_8 s
  && utf8_length s <= max_text
  && String.for_all
       (fun c ->
         Char.code c >= 32 && not (Char.equal c '|' || Char.equal c ':'))
       s

let of_osmc s =
  let fields = List.map String.trim (String.split_on_char ':' s) in
  let empty = String.equal "" in
  match fields with
  | [] | [ _ ] -> None
  | _way :: ground :: rest -> (
      (* The colour of the text is last, after the text (which may be empty). *)
      let rec strip = function x :: l when empty x -> strip l | l -> l in
      let rest, ink =
        match strip (List.rev rest) with
        | c :: (_ :: _ as l) when Option.is_some (colour_name c) ->
            (List.rev l, colour_name c)
        | l -> (List.rev l, None)
      in
      let ground, first =
        match ground with
        | "" | "none" | "transparent" -> (Some None, [])
        | g -> (
            match colour_name g with
            | Some c -> (Some (Some c), [])
            | None -> (
                match coloured g with
                | Some sh -> (Some None, [ sh ])
                | None -> (None, [])))
      in
      let known = ref (Option.is_some ground) in
      let text = ref "" in
      let shapes =
        List.filter_map
          (fun f ->
            if empty f then None
            else if String.equal f "shell" || String.equal f "shell_modern" then
              (* The yellow shell of the ways of St James. *)
              Some ("yellow", Shell)
            else
              match coloured f with
              | Some _ as sh -> sh
              | None ->
                  (* A shape not known is not a text: [yellow_hiker], [wheel]. *)
                  if
                    String.contains f '_'
                    || (not (empty !text))
                    || (not (text_ok f))
                    || Option.is_some (colour_name f)
                    || String.length f > 3
                       && String.for_all
                            (function 'a' .. 'z' -> true | _ -> false)
                            f
                  then known := false
                  else text := f;
                  None)
          rest
      in
      let shapes = first @ shapes in
      let white (c, _) = String.equal c "white" in
      let ground =
        match Option.join ground with
        | Some g -> g
        (* Painted on anything; white alone would not show on white. *)
        | None ->
            if
              match shapes with
              | [] -> Option.equal String.equal ink (Some "white")
              | l -> List.for_all white l
            then "gray"
            else "white"
      in
      match (shapes, !text) with
      | _ when not !known -> None
      | [], "" -> None
      | _ ->
          Some
            {
              ground = Colour ground;
              shapes;
              text = !text;
              ink = Option.value ink ~default:"black";
            })

let default_ink = function
  | Cycle_number _ -> "white"
  | Colour _ | Hiking_number -> "black"

let number ground s =
  let s = match String.split_on_char ';' s with r :: _ -> r | [] -> s in
  let s = String.trim s in
  if String.equal s "" || not (text_ok s) then None
  else Some { ground; shapes = []; text = s; ink = default_ink ground }

let to_string t =
  let ground =
    match t.ground with
    | Colour c -> c
    | Cycle_number International -> "#i"
    | Cycle_number National -> "#n"
    | Cycle_number Regional -> "#r"
    | Cycle_number Local -> "#l"
    | Hiking_number -> "#h"
  in
  String.concat ":"
    ((ground :: List.map (fun (c, s) -> c ^ "_" ^ shape_name s) t.shapes)
    @
    if String.equal t.text "" then []
    else
      ("=" ^ t.text)
      ::
      (if String.equal t.ink (default_ink t.ground) then [] else [ "~" ^ t.ink ])
    )

let of_string s =
  let tail f = String.sub f 1 (String.length f - 1) in
  match String.split_on_char ':' s with
  | [] -> None
  | g :: rest ->
      let ground =
        match g with
        | "#i" -> Some (Cycle_number International)
        | "#n" -> Some (Cycle_number National)
        | "#r" -> Some (Cycle_number Regional)
        | "#l" -> Some (Cycle_number Local)
        | "#h" -> Some Hiking_number
        | g -> Option.map (fun c -> Colour c) (colour_name g)
      in
      Option.map
        (fun ground ->
          List.fold_left
            (fun t f ->
              if String.starts_with ~prefix:"=" f then { t with text = tail f }
              else if String.starts_with ~prefix:"~" f then
                { t with ink = tail f }
              else
                match coloured f with
                | Some sh -> { t with shapes = t.shapes @ [ sh ] }
                | None -> t)
            { ground; shapes = []; text = ""; ink = default_ink ground }
            rest)
        ground

(* ---- The routes of the signs ---- *)

type route = { network : network; name : string }

let max_routes = 4
let max_name = 100

let split s =
  match String.index_opt s '\t' with
  | None -> (s, "")
  | Some i -> (String.sub s 0 i, String.sub s i (String.length s - i))

let signs s =
  List.filter_map of_string (String.split_on_char '|' (fst (split s)))

(* Without the separators, and cut to [max_name] code points. *)
let clean s =
  let s =
    String.trim
      (String.map
         (fun c -> if Char.code c < 32 || Char.equal c '|' then ' ' else c)
         s)
  in
  if utf8_length s <= max_name then s
  else begin
    let n = ref 0 and i = ref 0 in
    while !n < max_name do
      incr i;
      if Char.code s.[!i] land 0xc0 <> 0x80 then incr n
    done;
    String.trim (String.sub s 0 !i) ^ "…"
  end

(* [name] says [ref] already, whatever the spaces and signs ("GR® 5" and "GR5"), but not
   as the start or the end of another number. *)
let mentions name ref =
  let compact s =
    let b = Buffer.create 32 in
    String.iter
      (function
        | ('a' .. 'z' | '0' .. '9') as c -> Buffer.add_char b c | _ -> ())
      (String.lowercase_ascii s);
    Buffer.contents b
  in
  let digit s i =
    i >= 0
    && i < String.length s
    && match s.[i] with '0' .. '9' -> true | _ -> false
  in
  let n = compact name and r = compact ref in
  let k = String.length r in
  let rec at i =
    i + k <= String.length n
    && (String.equal (String.sub n i k) r
        && (not (digit r 0 && digit n (i - 1)))
        && not (digit r (k - 1) && digit n (i + k))
       || at (i + 1))
  in
  k > 0 && at 0

let route_name ?name ?ref ?from ?to_ () =
  let get v =
    match Option.map clean v with
    | Some s when not (String.equal s "") -> Some s
    | _ -> None
  in
  match (get name, get ref, get from, get to_) with
  | Some n, Some r, _, _ when not (mentions n r) -> clean (r ^ " · " ^ n)
  | Some n, _, _, _ -> n
  | None, Some r, _, _ -> r
  | None, None, Some a, Some b -> clean (a ^ " – " ^ b)
  | _ -> ""

let label l =
  let take n = List.filteri (fun i _ -> i < n) in
  let signs =
    List.fold_left
      (fun acc (s, _) ->
        if List.exists (String.equal s) acc then acc else s :: acc)
      [] l
    |> List.rev |> take max_signs
  in
  let same a b =
    rank a.network = rank b.network && String.equal a.name b.name
  in
  let routes s =
    List.fold_left
      (fun acc (s', r) ->
        if String.equal s s' && not (List.exists (same r) acc) then r :: acc
        else acc)
      [] l
    |> List.rev |> take max_routes
    |> List.map (fun r -> string_of_int (rank r.network) ^ r.name)
    |> String.concat "|"
  in
  String.concat "\t" (String.concat "|" signs :: List.map routes signs)

let routes note =
  let route s =
    if String.equal s "" then None
    else
      let network = of_rank (Char.code s.[0] - Char.code '0') in
      Some { network; name = String.sub s 1 (String.length s - 1) }
  in
  match String.split_on_char '\t' note with
  | [] | [ _ ] -> []
  | _ :: l ->
      List.map (fun s -> List.filter_map route (String.split_on_char '|' s)) l

(* ---- The lines of the routes ---- *)

let line_class ~cycle network =
  (if cycle then "bicycle_route" else "hiking_route")
  ^
  match network with
  | International | National -> ""
  | Regional -> "_regional"
  | Local -> "_local"

let line_classes ~cycle =
  List.map (line_class ~cycle) [ National; Regional; Local ]

let is_line ~cycle name = List.exists (String.equal name) (line_classes ~cycle)

(* ---- Label classes ---- *)

let hiking = "hiking_sign"
let hiking_major = "hiking_sign_major"
let cycling = "cycle_sign"
let cycling_major = "cycle_sign_major"

let kind name =
  if String.equal name hiking || String.equal name hiking_major then
    Some `Hiking
  else if String.equal name cycling || String.equal name cycling_major then
    Some `Cycling
  else None

(* ---- Sizes ---- *)

(* The height Text_atlas gives a shield without its margin. *)
let side (s : Map_labels.style) =
  let pad = match s.shield with Some b -> b.pad_y | None -> 0. in
  (1.1 *. s.size_px) +. (2. *. pad)

let gap s = 0.15 *. side s

let width s measure t =
  let h = side s in
  if String.equal t.text "" then h
  else Float.max h (measure t.text +. (0.45 *. h))

let total_width s measure text =
  match signs text with
  | [] -> side s
  | l ->
      List.fold_left (fun a t -> a +. width s measure t) 0. l
      +. (gap s *. float (List.length l - 1))

let index_at s measure text x =
  let rec go i left = function
    | [] | [ _ ] -> i
    | t :: l ->
        let right = left +. width s measure t in
        if x <. right +. (gap s /. 2.) then i else go (i + 1) (right +. gap s) l
  in
  go 0 (-.total_width s measure text /. 2.) (signs text)

let least_width s text = total_width s (fun _ -> 0.) text

let guess_width (s : Map_labels.style) text =
  total_width s (fun t -> 0.65 *. s.size_px *. float (utf8_length t)) text
