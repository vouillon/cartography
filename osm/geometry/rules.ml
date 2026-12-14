open Engine

type tags = (string * string) list

(* ---- Stored and significant keys ---- *)

let discarded_keys =
  [
    "created_by";
    "converted_by";
    "source";
    "source_ref";
    "time";
    "attribution";
    "note";
    "fixme";
    "FIXME";
    "todo";
    "comment";
    "odbl";
    "history";
    "import";
    "import_uuid";
  ]

let discarded_prefixes =
  [
    "source:";
    "note:";
    "fixme:";
    "FIXME:";
    "odbl:";
    "openGeoDB:";
    "tiger:";
    "gnis:";
    "NHD:";
    "nhd:";
    "KSJ2:";
    "yh:";
    "osak:";
    "naptan:";
    "lacounty:";
    "linz:";
    "LINZ:";
    "geobase:";
    "canvec:";
  ]

let insignificant_keys = [ "ele"; "layer"; "area"; "type" ]

module String_tbl = Hashtbl.Make (String)

let set l =
  let h = String_tbl.create 32 in
  List.iter (fun k -> String_tbl.replace h k ()) l;
  String_tbl.mem h

let is_discarded_key = set discarded_keys
let is_insignificant_key = set insignificant_keys

let discarded k =
  is_discarded_key k
  || List.exists (fun p -> String.starts_with ~prefix:p k) discarded_prefixes

let significant k = (not (discarded k)) && not (is_insignificant_key k)
let is_feature tags = List.exists (fun (k, _) -> significant k) tags

(* ---- Areas ---- *)

type values = Any_but of string list | Only of string list

let area_keys =
  let any = Any_but [] in
  [
    ("building", any);
    ("building:part", any);
    ("landuse", any);
    ("amenity", any);
    ("leisure", Any_but [ "track"; "slipway" ]);
    ( "natural",
      Any_but
        [
          "coastline";
          "cliff";
          "ridge";
          "arete";
          "tree_row";
          "earth_bank";
          "valley";
          "gorge";
          "strait";
        ] );
    ("place", any);
    ("shop", any);
    ("tourism", any);
    ("historic", any);
    ("military", any);
    ("office", any);
    ("craft", any);
    ("boundary", any);
    ("sport", any);
    ("geological", any);
    ("water", any);
    ("wetland", any);
    ("area:highway", any);
    ("golf", any);
    ("aeroway", Any_but [ "runway"; "taxiway" ]);
    ( "man_made",
      Any_but
        [
          "embankment";
          "pipeline";
          "cutline";
          "dyke";
          "breakwater";
          "groyne";
          "goods_conveyor";
        ] );
    ("power", Any_but [ "line"; "minor_line"; "cable" ]);
    ("waterway", Only [ "riverbank"; "dock"; "boatyard"; "dam" ]);
    ("highway", Only [ "services"; "rest_area"; "platform" ]);
    ("railway", Only [ "platform"; "station"; "turntable" ]);
    ("public_transport", Only [ "platform"; "station" ]);
  ]

let rec mem_str (v : string) = function
  | [] -> false
  | x :: rest -> String.equal x v || mem_str v rest

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let rec mem_tag ((k, v) : string * string) = function
  | [] -> false
  | (k', v') :: rest ->
      (String.equal k k' && String.equal v v') || mem_tag (k, v) rest

let area_rule =
  let h = String_tbl.create 64 in
  List.iter (fun (k, r) -> String_tbl.replace h k r) area_keys;
  String_tbl.find_opt h

let makes_area (k, v) =
  (not (String.equal v "no"))
  &&
  match area_rule k with
  | None -> false
  | Some (Any_but l) -> not (mem_str v l)
  | Some (Only l) -> mem_str v l

let is_coastline tags = mem_tag ("natural", "coastline") tags

let is_area tags =
  match assoc_str "area" tags with
  | Some ("yes" | "1" | "true") -> true
  | Some ("no" | "0" | "false") -> false
  | _ -> List.exists makes_area tags

type way_kind = Line | Area | Coastline

let way_kind tags ~closed =
  if is_coastline tags then Coastline
  else if closed && is_area tags then Area
  else Line

let way_kind_name = function
  | Line -> "line"
  | Area -> "area"
  | Coastline -> "coastline"

(* ---- Relations ---- *)

let is_area_relation_type = function
  | "multipolygon" | "boundary" -> true
  | _ -> false

let compare_tag (k1, v1) (k2, v2) =
  let c = String.compare k1 k2 in
  if c <> 0 then c else String.compare v1 v2

let sort_tags tags = List.sort_uniq compare_tag tags

let lift ~own ~outer =
  if is_feature own then (sort_tags own, false)
  else
    match List.filter (fun t -> not (List.is_empty t)) outer with
    | [] -> (sort_tags own, false)
    | first :: rest ->
        let common =
          List.filter
            (fun t -> significant (fst t) && List.for_all (mem_tag t) rest)
            first
        in
        if List.is_empty common then (sort_tags own, false)
        else
          let type_ = List.filter (fun (k, _) -> String.equal k "type") own in
          (sort_tags (type_ @ common), true)

let has_independent_tags ~way ~relation =
  List.exists
    (fun ((k, _) as t) -> significant k && not (mem_tag t relation))
    way

(* ---- As expressions ---- *)

let zip = List.combine

let kept_key key =
  E.func1 "kept" Type.string Type.bool (fun k -> not (discarded k)) key

let significant_key key =
  E.func1 "significant" Type.string Type.bool significant key

let any_significant keys =
  E.func1 "any_significant"
    Type.(list string)
    Type.bool (List.exists significant) keys

let strings = Type.(list string)

let way_kind_expr keys values closed =
  E.func "way_kind" Type.string
    [ (strings, keys); (strings, values); (Type.bool, closed) ]
    (fun keys values closed ->
      way_kind_name (way_kind (zip keys values) ~closed))

module Int_tbl = Hashtbl.Make (Int)

type compiled_area_rule = C_any_but of int array | C_only of int array

type compiled_way_kind_rules = {
  k_dict : Slice.String_list_codes.dict_key;
  k_size : int;
  v_dict : Slice.String_list_codes.dict_key;
  v_size : int;
  k_natural : int;
  v_coastline : int;
  k_area : int;
  v_yes : int;
  v_1 : int;
  v_true : int;
  v_no : int;
  v_0 : int;
  v_false : int;
  rules : compiled_area_rule Int_tbl.t;
}

let way_kind_cache : compiled_way_kind_rules option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let mem_int (x : int) (a : int array) =
  let n = Array.length a in
  let rec go i =
    if i = n then false
    else if Array.unsafe_get a i = x then true
    else go (i + 1)
  in
  go 0

let compile_way_kind_rules kc vc =
  let module C = Slice.String_list_codes in
  let codes_of l =
    List.filter_map
      (fun s ->
        let c = C.find_code vc s in
        if c >= 0 then Some c else None)
      l
    |> Array.of_list
  in
  let rules = Int_tbl.create 64 in
  List.iter
    (fun (k, r) ->
      let kcode = C.find_code kc k in
      if kcode >= 0 then
        let cr =
          match r with
          | Any_but l -> C_any_but (codes_of l)
          | Only l -> C_only (codes_of l)
        in
        Int_tbl.replace rules kcode cr)
    area_keys;
  {
    k_dict = C.dict_key kc;
    k_size = C.dict_size kc;
    v_dict = C.dict_key vc;
    v_size = C.dict_size vc;
    k_natural = C.find_code kc "natural";
    v_coastline = C.find_code vc "coastline";
    k_area = C.find_code kc "area";
    v_yes = C.find_code vc "yes";
    v_1 = C.find_code vc "1";
    v_true = C.find_code vc "true";
    v_no = C.find_code vc "no";
    v_0 = C.find_code vc "0";
    v_false = C.find_code vc "false";
    rules;
  }

let compile_way_kind ~keys:kc ~values:vc =
  let module C = Slice.String_list_codes in
  let r =
    match Domain.DLS.get way_kind_cache with
    | Some c
      when C.same_dict_key c.k_dict kc
           && c.k_size = C.dict_size kc
           && C.same_dict_key c.v_dict vc
           && c.v_size = C.dict_size vc ->
        c
    | _ ->
        let c = compile_way_kind_rules kc vc in
        Domain.DLS.set way_kind_cache (Some c);
        c
  in
  fun row ~closed ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let len = k1 - k0 in
    let rec has_coastline j =
      if j = len then false
      else if
        C.code kc (k0 + j) = r.k_natural && C.code vc (v0 + j) = r.v_coastline
      then true
      else has_coastline (j + 1)
    in
    if r.k_natural >= 0 && r.v_coastline >= 0 && has_coastline 0 then
      "coastline"
    else if not closed then "line"
    else
      let rec area_tag j =
        if j = len then 0
        else if C.code kc (k0 + j) = r.k_area then
          let v = C.code vc (v0 + j) in
          if v = r.v_yes || v = r.v_1 || v = r.v_true then 1
          else if v = r.v_no || v = r.v_0 || v = r.v_false then -1
          else 0
        else area_tag (j + 1)
      in
      let explicit = if r.k_area >= 0 then area_tag 0 else 0 in
      if explicit > 0 then "area"
      else if explicit < 0 then "line"
      else
        let rec any_area j =
          if j = len then false
          else
            let v = C.code vc (v0 + j) in
            if v <> r.v_no then
              match Int_tbl.find_opt r.rules (C.code kc (k0 + j)) with
              | None -> any_area (j + 1)
              | Some (C_any_but arr) ->
                  if not (mem_int v arr) then true else any_area (j + 1)
              | Some (C_only arr) ->
                  if mem_int v arr then true else any_area (j + 1)
            else any_area (j + 1)
        in
        if any_area 0 then "area" else "line"

let has_independent_tags_expr way_keys way_values rel_keys rel_values =
  E.func "has_independent_tags" Type.bool
    [
      (strings, way_keys);
      (strings, way_values);
      (strings, rel_keys);
      (strings, rel_values);
    ]
    (fun wk wv rk rv ->
      has_independent_tags ~way:(zip wk wv) ~relation:(zip rk rv))

let tag key keys values =
  let has = E.func1 ("has_" ^ key) strings Type.bool (mem_str key) keys in
  let value =
    E.func2 key strings strings Type.string
      (* Evaluated on every row, also where the key is absent. *)
      (fun keys values ->
        Option.value ~default:"" (assoc_str key (zip keys values)))
      keys values
  in
  E.(if_ has ~then_:value ~else_:(null Type.string))
