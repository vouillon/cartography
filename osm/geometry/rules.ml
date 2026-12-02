open Engine

type tags = (string * string) list

(* ---- Stored and significant keys ---- *)

let discarded_keys =
  [
    "created_by"; "converted_by"; "source"; "source_ref"; "time"; "attribution"; "note";
    "fixme"; "FIXME"; "todo"; "comment"; "odbl"; "history"; "import"; "import_uuid";
  ]

let discarded_prefixes =
  [
    "source:"; "note:"; "fixme:"; "FIXME:"; "odbl:"; "openGeoDB:"; "tiger:"; "gnis:"; "NHD:";
    "nhd:"; "KSJ2:"; "yh:"; "osak:"; "naptan:"; "lacounty:"; "linz:"; "LINZ:"; "geobase:";
    "canvec:";
  ]

let insignificant_keys = [ "ele"; "layer"; "area"; "type" ]

let set l =
  let h = Hashtbl.create 32 in
  List.iter (fun k -> Hashtbl.replace h k ()) l;
  Hashtbl.mem h

let is_discarded_key = set discarded_keys
let is_insignificant_key = set insignificant_keys

let discarded k =
  is_discarded_key k || List.exists (fun p -> String.starts_with ~prefix:p k) discarded_prefixes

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
          "coastline"; "cliff"; "ridge"; "arete"; "tree_row"; "earth_bank"; "valley"; "gorge";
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
          "embankment"; "pipeline"; "cutline"; "dyke"; "breakwater"; "groyne"; "goods_conveyor";
        ] );
    ("power", Any_but [ "line"; "minor_line"; "cable" ]);
    ("waterway", Only [ "riverbank"; "dock"; "boatyard"; "dam" ]);
    ("highway", Only [ "services"; "rest_area"; "platform" ]);
    ("railway", Only [ "platform"; "station"; "turntable" ]);
    ("public_transport", Only [ "platform"; "station" ]);
  ]

let area_rule =
  let h = Hashtbl.create 64 in
  List.iter (fun (k, r) -> Hashtbl.replace h k r) area_keys;
  Hashtbl.find_opt h

let makes_area (k, v) =
  v <> "no"
  &&
  match area_rule k with
  | None -> false
  | Some (Any_but l) -> not (List.mem v l)
  | Some (Only l) -> List.mem v l

let is_coastline tags = List.mem ("natural", "coastline") tags

let is_area tags =
  match List.assoc_opt "area" tags with
  | Some ("yes" | "1" | "true") -> true
  | Some ("no" | "0" | "false") -> false
  | _ -> List.exists makes_area tags

type way_kind = Line | Area | Coastline

let way_kind tags ~closed =
  if is_coastline tags then Coastline else if closed && is_area tags then Area else Line

let way_kind_name = function Line -> "line" | Area -> "area" | Coastline -> "coastline"

(* ---- Relations ---- *)

let is_area_relation_type = function "multipolygon" | "boundary" -> true | _ -> false

let sort_tags tags = List.sort_uniq compare tags

let lift ~own ~outer =
  if is_feature own then (sort_tags own, false)
  else
    match List.filter (fun t -> t <> []) outer with
    | [] -> (sort_tags own, false)
    | first :: rest ->
        let common =
          List.filter (fun t -> significant (fst t) && List.for_all (List.mem t) rest) first
        in
        if common = [] then (sort_tags own, false)
        else
          let type_ = List.filter (fun (k, _) -> k = "type") own in
          (sort_tags (type_ @ common), true)

let has_independent_tags ~way ~relation =
  List.exists (fun ((k, _) as t) -> significant k && not (List.mem t relation)) way

(* ---- As expressions ---- *)

let zip = List.combine
let kept_key key = E.func1 "kept" Type.string Type.bool (fun k -> not (discarded k)) key
let significant_key key = E.func1 "significant" Type.string Type.bool significant key

let any_significant keys =
  E.func1 "any_significant" Type.(list string) Type.bool (List.exists significant) keys

let strings = Type.(list string)

let way_kind_expr keys values closed =
  E.func "way_kind" Type.string
    [ (strings, keys); (strings, values); (Type.bool, closed) ]
    (fun keys values closed -> way_kind_name (way_kind (zip keys values) ~closed))

let has_independent_tags_expr way_keys way_values rel_keys rel_values =
  E.func "has_independent_tags" Type.bool
    [ (strings, way_keys); (strings, way_values); (strings, rel_keys); (strings, rel_values) ]
    (fun wk wv rk rv -> has_independent_tags ~way:(zip wk wv) ~relation:(zip rk rv))

let tag key keys values =
  let has = E.func1 ("has_" ^ key) strings Type.bool (List.mem key) keys in
  let value =
    E.func2 key strings strings Type.string
      (* Evaluated on every row, also where the key is absent. *)
      (fun keys values -> Option.value ~default:"" (List.assoc_opt key (zip keys values)))
      keys values
  in
  E.(if_ has ~then_:value ~else_:(null Type.string))
