type bbox = { left : int; right : int; top : int; bottom : int }

type t = {
  required_features : string list;
  optional_features : string list;
  bbox : bbox option;
  writing_program : string option;
  source : string option;
  replication_timestamp : int option;
  replication_sequence_number : int option;
  replication_base_url : string option;
}

let decode_bbox s ~pos ~len =
  let c = Wire.cursor ~pos ~len s in
  let left = ref None and right = ref None in
  let top = ref None and bottom = ref None in
  while not (Wire.at_end c) do
    let k = Wire.key c in
    let set r =
      Wire.expect k Wire.wt_varint;
      r := Some (Wire.sint c)
    in
    match Wire.field_number k with
    | 1 -> set left
    | 2 -> set right
    | 3 -> set top
    | 4 -> set bottom
    | _ -> Wire.skip c k
  done;
  match (!left, !right, !top, !bottom) with
  | Some left, Some right, Some top, Some bottom -> { left; right; top; bottom }
  | _ -> Wire.malformed "HeaderBBox: missing required field"

let decode s =
  let c = Wire.cursor s in
  let required = ref [] and optional = ref [] in
  let bbox = ref None and writing_program = ref None and source = ref None in
  let timestamp = ref None and sequence = ref None and base_url = ref None in
  let str k =
    Wire.expect k Wire.wt_length_delimited;
    Wire.string c
  in
  let int k =
    Wire.expect k Wire.wt_varint;
    Wire.varint c
  in
  while not (Wire.at_end c) do
    let k = Wire.key c in
    match Wire.field_number k with
    | 1 ->
        Wire.expect k Wire.wt_length_delimited;
        let pos = Wire.length_delimited c in
        bbox := Some (decode_bbox s ~pos ~len:(c.pos - pos))
    | 4 -> required := str k :: !required
    | 5 -> optional := str k :: !optional
    | 16 -> writing_program := Some (str k)
    | 17 -> source := Some (str k)
    | 32 -> timestamp := Some (int k)
    | 33 -> sequence := Some (int k)
    | 34 -> base_url := Some (str k)
    | _ -> Wire.skip c k
  done;
  {
    required_features = List.rev !required;
    optional_features = List.rev !optional;
    bbox = !bbox;
    writing_program = !writing_program;
    source = !source;
    replication_timestamp = !timestamp;
    replication_sequence_number = !sequence;
    replication_base_url = !base_url;
  }

let sorted_type_then_id h =
  List.exists (String.equal "Sort.Type_then_ID") h.optional_features

let supported_features = [ "OsmSchema-V0.6"; "DenseNodes"; "LocationsOnWays" ]

let unsupported_features h =
  List.filter
    (fun f -> not (List.exists (String.equal f) supported_features))
    h.required_features
