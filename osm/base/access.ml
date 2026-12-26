let denied_values =
  [
    "no";
    "private";
    "agricultural";
    "forestry";
    "emergency";
    "psv";
    "military";
    "delivery";
  ]

let is_denied = function
  | "no" | "private" | "agricultural" | "forestry" | "emergency" | "psv"
  | "military" | "delivery" ->
      true
  | _ -> false

let is_allowed = function
  | "yes" | "permissive" | "designated" | "destination" | "customers"
  | "official" | "permit" ->
      true
  | _ -> false

let rec decision find = function
  | [] -> None
  | k :: rest -> (
      match find k with
      | Some v when is_denied v -> Some false
      | Some v when is_allowed v -> Some true
      | _ -> decision find rest)

let car = [ "motorcar"; "motor_vehicle"; "vehicle"; "access" ]
let bicycle = [ "bicycle"; "vehicle"; "access" ]
let foot = [ "foot"; "access" ]
