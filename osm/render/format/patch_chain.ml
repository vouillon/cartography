let magic = "OSMCHAIN"
let version = 1
let fixed = 32
let max_steps = 1000
let max_name = 255
let max_length = 1 lsl 20
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

type step = {
  old_identity : string;
  new_identity : string;
  data : string;
  index_length : int;
  start_length : int;
}

let name ~data ~identity =
  Printf.sprintf "%s.%s.patchchain"
    (Filename.remove_extension data)
    (Patch_set.hex identity)

(* In the directory of the map, whatever a file says: these names are put in URLs. *)
let is_name s =
  let n = String.length s in
  n > 0 && n <= max_name
  && (not (Char.equal s.[0] '.'))
  && String.for_all
       (function
         | '/' | '\\' | '?' | '#' | '%' | ':' | '\000' .. '\032' | '\127' ->
             false
         | _ -> true)
       s

let is_step s =
  String.length s.old_identity = 16
  && String.length s.new_identity = 16
  && is_name s.data
  && s.start_length > Patch_set.fixed
  && s.start_length <= s.index_length
  && s.index_length <= Patch_set.max_part

let read s =
  if String.length s < fixed then fail "patch chain: %d bytes" (String.length s);
  if not (String.equal (String.sub s 0 8) magic) then
    fail "patch chain: bad magic";
  let v = String.get_int32_le s 8 in
  if not (Int32.equal v (Int32.of_int version)) then
    fail "patch chain: version %lu, not %d" v version;
  let body = String.sub s fixed (String.length s - fixed) in
  if
    String.length body > max_length
    || not
         (Int32.equal (String.get_int32_le s 12)
            (Int32.of_int (String.length body)))
  then fail "patch chain: %d bytes, of another length" (String.length s);
  if not (String.equal (String.sub s 16 16) (Digest.string body)) then
    fail "patch chain: wrong checksum";
  let pos = ref 0 in
  let get () =
    try Bp32.get_uleb_int body ~pos
    with Bp32.Format_error e -> fail "patch chain: %s" e
  in
  let bytes n =
    if n > String.length body - !pos then fail "patch chain: truncated";
    pos := !pos + n;
    String.sub body (!pos - n) n
  in
  let count = get () in
  if count > max_steps then fail "patch chain: %d steps" count;
  let steps =
    List.init count (fun _ ->
        let old_identity = bytes 16 in
        let new_identity = bytes 16 in
        let data = bytes (get ()) in
        let index_length = get () in
        let start_length = get () in
        let step =
          { old_identity; new_identity; data; index_length; start_length }
        in
        if not (is_step step) then fail "patch chain: a bad step";
        step)
  in
  if !pos <> String.length body then
    fail "patch chain: %d bytes too many" (String.length body - !pos);
  steps

let to_string steps =
  if
    List.compare_length_with steps max_steps > 0
    || not (List.for_all is_step steps)
  then invalid_arg "Patch_chain.to_string";
  let b = Buffer.create 256 in
  Bp32.put_uleb_int b (List.length steps);
  List.iter
    (fun s ->
      Buffer.add_string b s.old_identity;
      Buffer.add_string b s.new_identity;
      Bp32.put_uleb_int b (String.length s.data);
      Buffer.add_string b s.data;
      Bp32.put_uleb_int b s.index_length;
      Bp32.put_uleb_int b s.start_length)
    steps;
  let body = Buffer.contents b in
  let b = Buffer.create (fixed + String.length body) in
  Buffer.add_string b magic;
  Buffer.add_int32_le b (Int32.of_int version);
  Buffer.add_int32_le b (Int32.of_int (String.length body));
  Buffer.add_string b (Digest.string body);
  Buffer.add_string b body;
  Buffer.contents b

let add steps step =
  let others =
    List.filter
      (fun s ->
        not
          (String.equal s.old_identity step.old_identity
          && String.equal s.new_identity step.new_identity))
      steps
  in
  let extra = List.length others + 1 - max_steps in
  List.filteri (fun i _ -> i >= extra) others @ [ step ]

module String_tbl = Hashtbl.Make (String)

let path steps ~held ~newest =
  let from = String_tbl.create 16 in
  List.iter (fun s -> String_tbl.add from s.old_identity s) steps;
  let seen = String_tbl.create 16 in
  (* The versions as far from [held], each with the steps to it, the last one first. *)
  let rec go = function
    | [] -> None
    | versions -> (
        match List.find_opt (fun (v, _) -> String.equal v newest) versions with
        | Some (_, steps) -> Some (List.rev steps)
        | None ->
            go
              (List.concat_map
                 (fun (v, steps) ->
                   List.filter_map
                     (fun s ->
                       if String_tbl.mem seen s.new_identity then None
                       else begin
                         String_tbl.replace seen s.new_identity ();
                         Some (s.new_identity, s :: steps)
                       end)
                     (String_tbl.find_all from v))
                 versions))
  in
  String_tbl.replace seen held ();
  go [ (held, []) ]
