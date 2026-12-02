(* Minimal reader for osmium's OPL text format, test-only: just what the
   multipolygon oracle needs (node coordinates, way node lists, relation
   tags and members). Fields are separated by spaces; tag and role strings
   escape special characters as %xxxx%, which we decode only for ASCII. *)

type relation = { id : int; tags : (string * string) list; members : (char * int * string) list }

type t =
  { nodes : (int, int * int) Hashtbl.t (* id -> (lon, lat) in 1e-7 degrees *)
  ; ways : (int, int array) Hashtbl.t
  ; relations : relation list (* in file order *)
  }

(* "7.4229093" -> 74229093, exactly (no float rounding). *)
let fixed7 s =
  let neg = String.length s > 0 && s.[0] = '-' in
  let s = if neg then String.sub s 1 (String.length s - 1) else s in
  let ip, fp =
    match String.index_opt s '.' with
    | None -> (s, "")
    | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  in
  let fp = if String.length fp >= 7 then String.sub fp 0 7 else fp ^ String.make (7 - String.length fp) '0' in
  let v = (int_of_string ip * 10_000_000) + int_of_string fp in
  if neg then -v else v

let unescape s =
  if not (String.contains s '%') then s
  else begin
    let b = Buffer.create (String.length s) in
    let n = String.length s in
    let i = ref 0 in
    while !i < n do
      if s.[!i] = '%' then begin
        match String.index_from_opt s (!i + 1) '%' with
        | Some j ->
            let code = int_of_string ("0x" ^ String.sub s (!i + 1) (j - !i - 1)) in
            if code < 128 then Buffer.add_char b (Char.chr code) else Buffer.add_char b '?';
            i := j + 1
        | None ->
            Buffer.add_char b '%';
            incr i
      end
      else begin
        Buffer.add_char b s.[!i];
        incr i
      end
    done;
    Buffer.contents b
  end

let split_list s = if s = "" then [] else String.split_on_char ',' s

let parse_tags s =
  List.filter_map
    (fun kv ->
      match String.index_opt kv '=' with
      | Some i -> Some (unescape (String.sub kv 0 i), unescape (String.sub kv (i + 1) (String.length kv - i - 1)))
      | None -> None)
    (split_list s)

let field fields c =
  List.find_map
    (fun f -> if String.length f > 0 && f.[0] = c then Some (String.sub f 1 (String.length f - 1)) else None)
    fields

let read path =
  let ic = open_in path in
  let nodes = Hashtbl.create 100_000 and ways = Hashtbl.create 10_000 in
  let relations = ref [] in
  (try
     while true do
       let line = input_line ic in
       match String.split_on_char ' ' line with
       | [] -> ()
       | first :: rest when String.length first > 1 -> (
           let id = int_of_string (String.sub first 1 (String.length first - 1)) in
           match first.[0] with
           | 'n' -> (
               match (field rest 'x', field rest 'y') with
               | Some x, Some y when x <> "" && y <> "" -> Hashtbl.replace nodes id (fixed7 x, fixed7 y)
               | _ -> ())
           | 'w' ->
               let refs = match field rest 'N' with Some s -> split_list s | None -> [] in
               let refs =
                 List.map (fun r -> int_of_string (String.sub r 1 (String.length r - 1))) refs
               in
               Hashtbl.replace ways id (Array.of_list refs)
           | 'r' ->
               let tags = match field rest 'T' with Some s -> parse_tags s | None -> [] in
               let members =
                 match field rest 'M' with
                 | None -> []
                 | Some s ->
                     List.map
                       (fun m ->
                         let at = String.index m '@' in
                         ( m.[0]
                         , int_of_string (String.sub m 1 (at - 1))
                         , unescape (String.sub m (at + 1) (String.length m - at - 1)) ))
                       (split_list s)
               in
               relations := { id; tags; members } :: !relations
           | _ -> ())
       | _ -> ()
     done
   with End_of_file -> ());
  close_in ic;
  { nodes; ways; relations = List.rev !relations }
