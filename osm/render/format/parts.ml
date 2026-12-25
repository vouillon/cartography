let max_name = 255

(* In the directory of the manifest, whatever a file says: these names are put in URLs. *)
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

let of_offset (parts : float array) offset =
  let n = Array.length parts in
  if n = 0 then (0, 0.)
  else
    (* Binary search for the first cut point strictly greater than [offset]. *)
    let lo = ref 0 and hi = ref n in
    while !lo < !hi do
      let mid = (!lo + !hi) lsr 1 in
      if parts.(mid) <=. offset then lo := mid + 1 else hi := mid
    done;
    let p = !lo in
    (p, if p = 0 then 0. else parts.(p - 1))

let part_end (parts : float array) ~total p =
  if p < Array.length parts then parts.(p) else total

let part_url base p =
  if p <= 0 then base
  else
    let cut =
      match (String.index_opt base '?', String.index_opt base '#') with
      | Some q, Some h -> min q h
      | Some q, None -> q
      | None, Some h -> h
      | None, None -> String.length base
    in
    let path = String.sub base 0 cut in
    let suffix = String.sub base cut (String.length base - cut) in
    let slash =
      match String.rindex_opt path '/' with Some i -> i | None -> -1
    in
    let tag = Printf.sprintf ".%03d" p in
    let path' =
      match String.rindex_opt path '.' with
      | Some dot when dot > slash + 1 ->
          String.sub path 0 dot ^ tag
          ^ String.sub path dot (String.length path - dot)
      | _ -> path ^ tag
    in
    path' ^ suffix

let check ~total (parts : float array) =
  if not (Float.is_finite total && total >=. 0.) then
    Error (Printf.sprintf "invalid total %g" total)
  else
    let n = Array.length parts in
    let rec go i prev =
      if i >= n then Ok ()
      else
        let b = parts.(i) in
        if not (Float.is_finite b && Float.is_integer b) then
          Error (Printf.sprintf "part %d: non-integer cut point %g" i b)
        else if b <=. prev then
          Error
            (Printf.sprintf "part %d: cut point %.0f not after %.0f" i b prev)
        else if b >=. total then
          Error
            (Printf.sprintf "part %d: cut point %.0f not below total %.0f" i b
               total)
        else go (i + 1) b
    in
    go 0 0.

let check_span ~total (parts : float array) ~offset ~length =
  if not (Float.is_finite total && Float.is_finite offset) then false
  else if offset <. 0. || length < 0 then false
  else if length = 0 then offset <=. total
  else
    let p, _ = of_offset parts offset in
    let stop = part_end parts ~total p in
    offset +. float length <=. stop

let plan_cuts ~max_bytes ~total spans =
  if not (Float.is_finite max_bytes && max_bytes >. 0.) then
    invalid_arg "Parts.plan_cuts: max_bytes must be positive";
  if not (Float.is_finite total && total >=. 0.) then
    invalid_arg "Parts.plan_cuts: invalid total";
  let sorted =
    List.sort
      (fun (o1, l1) (o2, l2) ->
        let c = Float.compare o1 o2 in
        if c <> 0 then c else Int.compare l1 l2)
      spans
  in
  (* Deduplicate identical spans and check non-overlap. *)
  let rec dedup acc = function
    | [] -> List.rev acc
    | [ x ] -> List.rev (x :: acc)
    | ((o1, l1) as a) :: ((o2, l2) as b) :: rest ->
        if o1 =. o2 && l1 = l2 then dedup acc (b :: rest)
        else dedup (a :: acc) (b :: rest)
  in
  let spans = dedup [] sorted in
  if total <=. max_bytes then (
    let prev_end = ref 0. in
    List.iter
      (fun (o, len) ->
        if
          (not (Float.is_finite o))
          || o <. 0. || len < 0
          || o +. float len >. total
        then invalid_arg "Parts.plan_cuts: span out of bounds";
        if o <. !prev_end then
          invalid_arg
            (Printf.sprintf "Parts.plan_cuts: overlapping span at %.0f" o);
        prev_end := o +. float len)
      spans;
    [||])
  else
    let part_start = ref 0. in
    let prev_end = ref 0. in
    let cuts = ref [] in
    List.iter
      (fun (o, len) ->
        if
          (not (Float.is_finite o))
          || o <. 0. || len < 0
          || o +. float len >. total
        then invalid_arg "Parts.plan_cuts: span out of bounds";
        if o <. !prev_end then
          invalid_arg
            (Printf.sprintf "Parts.plan_cuts: overlapping span at %.0f" o);
        if float len >. max_bytes then
          invalid_arg
            (Printf.sprintf "Parts.plan_cuts: span of %d bytes exceeds %.0f" len
               max_bytes);
        let end_ = o +. float len in
        if end_ -. !part_start >. max_bytes then begin
          let cut = if o -. !part_start <=. max_bytes then o else !prev_end in
          if cut <=. !part_start || cut -. !part_start >. max_bytes then
            invalid_arg
              (Printf.sprintf
                 "Parts.plan_cuts: cannot cut before %.0f within %.0f bytes" o
                 max_bytes);
          if end_ -. cut >. max_bytes then
            invalid_arg
              (Printf.sprintf
                 "Parts.plan_cuts: span %.0f+%d exceeds %.0f bytes after cut" o
                 len max_bytes);
          cuts := cut :: !cuts;
          part_start := cut
        end;
        prev_end := end_)
      spans;
    if total -. !part_start >. max_bytes then
      begin if !prev_end >. !part_start && total -. !prev_end <=. max_bytes then
        cuts := !prev_end :: !cuts
      else
        invalid_arg
          (Printf.sprintf "Parts.plan_cuts: trailing %.0f bytes exceed %.0f"
             (total -. !part_start) max_bytes)
      end;
    Array.of_list (List.rev !cuts)
