module P = Map_format.Chunk_patch
module Bp32 = Map_format.Bp32

(* The least bytes that a copy is looked for of (what is hashed), and that a copy resumed
   where the last one would be without the literals between must have: its operation is
   short, the literals took the place of as many bytes. *)
let least = 8
let least_resumed = 4
let max_tries = 64

(* A copy as long is taken without looking further. *)
let long = 512

open Bigarray

let hash s i bits =
  let h = Int64.mul (String.get_int64_le s i) 0x9E3779B97F4A7C15L in
  Int64.to_int (Int64.shift_right_logical h (64 - bits))

(* The operations and literals to make [b] from [a]. *)
let diff a b =
  let na = String.length a and nb = String.length b in
  let bits =
    let rec go k = if k < 20 && 1 lsl k < na then go (k + 1) else k in
    go 10
  in
  let head = Array1.create int32 c_layout (1 lsl bits)
  and next = Array1.create int32 c_layout (max 1 na) in
  Array1.fill head (-1l);
  Array1.fill next (-1l);
  for i = na - least downto 0 do
    let h = hash a i bits in
    Array1.unsafe_set next i (Array1.unsafe_get head h);
    Array1.unsafe_set head h (Int32.of_int i)
  done;
  let common i j =
    let most = min (na - i) (nb - j) in
    let l = ref 0 in
    while
      !l + 8 <= most
      && Int64.equal
           (String.get_int64_le a (i + !l))
           (String.get_int64_le b (j + !l))
    do
      l := !l + 8
    done;
    while
      !l < most
      && Char.equal
           (String.unsafe_get a (i + !l))
           (String.unsafe_get b (j + !l))
    do
      incr l
    done;
    !l
  in
  let ops = Buffer.create 1024 and literals = Buffer.create 1024 in
  (* [first]: the literals not written yet; [end_]: of the last copy, in [a]. *)
  let first = ref 0 and end_ = ref 0 in
  let best = ref 0 and best_at = ref 0 in
  (* The longest copy for [j], the one of the least move of equals. *)
  let search j =
    best := 0;
    let resumed = !end_ + j - !first in
    (if resumed < na then
       let l = common resumed j in
       if l >= least_resumed then begin
         best := l;
         best_at := resumed
       end);
    if !best < long && j + least <= nb then begin
      let rec go i tries =
        if i >= 0 && tries > 0 then begin
          let l = common i j in
          if
            l >= least
            && (l > !best
               || (l = !best && abs (i - !end_) < abs (!best_at - !end_)))
          then begin
            best := l;
            best_at := i
          end;
          go (Int32.to_int (Array1.unsafe_get next i)) (tries - 1)
        end
      in
      go (Int32.to_int (Array1.unsafe_get head (hash b j bits))) max_tries
    end
  in
  (* Cache the lazy-match lookahead at [j + 1]: neither [first] nor [end_]
     changes when we defer, so the next iteration reuses it directly. *)
  let cached_j = ref (-1) and cached_best = ref 0 and cached_at = ref 0 in
  let search_at pos =
    if !cached_j = pos then begin
      best := !cached_best;
      best_at := !cached_at
    end
    else begin
      search pos;
      cached_j := pos;
      cached_best := !best;
      cached_at := !best_at
    end
  in
  let j = ref 0 in
  while !j < nb do
    search_at !j;
    if !best = 0 then incr j
    else begin
      (* A longer one from the next byte is better. *)
      let l = !best and at = !best_at in
      let wait =
        l < 32
        && !j + 1 < nb
        && begin
          search_at (!j + 1);
          !best > l + 1
        end
      in
      if wait then incr j
      else begin
        Bp32.put_uleb_int ops (!j - !first);
        Buffer.add_substring literals b !first (!j - !first);
        Bp32.put_uleb_int ops (Bp32.zigzag32 (at - !end_));
        Bp32.put_uleb_int ops l;
        j := !j + l;
        first := !j;
        end_ := at + l;
        cached_j := -1
      end
    end
  done;
  Bp32.put_uleb_int ops (nb - !first);
  Buffer.add_substring literals b !first (nb - !first);
  (Buffer.contents ops, Buffer.contents literals)

(* Which references the operations copy from. *)
let used references ops =
  let lengths = Array.of_list (List.map String.length references) in
  let used = Array.map (fun _ -> false) lengths in
  let pos = ref 0 and end_ = ref 0 in
  let get () = Bp32.get_uleb_int ops ~pos in
  ignore (get () : int);
  while !pos < String.length ops do
    let start = !end_ + Bp32.unzigzag32 (get ()) in
    end_ := start + get ();
    let first = ref 0 in
    Array.iteri
      (fun k l ->
        if start < !first + l && !end_ > !first then used.(k) <- true;
        first := !first + l)
      lengths;
    ignore (get () : int)
  done;
  used

let literal_only chunk =
  let ops = Buffer.create 8 in
  Bp32.put_uleb_int ops (String.length chunk);
  (Buffer.contents ops, chunk)

let make_patch chunk (ops, literals) =
  P.to_string ~size:(String.length chunk) ~ops ~literals
    ~deflate:(Deflate.deflate_raw ~level:9)

let patch_opt ~references chunk =
  if List.is_empty references then None
  else
    let d = diff (String.concat "" references) chunk in
    let used = used references (fst d) in
    let all = List.mapi (fun k r -> (k, r)) references in
    let kept = List.filter (fun (k, _) -> used.(k)) all in
    if List.is_empty kept then None
    else if List.length kept = List.length all then
      Some (make_patch chunk d, List.map fst all)
    else
      (* Without the others: what is left may still be used less (then given for
         nothing). *)
      Some
        ( make_patch chunk (diff (String.concat "" (List.map snd kept)) chunk),
          List.map fst kept )

let patch ~references chunk =
  match patch_opt ~references chunk with
  | Some r -> r
  | None -> (make_patch chunk (literal_only chunk), [])
