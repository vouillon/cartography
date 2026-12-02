module A = Bigarray.Array1

(* ---- Row comparison across chunks ---- *)

let compare_column (Column.Any a) i b j =
  let b = Column.cast (Column.ty a) b in
  match (Column.data a, Column.data b, Column.validity a, Column.validity b) with
  | Column.Ints x, Column.Ints y, None, None ->
      Int.compare (Int64.to_int (A.unsafe_get x i)) (Int64.to_int (A.unsafe_get y j))
  | _ -> Column.compare_at a i b j

let compare_rows keys (a : Column.any array) i (b : Column.any array) j =
  let rec go = function
    | [] -> 0
    | k :: ks ->
        let c = compare_column a.(k) i b.(k) j in
        if c <> 0 then c else go ks
  in
  go keys

(* ---- Sources ---- *)

type source = {
  next : unit -> Column.any array option;  (** The next chunk, or [None] at the end. *)
  mutable cols : Column.any array;
  mutable pos : int;
  mutable len : int;
}

let source next = { next; cols = [||]; pos = 0; len = 0 }

(* Moves to the next non-empty chunk; false at the end. *)
let rec refill s =
  match s.next () with
  | None ->
      s.len <- 0;
      false
  | Some cols ->
      let n = Store.columns_length cols in
      if n = 0 then refill s
      else begin
        s.cols <- cols;
        s.pos <- 0;
        s.len <- n;
        true
      end

let alive s = s.pos < s.len

(* ---- Loser tree ----

   Sources are the leaves; each internal node keeps the loser of the match played there,
   [winner] the overall winner. An exhausted source loses every match; between equal
   rows, the lower source index wins, which makes the merge stable when sources are
   runs in input order. *)

let merge ~batch_size ~keys (types : Type.any array) (sources : source array) (emit : Batch.t -> unit)
    =
  let k = Array.length sources in
  Array.iter (fun s -> ignore (refill s : bool)) sources;
  (* [beats a b]: source [a]'s current row comes before source [b]'s. *)
  let beats a b =
    let sa = sources.(a) and sb = sources.(b) in
    match (alive sa, alive sb) with
    | false, _ -> false
    | true, false -> true
    | true, true ->
        let c = compare_rows keys sa.cols sa.pos sb.cols sb.pos in
        c < 0 || (c = 0 && a < b)
  in
  let tree = Array.make (max 1 k) (-1) in
  (* Builds the tree: plays every match bottom-up; returns the winner of a subtree. *)
  let rec build node =
    if node >= k then node - k
    else
      let l = build (2 * node) and r = build ((2 * node) + 1) in
      if beats l r then begin
        tree.(node) <- r;
        l
      end
      else begin
        tree.(node) <- l;
        r
      end
  in
  let winner = ref (if k = 0 then -1 else if k = 1 then 0 else build 1) in
  (* After the winner advanced: replays its path to the root. *)
  let replay () =
    let w = ref !winner and node = ref ((!winner + k) / 2) in
    while !node >= 1 do
      let other = tree.(!node) in
      if beats other !w then begin
        tree.(!node) <- !w;
        w := other
      end;
      node := !node / 2
    done;
    winner := !w
  in
  (* Output: runs of consecutive rows of one chunk are appended at once. *)
  let builders = ref None in
  let rows = ref 0 in
  let builder_set (cols : Column.any array) =
    match !builders with
    | Some bs -> bs
    | None ->
        let bs =
          Array.mapi
            (fun j (Type.Any ty) ->
              let dict = match cols.(j) with Column.Any c -> Column.dict c in
              Column.Builder.Any (Column.Builder.create ~capacity:batch_size ?dict ty))
            types
        in
        builders := Some bs;
        bs
  in
  let flush () =
    match !builders with
    | Some bs when !rows > 0 ->
        emit
          {
            Batch.length = !rows;
            columns = Array.map (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b)) bs;
            selection = None;
          };
        builders := None;
        rows := 0
    | _ -> ()
  in
  let append (s : source) pos len =
    let bs = builder_set s.cols in
    Array.iteri
      (fun j (Column.Builder.Any b) ->
        Column.Builder.append b (Column.cast (Column.Builder.ty b) s.cols.(j)) ~pos ~len)
      bs;
    rows := !rows + len;
    if !rows >= batch_size then flush ()
  in
  if k > 0 then
    while alive sources.(!winner) do
      let w = !winner in
      let s = sources.(w) in
      (* Rows of the winner while it keeps winning, up to the end of its chunk or of the
         output batch. *)
      let start = s.pos in
      let limit = min s.len (start + (batch_size - !rows)) in
      s.pos <- start + 1;
      if k > 1 then begin
        let continue = ref true in
        while !continue && s.pos < limit do
          replay ();
          if !winner = w then s.pos <- s.pos + 1 else continue := false
        done
      end
      else s.pos <- limit;
      append s start (s.pos - start);
      (* If another source took over, the tree is up to date (and [s] still has a row in
         its chunk). Otherwise the winner moved past its last replay: refill, replay. *)
      if !winner = w then begin
        if s.pos >= s.len then ignore (refill s : bool);
        if k > 1 then replay ()
      end
    done;
  flush ()
