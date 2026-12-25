module A = Bigarray.Array1
module B = Engine_buffer
module Builder = Column.Builder
module Int_tbl = Hashtbl.Make (Int)

(* The state of one aggregate over the current group. Batches are compacted (no
   selection); a group is given as runs of rows, possibly across batches. *)
type accumulator = {
  prepare : Batch.t -> unit;  (** Evaluates the arguments on a new batch. *)
  add : int -> int -> unit;
      (** Rows [\[lo, hi)] of the batch are in the current group. *)
  emit : unit -> unit;  (** Appends the group's result to the output; resets. *)
  take : unit -> Column.any;  (** The output so far; starts a new one. *)
}

(* ---- The rows of a group, for user-defined aggregates ---- *)

type group_rows = {
  g_prepare : Batch.t -> unit;
  g_add : int -> int -> unit;
  g_group : unit -> Expr.group;  (** The group so far; starts a new one. *)
}

(* A group within one batch is shown as slices of the batch's columns, without copying;
   one spanning several batches is copied into new columns. *)
(* A group spanning several batches keeps them alive until it ends: their bytes are
   reserved in the budget meanwhile (forced: the group must be held whole), so that other
   operators spill earlier. *)
let group_rows ?scratch (inputs : (Expr.any * Rexpr.any) list) =
  let inputs = Array.of_list inputs in
  let n_inputs = Array.length inputs in
  let exprs = Array.map fst inputs in
  let cols = ref [||] in
  let single_cols = ref [||] and single_lo = ref 0 and single_len = ref 0 in
  let multi = ref [] in
  let cur_cols = ref [||] and cur_lo = ref 0 and cur_len = ref 0 in
  let cur_multi = ref [||] and cur_multi_ps = ref [] in
  let held = ref 0 and counted = ref false in
  let hold () =
    match scratch with
    | Some s when not !counted ->
        counted := true;
        let n = Store.columns_bytes !cols in
        Scratch.force ~site:"group state" s n;
        held := !held + n
    | _ -> ()
  in
  let release () =
    if !held > 0 then begin
      (match scratch with Some s -> Scratch.release s !held | None -> ());
      held := 0
    end
  in
  let slice k ps : Slice.any =
    let _, Rexpr.Any e = Array.unsafe_get inputs k in
    let ty = Rexpr.ty e in
    let dict_of ((cs : Column.any array), _, _) =
      let (Column.Any c) = Array.unsafe_get cs k in
      Column.dict c
    in
    let dict =
      match ps with
      | p :: rest ->
          let d = dict_of p in
          if
            List.for_all
              (fun p' ->
                match (dict_of p', d) with
                | Some a, Some b -> a == b
                | _ -> false)
              rest
          then d
          else None
      | [] -> None
    in
    let b = Builder.create ~capacity:!cur_len ?dict ty in
    List.iter
      (fun ((cs : Column.any array), lo, hi) ->
        Builder.append b
          (Column.cast ty (Array.unsafe_get cs k))
          ~pos:lo ~len:(hi - lo))
      ps;
    Slice.Any (Slice.of_column (Builder.finish b))
  in
  let empty_slices = Array.make (Array.length inputs) None in
  let get k : Slice.any =
    let len = !cur_len in
    if len = 0 then (
      match Array.unsafe_get empty_slices k with
      | Some s -> s
      | None ->
          let _, Rexpr.Any e = Array.unsafe_get inputs k in
          let s =
            Slice.Any
              (Slice.of_column (Builder.finish (Builder.create (Rexpr.ty e))))
          in
          Array.unsafe_set empty_slices k (Some s);
          s)
    else if Array.length !cur_multi = 0 then
      let (Column.Any c) = Array.unsafe_get !cur_cols k in
      Slice.Any (Slice.of_range c ~pos:!cur_lo ~len)
    else
      match Array.unsafe_get !cur_multi k with
      | Some s -> s
      | None ->
          let s = slice k !cur_multi_ps in
          Array.unsafe_set !cur_multi k (Some s);
          s
  in
  let grp : Expr.group = { Expr.length = 0; exprs; get } in
  {
    g_prepare =
      (fun b ->
        cols :=
          Array.map (fun (_, Rexpr.Any e) -> Column.Any (Eval.eval e b)) inputs;
        counted := false);
    g_add =
      (fun lo hi ->
        let len = hi - lo in
        if len > 0 then
          begin match !multi with
          | [] ->
              let sl = !single_len in
              if sl = 0 then begin
                let c = !cols in
                if !single_cols != c then single_cols := c;
                single_lo := lo;
                single_len := len
              end
              else if !single_cols == !cols && lo = !single_lo + sl then
                single_len := sl + len
              else begin
                if !single_cols != !cols then hold ();
                multi :=
                  [
                    (!cols, lo, hi); (!single_cols, !single_lo, !single_lo + sl);
                  ];
                single_len := 0
              end
          | (c, _, _) :: _ ->
              if c != !cols then hold ();
              multi := (!cols, lo, hi) :: !multi
          end);
    g_group =
      (fun () ->
        match !multi with
        | [] ->
            let len = !single_len in
            grp.length <- len;
            let sc = !single_cols in
            if !cur_cols != sc then cur_cols := sc;
            cur_lo := !single_lo;
            cur_len := len;
            if Array.length !cur_multi <> 0 then cur_multi := [||];
            if not (List.is_empty !cur_multi_ps) then cur_multi_ps := [];
            single_len := 0;
            grp
        | m ->
            let ps = List.rev m in
            multi := [];
            release ();
            let len = List.fold_left (fun n (_, lo, hi) -> n + hi - lo) 0 ps in
            grp.length <- len;
            cur_cols := [||];
            cur_len := len;
            cur_multi := Array.make n_inputs None;
            cur_multi_ps := ps;
            single_len := 0;
            grp);
  }

type 'a slice_cache = {
  mutable any : Column.any;
  mutable col : 'a Column.t option;
}

type slot_writer =
  | W_int of int * int Builder.t * int array * int slice_cache
  | W_bool of int * bool Builder.t * int array * bool slice_cache
  | W_float of int * float Builder.t * float array * float slice_cache
  | W_string of int * string Builder.t * string array * string slice_cache
  | W_int_list of
      int
      * int list Builder.t
      * int array array
      * int array
      * int array
      * int list slice_cache
      * (unit -> unit)
  | W_other of (unit -> unit)

let dummy_any = Column.Any (Column.of_bools (B.create B.uint8 0))
let make_cache () = { any = dummy_any; col = None }

let[@inline always] add_from_cached (type a) (ty : a Type.t) (bld : a Builder.t)
    (cache : a slice_cache) (slice_cols : Column.any array)
    (slice_rows : int array) (k : int) =
  let any = Array.unsafe_get slice_cols k in
  let col =
    match cache.col with
    | Some c when any == cache.any -> c
    | _ -> (
        let (Column.Any c) = any in
        match Type.equal (Column.ty c) ty with
        | Some Equal ->
            cache.any <- any;
            cache.col <- Some c;
            c
        | None -> assert false)
  in
  Builder.add_from bld col (Array.unsafe_get slice_rows k)

let make_fast_writer (type a) (r : Expr.record_out) (k : int)
    (bld : a Builder.t) : slot_writer =
  match Builder.ty bld with
  | Type.Int -> W_int (k, bld, r.int_vals, make_cache ())
  | Type.Bool -> W_bool (k, bld, r.int_vals, make_cache ())
  | Type.Float -> W_float (k, bld, r.float_vals, make_cache ())
  | Type.String -> W_string (k, bld, r.str_vals, make_cache ())
  | Type.List Type.Int ->
      W_int_list
        ( k,
          bld,
          r.arr_vals,
          r.arr_pos,
          r.arr_len,
          make_cache (),
          Expr.make_slot_writer ~clear_tag:false r k bld )
  | _ -> W_other (Expr.make_slot_writer ~clear_tag:false r k bld)

let emit_slot (tags : int array) (slice_cols : Column.any array)
    (slice_rows : int array) = function
  | W_int (k, bld, vals, cache) ->
      let t = Array.unsafe_get tags k in
      if t = 1 then Builder.add_int bld (Array.unsafe_get vals k)
      else if t = 0 then Builder.add_null bld
      else if t = 6 then
        add_from_cached Type.Int bld cache slice_cols slice_rows k
      else assert false
  | W_bool (k, bld, vals, cache) ->
      let t = Array.unsafe_get tags k in
      if t = 3 then Builder.add_bool bld (Array.unsafe_get vals k <> 0)
      else if t = 0 then Builder.add_null bld
      else if t = 6 then
        add_from_cached Type.Bool bld cache slice_cols slice_rows k
      else assert false
  | W_int_list (k, bld, arrs, poss, lens, cache, fallback) ->
      let t = Array.unsafe_get tags k in
      if t = 5 then
        Builder.add_int_subarray bld (Array.unsafe_get arrs k)
          ~pos:(Array.unsafe_get poss k) ~len:(Array.unsafe_get lens k)
      else if t = 6 then
        add_from_cached (Type.List Type.Int) bld cache slice_cols slice_rows k
      else if t = 0 then Builder.add_null bld
      else fallback ()
  | W_float (k, bld, vals, cache) ->
      let t = Array.unsafe_get tags k in
      if t = 2 then Builder.add_float bld (Array.unsafe_get vals k)
      else if t = 0 then Builder.add_null bld
      else if t = 6 then
        add_from_cached Type.Float bld cache slice_cols slice_rows k
      else assert false
  | W_string (k, bld, vals, cache) ->
      let t = Array.unsafe_get tags k in
      if t = 4 then Builder.add_string bld (Array.unsafe_get vals k)
      else if t = 0 then Builder.add_null bld
      else if t = 6 then
        add_from_cached Type.String bld cache slice_cols slice_rows k
      else assert false
  | W_other fallback -> fallback ()

(* A multi-output aggregate, shared by its fields within one group_by. *)
type record_state = {
  rows : group_rows;
  mutable owner : int option;  (** The field that computes the record. *)
  mutable out : Expr.record_out option;  (** Of the last group. *)
}

(* ---- Built-in aggregates ---- *)

(* Growable int64 buffer with cached capacity to avoid Bigarray dim loads per group. *)
type offsets = { mutable buf : B.int64s; mutable cap : int; mutable len : int }

let[@inline never] grow_offsets o =
  let cap' = max 16 (2 * o.cap) in
  let buf = B.create B.int64 cap' in
  if o.len > 0 then B.unsafe_blit_i64 o.buf 0 buf 0 o.len;
  o.buf <- buf;
  o.cap <- cap'

let[@inline always] push_offset o v =
  let len = o.len in
  if len = o.cap then grow_offsets o;
  A.unsafe_set o.buf len (Int64.of_int v);
  o.len <- len + 1

let accumulator (type a) ?scratch ~est_groups records (agg : a Rexpr.agg) =
  let ty = Rexpr.agg_ty agg in
  (* The output builder shares the dictionary of the argument (known once a batch is
     seen), so that strings pass through as codes. *)
  let dict = ref None in
  let out = ref None in
  let builder () =
    match !out with
    | Some b -> b
    | None ->
        let b = Builder.create ~capacity:!est_groups ?dict:!dict ty in
        out := Some b;
        b
  in
  let take () =
    let c = Builder.finish (builder ()) in
    out := None;
    Column.Any c
  in
  (* The argument evaluated on the current batch. *)
  let arg e =
    let col = ref None in
    ( (fun b ->
        let c = Eval.eval e b in
        if Option.is_none !dict then dict := Column.dict c;
        col := Some c),
      fun () -> Option.get !col )
  in
  let make prepare add emit = { prepare; add; emit; take } in
  (* Sum-like folds over int columns, skipping nulls; null when no value. *)
  let int_fold e f (result : int option -> unit) =
    let prepare, col = arg e in
    let acc = ref 0 and seen = ref false in
    make prepare
      (fun lo hi ->
        let c = col () in
        match (Column.data c, Column.validity c) with
        | Column.Ints x, None ->
            if hi > lo then seen := true;
            let s = ref !acc in
            for i = lo to hi - 1 do
              s := f !s (Int64.to_int (A.unsafe_get x i))
            done;
            acc := !s
        | Column.Ints x, Some v ->
            for i = lo to hi - 1 do
              if A.unsafe_get v i <> 0 then begin
                seen := true;
                acc := f !acc (Int64.to_int (A.unsafe_get x i))
              end
            done
        | Column.Ints32 x, None ->
            if hi > lo then seen := true;
            let s = ref !acc in
            for i = lo to hi - 1 do
              s := f !s (Int32.to_int (A.unsafe_get x i))
            done;
            acc := !s
        | Column.Ints32 x, Some v ->
            for i = lo to hi - 1 do
              if A.unsafe_get v i <> 0 then begin
                seen := true;
                acc := f !acc (Int32.to_int (A.unsafe_get x i))
              end
            done)
      (fun () ->
        result (if !seen then Some !acc else None);
        acc := 0;
        seen := false)
  in
  let result_int (b : int Builder.t) = function
    | Some v -> Builder.add_int b v
    | None -> Builder.add_null b
  in
  (* Keeps a reference to the chosen row, copied to the output at the end of the
     group. *)
  let chosen e choose =
    let prepare, col = arg e in
    let row = ref None in
    make prepare
      (fun lo hi -> if hi > lo then row := choose !row (col ()) lo hi)
      (fun () ->
        (match !row with
        | Some (c, i) -> Builder.add_from (builder ()) c i
        | None -> Builder.add_null (builder ()));
        row := None)
  in
  let extremum e better =
    chosen e (fun row c lo hi ->
        let cmp = Column.comparator c c in
        let best = ref (-1) in
        for i = lo to hi - 1 do
          if (not (Column.is_null c i)) && (!best < 0 || better (cmp i !best))
          then best := i
        done;
        if !best < 0 then row
        else
          match row with
          | Some (c', i') when not (better (Column.compare_at c !best c' i')) ->
              row
          | _ -> Some (c, !best))
  in
  let bool_extremum (e : bool Rexpr.t) ~is_max (bld : unit -> bool Builder.t) =
    let cur_x = ref (B.create B.uint8 0) and cur_v = ref None in
    let seen = ref false and best = ref (not is_max) in
    make
      (fun b ->
        let c = Eval.eval e b in
        let (Column.Bools x) = Column.data c in
        cur_x := x;
        cur_v := Column.validity c)
      (fun lo hi ->
        if hi > lo && not (!seen && Bool.equal !best is_max) then
          let x = !cur_x in
          match !cur_v with
          | None ->
              seen := true;
              if is_max then begin
                let i = ref lo in
                while !i < hi && A.unsafe_get x !i = 0 do
                  incr i
                done;
                if !i < hi then best := true
              end
              else begin
                let i = ref lo in
                while !i < hi && A.unsafe_get x !i <> 0 do
                  incr i
                done;
                if !i < hi then best := false
              end
          | Some v ->
              for i = lo to hi - 1 do
                if A.unsafe_get v i <> 0 then begin
                  let b = A.unsafe_get x i <> 0 in
                  if not !seen then begin
                    seen := true;
                    best := b
                  end
                  else if Bool.equal b is_max then best := is_max
                end
              done)
      (fun () ->
        if !seen then Builder.add_bool (bld ()) !best
        else Builder.add_null (bld ());
        seen := false;
        best := not is_max)
  in
  let int_extremum (e : int Rexpr.t) ~is_max (bld : unit -> int Builder.t) =
    let cur_i64 = ref (B.create B.int64 0)
    and cur_i32 = ref (B.create B.int32 0) in
    let cur_is32 = ref false and cur_v = ref None in
    let seen = ref false and best = ref 0 in
    make
      (fun b ->
        let c = Eval.eval e b in
        (match Column.data c with
        | Column.Ints x ->
            cur_i64 := x;
            cur_is32 := false
        | Column.Ints32 x ->
            cur_i32 := x;
            cur_is32 := true);
        cur_v := Column.validity c)
      (fun lo hi ->
        if hi > lo then
          match (!cur_is32, !cur_v) with
          | false, None ->
              let x = !cur_i64 in
              let acc =
                ref (if !seen then !best else Int64.to_int (A.unsafe_get x lo))
              in
              let start = if !seen then lo else lo + 1 in
              seen := true;
              if is_max then
                for i = start to hi - 1 do
                  let v = Int64.to_int (A.unsafe_get x i) in
                  if v > !acc then acc := v
                done
              else
                for i = start to hi - 1 do
                  let v = Int64.to_int (A.unsafe_get x i) in
                  if v < !acc then acc := v
                done;
              best := !acc
          | true, None ->
              let x = !cur_i32 in
              let acc =
                ref (if !seen then !best else Int32.to_int (A.unsafe_get x lo))
              in
              let start = if !seen then lo else lo + 1 in
              seen := true;
              if is_max then
                for i = start to hi - 1 do
                  let v = Int32.to_int (A.unsafe_get x i) in
                  if v > !acc then acc := v
                done
              else
                for i = start to hi - 1 do
                  let v = Int32.to_int (A.unsafe_get x i) in
                  if v < !acc then acc := v
                done;
              best := !acc
          | false, Some vbuf ->
              let x = !cur_i64 in
              for i = lo to hi - 1 do
                if A.unsafe_get vbuf i <> 0 then begin
                  let v = Int64.to_int (A.unsafe_get x i) in
                  if (not !seen) || if is_max then v > !best else v < !best then begin
                    seen := true;
                    best := v
                  end
                end
              done
          | true, Some vbuf ->
              let x = !cur_i32 in
              for i = lo to hi - 1 do
                if A.unsafe_get vbuf i <> 0 then begin
                  let v = Int32.to_int (A.unsafe_get x i) in
                  if (not !seen) || if is_max then v > !best else v < !best then begin
                    seen := true;
                    best := v
                  end
                end
              done)
      (fun () ->
        if !seen then Builder.add_int (bld ()) !best
        else Builder.add_null (bld ());
        seen := false)
  in
  let int_first_last (e : int Rexpr.t) ~is_last (bld : unit -> int Builder.t) =
    let cur_i64 = ref (B.create B.int64 0)
    and cur_i32 = ref (B.create B.int32 0) in
    let cur_is32 = ref false and cur_v = ref None in
    (* 0 = unset, 1 = null, 2 = int *)
    let state = ref 0 and chosen_v = ref 0 in
    make
      (fun b ->
        let c = Eval.eval e b in
        (match Column.data c with
        | Column.Ints x ->
            cur_i64 := x;
            cur_is32 := false
        | Column.Ints32 x ->
            cur_i32 := x;
            cur_is32 := true);
        cur_v := Column.validity c)
      (fun lo hi ->
        if hi > lo && (is_last || !state = 0) then begin
          let idx = if is_last then hi - 1 else lo in
          match !cur_v with
          | Some vbuf when A.unsafe_get vbuf idx = 0 -> state := 1
          | _ ->
              chosen_v :=
                if !cur_is32 then Int32.to_int (A.unsafe_get !cur_i32 idx)
                else Int64.to_int (A.unsafe_get !cur_i64 idx);
              state := 2
        end)
      (fun () ->
        if !state = 2 then Builder.add_int (bld ()) !chosen_v
        else Builder.add_null (bld ());
        state := 0)
  in
  match agg with
  | Rexpr.Count ->
      let n = ref 0 in
      make ignore
        (fun lo hi -> n := !n + hi - lo)
        (fun () ->
          Builder.add_int (builder ()) !n;
          n := 0)
  | Rexpr.Sum e -> int_fold e ( + ) (fun r -> result_int (builder ()) r)
  | Rexpr.Xor e -> int_fold e ( lxor ) (fun r -> result_int (builder ()) r)
  | Rexpr.Sum_float e ->
      let prepare, col = arg e in
      let acc = ref 0. and seen = ref false in
      make prepare
        (fun lo hi ->
          let c = col () in
          match Column.data c with
          | Column.Floats x ->
              for i = lo to hi - 1 do
                if not (Column.is_null c i) then begin
                  seen := true;
                  acc := !acc +. A.unsafe_get x i
                end
              done)
        (fun () ->
          if !seen then Builder.add (builder ()) !acc
          else Builder.add_null (builder ());
          acc := 0.;
          seen := false)
  | Rexpr.Min e -> (
      match ty with
      | Type.Bool -> bool_extremum e ~is_max:false builder
      | Type.Int -> int_extremum e ~is_max:false builder
      | _ -> extremum e (fun c -> c < 0))
  | Rexpr.Max e -> (
      match ty with
      | Type.Bool -> bool_extremum e ~is_max:true builder
      | Type.Int -> int_extremum e ~is_max:true builder
      | _ -> extremum e (fun c -> c > 0))
  | Rexpr.First e -> (
      match ty with
      | Type.Int -> int_first_last e ~is_last:false builder
      | _ ->
          let cur = ref None in
          let chosen_col = ref None and chosen_idx = ref (-1) in
          {
            prepare =
              (fun b ->
                let c = Eval.eval e b in
                if Option.is_none !dict then dict := Column.dict c;
                cur := Some c);
            add =
              (fun lo hi ->
                if hi > lo && !chosen_idx < 0 then begin
                  let c = !cur in
                  if !chosen_col != c then chosen_col := c;
                  chosen_idx := lo
                end);
            emit =
              (fun () ->
                let i = !chosen_idx in
                if i >= 0 then begin
                  (match !chosen_col with
                  | Some c -> Builder.add_from (builder ()) c i
                  | None -> Builder.add_null (builder ()));
                  chosen_idx := -1
                end
                else Builder.add_null (builder ()));
            take =
              (fun () ->
                if !chosen_idx < 0 then chosen_col := None;
                take ());
          })
  | Rexpr.Last e -> (
      match ty with
      | Type.Int -> int_first_last e ~is_last:true builder
      | _ ->
          let cur = ref None in
          let chosen_col = ref None and chosen_idx = ref (-1) in
          {
            prepare =
              (fun b ->
                let c = Eval.eval e b in
                if Option.is_none !dict then dict := Column.dict c;
                cur := Some c);
            add =
              (fun lo hi ->
                if hi > lo then begin
                  let c = !cur in
                  if !chosen_col != c then chosen_col := c;
                  chosen_idx := hi - 1
                end);
            emit =
              (fun () ->
                let i = !chosen_idx in
                if i >= 0 then begin
                  (match !chosen_col with
                  | Some c -> Builder.add_from (builder ()) c i
                  | None -> Builder.add_null (builder ()));
                  chosen_idx := -1
                end
                else Builder.add_null (builder ()));
            take =
              (fun () ->
                if !chosen_idx < 0 then chosen_col := None;
                take ());
          })
  | Rexpr.List e ->
      (* Elements are coalesced across consecutive non-null group runs within a batch and
         copied in one [Builder.append] call at batch/flush boundaries instead of once per
         group. Sizes are estimated from the previous output batch to avoid doubling
         Bigarray churn. *)
      let (Type.List elt) = ty in
      let cur_col = ref None and cur_val = ref None in
      let seg_lo = ref 0 and seg_hi = ref 0 and elem_count = ref 0 in
      let elems = ref None and offsets = ref None in
      let est_elems = ref 64 and est_offs = ref 64 in
      let elements () =
        match !elems with
        | Some b -> b
        | None ->
            let b = Builder.create ~capacity:!est_elems ?dict:!dict elt in
            elems := Some b;
            b
      in
      let offs () =
        match !offsets with
        | Some o -> o
        | None ->
            let cap = max 16 !est_offs in
            let o = { buf = B.create B.int64 cap; cap; len = 0 } in
            push_offset o 0;
            offsets := Some o;
            o
      in
      let flush_seg () =
        let lo = !seg_lo and hi = !seg_hi in
        if hi > lo then begin
          (match !cur_col with
          | Some c -> Builder.append (elements ()) c ~pos:lo ~len:(hi - lo)
          | None -> ());
          seg_lo := hi
        end
      in
      let prepare b =
        flush_seg ();
        let c = Eval.eval e b in
        if Option.is_none !dict then dict := Column.dict c;
        cur_col := Some c;
        cur_val := Column.validity c;
        seg_lo := 0;
        seg_hi := 0;
        if b.length > !est_elems then est_elems := min (1 lsl 22) b.length;
        let eg = !est_groups + 1 in
        if eg > !est_offs then est_offs := min (1 lsl 20) eg
      in
      {
        prepare;
        add =
          (fun lo hi ->
            if hi > lo then
              match !cur_val with
              | None ->
                  if !seg_hi = lo then seg_hi := hi
                  else begin
                    flush_seg ();
                    seg_lo := lo;
                    seg_hi := hi
                  end;
                  elem_count := !elem_count + (hi - lo)
              | Some v ->
                  flush_seg ();
                  let c = Option.get !cur_col and b = elements () in
                  let added = ref 0 in
                  (match Column.data c with
                  | Column.Ints x ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get v i <> 0 then begin
                          Builder.add_int b (Int64.to_int (A.unsafe_get x i));
                          incr added
                        end
                      done
                  | Column.Ints32 x ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get v i <> 0 then begin
                          Builder.add_int b (Int32.to_int (A.unsafe_get x i));
                          incr added
                        end
                      done
                  | _ ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get v i <> 0 then begin
                          Builder.add_from b c i;
                          incr added
                        end
                      done);
                  elem_count := !elem_count + !added);
        emit = (fun () -> push_offset (offs ()) !elem_count);
        take =
          (fun () ->
            flush_seg ();
            let o = offs () and eb = elements () in
            let elen = Builder.length eb in
            est_elems := max 64 (min (1 lsl 22) (elen + (elen / 8)));
            est_offs := max 64 (min (1 lsl 20) o.len);
            let values = Builder.finish eb in
            elems := None;
            offsets := None;
            elem_count := 0;
            Column.Any
              (Column.of_offsets (B.sub o.buf ~pos:0 ~len:o.len) values));
      }
  | Rexpr.Udf { name; inputs; f; _ } ->
      let rows = group_rows ?scratch inputs in
      make rows.g_prepare rows.g_add (fun () ->
          let out = builder () in
          let before = Builder.length out in
          f (rows.g_group ()) out;
          let added = Builder.length out - before in
          if added <> 1 then
            Error.fail
              "Agg.udf %s: the function must add exactly one value per group, \
               it added %d"
              name added)
  | Rexpr.Field { record; index; _ } ->
      (* The record is computed by the first of its fields (see [group_by]); every field
         copies its own output via a cached typed slot writer. *)
      let shared = Option.get (Int_tbl.find_opt records record.uid) in
      let owner = Option.is_none shared.owner in
      if owner then begin
        shared.owner <- Some index;
        shared.out <- Some (Expr.record_out record.udf)
      end;
      let r_out = Option.get shared.out in
      let tags = r_out.tags
      and slice_cols = r_out.slice_cols
      and slice_rows = r_out.slice_rows in
      let writer = ref None in
      let get_writer () =
        match !writer with
        | Some w -> w
        | None ->
            let w = make_fast_writer r_out index (builder ()) in
            writer := Some w;
            w
      in
      {
        prepare = (if owner then shared.rows.g_prepare else ignore);
        add = (if owner then shared.rows.g_add else fun _ _ -> ());
        emit =
          (fun () ->
            if owner then begin
              Expr.reset_record_out r_out;
              record.udf.r_f (shared.rows.g_group ()) r_out
            end;
            emit_slot tags slice_cols slice_rows (get_writer ()));
        take =
          (fun () ->
            writer := None;
            if owner then Expr.clear_record_out_refs r_out;
            take ());
      }

(* ---- The operator ---- *)

type key_copier =
  | K_i64 of int Builder.t * B.int64s
  | K_i32 of int Builder.t * B.int32s
  | K_generic of (int -> unit)

let make_key_copier (Builder.Any bld) (col : Column.any) : key_copier =
  let c = Column.cast (Builder.ty bld) col in
  match (Builder.ty bld, Column.validity c) with
  | Type.Int, None -> (
      match Column.data c with
      | Column.Ints x -> K_i64 (bld, x)
      | Column.Ints32 x -> K_i32 (bld, x))
  | _ -> K_generic (fun i -> Builder.add_from bld c i)

let empty_batch : Batch.t =
  { Batch.length = 0; columns = [||]; selection = None }

let group_by ?scratch ?prime ~batch_size (schema : Schema.t) keys aggs
    (sink : Sink.t) =
  let records = Int_tbl.create 4 in
  Array.iter
    (fun (Rexpr.Any_agg a) ->
      match a with
      | Rexpr.Field { record; _ } when not (Int_tbl.mem records record.uid) ->
          Int_tbl.add records record.uid
            {
              rows = group_rows ?scratch record.inputs;
              owner = None;
              out = None;
            }
      | _ -> ())
    aggs;
  let est_groups = ref (min batch_size 64) in
  (* In order: the first field of a record computes it before the others copy it. *)
  let accs =
    Array.map
      (fun (Rexpr.Any_agg a) -> accumulator ?scratch ~est_groups records a)
      aggs
  in
  let naggs = Array.length accs in
  let keys_arr = Array.of_list keys in
  let nkeys = Array.length keys_arr in
  let key_types = Array.map (fun k -> schema.(k).Schema.ty) keys_arr in
  (* Key builders share the dictionaries of the input's key columns. *)
  let key_dicts = Array.make nkeys None in
  let key_builders = ref None in
  let builders () =
    match !key_builders with
    | Some bs -> bs
    | None ->
        let cap = !est_groups in
        let bs =
          Array.init nkeys (fun k ->
              let (Type.Any ty) = Array.unsafe_get key_types k in
              Builder.Any
                (Builder.create ~capacity:cap
                   ?dict:(Array.unsafe_get key_dicts k)
                   ty))
        in
        key_builders := Some bs;
        bs
  in
  (* Cached per-(batch, builders) key copiers so [close_group] avoids per-group casts. *)
  let copier_batch = ref empty_batch in
  let copier_bs = ref [||] in
  let copiers = ref [||] in
  (* The first row of the current group, and the last row seen. *)
  let has_current = ref false
  and cur_batch = ref empty_batch
  and cur_row = ref 0 in
  let has_last = ref false
  and last_batch = ref empty_batch
  and last_row = ref 0 in
  let groups = ref 0 in
  let flush () =
    if !groups > 0 then begin
      est_groups := max 64 (min batch_size !groups);
      let columns =
        Array.append
          (Array.map
             (fun (Builder.Any b) -> Column.Any (Builder.finish b))
             (builders ()))
          (Array.map (fun a -> a.take ()) accs)
      in
      sink.push { length = !groups; columns; selection = None };
      key_builders := None;
      copier_bs := [||];
      groups := 0
    end
  in
  let close_group () =
    if !has_current && nkeys > 0 then begin
      let b = !cur_batch and i = !cur_row in
      let bs = builders () in
      let cps =
        if !copier_batch == b && !copier_bs == bs then !copiers
        else begin
          let c =
            Array.init nkeys (fun k ->
                make_key_copier (Array.unsafe_get bs k)
                  (Array.unsafe_get b.columns (Array.unsafe_get keys_arr k)))
          in
          copier_batch := b;
          copier_bs := bs;
          copiers := c;
          c
        end
      in
      for k = 0 to nkeys - 1 do
        match Array.unsafe_get cps k with
        | K_i64 (bld, x) ->
            Builder.add_int bld (Int64.to_int (A.unsafe_get x i))
        | K_i32 (bld, x) ->
            Builder.add_int bld (Int32.to_int (A.unsafe_get x i))
        | K_generic f -> f i
      done
    end;
    for j = 0 to naggs - 1 do
      (Array.unsafe_get accs j).emit ()
    done;
    incr groups;
    if !groups >= batch_size then flush ()
  in
  let dicts_set = ref false in
  let set_dicts (b : Batch.t) =
    dicts_set := true;
    for k = 0 to nkeys - 1 do
      let (Column.Any c) = b.columns.(Array.unsafe_get keys_arr k) in
      Array.unsafe_set key_dicts k (Column.dict c)
    done
  in
  (* Dictionaries taken from [prime] as if it had been the first batch. *)
  Option.iter
    (fun (b : Batch.t) ->
      let b = Keys.compact b in
      if b.length > 0 then begin
        set_dicts b;
        for j = 0 to naggs - 1 do
          (Array.unsafe_get accs j).prepare b
        done
      end)
    prime;
  (* Reusable run-starts buffer so [group_by] avoids a per-batch major-heap array. *)
  let starts_buf = ref [||] in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      if not !dicts_set then set_dicts b;
      let starts =
        if Array.length !starts_buf < n then begin
          let a = Array.make n 0 in
          starts_buf := a;
          a
        end
        else !starts_buf
      in
      let runs = Keys.run_starts_into b.columns keys n starts in
      if runs > !est_groups then est_groups := min batch_size runs;
      for j = 0 to naggs - 1 do
        (Array.unsafe_get accs j).prepare b
      done;
      let continues =
        !has_last
        && Keys.equal_on !last_batch.columns b.columns keys !last_row 0
      in
      for r = 0 to runs - 1 do
        let lo = Array.unsafe_get starts r
        and hi = if r + 1 < runs then Array.unsafe_get starts (r + 1) else n in
        if not (r = 0 && continues) then begin
          if !has_current then close_group ();
          has_current := true;
          if !cur_batch != b then cur_batch := b;
          cur_row := lo
        end;
        for j = 0 to naggs - 1 do
          (Array.unsafe_get accs j).add lo hi
        done
      done;
      has_last := true;
      last_batch := b;
      last_row := n - 1
    end
  in
  let finish () =
    (* Without keys, there is exactly one group, even for an empty input. *)
    if !has_current || nkeys = 0 then close_group ();
    flush ();
    cur_batch := empty_batch;
    last_batch := empty_batch;
    copier_batch := empty_batch;
    copiers := [||];
    sink.finish ()
  in
  { Sink.push; finish }

(* ---- Hash aggregation fast path with bounded-memory spill-to-sort fallback ---- *)

type hash_agg_kind =
  | HCount
  | HSum of int Rexpr.t
  | HXor of int Rexpr.t
  | HMin of int Rexpr.t
  | HMax of int Rexpr.t

let classify_agg (Rexpr.Any_agg a) =
  match a with
  | Rexpr.Count -> Some HCount
  | Rexpr.Sum e -> Some (HSum e)
  | Rexpr.Xor e -> Some (HXor e)
  | Rexpr.Min e -> (
      match Type.equal (Rexpr.ty e) Type.Int with
      | Some Equal -> Some (HMin e)
      | None -> None)
  | Rexpr.Max e -> (
      match Type.equal (Rexpr.ty e) Type.Int with
      | Some Equal -> Some (HMax e)
      | None -> None)
  | _ -> None

let can_hash_agg (schema : Schema.t) keys sort_keys aggs =
  match (keys, sort_keys) with
  | [ k ], [ sk ] when k = sk -> (
      match schema.(k).Schema.ty with
      | Type.Any Type.Int | Type.Any Type.String ->
          Array.for_all (fun a -> Option.is_some (classify_agg a)) aggs
      | _ -> false)
  | _ -> false

type hash_agg_state = {
  kind : hash_agg_kind;
  mutable vals : int array;
  mutable has : bytes;
}

let grow_int_array a cap =
  let a' = Array.make cap 0 in
  Array.blit a 0 a' 0 (Array.length a);
  a'

let grow_bytes b cap =
  let b' = Bytes.make cap '\000' in
  Bytes.blit b 0 b' 0 (Bytes.length b);
  b'

let hash_int x =
  let h = x lxor (x lsr 30) * 0xbf58476d1ce4e5b land max_int in
  h lxor (h lsr 27)

let hash_partial_spec (schema : Schema.t) keys aggs =
  let key_col = List.hd keys in
  let kinds = Array.map (fun a -> Option.get (classify_agg a)) aggs in
  let naggs = Array.length kinds in
  let partial_schema =
    Array.init (1 + naggs) (fun i ->
        if i = 0 then schema.(key_col)
        else
          {
            Schema.id = Schema.fresh_id ();
            name = Printf.sprintf "_p%d" i;
            ty = Type.Any Type.Int;
            origin = None;
            alias = None;
          })
  in
  let final_aggs =
    Array.mapi
      (fun j k ->
        let inp = Rexpr.Input (Type.Int, 1 + j) in
        match k with
        | HCount | HSum _ -> Rexpr.Any_agg (Rexpr.Sum inp)
        | HXor _ -> Rexpr.Any_agg (Rexpr.Xor inp)
        | HMin _ -> Rexpr.Any_agg (Rexpr.Min inp)
        | HMax _ -> Rexpr.Any_agg (Rexpr.Max inp))
      kinds
  in
  (partial_schema, final_aggs)

let hash_group_by_impl ?scratch ?max_groups:max_groups_opt ?on_overflow
    ~partial_only ~batch_size (schema : Schema.t) keys aggs (sink : Sink.t) =
  let key_col = List.hd keys in
  let key_ty = schema.(key_col).Schema.ty in
  let is_string_key =
    match key_ty with Type.Any Type.String -> true | _ -> false
  in
  let kinds = Array.map (fun a -> Option.get (classify_agg a)) aggs in
  let naggs = Array.length kinds in
  let max_groups =
    match max_groups_opt with
    | Some mg -> mg
    | None ->
        if partial_only then
          if Budget.available () < 4 * 1024 * 1024 then 2048 else 16_384
        else if Budget.available () < 4 * 1024 * 1024 then 4096
        else 65_536
  in
  let init_cap = 256 in
  let cap = ref init_cap in
  let g_keys = ref (Array.make init_cap 0) in
  let states =
    Array.map
      (fun kind ->
        {
          kind;
          vals = Array.make init_cap 0;
          has =
            (match kind with
            | HCount -> Bytes.empty
            | _ -> Bytes.make init_cap '\000');
        })
      kinds
  in
  let ngroups = ref 0 in
  let null_gid = ref (-1) in
  let ht_size = ref 512 in
  let ht_keys = ref (Array.make 512 0) in
  let ht_gids = ref (Array.make 512 (-1)) in
  let base_dict : Dict.t option ref = ref None in
  let rows_seen = ref 0 in
  let bypass = ref false in
  let fallback : Sink.t option ref = ref None in
  let ensure_group_cap needed =
    if needed > !cap then begin
      let cap' = max needed (!cap * 2) in
      g_keys := grow_int_array !g_keys cap';
      for j = 0 to naggs - 1 do
        let st = Array.unsafe_get states j in
        st.vals <- grow_int_array st.vals cap';
        match st.kind with
        | HCount -> ()
        | _ -> st.has <- grow_bytes st.has cap'
      done;
      cap := cap'
    end
  in
  let rehash () =
    let old_k = !ht_keys and old_g = !ht_gids in
    let new_sz = !ht_size * 2 in
    let new_k = Array.make new_sz 0 and new_g = Array.make new_sz (-1) in
    let mask = new_sz - 1 in
    for i = 0 to Array.length old_g - 1 do
      let g = Array.unsafe_get old_g i in
      if g >= 0 then begin
        let k = Array.unsafe_get old_k i in
        let slot = ref (hash_int k land mask) in
        while Array.unsafe_get new_g !slot >= 0 do
          slot := (!slot + 1) land mask
        done;
        Array.unsafe_set new_k !slot k;
        Array.unsafe_set new_g !slot g
      end
    done;
    ht_size := new_sz;
    ht_keys := new_k;
    ht_gids := new_g
  in
  let alloc_gid key =
    let g = !ngroups in
    ensure_group_cap (g + 1);
    Array.unsafe_set !g_keys g key;
    for j = 0 to naggs - 1 do
      let st = Array.unsafe_get states j in
      Array.unsafe_set st.vals g 0;
      match st.kind with HCount -> () | _ -> Bytes.unsafe_set st.has g '\000'
    done;
    ngroups := g + 1;
    g
  in
  let find_or_add key =
    if (!ngroups + 1) * 2 >= !ht_size then rehash ();
    let mask = !ht_size - 1 in
    let hk = !ht_keys and hg = !ht_gids in
    let slot = ref (hash_int key land mask) in
    let rec probe () =
      let g = Array.unsafe_get hg !slot in
      if g < 0 then begin
        let g = alloc_gid key in
        Array.unsafe_set hk !slot key;
        Array.unsafe_set hg !slot g;
        g
      end
      else if Array.unsafe_get hk !slot = key then g
      else begin
        slot := (!slot + 1) land mask;
        probe ()
      end
    in
    probe ()
  in
  let get_null_gid () =
    if !null_gid >= 0 then !null_gid
    else begin
      let g = alloc_gid 0 in
      null_gid := g;
      g
    end
  in
  let ensure_fallback () =
    if partial_only then sink
    else
      match !fallback with
      | Some s -> s
      | None -> (
          match on_overflow with
          | Some ov ->
              fallback := Some ov;
              ov
          | None ->
              let scratch = Option.get scratch in
              let partial_schema, final_aggs =
                hash_partial_spec schema keys aggs
              in
              let partial_types =
                Array.map (fun (e : Schema.entry) -> e.ty) partial_schema
              in
              let make ~prime s =
                group_by ~scratch ?prime ~batch_size partial_schema [ 0 ]
                  final_aggs s
              in
              let final_gb =
                if Engine_pool.Pool.parallel () then
                  Chunked.sink ~scratch ~keys:[ 0 ] ~columns:[ 0 ] ~make sink
                else make ~prime:None sink
              in
              let s =
                Sort_op.sort ~batch_size ~scratch ~keys:[ 0 ] partial_types
                  final_gb
              in
              fallback := Some s;
              s)
  in
  let emit_gids (order : int array) (target : Sink.t) =
    let total = Array.length order in
    let ng = !null_gid in
    let pos = ref 0 in
    while !pos < total do
      let n = min batch_size (total - !pos) in
      let has_null = ng >= 0 && !pos = 0 && Array.unsafe_get order 0 = ng in
      let key_col_out =
        let validity =
          if not has_null then None
          else
            let v = B.create B.uint8 n in
            A.unsafe_set v 0 0;
            for k = 1 to n - 1 do
              A.unsafe_set v k 1
            done;
            Some v
        in
        if is_string_key then (
          let dict = Option.get !base_dict in
          let codes = B.create B.int32 n in
          for k = 0 to n - 1 do
            let g = Array.unsafe_get order (!pos + k) in
            A.unsafe_set codes k
              (if g = ng then 0l else Int32.of_int (Array.unsafe_get !g_keys g))
          done;
          Column.Any (Column.of_codes_unchecked ?validity dict codes))
        else
          let buf = B.create B.int64 n in
          for k = 0 to n - 1 do
            let g = Array.unsafe_get order (!pos + k) in
            A.unsafe_set buf k
              (if g = ng then 0L else Int64.of_int (Array.unsafe_get !g_keys g))
          done;
          Column.Any (Column.of_ints ?validity buf)
      in
      let cols = Array.make (1 + naggs) key_col_out in
      for j = 0 to naggs - 1 do
        let st = Array.unsafe_get states j in
        let buf = B.create B.int64 n in
        match st.kind with
        | HCount ->
            for k = 0 to n - 1 do
              let g = Array.unsafe_get order (!pos + k) in
              A.unsafe_set buf k (Int64.of_int (Array.unsafe_get st.vals g))
            done;
            cols.(1 + j) <- Column.Any (Column.of_ints buf)
        | _ ->
            let any_null = ref false in
            for k = 0 to n - 1 do
              let g = Array.unsafe_get order (!pos + k) in
              if Char.equal (Bytes.unsafe_get st.has g) '\000' then
                any_null := true
              else
                A.unsafe_set buf k (Int64.of_int (Array.unsafe_get st.vals g))
            done;
            let validity =
              if not !any_null then None
              else
                let v = B.create B.uint8 n in
                for k = 0 to n - 1 do
                  let g = Array.unsafe_get order (!pos + k) in
                  A.unsafe_set v k
                    (if Char.equal (Bytes.unsafe_get st.has g) '\000' then 0
                     else 1)
                done;
                Some v
            in
            cols.(1 + j) <- Column.Any (Column.of_ints ?validity buf)
      done;
      target.push { Batch.length = n; columns = cols; selection = None };
      pos := !pos + n
    done
  in
  let flush_to_fallback () =
    let total = !ngroups in
    if total > 0 then begin
      let sort_sink = ensure_fallback () in
      let ng = !null_gid in
      let order =
        if ng < 0 then Array.init total Fun.id
        else begin
          let a = Array.make total 0 in
          a.(0) <- ng;
          let idx = ref 1 in
          for g = 0 to total - 1 do
            if g <> ng then begin
              Array.unsafe_set a !idx g;
              incr idx
            end
          done;
          a
        end
      in
      emit_gids order sort_sink;
      ngroups := 0;
      null_gid := -1;
      rows_seen := 0;
      Array.fill !ht_gids 0 !ht_size (-1)
    end
  in
  let forward_batch (b : Batch.t) =
    let sort_sink = ensure_fallback () in
    let n = b.length in
    let cols = Array.make (1 + naggs) b.columns.(key_col) in
    for j = 0 to naggs - 1 do
      cols.(1 + j) <-
        (match Array.unsafe_get kinds j with
        | HCount ->
            let ones = B.create B.int64 n in
            for i = 0 to n - 1 do
              A.unsafe_set ones i 1L
            done;
            Column.Any (Column.of_ints ones)
        | HSum e | HXor e | HMin e | HMax e -> Column.Any (Eval.eval e b))
    done;
    sort_sink.push { Batch.length = n; columns = cols; selection = None }
  in
  let gids_buf = ref (Array.make 4096 0) in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then
      begin if !bypass then forward_batch b
      else begin
        let dict_ok =
          if not is_string_key then true
          else
            let kc = Column.cast Type.String b.columns.(key_col) in
            let (Column.Strings { dict; _ }) = Column.data kc in
            match !base_dict with
            | None ->
                base_dict := Some dict;
                true
            | Some d -> d == dict
        in
        if not dict_ok then begin
          flush_to_fallback ();
          bypass := true;
          forward_batch b
        end
        else begin
          rows_seen := !rows_seen + n;
          if Array.length !gids_buf < n then gids_buf := Array.make n 0;
          let gids = !gids_buf in
          let eval_cols =
            Array.map
              (fun k ->
                match k with
                | HCount -> None
                | HSum e | HXor e | HMin e | HMax e -> Some (Eval.eval e b))
              kinds
          in
          let apply_range lo hi =
            for j = 0 to naggs - 1 do
              let st = Array.unsafe_get states j in
              let vals = st.vals in
              match st.kind with
              | HCount ->
                  for i = lo to hi - 1 do
                    let g = Array.unsafe_get gids i in
                    Array.unsafe_set vals g (Array.unsafe_get vals g + 1)
                  done
              | HSum _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if Char.equal (Bytes.unsafe_get has g) '\000' then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                        else
                          Array.unsafe_set vals g (Array.unsafe_get vals g + v)
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if Char.equal (Bytes.unsafe_get has g) '\000' then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                          else
                            Array.unsafe_set vals g (Array.unsafe_get vals g + v)
                        end
                      done)
              | HXor _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if Char.equal (Bytes.unsafe_get has g) '\000' then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                        else
                          Array.unsafe_set vals g
                            (Array.unsafe_get vals g lxor v)
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if Char.equal (Bytes.unsafe_get has g) '\000' then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                          else
                            Array.unsafe_set vals g
                              (Array.unsafe_get vals g lxor v)
                        end
                      done)
              | HMin _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if
                          Char.equal (Bytes.unsafe_get has g) '\000'
                          || v < Array.unsafe_get vals g
                        then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if
                            Char.equal (Bytes.unsafe_get has g) '\000'
                            || v < Array.unsafe_get vals g
                          then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                        end
                      done)
              | HMax _ -> (
                  let c = Option.get (Array.unsafe_get eval_cols j) in
                  let xs = Column.to_int64s c in
                  let has = st.has in
                  match Column.validity c with
                  | None ->
                      for i = lo to hi - 1 do
                        let g = Array.unsafe_get gids i in
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if
                          Char.equal (Bytes.unsafe_get has g) '\000'
                          || v > Array.unsafe_get vals g
                        then begin
                          Array.unsafe_set vals g v;
                          Bytes.unsafe_set has g '\001'
                        end
                      done
                  | Some vbuf ->
                      for i = lo to hi - 1 do
                        if A.unsafe_get vbuf i <> 0 then begin
                          let g = Array.unsafe_get gids i in
                          let v = Int64.to_int (A.unsafe_get xs i) in
                          if
                            Char.equal (Bytes.unsafe_get has g) '\000'
                            || v > Array.unsafe_get vals g
                          then begin
                            Array.unsafe_set vals g v;
                            Bytes.unsafe_set has g '\001'
                          end
                        end
                      done)
            done
          in
          let pos = ref 0 in
          if is_string_key then begin
            let kc = Column.cast Type.String b.columns.(key_col) in
            let (Column.Strings { codes; _ }) = Column.data kc in
            let kval = Column.validity kc in
            let seg_start = ref 0 in
            while !pos < n do
              let i = !pos in
              let g =
                match kval with
                | Some v when A.unsafe_get v i = 0 -> get_null_gid ()
                | _ -> find_or_add (Int32.to_int (A.unsafe_get codes i))
              in
              Array.unsafe_set gids i g;
              incr pos;
              if
                !ngroups >= max_groups
                || (!ngroups = 8192 && !rows_seen < 12_288)
              then begin
                apply_range !seg_start !pos;
                let low_reduction = !rows_seen < !ngroups * 2 in
                flush_to_fallback ();
                seg_start := !pos;
                if low_reduction then begin
                  bypass := true;
                  if !pos < n then begin
                    let rem = n - !pos in
                    let sub_cols =
                      Array.map
                        (fun (Column.Any c) ->
                          Column.Any (Column.sub c ~pos:!pos ~len:rem))
                        b.columns
                    in
                    forward_batch
                      {
                        Batch.length = rem;
                        columns = sub_cols;
                        selection = None;
                      };
                    pos := n
                  end
                end
              end
            done;
            if !seg_start < !pos then apply_range !seg_start !pos
          end
          else begin
            let kc = Column.cast Type.Int b.columns.(key_col) in
            let xs = Column.to_int64s kc in
            let kval = Column.validity kc in
            let seg_start = ref 0 in
            while !pos < n do
              let i = !pos in
              let g =
                match kval with
                | Some v when A.unsafe_get v i = 0 -> get_null_gid ()
                | _ -> find_or_add (Int64.to_int (A.unsafe_get xs i))
              in
              Array.unsafe_set gids i g;
              incr pos;
              if
                !ngroups >= max_groups
                || (!ngroups = 8192 && !rows_seen < 12_288)
              then begin
                apply_range !seg_start !pos;
                let low_reduction = !rows_seen < !ngroups * 2 in
                flush_to_fallback ();
                seg_start := !pos;
                if low_reduction then begin
                  bypass := true;
                  if !pos < n then begin
                    let rem = n - !pos in
                    let sub_cols =
                      Array.map
                        (fun (Column.Any c) ->
                          Column.Any (Column.sub c ~pos:!pos ~len:rem))
                        b.columns
                    in
                    forward_batch
                      {
                        Batch.length = rem;
                        columns = sub_cols;
                        selection = None;
                      };
                    pos := n
                  end
                end
              end
            done;
            if !seg_start < !pos then apply_range !seg_start !pos
          end
        end
      end
      end
  in
  let finish () =
    if partial_only then begin
      flush_to_fallback ();
      sink.finish ()
    end
    else
      match !fallback with
      | Some sort_sink ->
          flush_to_fallback ();
          sort_sink.finish ()
      | None ->
          let total = !ngroups in
          if total > 0 then begin
            let ng = !null_gid in
            let non_null_n = if ng >= 0 then total - 1 else total in
            let non_null = Array.make non_null_n 0 in
            let idx = ref 0 in
            for g = 0 to total - 1 do
              if g <> ng then begin
                Array.unsafe_set non_null !idx g;
                incr idx
              end
            done;
            let keys_arr = !g_keys in
            if is_string_key then begin
              let dict = Option.get !base_dict in
              Array.sort
                (fun a b ->
                  Dict.compare dict
                    (Array.unsafe_get keys_arr a)
                    dict
                    (Array.unsafe_get keys_arr b))
                non_null
            end
            else
              Array.sort
                (fun a b ->
                  Int.compare
                    (Array.unsafe_get keys_arr a)
                    (Array.unsafe_get keys_arr b))
                non_null;
            let order =
              if ng < 0 then non_null
              else begin
                let a = Array.make total 0 in
                a.(0) <- ng;
                Array.blit non_null 0 a 1 non_null_n;
                a
              end
            in
            emit_gids order sink
          end;
          sink.finish ()
  in
  { Sink.push; finish }

let partial_hash_group_by ~batch_size schema keys aggs sink =
  hash_group_by_impl ~partial_only:true ~batch_size schema keys aggs sink

let hash_group_by ~scratch ~batch_size schema keys aggs sink =
  hash_group_by_impl ~scratch ~partial_only:false ~batch_size schema keys aggs
    sink

let parallel_hash_group_by ~scratch ~batch_size (schema : Schema.t) keys aggs
    (sink : Sink.t) =
  let key_col = List.hd keys in
  let is_string_key =
    match schema.(key_col).Schema.ty with
    | Type.Any Type.String -> true
    | _ -> false
  in
  if is_string_key || not (Engine_pool.Pool.parallel ()) then
    hash_group_by ~scratch ~batch_size schema keys aggs sink
  else begin
    let d = Engine_pool.Pool.domains () in
    let rec next_pow2 x target =
      if x >= target then x else next_pow2 (2 * x) target
    in
    let p_count = next_pow2 4 (min 64 (max 4 (2 * d))) in
    let p_mask = p_count - 1 in
    let per_part_cap =
      if Budget.available () < 4 * 1024 * 1024 then max 512 (4096 / p_count)
      else max 4096 (262_144 / p_count)
    in
    let kinds = Array.map (fun a -> Option.get (classify_agg a)) aggs in
    let naggs = Array.length kinds in
    let partial_schema, final_aggs = hash_partial_spec schema keys aggs in
    let partial_types =
      Array.map (fun (e : Schema.entry) -> e.ty) partial_schema
    in
    let make_sort_fallback () =
      let make ~prime s =
        group_by ~scratch ?prime ~batch_size partial_schema [ 0 ] final_aggs s
      in
      let final_gb =
        if Engine_pool.Pool.parallel () then
          Chunked.sink ~scratch ~keys:[ 0 ] ~columns:[ 0 ] ~make sink
        else make ~prime:None sink
      in
      Sort_op.sort ~batch_size ~scratch ~keys:[ 0 ] partial_types final_gb
    in
    let project_to_partial (b : Batch.t) =
      let b = Keys.compact b in
      let n = b.length in
      let cols = Array.make (1 + naggs) b.columns.(key_col) in
      for j = 0 to naggs - 1 do
        cols.(1 + j) <-
          (match Array.unsafe_get kinds j with
          | HCount ->
              let ones = B.create B.int64 n in
              for i = 0 to n - 1 do
                A.unsafe_set ones i 1L
              done;
              Column.Any (Column.of_ints ones)
          | HSum e | HXor e | HMin e | HMax e -> Column.Any (Eval.eval e b))
      done;
      { Batch.length = n; columns = cols; selection = None }
    in
    let pending : Batch.t list ref = ref [] in
    let pending_rows = ref 0 in
    let parallel_state = ref None in
    let sort_fallback : Sink.t option ref = ref None in
    let any_overflow = Atomic.make false in
    let init_parallel () =
      match !parallel_state with
      | Some st -> st
      | None ->
          let out_batches = Array.init p_count (fun _ -> ref []) in
          let ov_batches = Array.init p_count (fun _ -> ref []) in
          let part_sinks =
            Array.init p_count (fun p ->
                let ob = out_batches.(p) and ov = ov_batches.(p) in
                let ov_sink =
                  {
                    Sink.push =
                      (fun b ->
                        Atomic.set any_overflow true;
                        ov := b :: !ov);
                    finish = ignore;
                  }
                in
                let out_sink =
                  { Sink.push = (fun b -> ob := b :: !ob); finish = ignore }
                in
                hash_group_by_impl ~partial_only:false ~max_groups:per_part_cap
                  ~on_overflow:ov_sink ~batch_size schema keys aggs out_sink)
          in
          let st = (part_sinks, out_batches, ov_batches) in
          parallel_state := Some st;
          st
    in
    let ensure_sort () =
      match !sort_fallback with
      | Some s -> s
      | None ->
          let s = make_sort_fallback () in
          sort_fallback := Some s;
          s
    in
    let flush_macro () =
      let batches = Array.of_list (List.rev !pending) in
      pending := [];
      pending_rows := 0;
      let nb = Array.length batches in
      if nb > 0 then
        begin match !sort_fallback with
        | Some ss ->
            for bi = 0 to nb - 1 do
              ss.push (project_to_partial (Array.unsafe_get batches bi))
            done
        | None ->
            let part_sinks, _, ov_batches = init_parallel () in
            let scattered = Array.make nb [||] in
            Engine_pool.Pool.iter ~n:nb (fun bi ->
                let b = Keys.compact (Array.unsafe_get batches bi) in
                let n = b.length in
                if n = 0 then scattered.(bi) <- Array.make p_count None
                else begin
                  let kc = Column.cast Type.Int b.columns.(key_col) in
                  let xs = Column.to_int64s kc in
                  let kval = Column.validity kc in
                  let counts = Array.make p_count 0 in
                  let pids = Array.make n 0 in
                  for i = 0 to n - 1 do
                    let p =
                      match kval with
                      | Some v when A.unsafe_get v i = 0 -> 0
                      | _ ->
                          hash_int (Int64.to_int (A.unsafe_get xs i))
                          land p_mask
                    in
                    Array.unsafe_set pids i p;
                    Array.unsafe_set counts p (Array.unsafe_get counts p + 1)
                  done;
                  let row_lists =
                    Array.init p_count (fun p ->
                        let c = Array.unsafe_get counts p in
                        if c = 0 then [||] else Array.make c 0)
                  in
                  let curs = Array.make p_count 0 in
                  for i = 0 to n - 1 do
                    let p = Array.unsafe_get pids i in
                    let pos = Array.unsafe_get curs p in
                    Array.unsafe_set (Array.unsafe_get row_lists p) pos i;
                    Array.unsafe_set curs p (pos + 1)
                  done;
                  scattered.(bi) <-
                    Array.init p_count (fun p ->
                        let rows = Array.unsafe_get row_lists p in
                        let m = Array.length rows in
                        if m = 0 then None
                        else
                          let cols =
                            Array.map
                              (fun (Column.Any col) ->
                                Column.Any
                                  (Column.gather_unchecked ~missing:false ~len:m
                                     col rows))
                              b.columns
                          in
                          Some
                            {
                              Batch.length = m;
                              columns = cols;
                              selection = None;
                            })
                end);
            Engine_pool.Pool.iter ~n:p_count (fun p ->
                let ps = Array.unsafe_get part_sinks p in
                for bi = 0 to nb - 1 do
                  match Array.unsafe_get (Array.unsafe_get scattered bi) p with
                  | Some b -> ps.push b
                  | None -> ()
                done);
            if Atomic.get any_overflow then begin
              let ss = ensure_sort () in
              for p = 0 to p_count - 1 do
                let ov = ov_batches.(p) in
                List.iter ss.push (List.rev !ov);
                ov := []
              done
            end
        end
    in
    let macro_rows = max 16_384 (min 65_536 (4096 * d)) in
    let push (b : Batch.t) =
      let n = b.length in
      if n > 0 then
        begin match !sort_fallback with
        | Some ss -> ss.push (project_to_partial b)
        | None ->
            pending := b :: !pending;
            pending_rows := !pending_rows + n;
            if !pending_rows >= macro_rows then flush_macro ()
        end
    in
    let finish () =
      match !parallel_state with
      | None ->
          (* Small input: bypass partitioning completely and run single hash_group_by. *)
          let seq = hash_group_by ~scratch ~batch_size schema keys aggs sink in
          List.iter seq.push (List.rev !pending);
          pending := [];
          pending_rows := 0;
          seq.finish ()
      | Some (part_sinks, out_batches, ov_batches) ->
          if !pending_rows > 0 then flush_macro ();
          Engine_pool.Pool.iter ~n:p_count (fun p -> part_sinks.(p).finish ());
          if Atomic.get any_overflow || Option.is_some !sort_fallback then begin
            let ss = ensure_sort () in
            for p = 0 to p_count - 1 do
              let ov = ov_batches.(p) and ob = out_batches.(p) in
              List.iter ss.push (List.rev !ov);
              List.iter ss.push (List.rev !ob);
              ov := [];
              ob := []
            done;
            ss.finish ()
          end
          else begin
            let sources =
              Array.init p_count (fun p ->
                  let l = ref (List.rev !(out_batches.(p))) in
                  out_batches.(p) := [];
                  Merge.source (fun () ->
                      match !l with
                      | [] -> None
                      | b :: rest ->
                          l := rest;
                          Some b.Batch.columns))
            in
            Merge.merge ~batch_size ~keys:[ 0 ] partial_types sources sink.push;
            sink.finish ()
          end
    in
    { Sink.push; finish }
  end
