module A = Bigarray.Array1
module B = Engine_buffer
module Int_tbl = Hashtbl.Make (Int)

let empty_i64 = B.create B.int64 0
let empty_i32 = B.create B.int32 0
let[@inline] int_min (a : int) (b : int) = if a < b then a else b
let[@inline] int_max (a : int) (b : int) = if a > b then a else b

(* Growable int arrays, for the row pairs of a join. *)
module Ivec = struct
  type t = { mutable a : int array; mutable n : int }

  let create () = { a = Array.make 256 0; n = 0 }

  let[@inline never] grow v =
    let a = Array.make (2 * Array.length v.a) 0 in
    Array.blit v.a 0 a 0 v.n;
    v.a <- a

  let[@inline] ensure v need =
    let cur = Array.length v.a in
    if need > cur then begin
      let rec next c = if c >= need then c else next (c * 2) in
      let a = Array.make (next cur) 0 in
      Array.blit v.a 0 a 0 v.n;
      v.a <- a
    end

  let[@inline always] push v x =
    let n = v.n in
    if n = Array.length v.a then grow v;
    Array.unsafe_set v.a n x;
    v.n <- n + 1

  let[@inline always] clear v = v.n <- 0
  let sub v pos len = Array.sub v.a pos len
end

let gather_all ?len (cols : Column.any array) rows =
  if Array.length cols = 0 then [||]
  else
    let n = match len with Some l -> l | None -> Array.length rows in
    let (Column.Any c0) = cols.(0) in
    let clen = Column.length c0 in
    let missing = ref false in
    for k = 0 to n - 1 do
      let i = Array.unsafe_get rows k in
      if i < -1 || i >= clen then
        invalid_arg "Column.gather: index out of bounds";
      if i < 0 then missing := true
    done;
    let missing = !missing in
    Array.map
      (fun (Column.Any c) ->
        Column.Any (Column.gather_unchecked ~missing ~len:n c rows))
      cols

let selection_of (v : Ivec.t) =
  let s = B.create B.int32 v.n in
  for k = 0 to v.n - 1 do
    A.unsafe_set s k (Int32.of_int (Array.unsafe_get v.a k))
  done;
  s

(* Semi and anti joins keep left rows: a selection on the left batch. *)
let push_selection (sink : Sink.t) (b : Batch.t) (keep : Ivec.t) =
  if keep.n > 0 then
    if keep.n = b.length then sink.push { b with selection = None }
    else sink.push { b with selection = Some (selection_of keep) }

let null_key (b : Batch.t) keys =
  let nullable =
    List.filter_map
      (fun k ->
        let (Column.Any c) = b.columns.(k) in
        if Option.is_none (Column.validity c) then None else Some (Column.Any c))
      keys
  in
  match nullable with
  | [] -> fun _ -> false
  | cs -> fun i -> List.exists (fun (Column.Any c) -> Column.is_null c i) cs

let length (cols : Column.any array) =
  if Array.length cols = 0 then 0
  else
    let (Column.Any c) = cols.(0) in
    Column.length c

(* ---- Merge join ---- *)

(* The right input: one chunk in memory, or the chunks of a store read on demand, the
   current ones cached (the merge only moves forward). *)
type right = {
  rows : int;
  starts : int array;  (** [chunks + 1] first rows. *)
  get : int -> Column.any array;  (** Chunk [c]. *)
  drop_before : int -> unit;  (** Chunks before [c] are no longer needed. *)
  seek : (Column.any array -> int list -> int -> int) option;
      (** [seek columns keys i]: a right row at or before the first one whose
          key is not below the key of row [i] of [columns] (on [keys]), not
          null. *)
}

let right_of_columns cols =
  let n = length cols in
  {
    rows = n;
    starts = [| 0; n |];
    get = (fun _ -> cols);
    drop_before = ignore;
    seek = None;
  }

let right_of_store store =
  let lengths = Store.chunk_lengths store in
  let starts = Array.make (Array.length lengths + 1) 0 in
  Array.iteri (fun i l -> starts.(i + 1) <- starts.(i) + l) lengths;
  let cache = Int_tbl.create 4 in
  {
    rows = starts.(Array.length lengths);
    starts;
    get =
      (fun c ->
        match Int_tbl.find_opt cache c with
        | Some cols -> cols
        | None ->
            let cols = Store.read store c in
            Int_tbl.replace cache c cols;
            cols);
    drop_before =
      (fun c ->
        Int_tbl.filter_map_inplace
          (fun c' cols -> if c' < c then None else Some cols)
          cache);
    seek = None;
  }

let chunk_of (r : right) j =
  let lo = ref 0 and hi = ref (Array.length r.starts - 2) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if r.starts.(mid) <= j then lo := mid else hi := mid - 1
  done;
  !lo

(* Right rows [rows.(0 .. len - 1)], [-1] giving nulls, as columns: gathered from the
   chunks they are in using caller-owned scratch arrays. *)
let gather_right ~ids_buf ~offs_buf ~len (r : right) (types : Type.any array)
    (rows : int array) =
  if Array.length r.starts = 2 then gather_all ~len (r.get 0) rows
  else
    let n = len in
    let min_j = ref max_int and max_j = ref (-1) and has_null = ref false in
    for idx = 0 to n - 1 do
      let j = Array.unsafe_get rows idx in
      if j >= 0 then begin
        if j < !min_j then min_j := j;
        if j > !max_j then max_j := j
      end
      else has_null := true
    done;
    if !max_j < 0 then
      Array.map
        (fun (Type.Any ty) ->
          let b = Column.Builder.create ~capacity:n ty in
          for _ = 0 to n - 1 do
            Column.Builder.add_null b
          done;
          Column.Any (Column.Builder.finish b))
        types
    else
      let c0 = chunk_of r !min_j in
      if !max_j < Array.unsafe_get r.starts (c0 + 1) then begin
        let base = Array.unsafe_get r.starts c0 in
        let local_rows =
          if base = 0 then rows
          else begin
            for idx = 0 to n - 1 do
              let j = Array.unsafe_get rows idx in
              Array.unsafe_set offs_buf idx (if j >= 0 then j - base else -1)
            done;
            offs_buf
          end
        in
        gather_all ~len:n (r.get c0) local_rows
      end
      else begin
        (* The chunks used, numbered locally. *)
        let local = Int_tbl.create 4 and used = ref [] and count = ref 0 in
        let last_c = ref (-1) and last_k = ref (-1) in
        for idx = 0 to n - 1 do
          let j = Array.unsafe_get rows idx in
          if j < 0 then Array.unsafe_set ids_buf idx (-1)
          else begin
            let c = chunk_of r j in
            let k =
              if c = !last_c then !last_k
              else
                let k =
                  match Int_tbl.find_opt local c with
                  | Some k -> k
                  | None ->
                      let k = !count in
                      Int_tbl.add local c k;
                      used := c :: !used;
                      incr count;
                      k
                in
                last_c := c;
                last_k := k;
                k
            in
            Array.unsafe_set ids_buf idx k
          end
        done;
        let used = Array.of_list (List.rev !used) in
        for idx = 0 to n - 1 do
          let j = Array.unsafe_get rows idx in
          if j >= 0 then
            Array.unsafe_set offs_buf idx
              (j
              - Array.unsafe_get r.starts
                  (Array.unsafe_get used (Array.unsafe_get ids_buf idx)))
        done;
        let chunks = Array.map r.get used in
        let nulls = !has_null in
        Array.mapi
          (fun col (Type.Any ty) ->
            let g =
              Column.chunk_gatherer_unchecked
                (Array.map
                   (fun (cols : Column.any array) -> Column.cast ty cols.(col))
                   chunks)
            in
            Column.Any (g ~nulls ~len:n ids_buf offs_buf))
          types
      end

type merge_rkey =
  | R_none
  | R_i64 of B.int64s
  | R_i32 of B.int32s
  | R_cmp of (int -> int -> int)

let merge_join ~batch_size kind left_keys right_keys
    (right_types : Type.any array) (right : right) (sink : Sink.t) =
  let m = right.rows in
  (* Left rows come in key order, so the start of the matching run of right rows only
     moves forward. The last run is cached for duplicate left keys. *)
  let lo = ref 0 and run_start = ref (-1) and run_stop = ref (-1) in
  let has_prev_lv = ref false and prev_lv = ref 0 in
  (* A right side shared by tasks is sought for the first left key (the left rows of a
     task start anywhere in the key order). *)
  let sought = ref (Option.is_none right.seek) in
  let single = Array.length right.starts = 2 in
  (* Reusable output index buffers across batches. *)
  let lrows_buf = Ivec.create () and rrows_buf = Ivec.create () in
  let merge_ids_buf = ref [||] and merge_offs_buf = ref [||] in
  let ensure_merge_bufs len =
    if Array.length !merge_ids_buf < len then begin
      merge_ids_buf := Array.make len 0;
      merge_offs_buf := Array.make len 0
    end
  in
  let emit_pairs (b : Batch.t) (lbuf : Ivec.t) (rbuf : Ivec.t) =
    let n = lbuf.n in
    if n > 0 then
      if n <= batch_size then begin
        ensure_merge_bufs n;
        sink.push
          {
            length = n;
            columns =
              Array.append
                (gather_all ~len:n b.columns lbuf.a)
                (gather_right ~ids_buf:!merge_ids_buf ~offs_buf:!merge_offs_buf
                   ~len:n right right_types rbuf.a);
            selection = None;
          }
      end
      else begin
        let pos = ref 0 in
        while !pos < n do
          let len = int_min batch_size (n - !pos) in
          let l = Ivec.sub lbuf !pos len and r = Ivec.sub rbuf !pos len in
          ensure_merge_bufs len;
          sink.push
            {
              length = len;
              columns =
                Array.append
                  (gather_all ~len b.columns l)
                  (gather_right ~ids_buf:!merge_ids_buf
                     ~offs_buf:!merge_offs_buf ~len right right_types r);
              selection = None;
            };
          pos := !pos + len
        done
      end
  in
  let semi_state = Array.make 6 0 and inner_state = Array.make 8 0 in
  let is_none_rk = function R_none -> true | _ -> false in
  let c_start = ref 0 and c_stop = ref 0 and rk_cur = ref R_none in
  let push_fast_int (b : Batch.t) rk (lx64 : B.int64s option)
      (lx32 : B.int32s option) =
    let ensure_chunk j =
      let c = if single then 0 else chunk_of right j in
      c_start := Array.unsafe_get right.starts c;
      c_stop := Array.unsafe_get right.starts (c + 1);
      let rcols = right.get c in
      let (Column.Any rc) = Array.unsafe_get rcols rk in
      rk_cur :=
        match (Column.data rc, Column.validity rc) with
        | Column.Ints rx, None -> R_i64 rx
        | Column.Ints32 rx, None -> R_i32 rx
        | _ -> R_cmp (Keys.compare_pairs b.columns left_keys rcols right_keys)
    in
    (match !rk_cur with R_cmp _ -> rk_cur := R_none | _ -> ());
    let right_eq i j lv =
      if j < !c_start || j >= !c_stop || is_none_rk !rk_cur then ensure_chunk j;
      match !rk_cur with
      | R_i64 rx -> Int64.to_int (A.unsafe_get rx (j - !c_start)) = lv
      | R_i32 rx -> Int32.to_int (A.unsafe_get rx (j - !c_start)) = lv
      | R_cmp cmp -> cmp i (j - !c_start) = 0
      | R_none -> assert false
    in
    let finish_eq_scan i lv start_hi =
      let hi = ref start_hi and stop_eq = ref false in
      while (not !stop_eq) && !hi < m do
        let j = !hi in
        if j < !c_start || j >= !c_stop || is_none_rk !rk_cur then
          ensure_chunk j;
        let base = !c_start and lim = int_min m !c_stop in
        match !rk_cur with
        | R_i64 rx ->
            let p = ref j in
            while !p < lim && Int64.to_int (A.unsafe_get rx (!p - base)) = lv do
              incr p
            done;
            hi := !p;
            if !p < lim then stop_eq := true
        | R_i32 rx ->
            let p = ref j in
            while !p < lim && Int32.to_int (A.unsafe_get rx (!p - base)) = lv do
              incr p
            done;
            hi := !p;
            if !p < lim then stop_eq := true
        | R_cmp cmp ->
            let p = ref j in
            while !p < lim && cmp i (!p - base) = 0 do
              incr p
            done;
            hi := !p;
            if !p < lim then stop_eq := true
        | R_none -> assert false
      done;
      run_start := !lo;
      run_stop := !hi;
      has_prev_lv := true;
      prev_lv := lv
    in
    let match_row i lv =
      if !has_prev_lv && !prev_lv = lv then ()
      else begin
        let stop = ref false in
        while (not !stop) && !lo < m do
          let j = !lo in
          if j < !c_start || j >= !c_stop || is_none_rk !rk_cur then
            ensure_chunk j;
          let base = !c_start and lim = int_min m !c_stop in
          match !rk_cur with
          | R_i64 rx ->
              let p = ref j and step = ref 1 in
              while
                !p < lim && Int64.to_int (A.unsafe_get rx (!p - base)) < lv
              do
                let nxt = !p + !step in
                if nxt < lim && Int64.to_int (A.unsafe_get rx (nxt - base)) < lv
                then begin
                  p := nxt;
                  step := !step lsl 1
                end
                else begin
                  let a = ref (!p + 1) and b = ref (int_min lim nxt) in
                  while !a < !b do
                    let mid = (!a + !b) lsr 1 in
                    if Int64.to_int (A.unsafe_get rx (mid - base)) < lv then
                      a := mid + 1
                    else b := mid
                  done;
                  p := !a
                end
              done;
              lo := !p;
              if !p < lim then stop := true
          | R_i32 rx ->
              let p = ref j and step = ref 1 in
              while
                !p < lim && Int32.to_int (A.unsafe_get rx (!p - base)) < lv
              do
                let nxt = !p + !step in
                if nxt < lim && Int32.to_int (A.unsafe_get rx (nxt - base)) < lv
                then begin
                  p := nxt;
                  step := !step lsl 1
                end
                else begin
                  let a = ref (!p + 1) and b = ref (int_min lim nxt) in
                  while !a < !b do
                    let mid = (!a + !b) lsr 1 in
                    if Int32.to_int (A.unsafe_get rx (mid - base)) < lv then
                      a := mid + 1
                    else b := mid
                  done;
                  p := !a
                end
              done;
              lo := !p;
              if !p < lim then stop := true
          | R_cmp cmp ->
              let p = ref j in
              while !p < lim && cmp i (!p - base) > 0 do
                incr p
              done;
              lo := !p;
              if !p < lim then stop := true
          | R_none -> assert false
        done;
        if
          not
            (!run_start = !lo && !run_stop > !run_start
           && right_eq i !run_start lv)
        then finish_eq_scan i lv !lo
        else begin
          has_prev_lv := true;
          prev_lv := lv
        end
      end
    in
    let nrows =
      match b.selection with None -> b.length | Some sel -> A.dim sel
    in
    if nrows > 0 && not !sought then begin
      sought := true;
      let i0 =
        match b.selection with
        | None -> 0
        | Some sel -> Int32.to_int (A.unsafe_get sel 0)
      in
      lo := int_max !lo (Option.get right.seek b.columns left_keys i0)
    end;
    let lx_is_i64 = Option.is_some lx64 in
    let lx64_b = match lx64 with Some x -> x | None -> empty_i64 in
    let lx32_b = match lx32 with Some x -> x | None -> empty_i32 in
    let has_sel = Option.is_some b.selection in
    let sel_b = match b.selection with Some s -> s | None -> empty_i32 in
    let[@inline always] row_of idx =
      if has_sel then Int32.to_int (A.unsafe_get sel_b idx) else idx
    in
    let[@inline always] lv_of row =
      if lx_is_i64 then Int64.to_int (A.unsafe_get lx64_b row)
      else Int32.to_int (A.unsafe_get lx32_b row)
    in
    (match kind with
    | Logical.Semi | Logical.Anti ->
        let out_sel = B.create B.int32 nrows in
        let out_n = ref 0 in
        let semi = match kind with Logical.Semi -> true | _ -> false in
        let k = ref 0 in
        while !k < nrows do
          if !lo >= m then begin
            if not semi then
              for i = !k to nrows - 1 do
                A.unsafe_set out_sel !out_n (Int32.of_int (row_of i));
                incr out_n
              done;
            k := nrows
          end
          else begin
            if !lo < !c_start || !lo >= !c_stop || is_none_rk !rk_cur then
              ensure_chunk !lo;
            let base = !c_start and lim = int_min m !c_stop in
            match !rk_cur with
            | R_i64 rx ->
                semi_state.(0) <- !k;
                semi_state.(1) <- !lo;
                semi_state.(2) <- (if !has_prev_lv then 1 else 0);
                semi_state.(3) <- !prev_lv;
                semi_state.(4) <- (if !run_stop > !run_start then 1 else 0);
                semi_state.(5) <- !out_n;
                Engine_kernels.Active.merge_semi_anti ~lx64:lx64_b ~lx32:lx32_b
                  ~lx_is_i64 ~sel:sel_b ~has_sel ~nrows ~rx64:rx ~rx32:empty_i32
                  ~rx_is_i64:true ~base ~lim ~semi ~out_sel ~state:semi_state;
                k := semi_state.(0);
                lo := semi_state.(1);
                has_prev_lv := semi_state.(2) <> 0;
                prev_lv := semi_state.(3);
                out_n := semi_state.(5);
                if !has_prev_lv then begin
                  run_start := !lo;
                  run_stop := if semi_state.(4) <> 0 then !lo + 1 else !lo
                end
            | R_i32 rx ->
                semi_state.(0) <- !k;
                semi_state.(1) <- !lo;
                semi_state.(2) <- (if !has_prev_lv then 1 else 0);
                semi_state.(3) <- !prev_lv;
                semi_state.(4) <- (if !run_stop > !run_start then 1 else 0);
                semi_state.(5) <- !out_n;
                Engine_kernels.Active.merge_semi_anti ~lx64:lx64_b ~lx32:lx32_b
                  ~lx_is_i64 ~sel:sel_b ~has_sel ~nrows ~rx64:empty_i64 ~rx32:rx
                  ~rx_is_i64:false ~base ~lim ~semi ~out_sel ~state:semi_state;
                k := semi_state.(0);
                lo := semi_state.(1);
                has_prev_lv := semi_state.(2) <> 0;
                prev_lv := semi_state.(3);
                out_n := semi_state.(5);
                if !has_prev_lv then begin
                  run_start := !lo;
                  run_stop := if semi_state.(4) <> 0 then !lo + 1 else !lo
                end
            | _ ->
                let row = row_of !k in
                match_row row (lv_of row);
                if Bool.equal (!run_stop > !run_start) semi then begin
                  A.unsafe_set out_sel !out_n (Int32.of_int row);
                  incr out_n
                end;
                incr k
          end
        done;
        let kn = !out_n in
        if kn > 0 then
          if kn = b.length then sink.push { b with selection = None }
          else
            sink.push { b with selection = Some (B.sub out_sel ~pos:0 ~len:kn) }
    | Logical.Inner | Logical.Left ->
        Ivec.clear lrows_buf;
        Ivec.clear rrows_buf;
        let left = match kind with Logical.Left -> true | _ -> false in
        let k = ref 0 in
        while !k < nrows do
          if !lo >= m then begin
            if left then
              for i = !k to nrows - 1 do
                Ivec.push lrows_buf (row_of i);
                Ivec.push rrows_buf (-1)
              done;
            k := nrows
          end
          else begin
            if !lo < !c_start || !lo >= !c_stop || is_none_rk !rk_cur then
              ensure_chunk !lo;
            let base = !c_start and lim = int_min m !c_stop in
            match !rk_cur with
            | R_i64 rx ->
                inner_state.(0) <- !k;
                inner_state.(1) <- !lo;
                inner_state.(2) <- !run_start;
                inner_state.(3) <- !run_stop;
                inner_state.(4) <- (if !has_prev_lv then 1 else 0);
                inner_state.(5) <- !prev_lv;
                inner_state.(6) <- lrows_buf.n;
                let rec run_chunk () =
                  let reason =
                    Engine_kernels.Active.merge_inner_left ~lx64:lx64_b
                      ~lx32:lx32_b ~lx_is_i64 ~sel:sel_b ~has_sel ~nrows
                      ~rx64:rx ~rx32:empty_i32 ~rx_is_i64:true ~base ~lim
                      ~is_left:left ~lrows:lrows_buf.a ~rrows:rrows_buf.a
                      ~state:inner_state
                  in
                  lrows_buf.n <- inner_state.(6);
                  rrows_buf.n <- inner_state.(6);
                  if reason = 1 then begin
                    let need = inner_state.(6) + inner_state.(7) in
                    Ivec.ensure lrows_buf need;
                    Ivec.ensure rrows_buf need;
                    run_chunk ()
                  end
                  else reason
                in
                let reason = run_chunk () in
                k := inner_state.(0);
                lo := inner_state.(1);
                run_start := inner_state.(2);
                run_stop := inner_state.(3);
                has_prev_lv := inner_state.(4) <> 0;
                prev_lv := inner_state.(5);
                if reason = 2 then begin
                  let row = row_of !k in
                  let lv = lv_of row in
                  finish_eq_scan row lv lim;
                  let rs = !run_start and re = !run_stop in
                  let cnt = re - rs in
                  Ivec.ensure lrows_buf (lrows_buf.n + cnt);
                  Ivec.ensure rrows_buf (rrows_buf.n + cnt);
                  for j = rs to re - 1 do
                    Ivec.push lrows_buf row;
                    Ivec.push rrows_buf j
                  done;
                  incr k
                end
            | R_i32 rx ->
                inner_state.(0) <- !k;
                inner_state.(1) <- !lo;
                inner_state.(2) <- !run_start;
                inner_state.(3) <- !run_stop;
                inner_state.(4) <- (if !has_prev_lv then 1 else 0);
                inner_state.(5) <- !prev_lv;
                inner_state.(6) <- lrows_buf.n;
                let rec run_chunk () =
                  let reason =
                    Engine_kernels.Active.merge_inner_left ~lx64:lx64_b
                      ~lx32:lx32_b ~lx_is_i64 ~sel:sel_b ~has_sel ~nrows
                      ~rx64:empty_i64 ~rx32:rx ~rx_is_i64:false ~base ~lim
                      ~is_left:left ~lrows:lrows_buf.a ~rrows:rrows_buf.a
                      ~state:inner_state
                  in
                  lrows_buf.n <- inner_state.(6);
                  rrows_buf.n <- inner_state.(6);
                  if reason = 1 then begin
                    let need = inner_state.(6) + inner_state.(7) in
                    Ivec.ensure lrows_buf need;
                    Ivec.ensure rrows_buf need;
                    run_chunk ()
                  end
                  else reason
                in
                let reason = run_chunk () in
                k := inner_state.(0);
                lo := inner_state.(1);
                run_start := inner_state.(2);
                run_stop := inner_state.(3);
                has_prev_lv := inner_state.(4) <> 0;
                prev_lv := inner_state.(5);
                if reason = 2 then begin
                  let row = row_of !k in
                  let lv = lv_of row in
                  finish_eq_scan row lv lim;
                  let rs = !run_start and re = !run_stop in
                  let cnt = re - rs in
                  Ivec.ensure lrows_buf (lrows_buf.n + cnt);
                  Ivec.ensure rrows_buf (rrows_buf.n + cnt);
                  for j = rs to re - 1 do
                    Ivec.push lrows_buf row;
                    Ivec.push rrows_buf j
                  done;
                  incr k
                end
            | _ ->
                let row = row_of !k in
                match_row row (lv_of row);
                let rs = !run_start and re = !run_stop in
                if re > rs then
                  for j = rs to re - 1 do
                    Ivec.push lrows_buf row;
                    Ivec.push rrows_buf j
                  done
                else if left then begin
                  Ivec.push lrows_buf row;
                  Ivec.push rrows_buf (-1)
                end;
                incr k
          end
        done;
        emit_pairs b lrows_buf rrows_buf);
    if m > 0 then right.drop_before (chunk_of right (int_min !lo (m - 1)))
  in
  let push_general (b : Batch.t) =
    (* One comparator per right chunk met in this batch; the right rows compared are
       mostly in the chunk of the previous comparison. *)
    let comparators = Int_tbl.create 2 in
    let comparator c =
      match Int_tbl.find_opt comparators c with
      | Some f -> f
      | None ->
          let f =
            Keys.compare_pairs b.columns left_keys (right.get c) right_keys
          in
          Int_tbl.replace comparators c f;
          f
    in
    (* Only called on right rows that exist ([j < m]). *)
    let last_chunk = ref (-1) and last_cmp = ref (fun _ _ -> 0) in
    let cmp i j =
      let c = !last_chunk in
      if
        c < 0
        || ((not single) && (j < right.starts.(c) || j >= right.starts.(c + 1)))
      then begin
        let c = if single then 0 else chunk_of right j in
        last_chunk := c;
        last_cmp := comparator c
      end;
      !last_cmp i (j - right.starts.(!last_chunk))
    in
    let null = null_key b left_keys in
    let matches i =
      if null i then (0, 0)
      else begin
        if not !sought then begin
          sought := true;
          lo := max !lo (Option.get right.seek b.columns left_keys i)
        end;
        while !lo < m && cmp i !lo > 0 do
          incr lo
        done;
        if !run_start = !lo && !run_stop > !run_start && cmp i !run_start = 0
        then (!run_start, !run_stop)
        else begin
          let hi = ref !lo in
          while !hi < m && cmp i !hi = 0 do
            incr hi
          done;
          run_start := !lo;
          run_stop := !hi;
          (!lo, !hi)
        end
      end
    in
    (match kind with
    | Logical.Semi | Logical.Anti ->
        Ivec.clear lrows_buf;
        let semi = match kind with Logical.Semi -> true | _ -> false in
        Batch.iter_rows b (fun i ->
            let lo, hi = matches i in
            if Bool.equal (hi > lo) semi then Ivec.push lrows_buf i);
        push_selection sink b lrows_buf
    | Logical.Inner | Logical.Left ->
        Ivec.clear lrows_buf;
        Ivec.clear rrows_buf;
        let left = match kind with Logical.Left -> true | _ -> false in
        Batch.iter_rows b (fun i ->
            let lo, hi = matches i in
            if hi > lo then
              for j = lo to hi - 1 do
                Ivec.push lrows_buf i;
                Ivec.push rrows_buf j
              done
            else if left then begin
              Ivec.push lrows_buf i;
              Ivec.push rrows_buf (-1)
            end);
        emit_pairs b lrows_buf rrows_buf);
    if m > 0 then right.drop_before (chunk_of right (int_min !lo (m - 1)))
  in
  let push (b : Batch.t) =
    match (left_keys, right_keys) with
    | [ lk ], [ rk ] -> (
        let (Column.Any lc) = Array.unsafe_get b.columns lk in
        match (Column.data lc, Column.validity lc) with
        | Column.Ints lx, None -> push_fast_int b rk (Some lx) None
        | Column.Ints32 lx, None -> push_fast_int b rk None (Some lx)
        | _ ->
            has_prev_lv := false;
            push_general b)
    | _ ->
        has_prev_lv := false;
        push_general b
  in
  { sink with push }

(* ---- A right side shared by tasks ----

   The left input of a merge join is cut into pieces joined by tasks of the domain pool
   (see {!Exec}); each task reads the right store through its own view, starting where
   its first left key is: the first key of each right chunk is kept to find that chunk,
   then a binary search within it. Chunks decoded from disk (or a table) are shared by
   the views: neighbouring pieces meet in a chunk, which is decoded once. A chunk stays
   while a view holds it, then among the last few released ones (in case the next piece
   starts there); it is counted in the budget meanwhile. *)

type slot_state = Empty | Loading | Ready of Column.any array * int

type slot = {
  mutable state : slot_state;
  mutable refs : int;
  mutable stamp : int;
}

type shared = {
  store : Store.t;
  scratch : Scratch.t;
  s_starts : int array;
  firsts : Column.any array array;
      (** Per chunk, its first row's key columns. *)
  s_keys : int list;  (** The key positions of the right side. *)
  slots : slot array;
  lock : Mutex.t;
  loaded : Condition.t;
  idle : (int * int) Queue.t;
      (** Released chunks [(chunk, stamp)], oldest first. *)
  mutable idle_count : int;
  mutable idle_bytes : int;
  mutable clock : int;
}

let share ~scratch store right_keys =
  (* Closed first (its first read would do it, not thread-safe). *)
  let lengths = Store.chunk_lengths store in
  let n = Array.length lengths in
  let starts = Array.make (n + 1) 0 in
  Array.iteri (fun i l -> starts.(i + 1) <- starts.(i) + l) lengths;
  let firsts = Array.make n [||] in
  let read_first_chunk c =
    let cols = Store.read_columns store c right_keys in
    let res =
      Array.map
        (fun (Column.Any col) -> Column.Any (Column.gather col [| 0 |]))
        cols
    in
    if not (Store.resident store c) then
      Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols;
    res
  in
  let single_int_zone =
    match right_keys with
    | [ k ] -> (
        match (Store.types store).(k) with
        | Type.Any Type.Int -> Store.table_key_zone store k
        | _ -> None)
    | _ -> None
  in
  (match single_int_zone with
  | Some zone_of ->
      (* On a sorted single-int table key, once any earlier chunk has a non-null value,
         all nulls (which sort first) are strictly before this chunk, so [min] from the
         zone map equals row 0 with zero disk reads or decompression. *)
      let need_read = ref [] in
      let seen_non_null = ref false in
      for c = 0 to n - 1 do
        if lengths.(c) > 0 then
          match zone_of c with
          | Table.Range (mn, _) when !seen_non_null ->
              let b = B.create B.int64 1 in
              A.unsafe_set b 0 mn;
              firsts.(c) <- [| Column.Any (Column.of_ints b) |]
          | Table.Range _ ->
              need_read := c :: !need_read;
              seen_non_null := true
          | Table.No_value | Table.Unknown -> need_read := c :: !need_read
      done;
      let to_read = Array.of_list (List.rev !need_read) in
      let nr = Array.length to_read in
      if nr > 1 && Engine_pool.Pool.parallel () then
        Engine_pool.Pool.iter ~n:nr (fun i ->
            let c = Array.unsafe_get to_read i in
            firsts.(c) <- read_first_chunk c)
      else
        for i = 0 to nr - 1 do
          let c = Array.unsafe_get to_read i in
          firsts.(c) <- read_first_chunk c
        done
  | None ->
      Engine_pool.Pool.iter ~n (fun c ->
          if lengths.(c) > 0 then firsts.(c) <- read_first_chunk c));
  {
    store;
    scratch;
    s_starts = starts;
    firsts;
    s_keys = right_keys;
    slots = Array.init n (fun _ -> { state = Empty; refs = 0; stamp = 0 });
    lock = Mutex.create ();
    loaded = Condition.create ();
    idle = Queue.create ();
    idle_count = 0;
    idle_bytes = 0;
    clock = 0;
  }

(* Released chunks kept decoded, besides those held. Capped by both chunk count and
   available budget so wide List-column tables do not pin multi-GB idle chunks. *)
let idle_kept () = min 8 (2 * Engine_pool.Pool.domains ())

let idle_byte_cap () =
  match Settings.memory () with
  | None -> max_int
  | Some m ->
      let avail = Budget.available () in
      max (4 lsl 20) (min (m / 12) (avail / 3))

let acquire sh c =
  if Store.resident sh.store c then Store.read sh.store c
  else begin
    let slot = sh.slots.(c) in
    Mutex.lock sh.lock;
    let rec go () =
      match slot.state with
      | Ready (cols, bytes) ->
          if slot.refs = 0 then begin
            sh.idle_count <- sh.idle_count - 1;
            sh.idle_bytes <- sh.idle_bytes - bytes
          end;
          slot.refs <- slot.refs + 1;
          Mutex.unlock sh.lock;
          cols
      | Loading ->
          Condition.wait sh.loaded sh.lock;
          go ()
      | Empty -> (
          slot.state <- Loading;
          Mutex.unlock sh.lock;
          if c + 1 < Array.length sh.slots then
            Store.advise_chunk sh.store (c + 1);
          match Store.read sh.store c with
          | cols ->
              let bytes = Store.columns_bytes cols in
              Scratch.force ~site:"merge join right chunk" sh.scratch bytes;
              Mutex.protect sh.lock (fun () ->
                  slot.state <- Ready (cols, bytes);
                  slot.refs <- 1;
                  Condition.broadcast sh.loaded);
              cols
          | exception e ->
              Mutex.protect sh.lock (fun () ->
                  slot.state <- Empty;
                  Condition.broadcast sh.loaded);
              raise e)
    in
    go ()
  end

let release_chunk sh c =
  if not (Store.resident sh.store c) then
    Mutex.protect sh.lock (fun () ->
        let slot = sh.slots.(c) in
        slot.refs <- slot.refs - 1;
        if slot.refs = 0 then begin
          let b =
            match slot.state with
            | Ready (_, bytes) -> bytes
            | Empty | Loading -> 0
          in
          sh.clock <- sh.clock + 1;
          slot.stamp <- sh.clock;
          Queue.push (c, sh.clock) sh.idle;
          sh.idle_count <- sh.idle_count + 1;
          sh.idle_bytes <- sh.idle_bytes + b;
          (* The oldest released chunks beyond count or budget cap are dropped (entries of
             chunks taken again since are stale). *)
          let byte_cap = idle_byte_cap () in
          while
            (not (Queue.is_empty sh.idle))
            && (sh.idle_count > idle_kept ()
               || (sh.idle_count > 1 && sh.idle_bytes > byte_cap))
          do
            let c', stamp = Queue.pop sh.idle in
            let s = sh.slots.(c') in
            if s.refs = 0 && s.stamp = stamp then
              match s.state with
              | Ready (cols, bytes) ->
                  s.state <- Empty;
                  sh.idle_count <- sh.idle_count - 1;
                  sh.idle_bytes <- sh.idle_bytes - bytes;
                  Array.iter (fun (Column.Any c) -> Column.try_destroy c) cols;
                  Scratch.release sh.scratch bytes
              | Empty | Loading -> ()
          done
        end)

(* Every chunk still decoded is dropped (no view is left). *)
let unshare sh =
  Mutex.protect sh.lock (fun () ->
      Array.iter
        (fun s ->
          match s.state with
          | Ready (cols, bytes) ->
              s.state <- Empty;
              Array.iter (fun (Column.Any c) -> Column.try_destroy c) cols;
              Scratch.release sh.scratch bytes
          | Empty | Loading -> ())
        sh.slots;
      Queue.clear sh.idle;
      sh.idle_count <- 0;
      sh.idle_bytes <- 0)

let shared_view sh =
  (* The chunks this view holds. *)
  let held = Int_tbl.create 4 in
  let get c =
    match Int_tbl.find_opt held c with
    | Some cols -> cols
    | None ->
        let cols = acquire sh c in
        Int_tbl.replace held c cols;
        cols
  in
  let drop_before c =
    Int_tbl.filter_map_inplace
      (fun c' cols ->
        if c' < c then begin
          release_chunk sh c';
          None
        end
        else Some cols)
      held
  in
  let release () =
    Int_tbl.iter (fun c _ -> release_chunk sh c) held;
    Int_tbl.reset held
  in
  let n = Array.length sh.firsts in
  let key_positions = List.init (List.length sh.s_keys) Fun.id in
  let seek cols left_keys i =
    (* The last chunk whose first key is below the left key (chunk 0 if none), then the
       first row of that chunk not below it. *)
    let below c =
      Array.length sh.firsts.(c) > 0
      && Keys.compare_pairs cols left_keys sh.firsts.(c) key_positions i 0 > 0
    in
    let lo = ref (-1) and hi = ref (n - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi + 1) / 2 in
      if below mid then lo := mid else hi := mid - 1
    done;
    if !lo < 0 then 0
    else begin
      let c = !lo in
      let chunk = get c in
      let cmp = Keys.compare_pairs cols left_keys chunk sh.s_keys in
      let a = ref 0 and b = ref (length chunk) in
      while !a < !b do
        let mid = (!a + !b) / 2 in
        if cmp i mid > 0 then a := mid + 1 else b := mid
      done;
      sh.s_starts.(c) + !a
    end
  in
  ( {
      rows = sh.s_starts.(n);
      starts = sh.s_starts;
      get;
      drop_before;
      seek = Some seek;
    },
    release )

(* ---- Lookup join ----

   The right side is unique on one int key: each left row has at most one match, found
   in a {!Key_index}. The output follows the left rows, in their order. *)

type lookup = {
  index : Key_index.t;
  gather_right :
    ids_buf:int array ->
    offs_buf:int array ->
    len:int ->
    int array ->
    Column.any array;
      (** Right rows [rows.(0 .. len - 1)], [-1] giving nulls. *)
}

(* The index and the gatherers are only read once built: tasks share them. *)
let lookup_prepare ?out_right kind right_key (chunks : Column.any array array) =
  let unique =
    match kind with Logical.Inner | Logical.Left -> true | _ -> false
  in
  let index =
    Key_index.build_chunks ~unique
      (Array.map
         (fun (cols : Column.any array) ->
           Column.cast Type.Int cols.(right_key))
         chunks)
  in
  (* Right rows by global number, [-1] giving nulls: gathered from the chunks, without
     concatenating them. Only the columns in [out_right] are gathered. *)
  let nchunks = Array.length chunks in
  let out_right =
    match out_right with
    | Some a -> a
    | None -> Array.init (Array.length chunks.(0)) Fun.id
  in
  let cols0 = Array.map (fun col -> chunks.(0).(col)) out_right in
  let starts = Array.make (nchunks + 1) 0 in
  Array.iteri (fun c cols -> starts.(c + 1) <- starts.(c) + length cols) chunks;
  let uniform =
    if nchunks <= 1 then 0
    else
      let l0 = starts.(1) in
      let ok = ref (l0 > 0 && starts.(nchunks) - starts.(nchunks - 1) <= l0) in
      for c = 1 to nchunks - 2 do
        if starts.(c + 1) - starts.(c) <> l0 then ok := false
      done;
      if !ok then l0 else 0
  in
  let chunk_of j =
    let lo = ref 0 and hi = ref (nchunks - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi + 1) / 2 in
      if Array.unsafe_get starts mid <= j then lo := mid else hi := mid - 1
    done;
    !lo
  in
  let total = starts.(nchunks) in
  let gatherers =
    Array.map
      (fun col ->
        let (Column.Any c0) = chunks.(0).(col) in
        let ty = Column.ty c0 in
        let g =
          Column.chunk_gatherer_unchecked
            (Array.map
               (fun (cols : Column.any array) -> Column.cast ty cols.(col))
               chunks)
        in
        fun nulls len ids offsets -> Column.Any (g ~nulls ~len ids offsets))
      out_right
  in
  let gather_right ~ids_buf ~offs_buf ~len rows =
    if Array.length out_right = 0 then [||]
    else if nchunks = 1 then gather_all ~len cols0 rows
    else begin
      let has_null = ref false in
      if uniform > 0 then
        for k = 0 to len - 1 do
          let j = Array.unsafe_get rows k in
          if j < 0 then begin
            has_null := true;
            Array.unsafe_set ids_buf k (-1)
          end
          else begin
            if j >= total then
              invalid_arg "Join_op.gather_right: index out of bounds";
            let c = j / uniform in
            Array.unsafe_set ids_buf k c;
            Array.unsafe_set offs_buf k (j - (c * uniform))
          end
        done
      else
        for k = 0 to len - 1 do
          let j = Array.unsafe_get rows k in
          if j < 0 then begin
            has_null := true;
            Array.unsafe_set ids_buf k (-1)
          end
          else begin
            if j >= total then
              invalid_arg "Join_op.gather_right: index out of bounds";
            let c = chunk_of j in
            Array.unsafe_set ids_buf k c;
            Array.unsafe_set offs_buf k (j - Array.unsafe_get starts c)
          end
        done;
      let nulls = !has_null in
      Array.map (fun g -> g nulls len ids_buf offs_buf) gatherers
    end
  in
  { index; gather_right }

let lookup_sink ?out_left { index; gather_right } kind left_key (sink : Sink.t)
    =
  let project_left =
    match out_left with
    | None -> Fun.id
    | Some ol -> fun cols -> Array.map (fun j -> Array.unsafe_get cols j) ol
  in
  let matches_buf = ref (Engine_buffer.create Engine_buffer.int32 4096) in
  let probes_buf = ref (Engine_buffer.create Engine_buffer.int64 4096) in
  let lrows = Ivec.create () and rrows = Ivec.create () in
  let ids_buf = ref [||] and offs_buf = ref [||] in
  let ensure_matches n =
    if A.dim !matches_buf < n then
      matches_buf := Engine_buffer.create Engine_buffer.int32 n;
    !matches_buf
  in
  let ensure_probes n =
    if A.dim !probes_buf < n then
      probes_buf := Engine_buffer.create Engine_buffer.int64 n;
    !probes_buf
  in
  let ensure_gather_bufs n =
    if Array.length !ids_buf < n then begin
      ids_buf := Array.make n 0;
      offs_buf := Array.make n 0
    end
  in
  let push (b : Batch.t) =
    let key = Column.cast Type.Int b.columns.(left_key) in
    let x = Column.to_int64s key in
    let val_opt = Column.validity key in
    match b.selection with
    | None ->
        let n = b.length in
        if n > 0 then begin
          let m = ensure_matches n in
          Key_index.find_batch index x ~pos:0 ~len:n ~out:m ~dst:0;
          (match val_opt with
          | None -> ()
          | Some v ->
              for i = 0 to n - 1 do
                if A.unsafe_get v i = 0 then A.unsafe_set m i (-1l)
              done);
          match kind with
          | Logical.Semi | Logical.Anti ->
              Ivec.clear lrows;
              Ivec.ensure lrows n;
              let semi = match kind with Logical.Semi -> true | _ -> false in
              for i = 0 to n - 1 do
                if Bool.equal (Int32.to_int (A.unsafe_get m i) >= 0) semi then
                  Ivec.push lrows i
              done;
              push_selection sink
                { b with columns = project_left b.columns }
                lrows
          | Logical.Left ->
              Ivec.clear rrows;
              Ivec.ensure rrows n;
              let ra = rrows.a in
              for i = 0 to n - 1 do
                Array.unsafe_set ra i (Int32.to_int (A.unsafe_get m i))
              done;
              ensure_gather_bufs n;
              sink.push
                {
                  b with
                  columns =
                    Array.append (project_left b.columns)
                      (gather_right ~ids_buf:!ids_buf ~offs_buf:!offs_buf ~len:n
                         ra);
                }
          | Logical.Inner ->
              Ivec.clear lrows;
              Ivec.clear rrows;
              Ivec.ensure lrows n;
              Ivec.ensure rrows n;
              let la = lrows.a and ra = rrows.a in
              let k = ref 0 in
              for i = 0 to n - 1 do
                let r = Int32.to_int (A.unsafe_get m i) in
                if r >= 0 then begin
                  let j = !k in
                  Array.unsafe_set la j i;
                  Array.unsafe_set ra j r;
                  k := j + 1
                end
              done;
              let len = !k in
              if len = n then begin
                ensure_gather_bufs n;
                sink.push
                  {
                    b with
                    columns =
                      Array.append (project_left b.columns)
                        (gather_right ~ids_buf:!ids_buf ~offs_buf:!offs_buf
                           ~len:n ra);
                  }
              end
              else if len > 0 then begin
                ensure_gather_bufs len;
                sink.push
                  {
                    length = len;
                    columns =
                      Array.append
                        (gather_all ~len (project_left b.columns) la)
                        (gather_right ~ids_buf:!ids_buf ~offs_buf:!offs_buf ~len
                           ra);
                    selection = None;
                  }
              end
        end
    | Some sel ->
        let n = A.dim sel in
        if n > 0 then begin
          let pb = ensure_probes n in
          let m = ensure_matches n in
          for k = 0 to n - 1 do
            let i = Int32.to_int (A.unsafe_get sel k) in
            A.unsafe_set pb k (A.unsafe_get x i)
          done;
          Key_index.find_batch index pb ~pos:0 ~len:n ~out:m ~dst:0;
          (match val_opt with
          | None -> ()
          | Some v ->
              for k = 0 to n - 1 do
                let i = Int32.to_int (A.unsafe_get sel k) in
                if A.unsafe_get v i = 0 then A.unsafe_set m k (-1l)
              done);
          match kind with
          | Logical.Semi | Logical.Anti ->
              Ivec.clear lrows;
              Ivec.ensure lrows n;
              let semi = match kind with Logical.Semi -> true | _ -> false in
              for k = 0 to n - 1 do
                if Bool.equal (Int32.to_int (A.unsafe_get m k) >= 0) semi then
                  Ivec.push lrows (Int32.to_int (A.unsafe_get sel k))
              done;
              push_selection sink
                { b with columns = project_left b.columns }
                lrows
          | Logical.Inner | Logical.Left ->
              Ivec.clear lrows;
              Ivec.clear rrows;
              Ivec.ensure lrows n;
              Ivec.ensure rrows n;
              let la = lrows.a and ra = rrows.a in
              let left = match kind with Logical.Left -> true | _ -> false in
              let out_k = ref 0 in
              for k = 0 to n - 1 do
                let r = Int32.to_int (A.unsafe_get m k) in
                if r >= 0 || left then begin
                  let j = !out_k in
                  Array.unsafe_set la j (Int32.to_int (A.unsafe_get sel k));
                  Array.unsafe_set ra j r;
                  out_k := j + 1
                end
              done;
              let len = !out_k in
              if len > 0 then begin
                ensure_gather_bufs len;
                sink.push
                  {
                    length = len;
                    columns =
                      Array.append
                        (gather_all ~len (project_left b.columns) la)
                        (gather_right ~ids_buf:!ids_buf ~offs_buf:!offs_buf ~len
                           ra);
                    selection = None;
                  }
              end
        end
  in
  { sink with push }

let lookup_free l = Key_index.free l.index

let lookup_join kind left_key right_key chunks sink =
  lookup_sink (lookup_prepare kind right_key chunks) kind left_key sink

(* ---- Partitioned lookup join ----

   When the right side does not fit in the memory budget (its store spilled): it is
   sorted by its key (unless it already is), and cut into ranges of keys whose rows fit
   in half the budget. Left rows are numbered (a sequence column), routed to the
   partition of their key, and spilled there in their order. Each partition is then
   joined in memory, its output spilled; the outputs, each in sequence order, are merged
   on the sequence number, which restores the order of the left input (Strategy B of
   the design note, with a loser tree). *)

(* Rows of the chunks, as one chunk. *)
let concat_chunks (types : Type.any array) (chunks : Column.any array list) =
  match chunks with
  | [ c ] -> c
  | _ ->
      let chunks = Array.of_list chunks in
      Array.mapi
        (fun j (Type.Any ty) ->
          (* The chunks' dictionary if they share one (never adding to a shared one:
             this runs on several domains). *)
          let dicts =
            Array.map
              (fun (cols : Column.any array) ->
                match cols.(j) with Column.Any c -> Column.dict c)
              chunks
          in
          let dict =
            if
              Array.length dicts > 0
              && Array.for_all
                   (fun d ->
                     match (d, dicts.(0)) with
                     | Some a, Some b -> a == b
                     | _ -> false)
                   dicts
            then dicts.(0)
            else None
          in
          let total =
            Array.fold_left (fun n c -> n + Store.columns_length c) 0 chunks
          in
          let b = Column.Builder.create ~capacity:total ?dict ty in
          Array.iter
            (fun (cols : Column.any array) ->
              let c = Column.cast ty cols.(j) in
              Column.Builder.append b c ~pos:0 ~len:(Column.length c))
            chunks;
          Column.Any (Column.Builder.finish b))
        types

let int_column (cols : Column.any array) k = Column.cast Type.Int cols.(k)

(* The first and last keys of a chunk ([min_int] for null: nulls sort first). *)
let key_range (cols : Column.any array) key =
  let c = int_column cols key in
  let n = Column.length c in
  let at i = if Column.is_null c i then min_int else Column.get c i in
  (at 0, at (n - 1))

let sorted_by_key store key =
  let ok = ref true and prev = ref min_int in
  Store.iter store (fun cols ->
      let c = int_column cols key in
      for i = 0 to Column.length c - 1 do
        let v = if Column.is_null c i then min_int else Column.get c i in
        if v < !prev then ok := false;
        prev := v
      done);
  !ok

type part_macro_scratch = {
  mutable part_ids : B.int32s;
  mutable counts : B.int32s;
}

let part_macro_dls =
  Domain.DLS.new_key (fun () ->
      { part_ids = B.create B.int32 0; counts = B.create B.int32 0 })

let dedup_sorted_keys ~scratch ~batch_size (build : Store.t) right_key =
  let dedup = Store.create scratch [| Type.Any Type.Int |] in
  let bld = ref (Column.Builder.create ~capacity:batch_size Type.Int) in
  let has_prev = ref false and prev = ref min_int in
  let flush_bld () =
    if Column.Builder.length !bld > 0 then begin
      let col = Column.Builder.finish !bld in
      bld := Column.Builder.create ~capacity:batch_size Type.Int;
      Store.add_columns dedup [| Column.Any col |]
    end
  in
  let push_col (kc : int Column.t) =
    let n = Column.length kc in
    let kval = Column.validity kc in
    match Column.data kc with
    | Column.Ints xs ->
        for i = 0 to n - 1 do
          let valid =
            match kval with None -> true | Some v -> A.unsafe_get v i <> 0
          in
          if valid then begin
            let v = Int64.to_int (A.unsafe_get xs i) in
            if (not !has_prev) || v <> !prev then begin
              has_prev := true;
              prev := v;
              Column.Builder.add_int !bld v;
              if Column.Builder.length !bld >= batch_size then flush_bld ()
            end
          end
        done
    | Column.Ints32 xs ->
        for i = 0 to n - 1 do
          let valid =
            match kval with None -> true | Some v -> A.unsafe_get v i <> 0
          in
          if valid then begin
            let v = Int32.to_int (A.unsafe_get xs i) in
            if (not !has_prev) || v <> !prev then begin
              has_prev := true;
              prev := v;
              Column.Builder.add_int !bld v;
              if Column.Builder.length !bld >= batch_size then flush_bld ()
            end
          end
        done
  in
  let nchunks = Store.chunk_count build in
  for c = 0 to nchunks - 1 do
    let cols = Store.read_columns build c [ right_key ] in
    push_col (int_column cols 0);
    if not (Store.resident build c) then
      Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols
  done;
  flush_bld ();
  Store.free build;
  dedup

let lookup_join_partitioned ?(sorted = false) ?out_left ?out_right ~batch_size
    ~scratch ~budget kind left_key right_key (left_types : Type.any array)
    (right_types : Type.any array) (build : Store.t) (sink : Sink.t) =
  let is_semi_anti =
    match kind with Logical.Semi | Logical.Anti -> true | _ -> false
  in
  (* The build side in key order (known, or checked). For Semi/Anti on unsorted inputs,
     sort only the key column and drop NULLs/duplicates on the fly so skewed keys never
     bloat or overflow a partition's 32-bit Key_index. *)
  let build, right_types, right_key =
    if sorted || sorted_by_key build right_key then
      (build, right_types, right_key)
    else if is_semi_anti then begin
      let key_types = [| Type.Any Type.Int |] in
      let dedup = Store.create scratch key_types in
      let bld = ref (Column.Builder.create ~capacity:batch_size Type.Int) in
      let has_prev = ref false and prev = ref min_int in
      let flush_bld () =
        if Column.Builder.length !bld > 0 then begin
          let col = Column.Builder.finish !bld in
          bld := Column.Builder.create ~capacity:batch_size Type.Int;
          Store.add_columns dedup [| Column.Any col |]
        end
      in
      let s =
        Sort_op.sort ~batch_size ~scratch ~keys:[ 0 ] key_types
          {
            push =
              (fun (b : Batch.t) ->
                let b = Keys.compact b in
                let kc = int_column b.columns 0 in
                let n = Column.length kc in
                let kval = Column.validity kc in
                match Column.data kc with
                | Column.Ints xs ->
                    for i = 0 to n - 1 do
                      let valid =
                        match kval with
                        | None -> true
                        | Some v -> A.unsafe_get v i <> 0
                      in
                      if valid then begin
                        let v = Int64.to_int (A.unsafe_get xs i) in
                        if (not !has_prev) || v <> !prev then begin
                          has_prev := true;
                          prev := v;
                          Column.Builder.add_int !bld v;
                          if Column.Builder.length !bld >= batch_size then
                            flush_bld ()
                        end
                      end
                    done
                | Column.Ints32 xs ->
                    for i = 0 to n - 1 do
                      let valid =
                        match kval with
                        | None -> true
                        | Some v -> A.unsafe_get v i <> 0
                      in
                      if valid then begin
                        let v = Int32.to_int (A.unsafe_get xs i) in
                        if (not !has_prev) || v <> !prev then begin
                          has_prev := true;
                          prev := v;
                          Column.Builder.add_int !bld v;
                          if Column.Builder.length !bld >= batch_size then
                            flush_bld ()
                        end
                      end
                    done);
            finish = flush_bld;
          }
      in
      let nchunks = Store.chunk_count build in
      for c = 0 to nchunks - 1 do
        let cols = Store.read_columns build c [ right_key ] in
        s.push
          {
            Batch.length = Store.columns_length cols;
            columns = cols;
            selection = None;
          }
      done;
      s.finish ();
      Store.free build;
      (dedup, key_types, 0)
    end
    else begin
      let sorted = Store.create scratch right_types in
      let s =
        Sort_op.sort ~batch_size ~scratch ~keys:[ right_key ] right_types
          { push = Store.add sorted; finish = ignore }
      in
      Store.iter build (fun cols ->
          s.push
            {
              Batch.length = Store.columns_length cols;
              columns = cols;
              selection = None;
            });
      s.finish ();
      Store.free build;
      (sorted, right_types, right_key)
    end
  in
  let d = Engine_pool.Pool.domains () in
  (* Partitions: consecutive chunks of at most [budget / (2 * domains)] bytes with their index, cut where the key
     increases strictly, so that each key is in one partition. *)
  let rec plan_partitions ~can_dedup build right_types right_key =
    let chunks = Store.chunk_count build in
    let firsts = Array.make chunks 0
    and lasts = Array.make chunks 0
    and sizes = Array.make chunks 0 in
    let chunk_lens = Store.chunk_lengths build in
    let fixed_bytes =
      let ok = ref true and sum = ref 0 in
      Array.iter
        (fun (Type.Any ty) ->
          match ty with
          | Type.Int | Type.Float -> sum := !sum + 8
          | Type.Bool -> sum := !sum + 1
          | Type.String -> sum := !sum + 4
          | Type.List _ -> ok := false)
        right_types;
      if !ok then Some (!sum + Array.length right_types) else None
    in
    (match (Store.table_key_zone build right_key, fixed_bytes) with
    | Some zone_of, Some est_row_bytes ->
        (* Stored table with fixed-width columns: sample first and last chunks for exact
           decoded width (catching Ints32 -> Ints widening on Planet IDs > 2^31), then read
           partition boundaries from column-file zone maps without decoding further pages. *)
        let sample_chunk c =
          if c >= 0 && c < chunks && chunk_lens.(c) > 0 then begin
            let cols = Store.read build c in
            let b =
              max 1
                ((Store.columns_bytes cols + chunk_lens.(c) - 1)
                / chunk_lens.(c))
            in
            if not (Store.resident build c) then
              Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols;
            b
          end
          else est_row_bytes
        in
        let row_bytes =
          if chunks > 1 then max (sample_chunk 0) (sample_chunk (chunks - 1))
          else sample_chunk 0
        in
        let zones = Array.init chunks zone_of in
        let unknown_ids = ref [] in
        for c = 0 to chunks - 1 do
          sizes.(c) <- chunk_lens.(c) * (row_bytes + Key_index.bytes_per_row);
          match Array.unsafe_get zones c with
          | Table.Unknown -> unknown_ids := c :: !unknown_ids
          | _ -> ()
        done;
        let unknown_arr = Array.of_list (List.rev !unknown_ids) in
        let nu = Array.length unknown_arr in
        if nu > 1 && Engine_pool.Pool.parallel () then
          Engine_pool.Pool.iter ~n:nu (fun k ->
              let c = Array.unsafe_get unknown_arr k in
              let cols = Store.read_columns build c [ right_key ] in
              let a, b = key_range cols 0 in
              if not (Store.resident build c) then
                Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols;
              firsts.(c) <- a;
              lasts.(c) <- b)
        else
          for k = 0 to nu - 1 do
            let c = Array.unsafe_get unknown_arr k in
            let cols = Store.read_columns build c [ right_key ] in
            let a, b = key_range cols 0 in
            if not (Store.resident build c) then
              Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols;
            firsts.(c) <- a;
            lasts.(c) <- b
          done;
        let prev_all_null = ref true in
        for c = 0 to chunks - 1 do
          match Array.unsafe_get zones c with
          | Table.No_value ->
              firsts.(c) <- min_int;
              lasts.(c) <- min_int
          | Table.Range (mn, mx) ->
              if c = 0 then begin
                firsts.(c) <- min_int;
                lasts.(c) <- Int64.to_int mx
              end
              else if not !prev_all_null then begin
                firsts.(c) <- Int64.to_int mn;
                lasts.(c) <- Int64.to_int mx
              end
              else begin
                let cols = Store.read_columns build c [ right_key ] in
                let a, b = key_range cols 0 in
                if not (Store.resident build c) then
                  Array.iter
                    (fun (Column.Any col) -> Column.try_destroy col)
                    cols;
                firsts.(c) <- a;
                lasts.(c) <- b
              end;
              prev_all_null := false
          | Table.Unknown -> if lasts.(c) > min_int then prev_all_null := false
        done
    | _ ->
        Engine_pool.Pool.iter ~n:chunks (fun c ->
            let cols = Store.read build c in
            let a, b = key_range cols right_key in
            firsts.(c) <- a;
            lasts.(c) <- b;
            sizes.(c) <-
              Store.columns_bytes cols
              + (Key_index.bytes_per_row * Store.columns_length cols);
            if not (Store.resident build c) then
              Array.iter (fun (Column.Any col) -> Column.try_destroy col) cols));
    let total_build = Array.fold_left ( + ) 0 sizes in
    let target_by_d = max 1 (budget * 2 / (5 * d)) in
    (* Scale [max_parts] up to 2048 for Planet-scale builds and 32-64+ core servers
       (safe because Scratch.writer pools FDs) so partitions still fit [target_by_d]
       without throttling [max_conc]. *)
    let max_parts =
      max 256
        (min 2048 (max (4 * d) ((total_build + target_by_d - 1) / target_by_d)))
    in
    (* Aim for at least ~2 * d partitions when partitioning so LPT scheduling avoids
       single-wave tail stragglers across domains while staying below [max_parts]. *)
    let target_bal =
      if d > 1 && total_build > target_by_d then
        min target_by_d (max (8 lsl 20) (total_build / (2 * d)))
      else target_by_d
    in
    let target_by_cap = (total_build + max_parts - 1) / max_parts in
    let target =
      max 1 (min (max 1 (budget / 2)) (max target_bal target_by_cap))
    in
    (* Keep every partition well below Key_index's 2^31 - 1 row-index ceiling even on
       high-RAM Planet servers. *)
    let max_part_rows = 1_000_000_000 in
    let cuts = ref [ 0 ]
    and acc = ref 0
    and acc_rows = ref 0
    and uncut_overflow = ref false in
    for c = 0 to chunks - 1 do
      if
        c > 0
        && (!acc + sizes.(c) > target
           || !acc_rows + chunk_lens.(c) > max_part_rows)
      then
        if firsts.(c) > lasts.(c - 1) then begin
          cuts := c :: !cuts;
          acc := 0;
          acc_rows := 0
        end
        else if
          !acc_rows + chunk_lens.(c) > max_part_rows
          || !acc + sizes.(c) > max (2 * target) (budget / 2)
        then uncut_overflow := true;
      acc := !acc + sizes.(c);
      acc_rows := !acc_rows + chunk_lens.(c)
    done;
    if !uncut_overflow && can_dedup && is_semi_anti then
      let dedup = dedup_sorted_keys ~scratch ~batch_size build right_key in
      plan_partitions ~can_dedup:false dedup [| Type.Any Type.Int |] 0
    else
      ( build,
        right_types,
        right_key,
        chunks,
        firsts,
        Array.of_list (List.rev !cuts),
        max_parts,
        target )
  in
  let build, right_types, right_key, chunks, firsts, cuts, max_parts, target =
    plan_partitions ~can_dedup:true build right_types right_key
  in
  let parts = Array.length cuts in
  (* Cap concurrent active partitions when [target] grew above [budget * 2 / (5 * d)]
     so capping [parts <= 256] on high-core Planet runs never overshoots RAM. *)
  let max_conc = max 1 (min d (budget * 2 / (5 * target))) in
  (* Headroom reserved for [min parts max_conc] concurrent partitions during the join phase
     so in-memory probe/output chunks never starve concurrent [Key_index] builds. *)
  let join_headroom = min (budget * 2 / 5) (min parts max_conc * target) in
  (* Lower key bound of each partition (the first is open). *)
  let lower_buf = B.create B.int64 parts in
  for p = 0 to parts - 1 do
    A.unsafe_set lower_buf p
      (Int64.of_int (if p = 0 then min_int else firsts.(cuts.(p))))
  done;
  let counts_buf = B.create B.int32 parts in
  let part_ids_buf = ref (B.create B.int32 0) in
  (* Probe rows, numbered, per partition: scattered directly into per-partition builders
     (eliminating per-batch intermediate gathered columns and [concat_chunks] copies). *)
  let probe_types = Array.append left_types [| Type.Any Type.Int |] in
  let probes = Array.init parts (fun _ -> Store.create scratch probe_types) in
  let part_builders = Array.make parts None in
  let pending_rows = Array.make parts 0 in
  let pending_bytes = Array.make parts 0 in
  let part_rows = Array.init parts (fun _ -> Ivec.create ()) in
  let has_list_probe =
    Array.exists
      (fun (Type.Any ty) -> match ty with Type.List _ -> true | _ -> false)
      probe_types
  in
  let probe_row_bytes = max 8 (8 * Array.length probe_types) in
  let probe_flush_bytes =
    max (64 lsl 10) (min Store.disk_chunk_bytes (budget / max 1 (16 * parts)))
  in
  let min_flush_rows = if has_list_probe then 256 else min batch_size 1024 in
  let probe_flush_rows =
    max min_flush_rows (min 65_536 (probe_flush_bytes / probe_row_bytes))
  in
  let builder_cap = max 256 (min batch_size probe_flush_rows) in
  let get_builders p (cols : Column.any array) =
    match Array.unsafe_get part_builders p with
    | Some bs -> bs
    | None ->
        let bs =
          Array.mapi
            (fun j (Type.Any ty) ->
              let dict = match cols.(j) with Column.Any c -> Column.dict c in
              Column.Builder.Any
                (Column.Builder.create ~capacity:builder_cap ?dict ty))
            probe_types
        in
        Array.unsafe_set part_builders p (Some bs);
        bs
  in
  let flush p =
    match Array.unsafe_get part_builders p with
    | Some bs when Array.unsafe_get pending_rows p > 0 ->
        let chunk =
          Array.map
            (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b))
            bs
        in
        Array.unsafe_set part_builders p None;
        Array.unsafe_set pending_rows p 0;
        Array.unsafe_set pending_bytes p 0;
        if Budget.available () < join_headroom then begin
          Store.spill_destroy probes.(p);
          Store.add_to_disk_destroy probes.(p) chunk
        end
        else Store.add_columns probes.(p) chunk
    | _ -> ()
  in
  (* On multiple domains, buffer a macro-batch of probe batches and run key partitioning,
     row scattering, per-partition builder appends, and probe spills in parallel across
     domains while keeping exact ascending sequence order in every partition. *)
  let macro_target_rows = d * 262_144 in
  let macro_target_bytes =
    max (1 lsl 20) (min (max (64 lsl 20) (d * (8 lsl 20))) (budget / 16))
  in
  let macro_buf = ref [] and macro_rows = ref 0 and macro_bytes = ref 0 in
  let macro_in_flight : unit Engine_pool.Pool.promise option ref = ref None in
  let await_macro () =
    match !macro_in_flight with
    | None -> ()
    | Some p ->
        macro_in_flight := None;
        Engine_pool.Pool.await p
  in
  let run_macro items =
    let nb = Array.length items in
    let item_cols = Array.make nb [||] in
    let item_offs = Array.make nb [||] in
    let item_scatter = Array.make nb [||] in
    Engine_pool.Pool.iter ~n:nb (fun bi ->
        let cols_in, base, n = items.(bi) in
        let numbers = Engine_buffer.create Engine_buffer.int64 n in
        for i = 0 to n - 1 do
          A.unsafe_set numbers i (Int64.of_int (base + i))
        done;
        let cols =
          Array.append cols_in [| Column.Any (Column.of_ints numbers) |]
        in
        let key = int_column cols left_key in
        let val_opt = Column.validity key in
        let ms = Domain.DLS.get part_macro_dls in
        let part_ids =
          if B.length ms.part_ids >= n then ms.part_ids
          else if n <= 131_072 then begin
            let b =
              B.create B.int32 (max n (max 4096 (2 * B.length ms.part_ids)))
            in
            ms.part_ids <- b;
            b
          end
          else B.create B.int32 n
        in
        let counts =
          if B.length ms.counts >= parts then ms.counts
          else if parts <= 65_536 then begin
            let b =
              B.create B.int32 (max parts (max 64 (2 * B.length ms.counts)))
            in
            ms.counts <- b;
            b
          end
          else B.create B.int32 parts
        in
        for p = 0 to parts - 1 do
          A.unsafe_set counts p 0l
        done;
        (match Column.data key with
        | Column.Ints x ->
            Engine_kernels.Active.partition_keys_i64 ~keys:x ~valid:val_opt
              ~len:n ~lower:lower_buf ~parts ~part_ids ~counts
        | Column.Ints32 x ->
            Engine_kernels.Active.partition_keys_i32 ~keys:x ~valid:val_opt
              ~len:n ~lower:lower_buf ~parts ~part_ids ~counts);
        let offs = Array.make (parts + 1) 0 in
        let cur = Array.make parts 0 in
        let s = ref 0 in
        for p = 0 to parts - 1 do
          Array.unsafe_set offs p !s;
          Array.unsafe_set cur p !s;
          s := !s + Int32.to_int (A.unsafe_get counts p)
        done;
        Array.unsafe_set offs parts !s;
        let scatter = Array.make n 0 in
        for i = 0 to n - 1 do
          let p = Int32.to_int (A.unsafe_get part_ids i) in
          let k = Array.unsafe_get cur p in
          Array.unsafe_set scatter k i;
          Array.unsafe_set cur p (k + 1)
        done;
        item_cols.(bi) <- cols;
        item_offs.(bi) <- offs;
        item_scatter.(bi) <- scatter);
    (item_cols, item_offs, item_scatter)
  in
  let apply_macro nb item_cols item_offs item_scatter =
    let item_col_bytes =
      Array.init nb (fun bi ->
          Store.columns_bytes (Array.unsafe_get item_cols bi))
    and item_col_lens =
      Array.init nb (fun bi ->
          Store.columns_length (Array.unsafe_get item_cols bi))
    in
    Engine_pool.Pool.iter ~n:parts (fun p ->
        let iv = Array.unsafe_get part_rows p in
        for bi = 0 to nb - 1 do
          let offs = Array.unsafe_get item_offs bi in
          let s0 = Array.unsafe_get offs p in
          let cnt = Array.unsafe_get offs (p + 1) - s0 in
          if cnt > 0 then begin
            if cnt > Array.length iv.a then
              iv.a <- Array.make (max cnt (2 * Array.length iv.a)) 0;
            Array.blit (Array.unsafe_get item_scatter bi) s0 iv.a 0 cnt;
            let cols = Array.unsafe_get item_cols bi in
            let bs = get_builders p cols in
            let ncols = Array.length cols in
            for j = 0 to ncols - 1 do
              let (Column.Builder.Any bld) = Array.unsafe_get bs j in
              Column.Builder.append_rows bld
                (Column.cast (Column.Builder.ty bld) (Array.unsafe_get cols j))
                iv.a cnt
            done;
            let nr = Array.unsafe_get pending_rows p + cnt in
            let col_len = Array.unsafe_get item_col_lens bi in
            let added_b =
              max (cnt * probe_row_bytes)
                (if col_len > 0 then
                   Array.unsafe_get item_col_bytes bi * cnt / col_len
                 else 0)
            in
            let nb_p = Array.unsafe_get pending_bytes p + added_b in
            Array.unsafe_set pending_rows p nr;
            Array.unsafe_set pending_bytes p nb_p;
            if nr >= probe_flush_rows || nb_p >= probe_flush_bytes then flush p
          end
        done);
    (* Destroy the temporary sequence-number Bigarrays allocated for this macro-batch
       (all values were copied into per-partition builders above). *)
    for bi = 0 to nb - 1 do
      let cols = Array.unsafe_get item_cols bi in
      let last_c = Array.length cols - 1 in
      if last_c >= 0 then
        match Array.unsafe_get cols last_c with
        | Column.Any c -> Column.try_destroy c
    done
  in
  let flush_macro () =
    if not (List.is_empty !macro_buf) then begin
      let items = Array.of_list (List.rev !macro_buf) in
      let nb = Array.length items in
      macro_buf := [];
      macro_rows := 0;
      macro_bytes := 0;
      (* Overlap scanning/decoding the next macro-batch with scattering & spilling the
         current one; awaiting [prev] before touching [part_builders]/[probes] preserves
         exact deterministic order. *)
      await_macro ();
      macro_in_flight :=
        Some
          (Engine_pool.Pool.async (fun () ->
               let item_cols, item_offs, item_scatter = run_macro items in
               apply_macro nb item_cols item_offs item_scatter))
    end
  in
  Scratch.on_cleanup scratch (fun () -> try await_macro () with _ -> ());
  let seq = ref 0 in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      let base = !seq in
      seq := base + n;
      if parts = 1 then begin
        let numbers = Engine_buffer.create Engine_buffer.int64 n in
        for i = 0 to n - 1 do
          A.unsafe_set numbers i (Int64.of_int (base + i))
        done;
        let cols =
          Array.append b.columns [| Column.Any (Column.of_ints numbers) |]
        in
        Store.add_columns probes.(0) cols
      end
      else if Engine_pool.Pool.parallel () then begin
        macro_buf := (b.columns, base, n) :: !macro_buf;
        macro_rows := !macro_rows + n;
        macro_bytes := !macro_bytes + Store.columns_bytes b.columns;
        if
          !macro_rows >= macro_target_rows || !macro_bytes >= macro_target_bytes
        then flush_macro ()
      end
      else begin
        let numbers = Engine_buffer.create Engine_buffer.int64 n in
        for i = 0 to n - 1 do
          A.unsafe_set numbers i (Int64.of_int (base + i))
        done;
        let cols =
          Array.append b.columns [| Column.Any (Column.of_ints numbers) |]
        in
        let key = int_column cols left_key in
        let val_opt = Column.validity key in
        if B.length !part_ids_buf < n then part_ids_buf := B.create B.int32 n;
        let part_ids = !part_ids_buf in
        for p = 0 to parts - 1 do
          A.unsafe_set counts_buf p 0l
        done;
        (match Column.data key with
        | Column.Ints x ->
            Engine_kernels.Active.partition_keys_i64 ~keys:x ~valid:val_opt
              ~len:n ~lower:lower_buf ~parts ~part_ids ~counts:counts_buf
        | Column.Ints32 x ->
            Engine_kernels.Active.partition_keys_i32 ~keys:x ~valid:val_opt
              ~len:n ~lower:lower_buf ~parts ~part_ids ~counts:counts_buf);
        for p = 0 to parts - 1 do
          let iv = Array.unsafe_get part_rows p in
          let c = Int32.to_int (A.unsafe_get counts_buf p) in
          if c > Array.length iv.a then
            iv.a <- Array.make (max c (2 * Array.length iv.a)) 0;
          iv.n <- 0
        done;
        for i = 0 to n - 1 do
          let p = Int32.to_int (A.unsafe_get part_ids i) in
          let iv = Array.unsafe_get part_rows p in
          let k = iv.n in
          Array.unsafe_set iv.a k i;
          iv.n <- k + 1
        done;
        let ncols = Array.length cols in
        let col_bytes = Store.columns_bytes cols in
        for p = 0 to parts - 1 do
          let iv = Array.unsafe_get part_rows p in
          if iv.n > 0 then begin
            let bs = get_builders p cols in
            for j = 0 to ncols - 1 do
              let (Column.Builder.Any bld) = Array.unsafe_get bs j in
              Column.Builder.append_rows bld
                (Column.cast (Column.Builder.ty bld) (Array.unsafe_get cols j))
                iv.a iv.n
            done;
            let nr = Array.unsafe_get pending_rows p + iv.n in
            let added_b =
              max (iv.n * probe_row_bytes) (col_bytes * iv.n / max 1 n)
            in
            let nb_p = Array.unsafe_get pending_bytes p + added_b in
            Array.unsafe_set pending_rows p nr;
            Array.unsafe_set pending_bytes p nb_p;
            if nr >= probe_flush_rows || nb_p >= probe_flush_bytes then flush p
          end
        done
      end
    end
  in
  let finish () =
    let width = Array.length left_types in
    let out_left = Option.value out_left ~default:(Array.init width Fun.id) in
    let out_right =
      Option.value out_right
        ~default:
          (match kind with
          | Logical.Semi | Logical.Anti -> [||]
          | Logical.Inner | Logical.Left ->
              Array.init (Array.length right_types) Fun.id)
    in
    let ol = Array.length out_left in
    let out_left_with_seq = Array.append out_left [| width |] in
    let out_left_types = Array.map (fun j -> left_types.(j)) out_left in
    let out_right_types = Array.map (fun j -> right_types.(j)) out_right in
    let out_types =
      match kind with
      | Logical.Inner | Logical.Left ->
          Array.concat
            [ out_left_types; out_right_types; [| Type.Any Type.Int |] ]
      | Logical.Semi | Logical.Anti ->
          Array.append out_left_types [| Type.Any Type.Int |]
    in
    let last = Array.length out_types - 1 in
    let outputs =
      Array.init parts (fun _ ->
          Store.create ~first_keys:[ last ] scratch out_types)
    in
    let total_out_bytes = Atomic.make 0 in
    (* Size per-partition output chunks to match [Sort_op.merge_runs]'s [default_fan_in]
       ([budget / (4 * (d + 1) * avg_chunk_bytes)]) so final merges stay single-pass
       whenever memory permits while keeping <= 1 boundary chunk per active run in budget. *)
    let out_chunk_bytes =
      if parts <= 1 then Store.disk_chunk_bytes
      else
        let merge_fan_in = min parts max_parts in
        min Store.disk_chunk_bytes
          (max (128 lsl 10) (budget / (4 * (d + 1) * merge_fan_in)))
    in
    let conc_lock = Mutex.create ()
    and conc_cond = Condition.create ()
    and conc_active = ref 0 in
    let with_part_slot f =
      if max_conc >= d || not (Engine_pool.Pool.parallel ()) then f ()
      else begin
        Mutex.lock conc_lock;
        while !conc_active >= max_conc do
          Condition.wait conc_cond conc_lock
        done;
        incr conc_active;
        Mutex.unlock conc_lock;
        Fun.protect
          ~finally:(fun () ->
            Mutex.lock conc_lock;
            decr conc_active;
            Condition.signal conc_cond;
            Mutex.unlock conc_lock)
          f
      end
    in
    Fun.protect
      ~finally:(fun () ->
        (try await_macro () with _ -> ());
        Array.iter Store.free probes;
        Array.iter Store.free outputs;
        Store.free build)
      (fun () ->
        flush_macro ();
        await_macro ();
        Engine_pool.Pool.iter ~n:parts (fun p -> flush p);
        (* The probe rows held in memory took the budget while the left input came: they
           go to disk when the partitions joined at once ([domains] of them, each forced
           in the budget) would not fit beside them. *)
        if Budget.available () < join_headroom then
          Engine_pool.Pool.iter ~n:parts (fun p ->
              if parts > 1 then Store.spill_destroy probes.(p)
              else Store.spill probes.(p));
        Engine_pool.Pool.iter ~n:parts (fun p ->
            ignore (Store.chunk_count probes.(p) : int));
        (* Partitions are independent: schedule largest probe partitions first (LPT) so
           heavy partitions do not become tail stragglers, gated to at most [max_conc]
           concurrent active partitions when partitions were capped at 256. *)
        let part_order = Array.init parts Fun.id in
        Array.sort
          (fun a b ->
            let c =
              Int.compare (Store.length probes.(b)) (Store.length probes.(a))
            in
            if c <> 0 then c else Int.compare a b)
          part_order;
        Engine_pool.Pool.iter ~n:parts (fun idx ->
            let p = Array.unsafe_get part_order idx in
            if Store.length probes.(p) > 0 then
              with_part_slot (fun () ->
                  let stop = if p + 1 < parts then cuts.(p + 1) else chunks in
                  (* The partition's chunks as they are (lookup_join gathers from several): a
               concatenated copy doubled the memory of each partition joined. Its rows
               and their index are counted. *)
                  let right, right_owned =
                    if chunks = 0 then
                      (* An empty right side (partitioned only because other operators held
                   more than the budget): one empty chunk, as when not partitioned. *)
                      ([| Store.to_columns build |], [| false |])
                    else
                      let len = stop - cuts.(p) in
                      let owned = Array.make len false in
                      let arr =
                        Array.init len (fun k ->
                            let ci = cuts.(p) + k in
                            owned.(k) <- not (Store.resident build ci);
                            Store.read build ci)
                      in
                      (arr, owned)
                  in
                  let destroy_right () =
                    for k = 0 to Array.length right - 1 do
                      if right_owned.(k) then
                        Array.iter
                          (fun (Column.Any c) -> Column.try_destroy c)
                          right.(k)
                    done
                  in
                  let bytes =
                    Array.fold_left
                      (fun n cols ->
                        n + Store.columns_bytes cols
                        + (Key_index.bytes_per_row * Store.columns_length cols))
                      0 right
                  in
                  Scratch.force ~site:"lookup partition" scratch bytes;
                  let out_buf = ref []
                  and out_bytes = ref 0
                  and owned_probes = ref [] in
                  let destroy_cols (cs : Column.any array) =
                    Array.iter (fun (Column.Any c) -> Column.try_destroy c) cs
                  in
                  let flush_out () =
                    let ops = !owned_probes in
                    owned_probes := [];
                    if not (List.is_empty !out_buf) then begin
                      let batches = List.rev !out_buf in
                      let multi =
                        match batches with _ :: _ :: _ -> true | _ -> false
                      in
                      let chunk = concat_chunks out_types batches in
                      let cb = Store.columns_bytes chunk in
                      ignore (Atomic.fetch_and_add total_out_bytes cb : int);
                      out_buf := [];
                      out_bytes := 0;
                      let spill_now = Budget.available () < join_headroom in
                      if spill_now then
                        begin if multi then begin
                          Store.add_to_disk_destroy outputs.(p) chunk;
                          List.iter destroy_cols ops
                        end
                        else begin
                          Store.add_to_disk outputs.(p) chunk;
                          (* Destroy freshly gathered right columns + disk-decoded probes. *)
                          (match kind with
                          | Logical.Inner | Logical.Left ->
                              for j = ol to Array.length chunk - 2 do
                                match Array.unsafe_get chunk j with
                                | Column.Any c -> Column.try_destroy c
                              done
                          | Logical.Semi | Logical.Anti -> ());
                          List.iter destroy_cols ops
                        end
                        end
                      else begin
                        Store.add_columns outputs.(p) chunk;
                        if multi then List.iter destroy_cols ops
                      end
                    end
                    else List.iter destroy_cols ops
                  in
                  let prep = lookup_prepare ~out_right kind right_key right in
                  Fun.protect
                    ~finally:(fun () ->
                      lookup_free prep;
                      destroy_right ();
                      Scratch.release scratch bytes)
                    (fun () ->
                      let join =
                        lookup_sink ~out_left:out_left_with_seq prep kind
                          left_key
                          {
                            push =
                              (fun (o : Batch.t) ->
                                let o = Keys.compact o in
                                (* Move the sequence column (at index [ol]) last. *)
                                let cols =
                                  match kind with
                                  | Logical.Semi | Logical.Anti -> o.columns
                                  | Logical.Inner | Logical.Left ->
                                      let n = Array.length o.columns in
                                      Array.init n (fun j ->
                                          if j < ol then o.columns.(j)
                                          else if j = n - 1 then o.columns.(ol)
                                          else o.columns.(j + 1))
                                in
                                out_buf := cols :: !out_buf;
                                out_bytes :=
                                  !out_bytes + Store.columns_bytes cols;
                                if !out_bytes >= out_chunk_bytes then
                                  flush_out ());
                            finish = ignore;
                          }
                      in
                      let n_probe_chunks = Store.chunk_count probes.(p) in
                      let last_probe_advised = ref 0 in
                      for ci = 0 to n_probe_chunks - 1 do
                        let is_disk = not (Store.resident probes.(p) ci) in
                        let cols = Store.read probes.(p) ci in
                        if is_disk then owned_probes := cols :: !owned_probes;
                        join.push
                          {
                            Batch.length = Store.columns_length cols;
                            columns = cols;
                            selection = None;
                          };
                        if ci > 0 then
                          Store.advise_before probes.(p) ci last_probe_advised
                      done;
                      flush_out ();
                      Store.free probes.(p));
                  if Budget.available () < join_headroom then
                    if parts > 1 then Store.spill_destroy outputs.(p)
                    else Store.spill outputs.(p)));
        (* If in-memory partition outputs consumed over 40% of the budget, spill
           enough of them (in parallel when several) to restore 75% headroom
           for parallel merging and downstream table writers without overshooting
           anon RSS. *)
        (match Settings.memory () with
        | Some m
          when Engine_pool.Pool.parallel ()
               && parts > 1
               && Budget.available () < m * 3 / 5 ->
            let need = ref ((m * 3 / 4) - Budget.available ()) in
            let to_spill = ref [] in
            for p = 0 to parts - 1 do
              if !need > 0 then begin
                let mb = Store.memory_bytes outputs.(p) in
                if mb > 0 then begin
                  to_spill := p :: !to_spill;
                  need := !need - mb
                end
              end
            done;
            let ps = Array.of_list (List.rev !to_spill) in
            if Array.length ps = 1 then Store.spill_destroy outputs.(ps.(0))
            else if Array.length ps > 1 then
              Engine_pool.Pool.iter ~n:(Array.length ps) (fun i ->
                  Store.spill_destroy outputs.(ps.(i)))
        | _ -> ());
        Engine_pool.Pool.iter ~n:parts (fun p ->
            ignore (Store.chunk_count outputs.(p) : int));
        (* The outputs, merged back into the order of the left input. *)
        let sources () =
          Array.map
            (fun st ->
              let i = ref 0 and last_advised = ref 0 in
              Merge.source (fun () ->
                  let cur = !i in
                  if cur > 0 then Store.advise_before st cur last_advised;
                  if cur < Store.chunk_count st then begin
                    incr i;
                    Some (Store.read st cur)
                  end
                  else None))
            outputs
        in
        let rows =
          Array.fold_left (fun n st -> n + Store.length st) 0 outputs
        in
        let bytes = max 1 (Atomic.get total_out_bytes) in
        Sort_op.merge_runs
          ~on_run_done:(fun p -> Store.free outputs.(p))
          ~batch_size ~scratch ~keys:[ last ] ~rows ~bytes out_types
          (Array.map (Merge.run_of_store ~keys:[ last ]) outputs)
          sources
          (fun (o : Batch.t) ->
            sink.push { o with columns = Array.sub o.columns 0 last }));
    sink.finish ()
  in
  { Sink.push; finish }
