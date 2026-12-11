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

  let[@inline always] push v x =
    let n = v.n in
    if n = Array.length v.a then grow v;
    Array.unsafe_set v.a n x;
    v.n <- n + 1

  let[@inline always] clear v = v.n <- 0
  let sub v pos len = Array.sub v.a pos len
end

let gather_all (cols : Column.any array) rows =
  if Array.length cols = 0 then [||]
  else
    let (Column.Any c0) = cols.(0) in
    let missing = Column.validate_gather_rows ~length:(Column.length c0) rows in
    Array.map (fun (Column.Any c) -> Column.Any (Column.gather_unchecked ~missing c rows)) cols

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
      (** [seek columns keys i]: a right row at or before the first one whose key is not
          below the key of row [i] of [columns] (on [keys]), not null. *)
}

let right_of_columns cols =
  let n = length cols in
  { rows = n; starts = [| 0; n |]; get = (fun _ -> cols); drop_before = ignore; seek = None }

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
        Int_tbl.filter_map_inplace (fun c' cols -> if c' < c then None else Some cols) cache);
    seek = None;
  }

let chunk_of (r : right) j =
  let lo = ref 0 and hi = ref (Array.length r.starts - 2) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if r.starts.(mid) <= j then lo := mid else hi := mid - 1
  done;
  !lo

(* Right rows, [-1] giving nulls, as columns: gathered from the chunks they are in. *)
let gather_right (r : right) (types : Type.any array) (rows : int array) =
  if Array.length r.starts = 2 then gather_all (r.get 0) rows
  else
    let n = Array.length rows in
    let min_j = ref max_int and max_j = ref (-1) in
    for idx = 0 to n - 1 do
      let j = Array.unsafe_get rows idx in
      if j >= 0 then begin
        if j < !min_j then min_j := j;
        if j > !max_j then max_j := j
      end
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
          else
            let a = Array.make n (-1) in
            for idx = 0 to n - 1 do
              let j = Array.unsafe_get rows idx in
              if j >= 0 then Array.unsafe_set a idx (j - base)
            done;
            a
        in
        gather_all (r.get c0) local_rows
      end
      else begin
        (* The chunks used, numbered locally. *)
        let local = Int_tbl.create 4 and used = ref [] and count = ref 0 in
        let last_c = ref (-1) and last_k = ref (-1) in
        let ids = Array.make n (-1) in
        for idx = 0 to n - 1 do
          let j = Array.unsafe_get rows idx in
          if j >= 0 then begin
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
            Array.unsafe_set ids idx k
          end
        done;
        let used = Array.of_list (List.rev !used) in
        let offsets = Array.make n 0 in
        for idx = 0 to n - 1 do
          let j = Array.unsafe_get rows idx in
          if j >= 0 then
            Array.unsafe_set offsets idx
              (j - Array.unsafe_get r.starts (Array.unsafe_get used (Array.unsafe_get ids idx)))
        done;
        let chunks = Array.map r.get used in
        Array.mapi
          (fun col (Type.Any ty) ->
            Column.Any
              (Column.gather_chunks
                 (Array.map (fun (cols : Column.any array) -> Column.cast ty cols.(col)) chunks)
                 ids offsets))
          types
      end

type merge_rkey =
  | R_none
  | R_i64 of B.int64s
  | R_i32 of B.int32s
  | R_cmp of (int -> int -> int)

let merge_join ~batch_size kind left_keys right_keys (right_types : Type.any array) (right : right)
    (sink : Sink.t) =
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
  let is_none_rk = function R_none -> true | _ -> false in
  let c_start = ref 0 and c_stop = ref 0 and rk_cur = ref R_none in
  let push_fast_int (b : Batch.t) rk (lx64 : B.int64s option) (lx32 : B.int32s option) =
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
        if j < !c_start || j >= !c_stop || is_none_rk !rk_cur then ensure_chunk j;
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
          if j < !c_start || j >= !c_stop || is_none_rk !rk_cur then ensure_chunk j;
          let base = !c_start and lim = int_min m !c_stop in
          match !rk_cur with
          | R_i64 rx ->
              let p = ref j and step = ref 1 in
              while !p < lim && Int64.to_int (A.unsafe_get rx (!p - base)) < lv do
                let nxt = !p + !step in
                if nxt < lim && Int64.to_int (A.unsafe_get rx (nxt - base)) < lv then begin
                  p := nxt;
                  step := !step lsl 1
                end
                else begin
                  let a = ref (!p + 1) and b = ref (int_min lim nxt) in
                  while !a < !b do
                    let mid = (!a + !b) lsr 1 in
                    if Int64.to_int (A.unsafe_get rx (mid - base)) < lv then a := mid + 1
                    else b := mid
                  done;
                  p := !a
                end
              done;
              lo := !p;
              if !p < lim then stop := true
          | R_i32 rx ->
              let p = ref j and step = ref 1 in
              while !p < lim && Int32.to_int (A.unsafe_get rx (!p - base)) < lv do
                let nxt = !p + !step in
                if nxt < lim && Int32.to_int (A.unsafe_get rx (nxt - base)) < lv then begin
                  p := nxt;
                  step := !step lsl 1
                end
                else begin
                  let a = ref (!p + 1) and b = ref (int_min lim nxt) in
                  while !a < !b do
                    let mid = (!a + !b) lsr 1 in
                    if Int32.to_int (A.unsafe_get rx (mid - base)) < lv then a := mid + 1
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
        if not (!run_start = !lo && !run_stop > !run_start && right_eq i !run_start lv) then
          finish_eq_scan i lv !lo
        else begin
          has_prev_lv := true;
          prev_lv := lv
        end
      end
    in
    let nrows = match b.selection with None -> b.length | Some sel -> A.dim sel in
    if nrows > 0 && not !sought then begin
      sought := true;
      let i0 = match b.selection with None -> 0 | Some sel -> Int32.to_int (A.unsafe_get sel 0) in
      lo := int_max !lo (Option.get right.seek b.columns left_keys i0)
    end;
    let[@inline always] gallop_i64 (rx : B.int64s) base lim p0 lv =
      let p = ref p0 in
      if !p < lim && Int64.to_int (A.unsafe_get rx (!p - base)) < lv then begin
        let step = ref 1 in
        while !p < lim && Int64.to_int (A.unsafe_get rx (!p - base)) < lv do
          let nxt = !p + !step in
          if nxt < lim && Int64.to_int (A.unsafe_get rx (nxt - base)) < lv then begin
            p := nxt;
            step := !step lsl 1
          end
          else begin
            let a = ref (!p + 1) and hi_b = ref (int_min lim nxt) in
            while !a < !hi_b do
              let mid = (!a + !hi_b) lsr 1 in
              if Int64.to_int (A.unsafe_get rx (mid - base)) < lv then a := mid + 1
              else hi_b := mid
            done;
            p := !a
          end
        done
      end;
      !p
    in
    let[@inline always] gallop_i32 (rx : B.int32s) base lim p0 lv =
      let p = ref p0 in
      if !p < lim && Int32.to_int (A.unsafe_get rx (!p - base)) < lv then begin
        let step = ref 1 in
        while !p < lim && Int32.to_int (A.unsafe_get rx (!p - base)) < lv do
          let nxt = !p + !step in
          if nxt < lim && Int32.to_int (A.unsafe_get rx (nxt - base)) < lv then begin
            p := nxt;
            step := !step lsl 1
          end
          else begin
            let a = ref (!p + 1) and hi_b = ref (int_min lim nxt) in
            while !a < !hi_b do
              let mid = (!a + !hi_b) lsr 1 in
              if Int32.to_int (A.unsafe_get rx (mid - base)) < lv then a := mid + 1
              else hi_b := mid
            done;
            p := !a
          end
        done
      end;
      !p
    in
    let is_lx64 = Option.is_some lx64 in
    let lx64_b = match lx64 with Some x -> x | None -> empty_i64 in
    let lx32_b = match lx32 with Some x -> x | None -> empty_i32 in
    let has_sel = Option.is_some b.selection in
    let sel_b = match b.selection with Some s -> s | None -> empty_i32 in
    let[@inline always] row_of idx =
      if has_sel then Int32.to_int (A.unsafe_get sel_b idx) else idx
    in
    let[@inline always] lv_of row =
      if is_lx64 then Int64.to_int (A.unsafe_get lx64_b row)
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
            if !lo < !c_start || !lo >= !c_stop || is_none_rk !rk_cur then ensure_chunk !lo;
            let base = !c_start and lim = int_min m !c_stop in
            match !rk_cur with
            | R_i64 rx ->
                let i = ref !k in
                let cur_lo = ref !lo in
                let hp = ref !has_prev_lv and pv = ref !prev_lv in
                let pm = ref (!run_stop > !run_start) in
                let cont = ref true in
                while !cont && !i < nrows do
                  let row = row_of !i in
                  let lv = lv_of row in
                  if !hp && !pv = lv then begin
                    if Bool.equal !pm semi then begin
                      A.unsafe_set out_sel !out_n (Int32.of_int row);
                      incr out_n
                    end;
                    incr i
                  end
                  else begin
                    let p = gallop_i64 rx base lim !cur_lo lv in
                    cur_lo := p;
                    if p < lim then begin
                      let matched = Int64.to_int (A.unsafe_get rx (p - base)) = lv in
                      hp := true;
                      pv := lv;
                      pm := matched;
                      if Bool.equal matched semi then begin
                        A.unsafe_set out_sel !out_n (Int32.of_int row);
                        incr out_n
                      end;
                      incr i
                    end
                    else cont := false
                  end
                done;
                k := !i;
                lo := !cur_lo;
                has_prev_lv := !hp;
                prev_lv := !pv;
                if !hp then begin
                  run_start := !cur_lo;
                  run_stop := if !pm then !cur_lo + 1 else !cur_lo
                end
            | R_i32 rx ->
                let i = ref !k in
                let cur_lo = ref !lo in
                let hp = ref !has_prev_lv and pv = ref !prev_lv in
                let pm = ref (!run_stop > !run_start) in
                let cont = ref true in
                while !cont && !i < nrows do
                  let row = row_of !i in
                  let lv = lv_of row in
                  if !hp && !pv = lv then begin
                    if Bool.equal !pm semi then begin
                      A.unsafe_set out_sel !out_n (Int32.of_int row);
                      incr out_n
                    end;
                    incr i
                  end
                  else begin
                    let p = gallop_i32 rx base lim !cur_lo lv in
                    cur_lo := p;
                    if p < lim then begin
                      let matched = Int32.to_int (A.unsafe_get rx (p - base)) = lv in
                      hp := true;
                      pv := lv;
                      pm := matched;
                      if Bool.equal matched semi then begin
                        A.unsafe_set out_sel !out_n (Int32.of_int row);
                        incr out_n
                      end;
                      incr i
                    end
                    else cont := false
                  end
                done;
                k := !i;
                lo := !cur_lo;
                has_prev_lv := !hp;
                prev_lv := !pv;
                if !hp then begin
                  run_start := !cur_lo;
                  run_stop := if !pm then !cur_lo + 1 else !cur_lo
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
          else sink.push { b with selection = Some (B.sub out_sel ~pos:0 ~len:kn) }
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
            if !lo < !c_start || !lo >= !c_stop || is_none_rk !rk_cur then ensure_chunk !lo;
            let base = !c_start and lim = int_min m !c_stop in
            match !rk_cur with
            | R_i64 rx ->
                let i = ref !k in
                let cur_lo = ref !lo in
                let cur_rs = ref !run_start and cur_re = ref !run_stop in
                let hp = ref !has_prev_lv and pv = ref !prev_lv in
                let cont = ref true in
                while !cont && !i < nrows do
                  let row = row_of !i in
                  let lv = lv_of row in
                  if !hp && !pv = lv then begin
                    let rs = !cur_rs and re = !cur_re in
                    if re > rs then
                      for j = rs to re - 1 do
                        Ivec.push lrows_buf row;
                        Ivec.push rrows_buf j
                      done
                    else if left then begin
                      Ivec.push lrows_buf row;
                      Ivec.push rrows_buf (-1)
                    end;
                    incr i
                  end
                  else begin
                    let p = gallop_i64 rx base lim !cur_lo lv in
                    cur_lo := p;
                    if p < lim then begin
                      if Int64.to_int (A.unsafe_get rx (p - base)) = lv then begin
                        let q = ref (p + 1) in
                        while !q < lim && Int64.to_int (A.unsafe_get rx (!q - base)) = lv do
                          incr q
                        done;
                        if !q < lim then begin
                          let re = !q in
                          cur_rs := p;
                          cur_re := re;
                          hp := true;
                          pv := lv;
                          for j = p to re - 1 do
                            Ivec.push lrows_buf row;
                            Ivec.push rrows_buf j
                          done;
                          incr i
                        end
                        else begin
                          lo := p;
                          finish_eq_scan row lv !q;
                          let rs = !run_start and re = !run_stop in
                          cur_rs := rs;
                          cur_re := re;
                          hp := true;
                          pv := lv;
                          for j = rs to re - 1 do
                            Ivec.push lrows_buf row;
                            Ivec.push rrows_buf j
                          done;
                          incr i;
                          cont := false
                        end
                      end
                      else begin
                        cur_rs := p;
                        cur_re := p;
                        hp := true;
                        pv := lv;
                        if left then begin
                          Ivec.push lrows_buf row;
                          Ivec.push rrows_buf (-1)
                        end;
                        incr i
                      end
                    end
                    else cont := false
                  end
                done;
                k := !i;
                lo := !cur_lo;
                run_start := !cur_rs;
                run_stop := !cur_re;
                has_prev_lv := !hp;
                prev_lv := !pv
            | R_i32 rx ->
                let i = ref !k in
                let cur_lo = ref !lo in
                let cur_rs = ref !run_start and cur_re = ref !run_stop in
                let hp = ref !has_prev_lv and pv = ref !prev_lv in
                let cont = ref true in
                while !cont && !i < nrows do
                  let row = row_of !i in
                  let lv = lv_of row in
                  if !hp && !pv = lv then begin
                    let rs = !cur_rs and re = !cur_re in
                    if re > rs then
                      for j = rs to re - 1 do
                        Ivec.push lrows_buf row;
                        Ivec.push rrows_buf j
                      done
                    else if left then begin
                      Ivec.push lrows_buf row;
                      Ivec.push rrows_buf (-1)
                    end;
                    incr i
                  end
                  else begin
                    let p = gallop_i32 rx base lim !cur_lo lv in
                    cur_lo := p;
                    if p < lim then begin
                      if Int32.to_int (A.unsafe_get rx (p - base)) = lv then begin
                        let q = ref (p + 1) in
                        while !q < lim && Int32.to_int (A.unsafe_get rx (!q - base)) = lv do
                          incr q
                        done;
                        if !q < lim then begin
                          let re = !q in
                          cur_rs := p;
                          cur_re := re;
                          hp := true;
                          pv := lv;
                          for j = p to re - 1 do
                            Ivec.push lrows_buf row;
                            Ivec.push rrows_buf j
                          done;
                          incr i
                        end
                        else begin
                          lo := p;
                          finish_eq_scan row lv !q;
                          let rs = !run_start and re = !run_stop in
                          cur_rs := rs;
                          cur_re := re;
                          hp := true;
                          pv := lv;
                          for j = rs to re - 1 do
                            Ivec.push lrows_buf row;
                            Ivec.push rrows_buf j
                          done;
                          incr i;
                          cont := false
                        end
                      end
                      else begin
                        cur_rs := p;
                        cur_re := p;
                        hp := true;
                        pv := lv;
                        if left then begin
                          Ivec.push lrows_buf row;
                          Ivec.push rrows_buf (-1)
                        end;
                        incr i
                      end
                    end
                    else cont := false
                  end
                done;
                k := !i;
                lo := !cur_lo;
                run_start := !cur_rs;
                run_stop := !cur_re;
                has_prev_lv := !hp;
                prev_lv := !pv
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
        let n = lrows_buf.n in
        let pos = ref 0 in
        while !pos < n do
          let len = int_min batch_size (n - !pos) in
          let l = Ivec.sub lrows_buf !pos len and r = Ivec.sub rrows_buf !pos len in
          sink.push
            {
              length = len;
              columns = Array.append (gather_all b.columns l) (gather_right right right_types r);
              selection = None;
            };
          pos := !pos + len
        done);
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
          let f = Keys.compare_pairs b.columns left_keys (right.get c) right_keys in
          Int_tbl.replace comparators c f;
          f
    in
    (* Only called on right rows that exist ([j < m]). *)
    let last_chunk = ref (-1) and last_cmp = ref (fun _ _ -> 0) in
    let cmp i j =
      let c = !last_chunk in
      if c < 0 || ((not single) && (j < right.starts.(c) || j >= right.starts.(c + 1))) then begin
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
        if !run_start = !lo && !run_stop > !run_start && cmp i !run_start = 0 then
          (!run_start, !run_stop)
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
        let keep = Ivec.create () in
        let semi = match kind with Logical.Semi -> true | _ -> false in
        Batch.iter_rows b (fun i ->
            let lo, hi = matches i in
            if Bool.equal (hi > lo) semi then Ivec.push keep i);
        push_selection sink b keep
    | Logical.Inner | Logical.Left ->
        let lrows = Ivec.create () and rrows = Ivec.create () in
        let left = match kind with Logical.Left -> true | _ -> false in
        Batch.iter_rows b (fun i ->
            let lo, hi = matches i in
            if hi > lo then
              for j = lo to hi - 1 do
                Ivec.push lrows i;
                Ivec.push rrows j
              done
            else if left then begin
              Ivec.push lrows i;
              Ivec.push rrows (-1)
            end);
        let n = lrows.n in
        let pos = ref 0 in
        while !pos < n do
          let len = int_min batch_size (n - !pos) in
          let l = Ivec.sub lrows !pos len and r = Ivec.sub rrows !pos len in
          sink.push
            {
              length = len;
              columns = Array.append (gather_all b.columns l) (gather_right right right_types r);
              selection = None;
            };
          pos := !pos + len
        done);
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

type slot = { mutable state : slot_state; mutable refs : int; mutable stamp : int }

type shared = {
  store : Store.t;
  scratch : Scratch.t;
  s_starts : int array;
  firsts : Column.any array array;  (** Per chunk, its first row's key columns. *)
  s_keys : int list;  (** The key positions of the right side. *)
  slots : slot array;
  lock : Mutex.t;
  loaded : Condition.t;
  idle : (int * int) Queue.t;  (** Released chunks [(chunk, stamp)], oldest first. *)
  mutable idle_count : int;
  mutable clock : int;
}

let share ~scratch store right_keys =
  (* Closed first (its first read would do it, not thread-safe). *)
  let lengths = Store.chunk_lengths store in
  let n = Array.length lengths in
  let starts = Array.make (n + 1) 0 in
  Array.iteri (fun i l -> starts.(i + 1) <- starts.(i) + l) lengths;
  let firsts = Array.make n [||] in
  Engine_pool.Pool.iter ~n (fun c ->
      if lengths.(c) > 0 then
        firsts.(c) <-
          Array.map
            (fun (Column.Any col) -> Column.Any (Column.gather col [| 0 |]))
            (Store.read_columns store c right_keys));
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
    clock = 0;
  }

(* Released chunks kept decoded, besides those held. *)
let idle_kept () = 2 * Engine_pool.Pool.domains ()

let acquire sh c =
  if Store.resident sh.store c then Store.read sh.store c
  else begin
    let slot = sh.slots.(c) in
    Mutex.lock sh.lock;
    let rec go () =
      match slot.state with
      | Ready (cols, _) ->
          if slot.refs = 0 then sh.idle_count <- sh.idle_count - 1;
          slot.refs <- slot.refs + 1;
          Mutex.unlock sh.lock;
          cols
      | Loading ->
          Condition.wait sh.loaded sh.lock;
          go ()
      | Empty -> (
          slot.state <- Loading;
          Mutex.unlock sh.lock;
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
          sh.clock <- sh.clock + 1;
          slot.stamp <- sh.clock;
          Queue.push (c, sh.clock) sh.idle;
          sh.idle_count <- sh.idle_count + 1;
          (* The oldest released chunks beyond the few kept are dropped (entries of
             chunks taken again since are stale). *)
          while sh.idle_count > idle_kept () do
            let c', stamp = Queue.pop sh.idle in
            let s = sh.slots.(c') in
            if s.refs = 0 && s.stamp = stamp then
              match s.state with
              | Ready (_, bytes) ->
                  s.state <- Empty;
                  sh.idle_count <- sh.idle_count - 1;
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
          | Ready (_, bytes) ->
              s.state <- Empty;
              Scratch.release sh.scratch bytes
          | Empty | Loading -> ())
        sh.slots;
      Queue.clear sh.idle;
      sh.idle_count <- 0)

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
  gather_right : int array -> Column.any array;  (** Right rows, [-1] giving nulls. *)
}

(* The index and the gatherers are only read once built: tasks share them. *)
let lookup_prepare kind right_key (chunks : Column.any array array) =
  let unique = match kind with Logical.Inner | Logical.Left -> true | _ -> false in
  let index =
    Key_index.build_chunks ~unique
      (Array.map (fun (cols : Column.any array) -> Column.cast Type.Int cols.(right_key)) chunks)
  in
  (* Right rows by global number, [-1] giving nulls: gathered from the chunks, without
     concatenating them. *)
  let nchunks = Array.length chunks in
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
    Array.mapi
      (fun col (Column.Any c0) ->
        let ty = Column.ty c0 in
        let g =
          Column.chunk_gatherer_unchecked
            (Array.map (fun (cols : Column.any array) -> Column.cast ty cols.(col)) chunks)
        in
        fun nulls ids offsets -> Column.Any (g ~nulls ids offsets))
      chunks.(0)
  in
  let gather_right rows =
    if nchunks = 1 then gather_all chunks.(0) rows
    else begin
      let n = Array.length rows in
      let ids = Array.make n 0 and offsets = Array.make n 0 in
      let has_null = ref false in
      if uniform > 0 then
        for k = 0 to n - 1 do
          let j = Array.unsafe_get rows k in
          if j < 0 then begin
            has_null := true;
            Array.unsafe_set ids k (-1)
          end
          else begin
            if j >= total then invalid_arg "Join_op.gather_right: index out of bounds";
            let c = j / uniform in
            Array.unsafe_set ids k c;
            Array.unsafe_set offsets k (j - (c * uniform))
          end
        done
      else
        for k = 0 to n - 1 do
          let j = Array.unsafe_get rows k in
          if j < 0 then begin
            has_null := true;
            Array.unsafe_set ids k (-1)
          end
          else begin
            if j >= total then invalid_arg "Join_op.gather_right: index out of bounds";
            let c = chunk_of j in
            Array.unsafe_set ids k c;
            Array.unsafe_set offsets k (j - Array.unsafe_get starts c)
          end
        done;
      let nulls = !has_null in
      Array.map (fun g -> g nulls ids offsets) gatherers
    end
  in
  { index; gather_right }

let lookup_sink { index; gather_right } kind left_key (sink : Sink.t) =
  let matches_buf = ref (Engine_buffer.create Engine_buffer.int32 4096) in
  let probes_buf = ref (Engine_buffer.create Engine_buffer.int64 4096) in
  let ensure_matches n =
    if A.dim !matches_buf < n then matches_buf := Engine_buffer.create Engine_buffer.int32 n;
    !matches_buf
  in
  let ensure_probes n =
    if A.dim !probes_buf < n then probes_buf := Engine_buffer.create Engine_buffer.int64 n;
    !probes_buf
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
              let keep = Ivec.create () in
              let semi = match kind with Logical.Semi -> true | _ -> false in
              for i = 0 to n - 1 do
                if Bool.equal (Int32.to_int (A.unsafe_get m i) >= 0) semi then Ivec.push keep i
              done;
              push_selection sink b keep
          | Logical.Left ->
              let r = Array.init n (fun i -> Int32.to_int (A.unsafe_get m i)) in
              sink.push { b with columns = Array.append b.columns (gather_right r) }
          | Logical.Inner ->
              let lrows = Ivec.create () and rrows = Ivec.create () in
              for i = 0 to n - 1 do
                let r = Int32.to_int (A.unsafe_get m i) in
                if r >= 0 then begin
                  Ivec.push lrows i;
                  Ivec.push rrows r
                end
              done;
              if lrows.n = n then
                sink.push
                  {
                    b with
                    columns =
                      Array.append b.columns (gather_right (Ivec.sub rrows 0 n));
                  }
              else if lrows.n > 0 then
                sink.push
                  {
                    length = lrows.n;
                    columns =
                      Array.append
                        (gather_all b.columns (Ivec.sub lrows 0 lrows.n))
                        (gather_right (Ivec.sub rrows 0 rrows.n));
                    selection = None;
                  }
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
              let keep = Ivec.create () in
              let semi = match kind with Logical.Semi -> true | _ -> false in
              for k = 0 to n - 1 do
                if Bool.equal (Int32.to_int (A.unsafe_get m k) >= 0) semi then
                  Ivec.push keep (Int32.to_int (A.unsafe_get sel k))
              done;
              push_selection sink b keep
          | Logical.Inner | Logical.Left ->
              let lrows = Ivec.create () and rrows = Ivec.create () in
              let left = match kind with Logical.Left -> true | _ -> false in
              for k = 0 to n - 1 do
                let r = Int32.to_int (A.unsafe_get m k) in
                if r >= 0 || left then begin
                  Ivec.push lrows (Int32.to_int (A.unsafe_get sel k));
                  Ivec.push rrows r
                end
              done;
              if lrows.n > 0 then
                sink.push
                  {
                    length = lrows.n;
                    columns =
                      Array.append
                        (gather_all b.columns (Ivec.sub lrows 0 lrows.n))
                        (gather_right (Ivec.sub rrows 0 rrows.n));
                    selection = None;
                  }
        end
  in
  { sink with push }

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
          let dicts = Array.map (fun (cols : Column.any array) -> match cols.(j) with Column.Any c -> Column.dict c) chunks in
          let dict =
            if Array.length dicts > 0 && Array.for_all (fun d -> match (d, dicts.(0)) with Some a, Some b -> a == b | _ -> false) dicts
            then dicts.(0)
            else None
          in
          let total = Array.fold_left (fun n c -> n + Store.columns_length c) 0 chunks in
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

let lookup_join_partitioned ?(sorted = false) ~batch_size ~scratch ~budget kind left_key right_key
    (left_types : Type.any array) (right_types : Type.any array) (build : Store.t)
    (sink : Sink.t) =
  (* The build side in key order (known, or checked). *)
  let build =
    if sorted || sorted_by_key build right_key then build
    else begin
      let sorted = Store.create scratch right_types in
      let s =
        Sort_op.sort ~batch_size ~scratch ~keys:[ right_key ] right_types
          { push = Store.add sorted; finish = ignore }
      in
      Store.iter build (fun cols ->
          s.push { Batch.length = Store.columns_length cols; columns = cols; selection = None });
      s.finish ();
      Store.free build;
      sorted
    end
  in
  (* Partitions: consecutive chunks of at most [budget / (2 * domains)] bytes with their index, cut where the key
     increases strictly, so that each key is in one partition. *)
  let chunks = Store.chunk_count build in
  let firsts = Array.make chunks 0 and lasts = Array.make chunks 0 and sizes = Array.make chunks 0 in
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
  | Some zone_of, Some row_bytes ->
      (* Stored table with fixed-width columns: read partition boundaries from column-file
         zone maps without decoding any page from disk. *)
      let prev_all_null = ref true in
      for c = 0 to chunks - 1 do
        sizes.(c) <- chunk_lens.(c) * (row_bytes + Key_index.bytes_per_row);
        match zone_of c with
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
              firsts.(c) <- a;
              lasts.(c) <- b
            end;
            prev_all_null := false
        | Table.Unknown ->
            let cols = Store.read_columns build c [ right_key ] in
            let a, b = key_range cols 0 in
            firsts.(c) <- a;
            lasts.(c) <- b;
            if b > min_int then prev_all_null := false
      done
  | _ ->
      Engine_pool.Pool.iter ~n:chunks (fun c ->
          let cols = Store.read build c in
          let a, b = key_range cols right_key in
          firsts.(c) <- a;
          lasts.(c) <- b;
          sizes.(c) <-
            Store.columns_bytes cols + (Key_index.bytes_per_row * Store.columns_length cols)));
  let target = max 1 (budget / (2 * Engine_pool.Pool.domains ())) in
  (* Keep every partition well below Key_index's 2^31 - 1 row-index ceiling even on
     high-RAM Planet servers. *)
  let max_part_rows = 1_000_000_000 in
  let cuts = ref [ 0 ] and acc = ref 0 and acc_rows = ref 0 in
  for c = 0 to chunks - 1 do
    if
      c > 0
      && (!acc + sizes.(c) > target || !acc_rows + chunk_lens.(c) > max_part_rows)
      && firsts.(c) > lasts.(c - 1)
    then begin
      cuts := c :: !cuts;
      acc := 0;
      acc_rows := 0
    end;
    acc := !acc + sizes.(c);
    acc_rows := !acc_rows + chunk_lens.(c)
  done;
  let cuts = Array.of_list (List.rev !cuts) in
  let parts = Array.length cuts in
  (* Lower key bound of each partition (the first is open). *)
  let lower_buf = B.create B.int64 parts in
  for p = 0 to parts - 1 do
    A.unsafe_set lower_buf p (Int64.of_int (if p = 0 then min_int else firsts.(cuts.(p))))
  done;
  let counts_buf = B.create B.int32 parts in
  let part_ids_buf = ref (B.create B.int32 0) in
  (* Probe rows, numbered, per partition: scattered directly into per-partition builders
     (eliminating per-batch intermediate gathered columns and [concat_chunks] copies). *)
  let probe_types = Array.append left_types [| Type.Any Type.Int |] in
  let probes = Array.init parts (fun _ -> Store.create scratch probe_types) in
  let part_builders = Array.make parts None in
  let pending_rows = Array.make parts 0 in
  let part_rows = Array.init parts (fun _ -> Ivec.create ()) in
  let builder_cap = max 256 (min batch_size (max 256 (budget / max 1 (16 * parts * 8 * Array.length probe_types)))) in
  let get_builders p (cols : Column.any array) =
    match Array.unsafe_get part_builders p with
    | Some bs -> bs
    | None ->
        let bs =
          Array.mapi
            (fun j (Type.Any ty) ->
              let dict = match cols.(j) with Column.Any c -> Column.dict c in
              Column.Builder.Any (Column.Builder.create ~capacity:builder_cap ?dict ty))
            probe_types
        in
        Array.unsafe_set part_builders p (Some bs);
        bs
  in
  let flush p =
    match Array.unsafe_get part_builders p with
    | Some bs when Array.unsafe_get pending_rows p > 0 ->
        let chunk =
          Array.map (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b)) bs
        in
        Array.unsafe_set part_builders p None;
        Array.unsafe_set pending_rows p 0;
        Store.add_columns probes.(p) chunk
    | _ -> ()
  in
  let seq = ref 0 in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      let base = !seq in
      let numbers = Engine_buffer.create Engine_buffer.int64 n in
      for i = 0 to n - 1 do
        A.unsafe_set numbers i (Int64.of_int (base + i))
      done;
      seq := base + n;
      let cols = Array.append b.columns [| Column.Any (Column.of_ints numbers) |] in
      if parts = 1 then Store.add_columns probes.(0) cols
      else begin
        let key = int_column cols left_key in
        let val_opt = Column.validity key in
        if B.length !part_ids_buf < n then part_ids_buf := B.create B.int32 n;
        let part_ids = !part_ids_buf in
        for p = 0 to parts - 1 do
          A.unsafe_set counts_buf p 0l
        done;
        (match Column.data key with
        | Column.Ints x ->
            Engine_kernels.Active.partition_keys_i64 ~keys:x ~valid:val_opt ~len:n ~lower:lower_buf
              ~parts ~part_ids ~counts:counts_buf
        | Column.Ints32 x ->
            Engine_kernels.Active.partition_keys_i32 ~keys:x ~valid:val_opt ~len:n ~lower:lower_buf
              ~parts ~part_ids ~counts:counts_buf);
        for p = 0 to parts - 1 do
          let iv = Array.unsafe_get part_rows p in
          let c = Int32.to_int (A.unsafe_get counts_buf p) in
          if c > Array.length iv.a then iv.a <- Array.make (max c (2 * Array.length iv.a)) 0;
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
            Array.unsafe_set pending_rows p nr;
            if nr >= batch_size then flush p
          end
        done
      end
    end
  in
  let finish () =
    let out_types =
      match kind with
      | Logical.Inner | Logical.Left -> Array.concat [ left_types; right_types; [| Type.Any Type.Int |] ]
      | Logical.Semi | Logical.Anti -> probe_types
    in
    let outputs = Array.init parts (fun _ -> Store.create scratch out_types) in
    let total_out_bytes = Atomic.make 0 in
    let width = Array.length left_types in
    let d = Engine_pool.Pool.domains () in
    (* Size per-partition output chunks so parallel final merge has <= 1 boundary chunk per
       partition within the memory budget. *)
    let out_chunk_bytes =
      if parts <= 1 then Store.disk_chunk_bytes
      else min Store.disk_chunk_bytes (max (128 lsl 10) (budget / (4 * (d + 1) * parts)))
    in
    Fun.protect
      ~finally:(fun () ->
        Array.iter Store.free probes;
        Array.iter Store.free outputs;
        Store.free build)
      (fun () ->
        for p = 0 to parts - 1 do
          flush p
        done;
        (* The probe rows held in memory took the budget while the left input came: they
           go to disk when the partitions joined at once ([domains] of them, each forced
           in the budget) would not fit beside them. *)
        if Budget.available () < min parts d * target then
          Engine_pool.Pool.iter ~n:parts (fun p -> Store.spill probes.(p));
        Engine_pool.Pool.iter ~n:parts (fun p -> ignore (Store.chunk_count probes.(p) : int));
        (* Partitions are independent: joined by tasks of the domain pool. *)
        Engine_pool.Pool.iter ~n:parts (fun p ->
          if Store.length probes.(p) > 0 then begin
            let stop = if p + 1 < parts then cuts.(p + 1) else chunks in
            (* The partition's chunks as they are (lookup_join gathers from several): a
               concatenated copy doubled the memory of each partition joined. Its rows
               and their index are counted. *)
            let right =
              if chunks = 0 then
                (* An empty right side (partitioned only because other operators held
                   more than the budget): one empty chunk, as when not partitioned. *)
                [| Store.to_columns build |]
              else Array.init (stop - cuts.(p)) (fun k -> Store.read build (cuts.(p) + k))
            in
            let bytes =
              Array.fold_left
                (fun n cols -> n + Store.columns_bytes cols + (Key_index.bytes_per_row * Store.columns_length cols))
                0 right
            in
            Scratch.force ~site:"lookup partition" scratch bytes;
            let out_buf = ref [] and out_bytes = ref 0 in
            let flush_out () =
              if not (List.is_empty !out_buf) then begin
                let chunk = concat_chunks out_types (List.rev !out_buf) in
                let cb = Store.columns_bytes chunk in
                ignore (Atomic.fetch_and_add total_out_bytes cb : int);
                out_buf := [];
                out_bytes := 0;
                if Budget.available () < 0 then Store.add_to_disk outputs.(p) chunk
                else Store.add_columns outputs.(p) chunk
              end
            in
            Fun.protect
              ~finally:(fun () -> Scratch.release scratch bytes)
              (fun () ->
                let join =
                  lookup_join kind left_key right_key right
                    {
                      push =
                        (fun (o : Batch.t) ->
                          let o = Keys.compact o in
                          (* Move the sequence column (after the left columns) last. *)
                          let cols =
                            match kind with
                            | Logical.Semi | Logical.Anti -> o.columns
                            | Logical.Inner | Logical.Left ->
                                let n = Array.length o.columns in
                                Array.init n (fun j ->
                                    if j < width then o.columns.(j)
                                    else if j = n - 1 then o.columns.(width)
                                    else o.columns.(j + 1))
                          in
                          out_buf := cols :: !out_buf;
                          out_bytes := !out_bytes + Store.columns_bytes cols;
                          if !out_bytes >= out_chunk_bytes then flush_out ());
                      finish = ignore;
                    }
                in
                Store.iter probes.(p) (fun cols ->
                    join.push { Batch.length = Store.columns_length cols; columns = cols; selection = None });
                flush_out ();
                Store.free probes.(p));
            if Budget.available () < 0 then Store.spill outputs.(p);
            ignore (Store.chunk_count outputs.(p) : int)
          end);
        (* The outputs, merged back into the order of the left input. *)
        let sources () =
          Array.map
            (fun st ->
              let i = ref 0 in
              Merge.source (fun () ->
                  if !i < Store.chunk_count st then begin
                    incr i;
                    Some (Store.read st (!i - 1))
                  end
                  else None))
            outputs
        in
        let last = Array.length out_types - 1 in
        let rows = Array.fold_left (fun n st -> n + Store.length st) 0 outputs in
        let bytes = max 1 (Atomic.get total_out_bytes) in
        Sort_op.merge_runs ~batch_size ~scratch ~keys:[ last ] ~rows ~bytes out_types
          (Array.map (Merge.run_of_store ~keys:[ last ]) outputs)
          sources
          (fun (o : Batch.t) -> sink.push { o with columns = Array.sub o.columns 0 last }));
    sink.finish ()
  in
  { Sink.push; finish }
