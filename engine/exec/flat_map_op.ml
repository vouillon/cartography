module Builder = Column.Builder

type 'a slice_cache = {
  mutable any : Column.any;
  mutable col : 'a Column.t option;
}

type any_cache = Any_cache : 'a slice_cache -> any_cache

let dummy_any =
  Column.Any (Column.of_bools (Engine_buffer.create Engine_buffer.uint8 0))

let make_cache () = { any = dummy_any; col = None }

let clear_cache (Any_cache c) =
  c.any <- dummy_any;
  c.col <- None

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

type active_builders = {
  mutable builders : Builder.any array;
  mutable w_int_b : int Builder.t array;
  mutable w_bool_b : bool Builder.t array;
  mutable w_il_b : int list Builder.t array;
  mutable w_il_fb : (unit -> unit) array;
  mutable w_flt_b : float Builder.t array;
  mutable w_str_b : string Builder.t array;
  mutable w_other : (unit -> unit) array;
}

let flat_map ~batch_size ~inputs ~passthrough ~outputs ~kept ~ordinal ~name
    ~origin (f : Logical.row_fn) (sink : Sink.t) =
  let kept = Array.of_list kept and passthrough = Array.of_list passthrough in
  let nkept = Array.length kept and npass = Array.length passthrough in
  let udf =
    {
      Expr.r_name = name;
      origin;
      outputs = Array.to_list outputs;
      r_inputs = [];
      r_f = (fun _ _ -> ());
    }
  in
  let r = Expr.record_out udf in
  let tags = r.tags in
  let int_vals = r.int_vals in
  let float_vals = r.float_vals in
  let str_vals = r.str_vals in
  let arr_vals = r.arr_vals in
  let arr_pos = r.arr_pos in
  let arr_len = r.arr_len in
  let slice_cols = r.slice_cols in
  let slice_rows = r.slice_rows in
  let sources = if npass > 0 then Array.make batch_size 0 else [||] in
  let ordinals = if ordinal then Array.make batch_size 0 else [||] in
  let caches = Array.init nkept (fun _ -> Any_cache (make_cache ())) in
  (* Partition kept output slots statically by column type so [commit] runs tight
     monomorphic loops with zero variant matching or branch mispredictions across
     mixed-type schemas. *)
  let int_slots = ref []
  and bool_slots = ref []
  and il_slots = ref []
  and flt_slots = ref []
  and str_slots = ref []
  and other_slots = ref [] in
  for j = nkept - 1 downto 0 do
    let k = kept.(j) in
    let (Type.Any ty) = snd outputs.(k) in
    match ty with
    | Type.Int -> int_slots := (j, k) :: !int_slots
    | Type.Bool -> bool_slots := (j, k) :: !bool_slots
    | Type.List Type.Int -> il_slots := (j, k) :: !il_slots
    | Type.Float -> flt_slots := (j, k) :: !flt_slots
    | Type.String -> str_slots := (j, k) :: !str_slots
    | _ -> other_slots := (j, k) :: !other_slots
  done;
  let int_slots = Array.of_list !int_slots in
  let bool_slots = Array.of_list !bool_slots in
  let il_slots = Array.of_list !il_slots in
  let flt_slots = Array.of_list !flt_slots in
  let str_slots = Array.of_list !str_slots in
  let other_slots = Array.of_list !other_slots in
  let n_int = Array.length int_slots in
  let n_bool = Array.length bool_slots in
  let n_il = Array.length il_slots in
  let n_flt = Array.length flt_slots in
  let n_str = Array.length str_slots in
  let n_other = Array.length other_slots in
  let w_int_k = Array.map snd int_slots in
  let w_int_c =
    Array.map
      (fun (j, _) ->
        let (Any_cache c) = caches.(j) in
        (Obj.magic c : int slice_cache))
      int_slots
  in
  let w_bool_k = Array.map snd bool_slots in
  let w_bool_c =
    Array.map
      (fun (j, _) ->
        let (Any_cache c) = caches.(j) in
        (Obj.magic c : bool slice_cache))
      bool_slots
  in
  let w_il_k = Array.map snd il_slots in
  let w_il_c =
    Array.map
      (fun (j, _) ->
        let (Any_cache c) = caches.(j) in
        (Obj.magic c : int list slice_cache))
      il_slots
  in
  let w_flt_k = Array.map snd flt_slots in
  let w_flt_c =
    Array.map
      (fun (j, _) ->
        let (Any_cache c) = caches.(j) in
        (Obj.magic c : float slice_cache))
      flt_slots
  in
  let w_str_k = Array.map snd str_slots in
  let w_str_c =
    Array.map
      (fun (j, _) ->
        let (Any_cache c) = caches.(j) in
        (Obj.magic c : string slice_cache))
      str_slots
  in
  let est_cap = ref 64 in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      let args =
        {
          Batch.length = n;
          columns =
            Array.map (fun (Rexpr.Any e) -> Column.Any (Eval.eval e b)) inputs;
          selection = None;
        }
      in
      let ab =
        {
          builders = [||];
          w_int_b = [||];
          w_bool_b = [||];
          w_il_b = [||];
          w_il_fb = [||];
          w_flt_b = [||];
          w_str_b = [||];
          w_other = [||];
        }
      in
      let init_builders () =
        let cap = max 16 (min batch_size (min n !est_cap)) in
        let bs =
          Array.map
            (fun k ->
              let (Type.Any ty) = snd outputs.(k) in
              Builder.Any (Builder.create ~capacity:cap ty))
            kept
        in
        ab.builders <- bs;
        if n_int > 0 then
          ab.w_int_b <-
            Array.map
              (fun (j, _) ->
                let (Builder.Any bld) = Array.unsafe_get bs j in
                (Obj.magic bld : int Builder.t))
              int_slots;
        if n_bool > 0 then
          ab.w_bool_b <-
            Array.map
              (fun (j, _) ->
                let (Builder.Any bld) = Array.unsafe_get bs j in
                (Obj.magic bld : bool Builder.t))
              bool_slots;
        if n_il > 0 then begin
          let blds =
            Array.map
              (fun (j, _) ->
                let (Builder.Any bld) = Array.unsafe_get bs j in
                (Obj.magic bld : int list Builder.t))
              il_slots
          in
          ab.w_il_b <- blds;
          ab.w_il_fb <-
            Array.mapi
              (fun idx (_, k) ->
                Expr.make_slot_writer ~clear_tag:true r k
                  (Array.unsafe_get blds idx))
              il_slots
        end;
        if n_flt > 0 then
          ab.w_flt_b <-
            Array.map
              (fun (j, _) ->
                let (Builder.Any bld) = Array.unsafe_get bs j in
                (Obj.magic bld : float Builder.t))
              flt_slots;
        if n_str > 0 then
          ab.w_str_b <-
            Array.map
              (fun (j, _) ->
                let (Builder.Any bld) = Array.unsafe_get bs j in
                (Obj.magic bld : string Builder.t))
              str_slots;
        if n_other > 0 then
          ab.w_other <-
            Array.map
              (fun (j, k) ->
                let (Builder.Any bld) = Array.unsafe_get bs j in
                Expr.make_slot_writer ~clear_tag:true r k bld)
              other_slots
      in
      let count = ref 0 in
      let contig = ref true in
      let first_src = ref 0 in
      let flush () =
        let c = !count in
        if c > 0 then begin
          est_cap := max 16 (min batch_size c);
          let pass =
            if npass = 0 then [||]
            else if !contig then
              if !first_src = 0 && c = n then
                Array.map (fun j -> b.columns.(j)) passthrough
              else
                let pos = !first_src in
                Array.map
                  (fun j ->
                    let (Column.Any col) = b.columns.(j) in
                    Column.Any (Column.sub col ~pos ~len:c))
                  passthrough
            else
              Array.map
                (fun j ->
                  let (Column.Any col) = b.columns.(j) in
                  Column.Any
                    (Column.gather_unchecked ~missing:false ~len:c col sources))
                passthrough
          in
          let outs =
            Array.map
              (fun (Builder.Any bld) -> Column.Any (Builder.finish bld))
              ab.builders
          in
          let columns =
            if npass = 0 && not ordinal then outs
            else if not ordinal then Array.append pass outs
            else begin
              let b_ord = Engine_buffer.create Engine_buffer.int64 c in
              for i = 0 to c - 1 do
                Bigarray.Array1.unsafe_set b_ord i
                  (Int64.of_int (Array.unsafe_get ordinals i))
              done;
              Array.concat
                [ pass; outs; [| Column.Any (Column.of_ints b_ord) |] ]
            end
          in
          ab.builders <- [||];
          ab.w_int_b <- [||];
          ab.w_bool_b <- [||];
          ab.w_il_b <- [||];
          ab.w_il_fb <- [||];
          ab.w_flt_b <- [||];
          ab.w_str_b <- [||];
          ab.w_other <- [||];
          count := 0;
          contig := true;
          Expr.clear_record_out_refs r;
          sink.push { length = c; columns; selection = None }
        end
      in
      let cur_row = ref 0 and cur_rank = ref 0 in
      let commit () =
        let c = !count in
        if c = 0 then init_builders ();
        if n_int > 0 then begin
          let blds = ab.w_int_b in
          for j = 0 to n_int - 1 do
            let k = Array.unsafe_get w_int_k j in
            let t = Array.unsafe_get tags k in
            let bld = Array.unsafe_get blds j in
            if t = 1 then begin
              Array.unsafe_set tags k 0;
              Builder.add_int bld (Array.unsafe_get int_vals k)
            end
            else if t = 0 then Builder.add_null bld
            else if t = 6 then begin
              Array.unsafe_set tags k 0;
              add_from_cached Type.Int bld
                (Array.unsafe_get w_int_c j)
                slice_cols slice_rows k
            end
            else assert false
          done
        end;
        if n_bool > 0 then begin
          let blds = ab.w_bool_b in
          for j = 0 to n_bool - 1 do
            let k = Array.unsafe_get w_bool_k j in
            let t = Array.unsafe_get tags k in
            let bld = Array.unsafe_get blds j in
            if t = 3 then begin
              Array.unsafe_set tags k 0;
              Builder.add_bool bld (Array.unsafe_get int_vals k <> 0)
            end
            else if t = 0 then Builder.add_null bld
            else if t = 6 then begin
              Array.unsafe_set tags k 0;
              add_from_cached Type.Bool bld
                (Array.unsafe_get w_bool_c j)
                slice_cols slice_rows k
            end
            else assert false
          done
        end;
        if n_il > 0 then begin
          let blds = ab.w_il_b and fbs = ab.w_il_fb in
          for j = 0 to n_il - 1 do
            let k = Array.unsafe_get w_il_k j in
            let t = Array.unsafe_get tags k in
            if t = 5 then begin
              Array.unsafe_set tags k 0;
              Builder.add_int_subarray (Array.unsafe_get blds j)
                (Array.unsafe_get arr_vals k)
                ~pos:(Array.unsafe_get arr_pos k)
                ~len:(Array.unsafe_get arr_len k)
            end
            else if t = 6 then begin
              Array.unsafe_set tags k 0;
              add_from_cached (Type.List Type.Int) (Array.unsafe_get blds j)
                (Array.unsafe_get w_il_c j)
                slice_cols slice_rows k
            end
            else if t = 0 then Builder.add_null (Array.unsafe_get blds j)
            else (Array.unsafe_get fbs j) ()
          done
        end;
        if n_flt > 0 then begin
          let blds = ab.w_flt_b in
          for j = 0 to n_flt - 1 do
            let k = Array.unsafe_get w_flt_k j in
            let t = Array.unsafe_get tags k in
            let bld = Array.unsafe_get blds j in
            if t = 2 then begin
              Array.unsafe_set tags k 0;
              Builder.add_float bld (Array.unsafe_get float_vals k)
            end
            else if t = 0 then Builder.add_null bld
            else if t = 6 then begin
              Array.unsafe_set tags k 0;
              add_from_cached Type.Float bld
                (Array.unsafe_get w_flt_c j)
                slice_cols slice_rows k
            end
            else assert false
          done
        end;
        if n_str > 0 then begin
          let blds = ab.w_str_b in
          for j = 0 to n_str - 1 do
            let k = Array.unsafe_get w_str_k j in
            let t = Array.unsafe_get tags k in
            let bld = Array.unsafe_get blds j in
            if t = 4 then begin
              Array.unsafe_set tags k 0;
              Builder.add_string bld (Array.unsafe_get str_vals k)
            end
            else if t = 0 then Builder.add_null bld
            else if t = 6 then begin
              Array.unsafe_set tags k 0;
              add_from_cached Type.String bld
                (Array.unsafe_get w_str_c j)
                slice_cols slice_rows k
            end
            else assert false
          done
        end;
        if n_other > 0 then begin
          let fbs = ab.w_other in
          for j = 0 to n_other - 1 do
            (Array.unsafe_get fbs j) ()
          done
        end;
        if npass > 0 then begin
          let i = !cur_row in
          if c = 0 then first_src := i
          else if i <> !first_src + c then contig := false;
          Array.unsafe_set sources c i
        end;
        if ordinal then begin
          Array.unsafe_set ordinals c !cur_rank;
          incr cur_rank
        end;
        count := c + 1;
        if c + 1 >= batch_size then flush ()
      in
      let emitter = { Logical.record = r; commit } in
      Expr.reset_record_out r;
      let call = f args emitter in
      for i = 0 to n - 1 do
        cur_row := i;
        cur_rank := 0;
        call i
      done;
      flush ();
      Array.iter clear_cache caches;
      Expr.clear_record_out_refs r
    end
  in
  { sink with push }
