module Builder = Column.Builder

type 'a slice_cache = {
  mutable any : Column.any;
  mutable col : 'a Column.t option;
}

type any_cache = Any_cache : 'a slice_cache -> any_cache

type slot_writer =
  | W_int of int * int Builder.t * int slice_cache
  | W_bool of int * bool Builder.t * bool slice_cache
  | W_float of int * float Builder.t * float slice_cache
  | W_string of int * string Builder.t * string slice_cache
  | W_int_list of
      int * int list Builder.t * int list slice_cache * (unit -> unit)
  | W_other of (unit -> unit)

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

let make_fast_writer (type a) (r : Expr.record_out) (k : int)
    (bld : a Builder.t) (Any_cache cache : any_cache) : slot_writer =
  match Builder.ty bld with
  | Type.Int ->
      W_int (k, bld, (Obj.magic cache : int slice_cache))
  | Type.Bool ->
      W_bool (k, bld, (Obj.magic cache : bool slice_cache))
  | Type.Float ->
      W_float (k, bld, (Obj.magic cache : float slice_cache))
  | Type.String ->
      W_string (k, bld, (Obj.magic cache : string slice_cache))
  | Type.List Type.Int ->
      W_int_list
        ( k,
          bld,
          (Obj.magic cache : int list slice_cache),
          Expr.make_slot_writer ~clear_tag:true r k bld )
  | _ -> W_other (Expr.make_slot_writer ~clear_tag:true r k bld)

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
      let call = f args in
      let builders = ref [||] in
      let writers = ref [||] in
      let init_builders () =
        let cap = max 16 (min batch_size (min n !est_cap)) in
        let bs =
          Array.map
            (fun k ->
              let (Type.Any ty) = snd outputs.(k) in
              Builder.Any (Builder.create ~capacity:cap ty))
            kept
        in
        let ws =
          Array.mapi
            (fun j (Builder.Any bld) ->
              make_fast_writer r (Array.unsafe_get kept j) bld
                (Array.unsafe_get caches j))
            bs
        in
        builders := bs;
        writers := ws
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
              !builders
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
          builders := [||];
          writers := [||];
          count := 0;
          contig := true;
          Expr.clear_record_out_refs r;
          sink.push { length = c; columns; selection = None }
        end
      in
      let cur_row = ref 0 and cur_rank = ref 0 in
      let commit () =
        if !count = 0 then init_builders ();
        let ws = !writers in
        for j = 0 to nkept - 1 do
          match Array.unsafe_get ws j with
          | W_int (k, bld, cache) ->
              let t = Array.unsafe_get tags k in
              Array.unsafe_set tags k 0;
              if t = 1 then Builder.add_int bld (Array.unsafe_get int_vals k)
              else if t = 0 then Builder.add_null bld
              else if t = 6 then
                add_from_cached Type.Int bld cache slice_cols slice_rows k
              else assert false
          | W_bool (k, bld, cache) ->
              let t = Array.unsafe_get tags k in
              Array.unsafe_set tags k 0;
              if t = 3 then
                Builder.add_bool bld (Array.unsafe_get int_vals k <> 0)
              else if t = 0 then Builder.add_null bld
              else if t = 6 then
                add_from_cached Type.Bool bld cache slice_cols slice_rows k
              else assert false
          | W_int_list (k, bld, cache, fallback) ->
              let t = Array.unsafe_get tags k in
              if t = 5 then begin
                Array.unsafe_set tags k 0;
                Builder.add_int_subarray bld
                  (Array.unsafe_get arr_vals k)
                  ~pos:(Array.unsafe_get arr_pos k)
                  ~len:(Array.unsafe_get arr_len k)
              end
              else if t = 6 then begin
                Array.unsafe_set tags k 0;
                add_from_cached (Type.List Type.Int) bld cache slice_cols
                  slice_rows k
              end
              else if t = 0 then Builder.add_null bld
              else fallback ()
          | W_float (k, bld, cache) ->
              let t = Array.unsafe_get tags k in
              Array.unsafe_set tags k 0;
              if t = 2 then
                Builder.add_float bld (Array.unsafe_get float_vals k)
              else if t = 0 then Builder.add_null bld
              else if t = 6 then
                add_from_cached Type.Float bld cache slice_cols slice_rows k
              else assert false
          | W_string (k, bld, cache) ->
              let t = Array.unsafe_get tags k in
              Array.unsafe_set tags k 0;
              if t = 4 then Builder.add_string bld (Array.unsafe_get str_vals k)
              else if t = 0 then Builder.add_null bld
              else if t = 6 then
                add_from_cached Type.String bld cache slice_cols slice_rows k
              else assert false
          | W_other fallback -> fallback ()
        done;
        let c = !count in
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
      for i = 0 to n - 1 do
        cur_row := i;
        cur_rank := 0;
        call i emitter
      done;
      flush ();
      Array.iter clear_cache caches;
      Expr.clear_record_out_refs r
    end
  in
  { sink with push }
