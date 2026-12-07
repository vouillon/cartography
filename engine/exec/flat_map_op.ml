module Builder = Column.Builder

let int_min (a : int) (b : int) = if a <= b then a else b
let int_max (a : int) (b : int) = if a >= b then a else b

let flat_map ~batch_size ~inputs ~passthrough ~outputs ~kept ~ordinal ~name ~origin
    (f : Logical.row_fn) (sink : Sink.t) =
  let kept = Array.of_list kept and passthrough = Array.of_list passthrough in
  let nkept = Array.length kept in
  let udf =
    { Expr.r_name = name; origin; outputs = Array.to_list outputs; r_inputs = []; r_f = (fun _ _ -> ()) }
  in
  let r = Expr.record_out udf in
  let sources = Array.make batch_size 0 in
  let ordinals = if ordinal then Array.make batch_size 0 else [||] in
  let est_cap = ref 64 in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      let args =
        { Batch.length = n; columns = Array.map (fun (Rexpr.Any e) -> Column.Any (Eval.eval e b)) inputs; selection = None }
      in
      let call = f args in
      let builders = ref [||] in
      let writers = ref [||] in
      let init_builders () =
        let cap = int_max 16 (int_min batch_size (int_min n !est_cap)) in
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
              Expr.make_slot_writer ~clear_tag:true r (Array.unsafe_get kept j) bld)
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
          est_cap := int_max 16 (int_min batch_size c);
          let pass =
            if !contig then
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
              let rows = Array.sub sources 0 c in
              Array.map
                (fun j ->
                  let (Column.Any col) = b.columns.(j) in
                  Column.Any (Column.gather col rows))
                passthrough
          in
          let outs = Array.map (fun (Builder.Any bld) -> Column.Any (Builder.finish bld)) !builders in
          let ord =
            if ordinal then begin
              let b_ord = Engine_buffer.create Engine_buffer.int64 c in
              for i = 0 to c - 1 do
                Bigarray.Array1.unsafe_set b_ord i (Int64.of_int (Array.unsafe_get ordinals i))
              done;
              [| Column.Any (Column.of_ints b_ord) |]
            end
            else [||]
          in
          builders := [||];
          writers := [||];
          count := 0;
          contig := true;
          Expr.clear_record_out_refs r;
          sink.push { length = c; columns = Array.concat [ pass; outs; ord ]; selection = None }
        end
      in
      let cur_row = ref 0 and cur_rank = ref 0 in
      let emit set =
        if !count = 0 then init_builders ();
        set r;
        let ws = !writers in
        for j = 0 to nkept - 1 do
          (Array.unsafe_get ws j) ()
        done;
        let c = !count and i = !cur_row in
        if c = 0 then first_src := i
        else if i <> !first_src + c then contig := false;
        Array.unsafe_set sources c i;
        if ordinal then Array.unsafe_set ordinals c !cur_rank;
        incr cur_rank;
        count := c + 1;
        if c + 1 >= batch_size then flush ()
      in
      Expr.reset_record_out r;
      for i = 0 to n - 1 do
        cur_row := i;
        cur_rank := 0;
        call i emit
      done;
      flush ();
      Expr.clear_record_out_refs r
    end
  in
  { sink with push }
