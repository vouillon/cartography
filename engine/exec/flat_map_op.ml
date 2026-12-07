module Builder = Column.Builder

let flat_map ~batch_size ~inputs ~passthrough ~outputs ~kept ~ordinal ~name ~origin
    (f : Logical.row_fn) (sink : Sink.t) =
  let kept = Array.of_list kept and passthrough = Array.of_list passthrough in
  let udf =
    { Expr.r_name = name; origin; outputs = Array.to_list outputs; r_inputs = []; r_f = (fun _ _ -> ()) }
  in
  let r = Expr.record_out udf in
  let sources = Array.make batch_size 0 in
  let ordinals = if ordinal then Array.make batch_size 0 else [||] in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    let n = b.length in
    if n > 0 then begin
      let args =
        { Batch.length = n; columns = Array.map (fun (Rexpr.Any e) -> Column.Any (Eval.eval e b)) inputs; selection = None }
      in
      let call = f args in
      let new_builders () =
        Array.map
          (fun k ->
            let (Type.Any ty) = snd outputs.(k) in
            Builder.Any (Builder.create ty))
          kept
      in
      let builders = ref (new_builders ()) in
      let count = ref 0 in
      let contig = ref true in
      let first_src = ref 0 in
      let flush () =
        let c = !count in
        if c > 0 then begin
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
          sink.push { length = c; columns = Array.concat [ pass; outs; ord ]; selection = None };
          builders := new_builders ();
          count := 0;
          contig := true
        end
      in
      for i = 0 to n - 1 do
        let rank = ref 0 in
        call i (fun set ->
            Expr.reset_record_out r;
            set r;
            let bs = !builders in
            for j = 0 to Array.length kept - 1 do
              let k = Array.unsafe_get kept j in
              let (Builder.Any bld) = Array.unsafe_get bs j in
              match Array.unsafe_get r.slots k with
              | Expr.Unset -> Builder.add_null bld
              | Expr.Set (ty, v) -> (
                  match Type.equal ty (Builder.ty bld) with
                  | Some Equal -> Builder.add bld v
                  | None -> assert false (* checked by Record.set *))
              | Expr.Set_int_array arr -> (
                  match Type.equal (Type.List Type.Int) (Builder.ty bld) with
                  | Some Equal -> Builder.add_int_array bld arr
                  | None -> assert false)
              | Expr.Set_from_slice (ty, col, phys) -> (
                  match Type.equal ty (Builder.ty bld) with
                  | Some Equal -> Builder.add_from bld col phys
                  | None -> assert false)
            done;
            let c = !count in
            if c = 0 then first_src := i
            else if i <> !first_src + c then contig := false;
            Array.unsafe_set sources c i;
            if ordinal then Array.unsafe_set ordinals c !rank;
            incr rank;
            count := c + 1;
            if c + 1 >= batch_size then flush ())
      done;
      flush ()
    end
  in
  { sink with push }
