module Builder = Column.Builder

let flat_map ~batch_size ~inputs ~passthrough ~outputs ~kept ~ordinal ~name ~origin
    (f : Logical.row_fn) (sink : Sink.t) =
  let kept = Array.of_list kept and passthrough = Array.of_list passthrough in
  let udf =
    { Expr.r_name = name; origin; outputs = Array.to_list outputs; r_inputs = []; r_f = (fun _ _ -> ()) }
  in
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
      let sources = ref [] and ordinals = ref [] and count = ref 0 in
      let flush () =
        if !count > 0 then begin
          let rows = Array.of_list (List.rev !sources) in
          let pass = Array.map (fun j -> let (Column.Any c) = b.columns.(j) in Column.Any (Column.gather c rows)) passthrough in
          let outs = Array.map (fun (Builder.Any bld) -> Column.Any (Builder.finish bld)) !builders in
          let ord =
            if ordinal then
              [| Column.Any (Column.of_ints (Engine_buffer.init Engine_buffer.int64 !count
                   (let a = Array.of_list (List.rev !ordinals) in fun i -> Int64.of_int a.(i)))) |]
            else [||]
          in
          sink.push { length = !count; columns = Array.concat [ pass; outs; ord ]; selection = None };
          builders := new_builders ();
          sources := [];
          ordinals := [];
          count := 0
        end
      in
      for i = 0 to n - 1 do
        let rank = ref 0 in
        call i (fun set ->
            let r = Expr.record_out udf in
            set r;
            Array.iteri
              (fun j k ->
                let (Builder.Any bld) = !builders.(j) in
                match r.slots.(k) with
                | Expr.Unset -> Builder.add_null bld
                | Expr.Set (ty, v) -> (
                    match Type.equal ty (Builder.ty bld) with
                    | Some Equal -> Builder.add bld v
                    | None -> assert false (* checked by Record.set *)))
              kept;
            sources := i :: !sources;
            ordinals := !rank :: !ordinals;
            incr rank;
            incr count;
            if !count >= batch_size then flush ())
      done;
      flush ()
    end
  in
  { sink with push }
