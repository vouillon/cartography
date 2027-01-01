let now () = Js_of_ocaml.(Js.to_float Performance.performance##now)

let draw ?budget ?(shows_relief = true) ?relief ?labels ~motion renderer loader
    cam =
  let frame = (Chunk_loader.manifest loader).frame in
  Chunk_loader.set_hysteresis loader 0.3;
  Chunk_loader.set_budget loader budget;
  Chunk_loader.update loader cam;
  let active_relief = if shows_relief then relief else None in
  let passes = Chunk_loader.passes loader in
  let pipeline = Motion.active motion && not (List.is_empty passes) in
  let run_prep () =
    let relief_changed =
      Option.fold ~none:false
        ~some:(fun d ->
          let s0 = Relief.stamp d in
          Relief.update d frame cam;
          Relief.stamp d <> s0)
        active_relief
    in
    let labels_changed =
      Option.fold ~none:false
        ~some:(fun ll ->
          let old_trees = fst (Label_layer.trees ll) in
          Label_layer.set_bridge_height ll ~version:0
            (fun ~x:_ ~y:_ ~tx:_ ~ty:_ -> None);
          Label_layer.set_pylon_mask ll ~version:0 (fun ~x:_ ~y:_ -> false);
          let chunks = Chunk_loader.labels loader in
          Label_layer.update ll cam chunks;
          let version, trees = Label_layer.trees ll in
          Tree_layer.set_trees (Chunk_renderer.trees renderer) ~version trees;
          (match active_relief with
          | Some d ->
              let t0 = now () in
              let step = Relief.contour_step cam in
              (* Admit numbers as a batch, after both layers have arrived.
                 Otherwise the order in the shared atlas depends on I/O.
                 While panning or loading newly entered tiles/chunks, hold
                 the already-placed numbers instead of flashing them off. *)
              let candidates =
                if step = 0 then Some []
                else if Relief.settled d && Label_layer.labels_known ll chunks
                then Some (Relief.contours d frame cam)
                else None
              in
              Label_layer.set_contours ll cam ~step candidates;
              Relief.set_gaps d (Label_layer.contour_gaps ll cam);
              Label_layer.note_contour_ms ll (now () -. t0)
          | None ->
              if Option.is_some relief then
                Label_layer.set_contours ll cam ~step:0 (Some []));
          let laid =
            if pipeline then Label_layer.prepare_layout ll cam else false
          in
          laid || version <> old_trees)
        labels
    in
    relief_changed || labels_changed
  in
  if not pipeline then ignore (run_prep ());
  let labels =
    Option.map
      (fun ll () -> Label_layer.draw ~defer_layout:pipeline ll cam)
      labels
  in
  let stats =
    Chunk_renderer.draw ~fast:(Motion.flinging motion) ?labels
      ?relief:active_relief renderer cam passes
  in
  (stats, if pipeline then run_prep else fun () -> false)
