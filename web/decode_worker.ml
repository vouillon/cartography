open Js_of_ocaml
module Int_tbl = Hashtbl.Make (Int)

type job = {
  gen : int;
  client : int;
  on_result : Tri_wasm.decoded -> float -> (unit -> unit) -> unit;
  on_miss : unit -> unit;
  on_error : string -> unit;
  on_dead : unit -> unit;
}

type fetch_job = {
  f_gen : int;
  f_client : int;
  mutable f_fetched : bool;
  mutable f_weight : int;
  f_remaining : unit Int_tbl.t;
  f_on_done : bytes:int -> ok_chunks:int list -> stale_chunks:int list -> unit;
  f_on_result : int -> Tri_wasm.decoded -> float -> (unit -> unit) -> unit;
  f_on_error : int -> string -> unit;
  f_on_fetch_error : string -> unit;
  f_on_dead : fetched:bool -> remaining_chunks:int list -> unit;
}

type slot = {
  worker : Js.Unsafe.any;
  waiting : job Int_tbl.t;
  fetches : fetch_job Int_tbl.t;
  mutable alive : bool;
  mutable in_flight : int;
  has_store : bool;
}

type pool = {
  slots : slot array;
  mutable next : int;
  mutable rr : int;
  mutable next_client : int;
}

type t = { pool : pool; client : int; tall : bool }
type prestarted = Js.Unsafe.any array

let get (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let present (x : Js.Unsafe.any) = not (Js.Unsafe.equals x Js.null)
let inj = Js.Unsafe.inject
let str s = inj (Js.string s)
let num x = inj (Js.number_of_float x)
let num_i i = num (float_of_int i)
let to_float (x : Js.Unsafe.any) = Js.float_of_number (Js.Unsafe.coerce x)
let to_int (x : Js.Unsafe.any) = int_of_float (to_float x)

let to_string (x : Js.Unsafe.any) =
  Js.to_string (Js.Unsafe.coerce x : Js.js_string Js.t)

let to_bool (x : Js.Unsafe.any) = Js.to_bool (Js.Unsafe.coerce x)

let to_buf (x : Js.Unsafe.any) : Typed_array.arrayBuffer Js.t =
  Js.Unsafe.coerce x

let to_int_list (x : Js.Unsafe.any) =
  let a : Js.number Js.t Js.js_array Js.t = Js.Unsafe.coerce x in
  List.init a##.length (fun i ->
      int_of_float
        (Js.float_of_number
           (Js.Optdef.get (Js.array_get a i) (fun () -> assert false))))

let absolute url : string =
  Js.to_string
    (Js.Unsafe.get
       (Js.Unsafe.new_obj
          (Js.Unsafe.get Js.Unsafe.global "URL")
          [| str url; Js.Unsafe.get Dom_html.document "baseURI" |])
       "href")

let alive t = Array.exists (fun s -> s.alive) t.pool.slots

let has_store_port t =
  Array.exists (fun s -> s.alive && s.has_store) t.pool.slots

let terminate_worker w =
  try ignore (Js.Unsafe.meth_call w "terminate" [||] : Js.Unsafe.any)
  with _ -> ()

let die_slot s =
  if s.alive then begin
    s.alive <- false;
    s.in_flight <- 0;
    terminate_worker s.worker;
    let jobs = Int_tbl.fold (fun _ j acc -> j :: acc) s.waiting [] in
    let fetches = Int_tbl.fold (fun _ f acc -> f :: acc) s.fetches [] in
    Int_tbl.clear s.waiting;
    Int_tbl.clear s.fetches;
    List.iter (fun j -> j.on_dead ()) jobs;
    List.iter
      (fun f ->
        let rem = Int_tbl.fold (fun c () acc -> c :: acc) f.f_remaining [] in
        f.f_on_dead ~fetched:f.f_fetched ~remaining_chunks:rem)
      fetches
  end

let make_recycler s (buf : Typed_array.arrayBuffer Js.t) =
  let used = ref false in
  fun () ->
    if (not !used) && s.alive then begin
      used := true;
      let msg = Js.Unsafe.obj [| ("op", str "recycle"); ("buf", inj buf) |] in
      try
        ignore
          (Js.Unsafe.meth_call s.worker "postMessage"
             [| inj msg; inj (Js.array [| inj buf |]) |]
            : Js.Unsafe.any)
      with _ -> ()
    end

let decode_reply s (d : Js.Unsafe.any) : Tri_wasm.decoded * (unit -> unit) =
  let buf = to_buf (get d "packBuf") in
  let padded_points = to_int (get d "paddedPoints") in
  let index_count = to_int (get d "indexCount") in
  let group_count = to_int (get d "groupCount") in
  let wide = to_bool (get d "wide") in
  let o_indices = to_int (get d "oIndices") in
  let indices : Typed_array.arrayBufferView Js.t =
    if wide then
      (new%js Typed_array.uint32Array_inBuffer buf o_indices index_count
        :> Typed_array.arrayBufferView Js.t)
    else
      (new%js Typed_array.uint16Array_inBuffer buf o_indices index_count
        :> Typed_array.arrayBufferView Js.t)
  in
  let dist_count = to_int (get d "distCount") in
  let distances =
    if dist_count = 0 then None
    else
      let dist_padded = to_int (get d "distPadded") in
      Some
        ( new%js Typed_array.float32Array_inBuffer
            buf
            (to_int (get d "oDistances"))
            (2 * dist_padded),
          dist_count,
          dist_padded )
  in
  let off_count = to_int (get d "offCount") in
  let offset_points =
    if off_count = 0 then None
    else
      let off_padded = to_int (get d "offPadded") in
      Some
        ( new%js Typed_array.float32Array_inBuffer
            buf
            (to_int (get d "oOffsetPoints"))
            (2 * off_padded),
          off_count,
          off_padded )
  in
  let slice_count = to_int (get d "sliceCount") in
  let offset_slices =
    if slice_count = 0 then None
    else
      Some
        (new%js Typed_array.int32Array_inBuffer
           buf
           (to_int (get d "oOffsetSlices"))
           (4 * slice_count))
  in
  let tall_rows_padded = to_int (get d "tallRowsPadded") in
  let tall_rows =
    if tall_rows_padded <= 0 then None
    else
      Some
        ( new%js Typed_array.uint8Array_inBuffer
            buf
            (to_int (get d "oTallRows"))
            (2 * tall_rows_padded),
          tall_rows_padded )
  in
  let slope_corners_padded = to_int (get d "slopeCornersPadded") in
  let slope_corners =
    if slope_corners_padded <= 0 then None
    else
      Some
        ( new%js Typed_array.uint8Array_inBuffer
            buf
            (to_int (get d "oSlopeCorners"))
            (4 * slope_corners_padded),
          slope_corners_padded )
  in
  let building_bases =
    if tall_rows_padded <= 0 then None
    else
      Some
        ( new%js Typed_array.int16Array_inBuffer
            buf
            (to_int (get d "oBases"))
            (2 * tall_rows_padded),
          tall_rows_padded )
  in
  ( {
      Tri_wasm.tier = to_int (get d "tier");
      origin_x = to_float (get d "originX");
      origin_y = to_float (get d "originY");
      points =
        new%js Typed_array.float32Array_inBuffer
          buf
          (to_int (get d "oPoints"))
          (2 * padded_points);
      point_count = to_int (get d "pointCount");
      padded_points;
      indices;
      index_count;
      wide;
      group_count;
      groups =
        new%js Typed_array.int32Array_inBuffer
          buf
          (to_int (get d "oGroups"))
          (9 * group_count);
      source_ranges =
        new%js Typed_array.int32Array_inBuffer
          buf
          (to_int (get d "oSources"))
          (2 * group_count);
      route_ranges =
        new%js Typed_array.int32Array_inBuffer
          buf
          (to_int (get d "oRoutes"))
          (4 * to_int (get d "routeCount"));
      group_boxes =
        new%js Typed_array.float32Array_inBuffer
          buf
          (to_int (get d "oGroupBoxes"))
          (4 * group_count);
      group_dist_shifts =
        new%js Typed_array.int32Array_inBuffer
          buf
          (to_int (get d "oGroupDistShifts"))
          group_count;
      group_offset_ranges =
        new%js Typed_array.int32Array_inBuffer
          buf
          (to_int (get d "oGroupOffsetRanges"))
          (2 * group_count);
      distances;
      offset_points;
      offset_slices;
      tall_rows;
      slope_corners;
      building_bases;
    },
    make_recycler s buf )

let finish_fetch_chunk s id f chunk =
  Int_tbl.remove f.f_remaining chunk;
  f.f_weight <- max 0 (f.f_weight - 1);
  s.in_flight <- max 0 (s.in_flight - 1);
  if Int_tbl.length f.f_remaining = 0 then Int_tbl.remove s.fetches id

let on_message s (ev : Js.Unsafe.any) =
  let d = get ev "data" in
  if present d then
    match to_string (get d "op") with
    | "decoded" ->
        let id = to_int (get d "id") in
        if to_bool (get d "fetchChunk") then
          begin match Int_tbl.find_opt s.fetches id with
          | None -> (make_recycler s (to_buf (get d "packBuf"))) ()
          | Some f ->
              let chunk = to_int (get d "chunk") in
              if Int_tbl.mem f.f_remaining chunk then begin
                finish_fetch_chunk s id f chunk;
                let decoded, recycle = decode_reply s d in
                f.f_on_result chunk decoded
                  (to_float (get d "decodeMs"))
                  recycle
              end
              else (make_recycler s (to_buf (get d "packBuf"))) ()
          end
        else
          begin match Int_tbl.find_opt s.waiting id with
          | None -> (make_recycler s (to_buf (get d "packBuf"))) ()
          | Some job ->
              Int_tbl.remove s.waiting id;
              s.in_flight <- max 0 (s.in_flight - 1);
              let decoded, recycle = decode_reply s d in
              job.on_result decoded (to_float (get d "decodeMs")) recycle
          end
    | "error" ->
        let id = to_int (get d "id") in
        if to_bool (get d "fetchChunk") then
          begin match Int_tbl.find_opt s.fetches id with
          | None -> ()
          | Some f ->
              let chunk = to_int (get d "chunk") in
              if Int_tbl.mem f.f_remaining chunk then begin
                finish_fetch_chunk s id f chunk;
                f.f_on_error chunk (to_string (get d "msg"))
              end
          end
        else
          begin match Int_tbl.find_opt s.waiting id with
          | None -> ()
          | Some job ->
              Int_tbl.remove s.waiting id;
              s.in_flight <- max 0 (s.in_flight - 1);
              job.on_error (to_string (get d "msg"))
          end
    | "miss" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt s.waiting id with
        | None -> ()
        | Some job ->
            Int_tbl.remove s.waiting id;
            s.in_flight <- max 0 (s.in_flight - 1);
            job.on_miss ())
    | "fetchDone" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt s.fetches id with
        | None -> ()
        | Some f ->
            let ok_chunks = to_int_list (get d "okChunks")
            and stale_chunks = to_int_list (get d "staleChunks")
            and bytes = to_int (get d "bytes") in
            let n_ok = List.length ok_chunks in
            let delta = f.f_weight - n_ok in
            if delta > 0 then s.in_flight <- max 0 (s.in_flight - delta);
            f.f_weight <- n_ok;
            f.f_fetched <- true;
            Int_tbl.clear f.f_remaining;
            List.iter (fun c -> Int_tbl.replace f.f_remaining c ()) ok_chunks;
            if List.is_empty ok_chunks then Int_tbl.remove s.fetches id;
            f.f_on_done ~bytes ~ok_chunks ~stale_chunks)
    | "fetchError" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt s.fetches id with
        | None -> ()
        | Some f ->
            Int_tbl.remove s.fetches id;
            s.in_flight <- max 0 (s.in_flight - f.f_weight);
            f.f_weight <- 0;
            f.f_on_fetch_error (to_string (get d "msg")))
    | "failed" -> die_slot s
    | _ -> ()

let mask_pairs ~buckets (flags : bool array) =
  let count = ref 0 in
  for k = 0 to Array.length flags - 1 do
    if flags.(k) then incr count
  done;
  let a = new%js Typed_array.int32Array (2 * !count) in
  let j = ref 0 in
  for k = 0 to Array.length flags - 1 do
    if flags.(k) then begin
      Typed_array.set a !j (Js.number_of_float (float_of_int (k / buckets)));
      Typed_array.set a (!j + 1)
        (Js.number_of_float (float_of_int (k mod buckets)));
      j := !j + 2
    end
  done;
  a

let spawn_workers ~script count =
  let g = Js.Unsafe.global in
  let worker_ctor : Js.Unsafe.any = Js.Unsafe.get g "Worker" in
  if not (present worker_ctor) then [||]
  else
    let rec go acc n =
      if n <= 0 then Array.of_list (List.rev acc)
      else
        match Js.Unsafe.new_obj worker_ctor [| str script |] with
        | exception _ -> Array.of_list (List.rev acc)
        | w -> go (w :: acc) (n - 1)
    in
    go [] (max 1 count)

let prestart ?(script = "decode_worker.js") ~count () =
  let ws = spawn_workers ~script count in
  if Array.length ws = 0 then None else Some ws

let discard_prestarted ws = Array.iter terminate_worker ws

let share ?(tall = true) t =
  let client = t.pool.next_client in
  t.pool.next_client <- client + 1;
  { pool = t.pool; client; tall }

let create ?(script = "decode_worker.js") ?prestarted ?(count = 1)
    ?make_store_port ?tall_config ~(wasm_module : Tri_wasm.module_) ~buckets
    ~dashed ~has_offset ~(smoothing : Tri_wasm.smoothing option) () =
  let count = max 1 count in
  let workers =
    match prestarted with
    | Some ws ->
        let have = Array.length ws in
        if have >= count then begin
          for i = count to have - 1 do
            terminate_worker ws.(i)
          done;
          Array.sub ws 0 count
        end
        else Array.append ws (spawn_workers ~script (count - have))
    | None -> spawn_workers ~script count
  in
  if Array.length workers = 0 then None
  else
    let dashed_a = mask_pairs ~buckets dashed in
    let offset_a = mask_pairs ~buckets has_offset in
    let smooth_args =
      match smoothing with
      | None -> []
      | Some s ->
          [
            ("smoothTier", num_i s.smooth_tier);
            ("smoothClasses", inj (Js.array (Array.map num_i s.smooth_classes)));
          ]
    in
    let tall_template =
      Option.map
        (fun ( frame_origin_y,
               style_rows,
               slope_kind,
               slope_base,
               slope_top,
               part_kind ) ->
          let int32_of a =
            let t = new%js Typed_array.int32Array (Array.length a) in
            Array.iteri
              (fun i v -> Typed_array.set t i (Js.number_of_float (float v)))
              a;
            t
          and uint8_of a =
            let t = new%js Typed_array.uint8Array (Array.length a) in
            Array.iteri (fun i v -> Typed_array.set t i v) a;
            t
          and float32_of a =
            let t = new%js Typed_array.float32Array (Array.length a) in
            Array.iteri (fun i v -> Typed_array.set t i (Js.float v)) a;
            t
          in
          ( frame_origin_y,
            int32_of style_rows,
            uint8_of slope_kind,
            float32_of slope_base,
            float32_of slope_top,
            uint8_of part_kind ))
        tall_config
    in
    let init_slot worker =
      let store_port = Option.bind make_store_port (fun f -> f ()) in
      let s =
        {
          worker;
          waiting = Int_tbl.create 32;
          fetches = Int_tbl.create 16;
          alive = true;
          in_flight = 0;
          has_store = Option.is_some store_port;
        }
      in
      Js.Unsafe.set worker (Js.string "onmessage")
        (inj (Js.wrap_callback (fun ev -> on_message s ev)));
      Js.Unsafe.set worker (Js.string "onerror")
        (inj (Js.wrap_callback (fun _ -> die_slot s)));
      Js.Unsafe.set worker
        (Js.string "onmessageerror")
        (inj (Js.wrap_callback (fun _ -> die_slot s)));
      let d_buf = dashed_a##.buffer##slice 0 dashed_a##.byteLength in
      let o_buf = offset_a##.buffer##slice 0 offset_a##.byteLength in
      let d_view = new%js Typed_array.int32Array_fromBuffer d_buf
      and o_view = new%js Typed_array.int32Array_fromBuffer o_buf in
      let tall_args, tall_xfers =
        match tall_template with
        | None -> ([], [])
        | Some (foy, sr, sk, sb, st, pk) ->
            let sr_b = sr##.buffer##slice 0 sr##.byteLength
            and sk_b = sk##.buffer##slice 0 sk##.byteLength
            and sb_b = sb##.buffer##slice 0 sb##.byteLength
            and st_b = st##.buffer##slice 0 st##.byteLength
            and pk_b = pk##.buffer##slice 0 pk##.byteLength in
            let cfg =
              Js.Unsafe.obj
                [|
                  ("buckets", num_i buckets);
                  ("frameOriginY", num foy);
                  ( "styleRows",
                    inj (new%js Typed_array.int32Array_fromBuffer sr_b) );
                  ( "slopeKind",
                    inj (new%js Typed_array.uint8Array_fromBuffer sk_b) );
                  ( "slopeBase",
                    inj (new%js Typed_array.float32Array_fromBuffer sb_b) );
                  ( "slopeTop",
                    inj (new%js Typed_array.float32Array_fromBuffer st_b) );
                  ( "partKind",
                    inj (new%js Typed_array.uint8Array_fromBuffer pk_b) );
                |]
            in
            ( [ ("tall", cfg) ],
              [ inj sr_b; inj sk_b; inj sb_b; inj st_b; inj pk_b ] )
      in
      let msg =
        Js.Unsafe.obj
          (Array.of_list
             ([
                ("op", str "init");
                ("module", (wasm_module : Js.Unsafe.any));
                ("dashed", inj d_view);
                ("offset", inj o_view);
              ]
             @ smooth_args @ tall_args
             @
             match store_port with
             | Some p -> [ ("storePort", p) ]
             | None -> []))
      in
      let transfer =
        Js.array
          (Array.of_list
             ([ inj d_buf; inj o_buf ]
             @ tall_xfers
             @ match store_port with Some p -> [ p ] | None -> []))
      in
      try
        ignore
          (Js.Unsafe.meth_call worker "postMessage" [| inj msg; inj transfer |]
            : Js.Unsafe.any);
        Some s
      with _ ->
        die_slot s;
        None
    in
    let slots =
      Array.to_list workers |> List.filter_map init_slot |> Array.of_list
    in
    if Array.length slots = 0 then None
    else
      let pool = { slots; next = 1; rr = 0; next_client = 1 } in
      Some { pool; client = 0; tall = Option.is_some tall_config }

let pick_slot t ~need_store =
  let pool = t.pool in
  let n = Array.length pool.slots in
  let best = ref (-1) and best_load = ref max_int in
  for k = 0 to n - 1 do
    let idx = (pool.rr + k) mod n in
    let s = pool.slots.(idx) in
    if s.alive && ((not need_store) || s.has_store) && s.in_flight < !best_load
    then begin
      best := idx;
      best_load := s.in_flight
    end
  done;
  if !best < 0 then None
  else begin
    pool.rr <- (!best + 1) mod n;
    Some pool.slots.(!best)
  end

let cancel t ~generation =
  Array.iter
    (fun s ->
      let stale_jobs =
        Int_tbl.fold
          (fun id (j : job) acc ->
            if j.client = t.client && j.gen < generation then id :: acc else acc)
          s.waiting []
      in
      List.iter
        (fun id ->
          Int_tbl.remove s.waiting id;
          s.in_flight <- max 0 (s.in_flight - 1))
        stale_jobs;
      let stale_fetches =
        Int_tbl.fold
          (fun id f acc ->
            if f.f_client = t.client && f.f_gen < generation then (id, f) :: acc
            else acc)
          s.fetches []
      in
      List.iter
        (fun (id, f) ->
          Int_tbl.remove s.fetches id;
          s.in_flight <- max 0 (s.in_flight - f.f_weight);
          f.f_weight <- 0)
        stale_fetches;
      if s.alive then
        let msg =
          Js.Unsafe.obj
            [|
              ("op", str "cancel");
              ("client", num_i t.client);
              ("gen", num_i generation);
            |]
        in
        try
          ignore
            (Js.Unsafe.meth_call s.worker "postMessage" [| inj msg |]
              : Js.Unsafe.any)
        with _ -> die_slot s)
    t.pool.slots

let decode t ~generation ~chunk ~buf ~pos ~len ~transfer ~points ~features
    ~on_result ~on_error ~on_dead =
  match pick_slot t ~need_store:false with
  | None -> on_dead ()
  | Some s -> (
      let id = t.pool.next in
      t.pool.next <- id + 1;
      let send_buf, send_pos =
        if transfer && pos = 0 && len = buf##.byteLength then (buf, 0)
        else (buf##slice pos (pos + len), 0)
      in
      Int_tbl.replace s.waiting id
        {
          gen = generation;
          client = t.client;
          on_result;
          on_miss = ignore;
          on_error;
          on_dead;
        };
      s.in_flight <- s.in_flight + 1;
      let msg =
        Js.Unsafe.obj
          [|
            ("op", str "decode");
            ("id", num_i id);
            ("gen", num_i generation);
            ("client", num_i t.client);
            ("noTall", inj (Js.bool (not t.tall)));
            ("chunk", num_i chunk);
            ("buf", inj send_buf);
            ("pos", num_i send_pos);
            ("len", num_i len);
            ("points", num_i points);
            ("features", num_i features);
          |]
      in
      try
        ignore
          (Js.Unsafe.meth_call s.worker "postMessage"
             [| inj msg; inj (Js.array [| inj send_buf |]) |]
            : Js.Unsafe.any)
      with _ ->
        Int_tbl.remove s.waiting id;
        s.in_flight <- max 0 (s.in_flight - 1);
        die_slot s;
        on_dead ())

let decode_store t ~generation ~chunk ~key ~len ~points ~features ~verify
    ~on_result ~on_miss ~on_error ~on_dead =
  match pick_slot t ~need_store:true with
  | None ->
      on_dead ();
      ignore
  | Some s -> (
      let id = t.pool.next in
      t.pool.next <- id + 1;
      Int_tbl.replace s.waiting id
        {
          gen = generation;
          client = t.client;
          on_result;
          on_miss;
          on_error;
          on_dead;
        };
      s.in_flight <- s.in_flight + 1;
      let msg =
        Js.Unsafe.obj
          [|
            ("op", str "decodeStore");
            ("id", num_i id);
            ("gen", num_i generation);
            ("client", num_i t.client);
            ("noTall", inj (Js.bool (not t.tall)));
            ("chunk", num_i chunk);
            ("key", str key);
            ("len", num_i len);
            ("points", num_i points);
            ("features", num_i features);
            ("verify", inj (Js.bool verify));
          |]
      in
      let abort () =
        if Int_tbl.mem s.waiting id then begin
          Int_tbl.remove s.waiting id;
          s.in_flight <- max 0 (s.in_flight - 1)
        end;
        if s.alive then
          let m =
            Js.Unsafe.obj [| ("op", str "abortStore"); ("id", num_i id) |]
          in
          try
            ignore
              (Js.Unsafe.meth_call s.worker "postMessage" [| inj m |]
                : Js.Unsafe.any)
          with _ -> die_slot s
      in
      try
        ignore
          (Js.Unsafe.meth_call s.worker "postMessage" [| inj msg |]
            : Js.Unsafe.any);
        abort
      with _ ->
        Int_tbl.remove s.waiting id;
        s.in_flight <- max 0 (s.in_flight - 1);
        die_slot s;
        on_dead ();
        ignore)

let fetch_decode t ~generation ~url ~first ~last ~items ~on_fetch_done
    ~on_chunk_result ~on_chunk_error ~on_fetch_error ~on_dead =
  match pick_slot t ~need_store:true with
  | None ->
      on_dead ~fetched:false ~remaining_chunks:[];
      ignore
  | Some s -> (
      let id = t.pool.next in
      t.pool.next <- id + 1;
      let weight = List.length items in
      let remaining = Int_tbl.create weight in
      Int_tbl.replace s.fetches id
        {
          f_gen = generation;
          f_client = t.client;
          f_fetched = false;
          f_weight = weight;
          f_remaining = remaining;
          f_on_done = on_fetch_done;
          f_on_result = on_chunk_result;
          f_on_error = on_chunk_error;
          f_on_fetch_error = on_fetch_error;
          f_on_dead = on_dead;
        };
      s.in_flight <- s.in_flight + weight;
      let js_items =
        Js.array
          (Array.of_list
             (List.map
                (fun (chunk, key, offset, len, points, features) ->
                  Js.array
                    [|
                      num_i chunk;
                      str key;
                      num offset;
                      num_i len;
                      num_i points;
                      num_i features;
                    |])
                items))
      in
      let msg =
        Js.Unsafe.obj
          [|
            ("op", str "fetchDecode");
            ("id", num_i id);
            ("gen", num_i generation);
            ("client", num_i t.client);
            ("noTall", inj (Js.bool (not t.tall)));
            ("url", str (absolute url));
            ("first", num first);
            ("last", num last);
            ("items", inj js_items);
          |]
      in
      let abort () =
        (match Int_tbl.find_opt s.fetches id with
        | Some f ->
            Int_tbl.remove s.fetches id;
            s.in_flight <- max 0 (s.in_flight - f.f_weight);
            f.f_weight <- 0
        | None -> ());
        if s.alive then
          let m =
            Js.Unsafe.obj [| ("op", str "abortFetch"); ("id", num_i id) |]
          in
          try
            ignore
              (Js.Unsafe.meth_call s.worker "postMessage" [| inj m |]
                : Js.Unsafe.any)
          with _ -> die_slot s
      in
      try
        ignore
          (Js.Unsafe.meth_call s.worker "postMessage" [| inj msg |]
            : Js.Unsafe.any);
        abort
      with _ ->
        Int_tbl.remove s.fetches id;
        s.in_flight <- max 0 (s.in_flight - weight);
        die_slot s;
        on_dead ~fetched:false ~remaining_chunks:[];
        ignore)
