open Js_of_ocaml
module Int_tbl = Hashtbl.Make (Int)

type job = {
  gen : int;
  on_result : Tri_wasm.decoded -> float -> unit;
  on_miss : unit -> unit;
  on_error : string -> unit;
  on_dead : unit -> unit;
}

type fetch_job = {
  f_gen : int;
  mutable f_fetched : bool;
  f_remaining : unit Int_tbl.t;
  f_on_done : bytes:int -> ok_chunks:int list -> stale_chunks:int list -> unit;
  f_on_result : int -> Tri_wasm.decoded -> float -> unit;
  f_on_error : int -> string -> unit;
  f_on_fetch_error : string -> unit;
  f_on_dead : fetched:bool -> remaining_chunks:int list -> unit;
}

type t = {
  worker : Js.Unsafe.any;
  waiting : job Int_tbl.t;
  fetches : fetch_job Int_tbl.t;
  mutable next : int;
  mutable alive : bool;
  has_store : bool;
}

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

let alive t = t.alive
let has_store_port t = t.alive && t.has_store

let die t =
  if t.alive then begin
    t.alive <- false;
    (try ignore (Js.Unsafe.meth_call t.worker "terminate" [||] : Js.Unsafe.any)
     with _ -> ());
    let jobs = Int_tbl.fold (fun _ j acc -> j :: acc) t.waiting [] in
    let fetches = Int_tbl.fold (fun _ f acc -> f :: acc) t.fetches [] in
    Int_tbl.clear t.waiting;
    Int_tbl.clear t.fetches;
    List.iter (fun j -> j.on_dead ()) jobs;
    List.iter
      (fun f ->
        let rem = Int_tbl.fold (fun c () acc -> c :: acc) f.f_remaining [] in
        f.f_on_dead ~fetched:f.f_fetched ~remaining_chunks:rem)
      fetches
  end

let decode_reply (d : Js.Unsafe.any) : Tri_wasm.decoded =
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
  {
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
  }

let finish_fetch_chunk t id f chunk =
  Int_tbl.remove f.f_remaining chunk;
  if Int_tbl.length f.f_remaining = 0 then Int_tbl.remove t.fetches id

let on_message t (ev : Js.Unsafe.any) =
  let d = get ev "data" in
  if present d then
    match to_string (get d "op") with
    | "decoded" ->
        let id = to_int (get d "id") in
        if to_bool (get d "fetchChunk") then begin
          match Int_tbl.find_opt t.fetches id with
          | None -> ()
          | Some f ->
              let chunk = to_int (get d "chunk") in
              if Int_tbl.mem f.f_remaining chunk then begin
                finish_fetch_chunk t id f chunk;
                f.f_on_result chunk (decode_reply d) (to_float (get d "decodeMs"))
              end
        end
        else begin
          match Int_tbl.find_opt t.waiting id with
          | None -> ()
          | Some job ->
              Int_tbl.remove t.waiting id;
              job.on_result (decode_reply d) (to_float (get d "decodeMs"))
        end
    | "error" ->
        let id = to_int (get d "id") in
        if to_bool (get d "fetchChunk") then begin
          match Int_tbl.find_opt t.fetches id with
          | None -> ()
          | Some f ->
              let chunk = to_int (get d "chunk") in
              if Int_tbl.mem f.f_remaining chunk then begin
                finish_fetch_chunk t id f chunk;
                f.f_on_error chunk (to_string (get d "msg"))
              end
        end
        else begin
          match Int_tbl.find_opt t.waiting id with
          | None -> ()
          | Some job ->
              Int_tbl.remove t.waiting id;
              job.on_error (to_string (get d "msg"))
        end
    | "miss" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt t.waiting id with
        | None -> ()
        | Some job ->
            Int_tbl.remove t.waiting id;
            job.on_miss ())
    | "fetchDone" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt t.fetches id with
        | None -> ()
        | Some f ->
            let ok_chunks = to_int_list (get d "okChunks")
            and stale_chunks = to_int_list (get d "staleChunks")
            and bytes = to_int (get d "bytes") in
            f.f_fetched <- true;
            Int_tbl.clear f.f_remaining;
            List.iter (fun c -> Int_tbl.replace f.f_remaining c ()) ok_chunks;
            if List.is_empty ok_chunks then Int_tbl.remove t.fetches id;
            f.f_on_done ~bytes ~ok_chunks ~stale_chunks)
    | "fetchError" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt t.fetches id with
        | None -> ()
        | Some f ->
            Int_tbl.remove t.fetches id;
            f.f_on_fetch_error (to_string (get d "msg")))
    | "failed" -> die t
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

let create ?(script = "decode_worker.js") ?store_port ~wasm ~buckets ~dashed
    ~has_offset () =
  let g = Js.Unsafe.global in
  let worker_ctor : Js.Unsafe.any = Js.Unsafe.get g "Worker" in
  if not (present worker_ctor) then None
  else
    match Js.Unsafe.new_obj worker_ctor [| str script |] with
    | exception _ -> None
    | worker ->
        let t =
          {
            worker;
            waiting = Int_tbl.create 32;
            fetches = Int_tbl.create 16;
            next = 1;
            alive = true;
            has_store = Option.is_some store_port;
          }
        in
        Js.Unsafe.set worker (Js.string "onmessage")
          (inj (Js.wrap_callback (fun ev -> on_message t ev)));
        Js.Unsafe.set worker (Js.string "onerror")
          (inj (Js.wrap_callback (fun _ -> die t)));
        Js.Unsafe.set worker (Js.string "onmessageerror")
          (inj (Js.wrap_callback (fun _ -> die t)));
        let wasm_copy = wasm##slice 0 wasm##.byteLength in
        let dashed_a = mask_pairs ~buckets dashed in
        let offset_a = mask_pairs ~buckets has_offset in
        let msg =
          Js.Unsafe.obj
            (Array.of_list
               ([
                  ("op", str "init");
                  ("wasm", inj wasm_copy);
                  ("dashed", inj dashed_a);
                  ("offset", inj offset_a);
                ]
               @
               match store_port with
               | Some p -> [ ("storePort", p) ]
               | None -> []))
        in
        let transfer =
          Js.array
            (Array.of_list
               ([
                  inj wasm_copy;
                  inj dashed_a##.buffer;
                  inj offset_a##.buffer;
                ]
               @ match store_port with Some p -> [ p ] | None -> []))
        in
        (try
           ignore
             (Js.Unsafe.meth_call worker "postMessage"
                [| inj msg; inj transfer |]
               : Js.Unsafe.any);
           Some t
         with _ ->
           die t;
           None)

let cancel t ~generation =
  let stale_jobs =
    Int_tbl.fold
      (fun id j acc -> if j.gen < generation then id :: acc else acc)
      t.waiting []
  in
  List.iter (Int_tbl.remove t.waiting) stale_jobs;
  let stale_fetches =
    Int_tbl.fold
      (fun id f acc -> if f.f_gen < generation then id :: acc else acc)
      t.fetches []
  in
  List.iter (Int_tbl.remove t.fetches) stale_fetches;
  if t.alive then
    let msg =
      Js.Unsafe.obj [| ("op", str "cancel"); ("gen", num_i generation) |]
    in
    try
      ignore
        (Js.Unsafe.meth_call t.worker "postMessage" [| inj msg |]
          : Js.Unsafe.any)
    with _ -> die t

let decode t ~generation ~chunk ~buf ~pos ~len ~transfer ~points ~features
    ~on_result ~on_error ~on_dead =
  if not t.alive then on_dead ()
  else begin
    let id = t.next in
    t.next <- id + 1;
    let send_buf, send_pos =
      if transfer && pos = 0 && len = buf##.byteLength then (buf, 0)
      else (buf##slice pos (pos + len), 0)
    in
    Int_tbl.replace t.waiting id
      { gen = generation; on_result; on_miss = ignore; on_error; on_dead };
    let msg =
      Js.Unsafe.obj
        [|
          ("op", str "decode");
          ("id", num_i id);
          ("gen", num_i generation);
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
        (Js.Unsafe.meth_call t.worker "postMessage"
           [| inj msg; inj (Js.array [| inj send_buf |]) |]
          : Js.Unsafe.any)
    with _ ->
      Int_tbl.remove t.waiting id;
      die t;
      on_dead ()
  end

let decode_store t ~generation ~chunk ~key ~len ~points ~features ~verify
    ~on_result ~on_miss ~on_error ~on_dead =
  if not (has_store_port t) then begin
    on_dead ();
    ignore
  end
  else begin
    let id = t.next in
    t.next <- id + 1;
    Int_tbl.replace t.waiting id
      { gen = generation; on_result; on_miss; on_error; on_dead };
    let msg =
      Js.Unsafe.obj
        [|
          ("op", str "decodeStore");
          ("id", num_i id);
          ("gen", num_i generation);
          ("chunk", num_i chunk);
          ("key", str key);
          ("len", num_i len);
          ("points", num_i points);
          ("features", num_i features);
          ("verify", inj (Js.bool verify));
        |]
    in
    let abort () =
      Int_tbl.remove t.waiting id;
      if t.alive then
        let m =
          Js.Unsafe.obj [| ("op", str "abortStore"); ("id", num_i id) |]
        in
        try
          ignore
            (Js.Unsafe.meth_call t.worker "postMessage" [| inj m |]
              : Js.Unsafe.any)
        with _ -> die t
    in
    try
      ignore
        (Js.Unsafe.meth_call t.worker "postMessage" [| inj msg |]
          : Js.Unsafe.any);
      abort
    with _ ->
      Int_tbl.remove t.waiting id;
      die t;
      on_dead ();
      ignore
  end

let fetch_decode t ~generation ~url ~first ~last ~items ~on_fetch_done
    ~on_chunk_result ~on_chunk_error ~on_fetch_error ~on_dead =
  if not (has_store_port t) then begin
    on_dead ~fetched:false ~remaining_chunks:[];
    ignore
  end
  else begin
    let id = t.next in
    t.next <- id + 1;
    let remaining = Int_tbl.create (List.length items) in
    Int_tbl.replace t.fetches id
      {
        f_gen = generation;
        f_fetched = false;
        f_remaining = remaining;
        f_on_done = on_fetch_done;
        f_on_result = on_chunk_result;
        f_on_error = on_chunk_error;
        f_on_fetch_error = on_fetch_error;
        f_on_dead = on_dead;
      };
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
          ("url", str (absolute url));
          ("first", num first);
          ("last", num last);
          ("items", inj js_items);
        |]
    in
    let abort () =
      Int_tbl.remove t.fetches id;
      if t.alive then
        let m =
          Js.Unsafe.obj [| ("op", str "abortFetch"); ("id", num_i id) |]
        in
        try
          ignore
            (Js.Unsafe.meth_call t.worker "postMessage" [| inj m |]
              : Js.Unsafe.any)
        with _ -> die t
    in
    try
      ignore
        (Js.Unsafe.meth_call t.worker "postMessage" [| inj msg |]
          : Js.Unsafe.any);
      abort
    with _ ->
      Int_tbl.remove t.fetches id;
      die t;
      on_dead ~fetched:false ~remaining_chunks:[];
      ignore
  end
