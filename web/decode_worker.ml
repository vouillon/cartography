open Js_of_ocaml
module Int_tbl = Hashtbl.Make (Int)

type job = {
  gen : int;
  on_result : Tri_wasm.decoded -> float -> unit;
  on_error : string -> unit;
  on_dead : unit -> unit;
}

type t = {
  worker : Js.Unsafe.any;
  waiting : job Int_tbl.t;
  mutable next : int;
  mutable alive : bool;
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

let alive t = t.alive

let die t =
  if t.alive then begin
    t.alive <- false;
    (try ignore (Js.Unsafe.meth_call t.worker "terminate" [||] : Js.Unsafe.any)
     with _ -> ());
    let jobs = Int_tbl.fold (fun _ j acc -> j :: acc) t.waiting [] in
    Int_tbl.clear t.waiting;
    List.iter (fun j -> j.on_dead ()) jobs
  end

let decode_reply (d : Js.Unsafe.any) : Tri_wasm.decoded =
  let wide = to_bool (get d "wide") in
  let indices_buf = to_buf (get d "indicesBuf") in
  let indices : Typed_array.arrayBufferView Js.t =
    if wide then
      (new%js Typed_array.uint32Array_fromBuffer indices_buf
        :> Typed_array.arrayBufferView Js.t)
    else
      (new%js Typed_array.uint16Array_fromBuffer indices_buf
        :> Typed_array.arrayBufferView Js.t)
  in
  let dist_count = to_int (get d "distCount") in
  let distances =
    if dist_count = 0 then None
    else
      Some
        ( new%js Typed_array.float32Array_fromBuffer (to_buf (get d "distancesBuf")),
          dist_count,
          to_int (get d "distPadded") )
  in
  let off_count = to_int (get d "offCount") in
  let offset_points =
    if off_count = 0 then None
    else
      Some
        ( new%js Typed_array.float32Array_fromBuffer
            (to_buf (get d "offsetPointsBuf")),
          off_count,
          to_int (get d "offPadded") )
  in
  let slice_count = to_int (get d "sliceCount") in
  let offset_slices =
    if slice_count = 0 then None
    else
      Some
        (new%js Typed_array.int32Array_fromBuffer
           (to_buf (get d "offsetSlicesBuf")))
  in
  {
    Tri_wasm.tier = to_int (get d "tier");
    origin_x = to_float (get d "originX");
    origin_y = to_float (get d "originY");
    points =
      new%js Typed_array.float32Array_fromBuffer (to_buf (get d "pointsBuf"));
    point_count = to_int (get d "pointCount");
    padded_points = to_int (get d "paddedPoints");
    indices;
    index_count = to_int (get d "indexCount");
    wide;
    group_count = to_int (get d "groupCount");
    groups =
      new%js Typed_array.int32Array_fromBuffer (to_buf (get d "groupsBuf"));
    group_boxes =
      new%js Typed_array.float32Array_fromBuffer (to_buf (get d "groupBoxesBuf"));
    group_dist_shifts =
      new%js Typed_array.int32Array_fromBuffer
        (to_buf (get d "groupDistShiftsBuf"));
    group_offset_ranges =
      new%js Typed_array.int32Array_fromBuffer
        (to_buf (get d "groupOffsetRangesBuf"));
    distances;
    offset_points;
    offset_slices;
  }

let on_message t (ev : Js.Unsafe.any) =
  let d = get ev "data" in
  if present d then
    match to_string (get d "op") with
    | "decoded" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt t.waiting id with
        | None -> ()
        | Some job ->
            Int_tbl.remove t.waiting id;
            job.on_result (decode_reply d) (to_float (get d "decodeMs")))
    | "error" -> (
        let id = to_int (get d "id") in
        match Int_tbl.find_opt t.waiting id with
        | None -> ()
        | Some job ->
            Int_tbl.remove t.waiting id;
            job.on_error (to_string (get d "msg")))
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
      Typed_array.set a (!j + 1) (Js.number_of_float (float_of_int (k mod buckets)));
      j := !j + 2
    end
  done;
  a

let create ?(script = "decode_worker.js") ~wasm ~buckets ~dashed ~has_offset () =
  let g = Js.Unsafe.global in
  let worker_ctor : Js.Unsafe.any = Js.Unsafe.get g "Worker" in
  if not (present worker_ctor) then None
  else
    match Js.Unsafe.new_obj worker_ctor [| str script |] with
    | exception _ -> None
    | worker ->
        let t = { worker; waiting = Int_tbl.create 32; next = 1; alive = true } in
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
            [|
              ("op", str "init");
              ("wasm", inj wasm_copy);
              ("dashed", inj dashed_a);
              ("offset", inj offset_a);
            |]
        in
        let transfer =
          Js.array
            [|
              inj wasm_copy;
              inj dashed_a##.buffer;
              inj offset_a##.buffer;
            |]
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
  let stale =
    Int_tbl.fold
      (fun id j acc -> if j.gen < generation then id :: acc else acc)
      t.waiting []
  in
  List.iter (Int_tbl.remove t.waiting) stale;
  if t.alive then
    let msg =
      Js.Unsafe.obj [| ("op", str "cancel"); ("gen", num_i generation) |]
    in
    try
      ignore (Js.Unsafe.meth_call t.worker "postMessage" [| inj msg |] : Js.Unsafe.any)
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
    Int_tbl.replace t.waiting id { gen = generation; on_result; on_error; on_dead };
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
