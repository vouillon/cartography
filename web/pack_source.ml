open Js_of_ocaml

let array1 ta = Bigarray.array1_of_genarray (Typed_array.to_genarray ta)

let of_array_buffer (buf : Typed_array.arrayBuffer Js.t) :
    Map_format.Container.source =
  let length = buf##.byteLength in
  let check pos len size =
    if
      pos < 0 || len < 0 || pos > length
      || len > (length - pos) / size
      || pos mod size <> 0
    then
      raise
        (Map_format.Container.Format_error
           (Printf.sprintf
              "view %d+%d*%d out of the buffer (%d bytes) or misaligned" pos len
              size length))
  in
  {
    length;
    sub_string =
      (fun ~pos ~len ->
        check pos len 1;
        Typed_array.String.of_uint8Array
          (new%js Typed_array.uint8Array_inBuffer buf pos len));
    uint16s =
      (fun ~pos ~len ->
        check pos len 2;
        array1 (new%js Typed_array.uint16Array_inBuffer buf pos len));
    int32s =
      (fun ~pos ~len ->
        check pos len 4;
        array1 (new%js Typed_array.int32Array_inBuffer buf pos len));
    float32s =
      (fun ~pos ~len ->
        check pos len 4;
        array1 (new%js Typed_array.float32Array_inBuffer buf pos len));
    float64s =
      (fun ~pos ~len ->
        check pos len 8;
        array1 (new%js Typed_array.float64Array_inBuffer buf pos len));
  }

let shares_buffer buf ba =
  let ta =
    Typed_array.from_genarray Typed_array.Float32
      (Bigarray.genarray_of_array1 ba)
  in
  if Js.strict_equals ta##.buffer buf then Some ta##.byteOffset else None
