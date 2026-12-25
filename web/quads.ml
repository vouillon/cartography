open Js_of_ocaml

type t = {
  gl : Gl.ctx;
  buffer : WebGL.buffer Js.t;
  mutable room : int;  (** Segments. *)
}

let bind t = t.gl##bindBuffer t.gl##._ELEMENT_ARRAY_BUFFER_ t.buffer

let reserve t n =
  if n > t.room then begin
    let rec twice r = if r >= n then r else twice (2 * r) in
    let room = twice (max 8192 t.room) in
    let b = Bytes.create (24 * room) in
    for i = 0 to room - 1 do
      let set k v =
        Bytes.set_int32_le b ((24 * i) + (4 * k)) (Int32.of_int ((6 * i) + v))
      in
      set 0 0;
      set 1 1;
      set 2 2;
      set 3 2;
      set 4 1;
      set 5 5
    done;
    let gl = t.gl in
    gl##bufferData
      gl##._ELEMENT_ARRAY_BUFFER_
      (Typed_array.Bytes.to_uint8Array b)
      gl##._STATIC_DRAW_;
    t.room <- room
  end

let create (gl : Gl.ctx) = { gl; buffer = gl##createBuffer; room = 0 }

let draw t n =
  reserve t n;
  let gl = t.gl in
  gl##drawElements gl##._TRIANGLES (6 * n) gl##._UNSIGNED_INT_ 0
