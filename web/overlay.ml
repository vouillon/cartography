open Js_of_ocaml

type style = Stroke | Shadow of float | Chevrons of float

type layer = {
  mutable texture : WebGL.texture Js.t;
  width : int;
  mutable capacity : int;
  mutable batches : batch list;
}

and batch = {
  first : int;
  count : int;
  colour : Map_format.Map_pack.colour;
  width_px : float;
  style : style;
}

type t = { gl : Gl.ctx; mutable layers : layer list }

let create gl = { gl; layers = [] }

let layer t ~capacity =
  let gl = t.gl in
  let capacity = max 1 capacity in
  let width = Line_program.max_width gl in
  gl##activeTexture gl##._TEXTURE0;
  let l =
    {
      texture = Line_program.storage gl ~width ~capacity;
      width;
      capacity;
      batches = [];
    }
  in
  Gl.check gl "creating an overlay";
  t.layers <- t.layers @ [ l ];
  l

(* A layer's texture grows when more points come (doubling): sized for the largest
   possible route from the start, France's (126 million shape points) asked for a texture
   larger than WebGL allows, and no route was drawn. *)
let set_points t l view ~points =
  if points > 0 then begin
    let gl = t.gl in
    gl##activeTexture gl##._TEXTURE0;
    if points > l.capacity then begin
      let capacity = max points (2 * l.capacity) in
      gl##deleteTexture l.texture;
      l.texture <- Line_program.storage gl ~width:l.width ~capacity;
      l.capacity <- capacity
    end;
    gl##bindTexture gl##._TEXTURE_2D_ l.texture;
    Line_program.upload gl ~width:l.width view points
  end

let set_batches l b = l.batches <- b

let draw t lp ~cx ~cy ~ppu ~w ~h ~dpr =
  let calls = ref 0 and segments = ref 0 and used = ref false in
  List.iter
    (fun l ->
      List.iter
        (fun b ->
          if b.count > 1 then begin
            if not !used then begin
              Line_program.use lp ~ppu ~w ~h;
              Line_program.set_centre lp cx cy;
              used := true
            end;
            Line_program.bind_points lp ~texture:l.texture ~width:l.width;
            let hw = b.width_px *. dpr /. 2. in
            (match b.style with
            | Stroke ->
                Line_program.draw lp ~first:b.first ~count:b.count
                  ~colour:b.colour ~half_width:hw
            | Shadow spread ->
                Line_program.draw lp ~bridge_shadow:(spread *. dpr)
                  ~first:b.first ~count:b.count ~colour:b.colour ~half_width:hw
            | Chevrons spacing ->
                Line_program.draw lp
                  ~chevrons:(spacing *. dpr, dpr)
                  ~first:b.first ~count:b.count ~colour:b.colour ~half_width:hw);
            incr calls;
            segments := !segments + b.count - 1
          end)
        l.batches)
    t.layers;
  (!calls, !segments)
