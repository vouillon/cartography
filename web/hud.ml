open Js_of_ocaml

let window = 60

type t = {
  div : Dom_html.divElement Js.t;
  times : float array;
  mutable n : int;
}

let create () =
  let div = Dom_html.createDiv Dom_html.document in
  div##.id := Js.string "hud";
  Dom.appendChild Dom_html.document##.body div;
  { div; times = Array.make window 0.; n = 0 }

let set_visible t visible =
  t.div##.className := Js.string (if visible then "visible" else "")

let record_frame t ms =
  t.times.(t.n mod window) <- ms;
  t.n <- t.n + 1

let frames t = t.n

let average_ms t =
  let k = min t.n window in
  if k = 0 then 0.
  else
    let s = ref 0. in
    for i = 0 to k - 1 do
      s := !s +. t.times.(i)
    done;
    !s /. float k

let kilo n =
  if n >= 10_000 then Printf.sprintf "%.0fk" (float n /. 1e3)
  else string_of_int n

let show ?(lines = []) t ~zoom (s : Renderer.stats) ~info =
  let extra = lines in
  let lines =
    [
      Printf.sprintf "z %.2f · %d draw calls · %s triangles · %s segments" zoom
        s.draw_calls (kilo s.triangles) (kilo s.segments);
      Printf.sprintf "frame %.2f ms (CPU, mean of last %d)" (average_ms t)
        (min t.n window);
      info;
    ]
    @ extra
    @ List.map (fun e -> "error: " ^ e) (Gl.errors ())
  in
  t.div##.textContent := Js.some (Js.string (String.concat "\n" lines))

let show_errors t =
  let errs = Gl.errors () in
  (match errs with [] -> () | _ -> set_visible t true);
  t.div##.textContent :=
    Js.some
      (Js.string (String.concat "\n" (List.map (fun e -> "error: " ^ e) errs)))
