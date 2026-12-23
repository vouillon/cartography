open Js_of_ocaml

let layers : (string * (unit -> unit)) list ref = ref []

(* Whether the entry of the history is the added one, and whether it is being left. *)
let added = ref false
let leaving = ref false
let scheduled = ref false
let stopped = ref false
let base = ref ""

(* The address as the page last set it: going back brings that of the entry before. *)
let address = ref ""
let window = Dom_html.window
let href () = Js.to_string window##.location##.href

let is_added () =
  Js.to_bool (Js.Unsafe.js_expr "Boolean(history.state && history.state.layer)")

let change name ~layer url =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function (f, l, u) { try { history[f](l ? { layer: true } : null, \
           '', u); } catch (e) {} })")
       [|
         Js.Unsafe.inject (Js.string name);
         Js.Unsafe.inject (Js.bool layer);
         Js.Unsafe.inject (Js.string url);
       |])

(* Later, once: a panel often closes as another opens. *)
let rec sync () =
  if not !scheduled then begin
    scheduled := true;
    ignore
      (window##setTimeout
         (Js.wrap_callback (fun () ->
              scheduled := false;
              if not (!leaving || !stopped) then
                match !layers with
                | _ :: _ when not !added ->
                    base := href ();
                    address := !base;
                    change "pushState" ~layer:true !base;
                    added := is_added ()
                | [] when !added ->
                    leaving := true;
                    window##.history##back
                | _ -> ()))
         (Js.float 0.))
  end

and popped () =
  if !leaving || (!added && String.equal (href ()) !base) then begin
    let by_user = not !leaving in
    leaving := false;
    added := false;
    change "replaceState" ~layer:false !address;
    if by_user then
      match !layers with
      | (key, close) :: _ ->
          layers := List.filter (fun (k, _) -> not (String.equal k key)) !layers;
          close ()
      | [] -> ()
  end
  else added := is_added ();
  sync ()

let set key is_open close =
  let known = List.exists (fun (k, _) -> String.equal k key) !layers in
  if not (Bool.equal known is_open) then begin
    layers :=
      if is_open then (key, close) :: !layers
      else List.filter (fun (k, _) -> not (String.equal k key)) !layers;
    sync ()
  end

let is_open () = not (List.is_empty !layers)
let stop () = stopped := true

let replace_hash hash =
  (* Not while the entry changes: the next move of the map sets it. *)
  if not !leaving then begin
    let l = window##.location in
    change "replaceState" ~layer:!added
      (Js.to_string l##.pathname ^ Js.to_string l##.search ^ hash);
    address := href ()
  end

let moved () =
  let url = href () in
  let other = not (String.equal url !address) in
  address := url;
  other

let init () =
  address := href ();
  (* Reloaded with a panel open. *)
  added := is_added ();
  ignore
    (Dom_html.addEventListener window
       (Dom_html.Event.make "popstate")
       (Dom_html.handler (fun _ ->
            popped ();
            Js._true))
       Js._false);
  sync ()
