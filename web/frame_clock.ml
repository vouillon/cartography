open Js_of_ocaml

let wanted () =
  let has s =
    Js.to_bool
      (Js.Unsafe.meth_call (Js.Unsafe.js_expr s) "test"
         [| Js.Unsafe.inject Dom_html.window##.navigator##.userAgent |])
  in
  let given =
    List.find_map
      (fun (k, v) -> if String.equal k "frameclock" then Some v else None)
      Url.Current.arguments
  in
  match given with
  | Some "worker" -> true
  | Some "page" -> false
  | _ -> has "/Android.*Chrome\\//"

(* The ticks go on for a few frames without a request: to start again takes a message
   to the worker. The time origins of the page and of the worker differ. *)
let source =
  {|let left = 0, asked = false;
const ask = () => { if (!asked) { asked = true; requestAnimationFrame(tick); } };
const tick = (t) => {
  asked = false;
  postMessage(performance.timeOrigin + t);
  if (--left > 0) ask();
};
onmessage = () => { left = 8; ask(); };|}

type worker = {
  w : Js.Unsafe.any;
  mutable waiting : (float -> unit) list;  (** The last first. *)
  mutable ticks : int;  (** Since the worker was last told to go on. *)
  mutable with_page : bool;  (** The last frame moved elements of the page. *)
}

let worker : worker option ref = ref None

let of_page f =
  ignore
    (Dom_html.window##requestAnimationFrame
       (Js.wrap_callback (fun ts -> f (Js.to_float ts))))

let go_on c =
  c.ticks <- 0;
  ignore (Js.Unsafe.meth_call c.w "postMessage" [| Js.Unsafe.inject 0 |])

let request f =
  match !worker with
  | None -> of_page f
  | Some c when c.with_page ->
      of_page (fun ts ->
          c.with_page <- false;
          f ts)
  | Some c ->
      if List.is_empty c.waiting && c.ticks >= 4 then go_on c;
      c.waiting <- f :: c.waiting

let page_moves () = Option.iter (fun c -> c.with_page <- true) !worker

(* A tick that waited for the end of a long frame is left out: another follows, and
   two frames would be drawn for one refresh. *)
let late = 11.

let tick c ts =
  c.ticks <- c.ticks + 1;
  let now = Js.to_float Performance.performance##now in
  if now -. ts <. late then begin
    let l = List.rev c.waiting in
    c.waiting <- [];
    if not (List.is_empty l) then c.with_page <- false;
    List.iter (fun f -> f ts) l
  end;
  if (not (List.is_empty c.waiting)) && c.ticks >= 4 then go_on c

let use_worker () =
  let make =
    Js.Unsafe.js_expr
      {|(function (s) {
          try {
            return new Worker(URL.createObjectURL(new Blob([s], { type: 'text/javascript' })));
          } catch (e) { return null; }
        })|}
  in
  let w = Js.Unsafe.fun_call make [| Js.Unsafe.inject (Js.string source) |] in
  if not (Js.Unsafe.equals w Js.null) then begin
    let c = { w; waiting = []; ticks = 0; with_page = false } in
    let origin =
      Js.to_float
        (Js.Unsafe.get Performance.performance (Js.string "timeOrigin"))
    in
    Js.Unsafe.set w (Js.string "onmessage")
      (Js.wrap_callback (fun e ->
           let ts = Js.to_float (Js.Unsafe.get e (Js.string "data")) in
           if Option.is_none !worker then worker := Some c;
           tick c (ts -. origin)));
    Js.Unsafe.set w (Js.string "onerror")
      (Js.wrap_callback (fun _ ->
           worker := None;
           let l = List.rev c.waiting in
           c.waiting <- [];
           List.iter of_page l));
    go_on c
  end
