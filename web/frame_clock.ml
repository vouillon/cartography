open Js_of_ocaml

let user_agent () =
  Js.to_string
    (Js.Unsafe.get Dom_html.window##.navigator (Js.string "userAgent"))

(* Chrome may hold the frames of the workers too (its feature ThrottleOffscreenCanvasTo60Hz,
   off by default in December 2026), without exception for a touch: better the frames of the page
   then, that a touch frees. It is remembered for a week, in that version of the browser:
   the ticks also come at 60 when the screen is set so. *)
let key = "osm-ng:clock-held"
let week = 7. *. 86_400_000.
let date () = Js.to_float (new%js Js.date_now)##getTime

let storage f =
  try Js.Optdef.iter Dom_html.window##.localStorage f with _ -> ()

let remember_held held =
  storage (fun s ->
      if held then
        s##setItem (Js.string key)
          (Js.string (Printf.sprintf "%.0f %s" (date ()) (user_agent ())))
      else s##removeItem (Js.string key))

let known_held () =
  let held = ref false in
  storage (fun s ->
      Js.Opt.iter
        (s##getItem (Js.string key))
        (fun v ->
          match String.split_on_char ' ' (Js.to_string v) with
          | at :: agent ->
              let age =
                date () -. Option.value (float_of_string_opt at) ~default:0.
              in
              held :=
                age >=. 0. && age <. week
                && String.equal (String.concat " " agent) (user_agent ())
          | [] -> ()));
  !held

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
  | _ -> has "/Android.*Chrome\\//" && not (known_held ())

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
  mutable last : float;  (** The time of the last tick. *)
  mutable intervals : int;  (** Those looked at, *)
  mutable short : int;  (** and those of a screen of more than 80 Hz. *)
  mutable held : bool option;  (** What was found, and remembered. *)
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
  | Some c ->
      if List.is_empty c.waiting && c.ticks >= 4 then go_on c;
      c.waiting <- f :: c.waiting

(* A tick that waited for the end of a long frame is left out: another follows, and
   two frames would be drawn for one refresh. *)
let late = 11.

(* About 4 s of movement at 60 Hz. *)
let enough = 240

let watch c ts =
  let d = ts -. c.last in
  c.last <- ts;
  (* Not from one movement to the next. *)
  if d >. 0. && d <. 40. then begin
    c.intervals <- c.intervals + 1;
    if d <. 12.5 then c.short <- c.short + 1;
    if c.intervals >= enough then begin
      let held = c.short * 20 < c.intervals in
      c.intervals <- 0;
      c.short <- 0;
      if not (Option.equal Bool.equal c.held (Some held)) then begin
        c.held <- Some held;
        remember_held held
      end
    end
  end

let tick c ts =
  watch c ts;
  c.ticks <- c.ticks + 1;
  let now = Js.to_float Performance.performance##now in
  if now -. ts <. late then begin
    let l = List.rev c.waiting in
    c.waiting <- [];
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
    let c =
      {
        w;
        waiting = [];
        ticks = 0;
        last = 0.;
        intervals = 0;
        short = 0;
        held = None;
      }
    in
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
