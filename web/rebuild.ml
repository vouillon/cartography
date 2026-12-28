open Js_of_ocaml

type t = { mutable last : float; mutable cost : float }

let make () = { last = Float.neg_infinity; cost = 0. }

(* When the last build of any ended. *)
let any = ref Float.neg_infinity
let now () = Js.to_float Performance.performance##now

let due t ~fast =
  (not fast)
  ||
  let now = now () in
  now -. t.last >=. Float.max 220. (Float.min 1000. (20. *. t.cost))
  && now -. !any >=. 12.

let slice_ms = 3.

let slice t ~first ~fast f =
  let t0 = now () in
  if fast && (not first) && t0 -. !any <. 8. then false
  else begin
    if first then begin
      t.last <- t0;
      t.cost <- 0.
    end;
    let rec go () =
      f () || (((not fast) || now () -. t0 <. slice_ms) && go ())
    in
    let finished = go () in
    let t1 = now () in
    t.cost <- t.cost +. t1 -. t0;
    any := t1;
    finished
  end

let run t f =
  let t0 = now () in
  let r = f () in
  let t1 = now () in
  t.last <- t0;
  t.cost <- t1 -. t0;
  any := t1;
  r
