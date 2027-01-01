open Js_of_ocaml
open Result.Syntax

type route = { duration : float; length : float; line : (float * float) array }
type t = { route : route; alternatives : route list }
type failure = No_route | Data_unavailable

let max_alternatives = 2

(* The search runs on the main thread. By bicycle or on foot, it holds it for up to 70 ms
   at this length around Paris, 200 at 130 km; by car, up to 50 for any length in
   France: there are far fewer roads. *)
let max_search_m routing ~metric =
  let profile = (Routing.header routing).h_profiles.(metric) in
  if String.equal (String.lowercase_ascii profile) "car" then Float.infinity
  else 50_000.

(* A status of the runtime. *)
let check routing = function
  | 0 -> Ok ()
  | 1 -> Error (`Failed No_route)
  | 2 -> Error (`Missing (Routing.needed routing))
  | status ->
      Gl.report (Printf.sprintf "routing: error %d" status);
      Error (`Failed Data_unavailable)

(* The route in the runtime's record. *)
let read routing =
  let xy = Routing.polyline_xy routing in
  {
    duration = Routing.time routing /. 10.;
    length = Routing.length_dm routing /. 10.;
    line =
      Array.init (Routing.points routing) (fun i ->
          (xy.{2 * i}, xy.{(2 * i) + 1}));
  }

let alternatives routing ~metric route =
  if route.length >. max_search_m routing ~metric then Ok []
  else
    match Routing.alternatives routing ~metric ~max:max_alternatives with
    | 2, _ -> Error (`Missing (Routing.needed routing))
    | _, found ->
        Ok
          (List.init found Fun.id
          |> List.filter_map (fun i ->
              if Routing.alternative routing i = 0 then Some (read routing)
              else None))

(* What both miss is fetched together. *)
let both first second =
  match (first, second) with
  | Error (`Missing first), Error (`Missing second) ->
      Error (`Missing (first @ second))
  | Error e, _ | _, Error e -> Error e
  | Ok (), Ok () -> Ok ()

let find routing ~metric ~origin ~destination =
  let customize () =
    if not (Routing.is_customized routing metric) then
      Routing.customize routing metric
  in
  let snap slot (x, y) =
    Routing.snap routing ~slot ~metric ~x ~y ~max_dist:Float.infinity
    |> check routing
  in
  Promise.make (fun ~resolve ~reject:_ ->
      (* The route, and the number of the last snap when it was found. *)
      let known = ref None in
      (* In one go, and again at each try if another request has used the runtime since
         the last one: it has a single record. *)
      let route () =
        match !known with
        | Some (route, last) when last = Routing.snaps routing -> Ok route
        | _ ->
            let first = snap 0 origin in
            let second = snap 1 destination in
            let* () = both first second in
            let+ () = check routing (Routing.route routing ~metric) in
            let route = read routing in
            known := Some (route, Routing.snaps routing);
            route
      in
      let step () =
        match
          let* route = route () in
          let+ alternatives = alternatives routing ~metric route in
          { route; alternatives }
        with
        | Ok found -> `Done (Ok found)
        | Error (`Failed failure) -> `Done (Error failure)
        | Error (`Missing items) -> `Fetch items
      in
      let on_error ~async:_ message =
        Gl.report message;
        resolve
          (match !known with
          | Some (route, _) -> Ok { route; alternatives = [] }
          | None -> Error Data_unavailable)
      in
      match customize () with
      | () ->
          Routing.run routing ~customize ~on_error step (fun _ answer ->
              resolve answer)
      | exception Failure message -> on_error ~async:false message)
