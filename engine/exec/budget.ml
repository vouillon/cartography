let reserved = Atomic.make 0
let peak_bytes = Atomic.make 0

let rec raise_peak v =
  let p = Atomic.get peak_bytes in
  if v > p && not (Atomic.compare_and_set peak_bytes p v) then raise_peak v

let rec try_reserve n =
  match Settings.memory () with
  | None ->
      raise_peak (Atomic.fetch_and_add reserved n + n);
      true
  | Some limit ->
      let r = Atomic.get reserved in
      if r + n > limit then false
      else if Atomic.compare_and_set reserved r (r + n) then begin
        raise_peak (r + n);
        true
      end
      else try_reserve n

module String_tbl = Hashtbl.Make (String)

(* Forced reservations that took the total beyond the budget, by call site: the largest
   excess seen right after one, and how many did. *)
let sites : (int * int) String_tbl.t = String_tbl.create 16
let sites_lock = Mutex.create ()

let force ?(site = "other") n =
  let r = Atomic.fetch_and_add reserved n + n in
  raise_peak r;
  match Settings.memory () with
  | Some limit when r > limit ->
      Mutex.protect sites_lock (fun () ->
          let over, count =
            Option.value (String_tbl.find_opt sites site) ~default:(0, 0)
          in
          String_tbl.replace sites site (max over (r - limit), count + 1))
  | _ -> ()

let over_budget () =
  Mutex.protect sites_lock (fun () ->
      List.sort
        (fun (_, a, _) (_, b, _) -> compare b a)
        (String_tbl.fold
           (fun site (over, count) acc -> (site, over, count) :: acc)
           sites []))

let release n = ignore (Atomic.fetch_and_add reserved (-n) : int)

let available () =
  match Settings.memory () with
  | None -> max_int
  | Some limit -> limit - Atomic.get reserved

let peak () = Atomic.get peak_bytes

let reset_peak () =
  Atomic.set peak_bytes (Atomic.get reserved);
  Mutex.protect sites_lock (fun () -> String_tbl.reset sites)

let reserved () = Atomic.get reserved
