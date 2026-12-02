let reserved = Atomic.make 0

let rec try_reserve n =
  match Settings.memory () with
  | None ->
      ignore (Atomic.fetch_and_add reserved n : int);
      true
  | Some limit ->
      let r = Atomic.get reserved in
      if r + n > limit then false
      else if Atomic.compare_and_set reserved r (r + n) then true
      else try_reserve n

let force n = ignore (Atomic.fetch_and_add reserved n : int)
let release n = ignore (Atomic.fetch_and_add reserved (-n) : int)
let reserved () = Atomic.get reserved
