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

let force n = raise_peak (Atomic.fetch_and_add reserved n + n)
let release n = ignore (Atomic.fetch_and_add reserved (-n) : int)
let available () =
  match Settings.memory () with None -> max_int | Some limit -> limit - Atomic.get reserved

let peak () = Atomic.get peak_bytes
let reset_peak () = Atomic.set peak_bytes (Atomic.get reserved)
let reserved () = Atomic.get reserved
