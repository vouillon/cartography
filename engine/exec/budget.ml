let reserved = Atomic.make 0
let peak_bytes = Atomic.make 0

(* Per-domain local credit pool (only active on multi-domain runs with budgets >= 64 MiB):
   small reservations and releases stay on the domain's own cache line without touching
   the global [reserved] atomic. [reserved] always includes every un-flushed local credit,
   so [try_reserve] never overshoots the limit; [flush_all] drains all credits so
   [reserved ()], [reset_peak ()], and tight [try_reserve] remain exact. *)
let credits_lock = Mutex.create ()
let credits : int Atomic.t list ref = ref []
let has_credits = Atomic.make false

let local_credit_key =
  Domain.DLS.new_key (fun () ->
      let c = Atomic.make 0 in
      Mutex.protect credits_lock (fun () -> credits := c :: !credits);
      c)

let flush_all () =
  if Atomic.get has_credits then
    Mutex.protect credits_lock (fun () ->
        if Atomic.get has_credits then begin
          Atomic.set has_credits false;
          let total = ref 0 in
          List.iter
            (fun c ->
              let v = Atomic.get c in
              if v > 0 then total := !total + Atomic.exchange c 0)
            !credits;
          if !total > 0 then
            ignore (Atomic.fetch_and_add reserved (- !total) : int)
        end)

let[@inline] batch_cap () =
  match Settings.memory () with
  | Some limit ->
      let d = Engine_pool.Pool.domains () in
      if d > 1 && limit >= 64 lsl 20 then min (1 lsl 20) (limit / (64 * d))
      else 0
  | None -> 0

let rec take_local c n =
  let cur = Atomic.get c in
  if cur < n then false
  else if Atomic.compare_and_set c cur (cur - n) then true
  else take_local c n

let rec raise_peak v =
  let p = Atomic.get peak_bytes in
  if v > p && not (Atomic.compare_and_set peak_bytes p v) then raise_peak v

let try_reserve n =
  if n <= 0 then true
  else
    let cap = batch_cap () in
    if cap > 0 && n <= cap && take_local (Domain.DLS.get local_credit_key) n
    then true
    else
      match Settings.memory () with
      | None ->
          raise_peak (Atomic.fetch_and_add reserved n + n);
          true
      | Some limit ->
          let rec go ~flushed =
            let r = Atomic.get reserved in
            let want =
              if cap > 0 && n <= cap then min (limit - r) (max n (cap / 2))
              else n
            in
            if r + n > limit then
              if (not flushed) && Atomic.get has_credits then begin
                flush_all ();
                go ~flushed:true
              end
              else begin
                Engine_buffer.trim_cache ();
                false
              end
            else if Atomic.compare_and_set reserved r (r + want) then begin
              raise_peak (r + want);
              let extra = want - n in
              if extra > 0 then begin
                ignore
                  (Atomic.fetch_and_add (Domain.DLS.get local_credit_key) extra
                    : int);
                if not (Atomic.get has_credits) then Atomic.set has_credits true
              end;
              true
            end
            else go ~flushed
          in
          go ~flushed:false

module String_tbl = Hashtbl.Make (String)

(* Forced reservations that took the total beyond the budget, by call site: the largest
   excess seen right after one, and how many did. *)
let sites : (int * int) String_tbl.t = String_tbl.create 16
let sites_lock = Mutex.create ()

let force ?(site = "other") n =
  if n > 0 then begin
    let cap = batch_cap () in
    if cap > 0 && n <= cap && take_local (Domain.DLS.get local_credit_key) n
    then ()
    else begin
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
    end
  end

let over_budget () =
  Mutex.protect sites_lock (fun () ->
      List.sort
        (fun (_, a, _) (_, b, _) -> compare b a)
        (String_tbl.fold
           (fun site (over, count) acc -> (site, over, count) :: acc)
           sites []))

let release n =
  if n > 0 then begin
    let cap = batch_cap () in
    if cap > 0 then begin
      let c = Domain.DLS.get local_credit_key in
      let rec put () =
        let cur = Atomic.get c in
        if cur + n <= cap then
          if Atomic.compare_and_set c cur (cur + n) then begin
            if cur = 0 && not (Atomic.get has_credits) then
              Atomic.set has_credits true;
            true
          end
          else put ()
        else false
      in
      if not (put ()) then ignore (Atomic.fetch_and_add reserved (-n) : int)
    end
    else ignore (Atomic.fetch_and_add reserved (-n) : int)
  end

let available () =
  match Settings.memory () with
  | None -> max_int
  | Some limit ->
      let avail = limit - Atomic.get reserved in
      if avail < limit / 4 && Atomic.get has_credits then begin
        flush_all ();
        limit - Atomic.get reserved
      end
      else avail

let peak () = Atomic.get peak_bytes

let reset_peak () =
  flush_all ();
  Atomic.set peak_bytes (Atomic.get reserved);
  Mutex.protect sites_lock (fun () -> String_tbl.reset sites)

let reserved () =
  flush_all ();
  Atomic.get reserved
