type usage = { anon : int; file : int; shmem : int; heap : int; reserved : int }

let zero = { anon = 0; file = 0; shmem = 0; heap = 0; reserved = 0 }

let status () =
  let anon = ref 0 and file = ref 0 and shmem = ref 0 in
  (try
     In_channel.with_open_text "/proc/self/status" (fun ic ->
         let rec go () =
           match In_channel.input_line ic with
           | None -> ()
           | Some l ->
               (match String.index_opt l ':' with
               | Some i -> (
                   let k = String.sub l 0 i in
                   let v () =
                     Scanf.sscanf
                       (String.sub l (i + 1) (String.length l - i - 1))
                       " %d"
                       (fun kb -> kb * 1024)
                   in
                   match k with
                   | "RssAnon" -> anon := v ()
                   | "RssFile" -> file := v ()
                   | "RssShmem" -> shmem := v ()
                   | _ -> ())
               | None -> ());
               go ()
         in
         go ())
   with Sys_error _ | Scanf.Scan_failure _ | End_of_file | Failure _ -> ());
  (!anon, !file, !shmem)

let current () =
  let anon, file, shmem = status () in
  let heap = (Gc.quick_stat ()).heap_words * (Sys.word_size / 8) in
  { anon; file; shmem; heap; reserved = Budget.reserved () }

let lock = Mutex.create ()
let peaks = ref zero

let merge a b =
  {
    anon = max a.anon b.anon;
    file = max a.file b.file;
    shmem = max a.shmem b.shmem;
    heap = max a.heap b.heap;
    reserved = max a.reserved b.reserved;
  }

let sample () =
  let u = current () in
  Mutex.protect lock (fun () -> peaks := merge !peaks u)

let started = Atomic.make false

let track () =
  if not (Atomic.exchange started true) then
    ignore
      (Thread.create
         (fun () ->
           while true do
             sample ();
             Thread.delay 0.05
           done)
         ()
        : Thread.t)

let peak () =
  sample ();
  Mutex.protect lock (fun () ->
      { !peaks with reserved = max !peaks.reserved (Budget.peak ()) })

let reset_peak () =
  Budget.reset_peak ();
  let u = current () in
  Mutex.protect lock (fun () -> peaks := u)

let gb n = float_of_int n /. 1e9

let to_string u =
  Printf.sprintf
    "anon %.2f GB (heap %.2f), file %.2f GB, shmem %.2f GB, budget %.2f GB"
    (gb u.anon) (gb u.heap) (gb u.file) (gb u.shmem) (gb u.reserved)

let over_budget () =
  String.concat ", "
    (List.map
       (fun (site, over, count) ->
         Printf.sprintf "%s +%.2f GB (%dx)" site
           (float_of_int over /. 1e9)
           count)
       (Budget.over_budget ()))
