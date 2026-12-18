module A = Bigarray.Array1
module B = Engine_buffer

type t = { mutable buf : B.int64s; mutable len : int }

let create () = { buf = B.create B.int64 1024; len = 0 }
let clear w = w.len <- 0
let length w = w.len
let buffer w = w.buf

(* Bounded thread-safe pool of reusable scratch buffers (at most 32 buffers,
   each <= 512K words = 4 MiB) to eliminate repeated grow-doubling Bigarray
   malloc/free churn across Store.spill and Table_file writes. *)
let pool_lock = Mutex.create ()
let pool : t list ref = ref []
let pool_count = ref 0
let max_pool_entries = 32
let max_pooled_words = 524_288

let acquire () =
  let found =
    Mutex.protect pool_lock (fun () ->
        match !pool with
        | w :: rest ->
            pool := rest;
            decr pool_count;
            Some w
        | [] -> None)
  in
  match found with
  | Some w ->
      w.len <- 0;
      w
  | None -> create ()

let release w =
  w.len <- 0;
  let kept =
    if A.dim w.buf <= max_pooled_words then
      Mutex.protect pool_lock (fun () ->
          if !pool_count < max_pool_entries then begin
            pool := w :: !pool;
            incr pool_count;
            true
          end
          else false)
    else false
  in
  if not kept then ignore (B.try_destroy w.buf : bool)

let trim_pool () =
  let old =
    Mutex.protect pool_lock (fun () ->
        let l = !pool in
        pool := [];
        pool_count := 0;
        l)
  in
  List.iter (fun w -> ignore (B.try_destroy w.buf : bool)) old

let reserve w n =
  let pos = w.len in
  let cap = A.dim w.buf in
  if pos + n > cap then begin
    let cap' = max (pos + n) (max 1024 (2 * cap)) in
    w.buf <-
      (if cap > 0 then B.unsafe_realloc w.buf cap' else B.create B.int64 cap')
  end;
  w.len <- pos + n;
  pos

let push w v =
  let pos = reserve w 1 in
  A.unsafe_set w.buf pos v

external write_fd : Unix.file_descr -> B.int64s -> int -> int
  = "caml_words_write_fd"

let output oc w =
  if w.len = 0 then ()
  else if w.len > 256 && not Sys.big_endian then begin
    Out_channel.flush oc;
    let rc = write_fd (Unix.descr_of_out_channel oc) w.buf w.len in
    if rc < 0 then
      failwith (Printf.sprintf "Words.output: write error (%d)" (-rc))
  end
  else begin
    let chunk = 8192 in
    let bytes = Bytes.create (8 * min chunk w.len) in
    let pos = ref 0 in
    while !pos < w.len do
      let n = min chunk (w.len - !pos) in
      for k = 0 to n - 1 do
        Bytes.set_int64_le bytes (8 * k) (A.unsafe_get w.buf (!pos + k))
      done;
      Out_channel.output oc bytes 0 (8 * n);
      pos := !pos + n
    done
  end
