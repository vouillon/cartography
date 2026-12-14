type t = { ic : In_channel.t; header : Header.t; mutable consumed : bool }

let open_file path =
  let ic = In_channel.open_bin path in
  match File.read_header ic with
  | header -> (
      match Header.unsupported_features header with
      | [] -> { ic; header; consumed = false }
      | l ->
          In_channel.close ic;
          Wire.unsupported "%s: unsupported required feature(s): %s" path
            (String.concat ", " l))
  | exception e ->
      In_channel.close ic;
      raise e

let header r = r.header
let close r = In_channel.close r.ic

let with_file path f =
  let r = open_file path in
  Fun.protect ~finally:(fun () -> close r) (fun () -> f r)

let default_domains () = max 1 (Domain.recommended_domain_count () - 1)
let decode_blob (blob : File.blob) = Block.decode (File.decompress blob.data)

(* Blob [index] (0-based among the OSMData blobs). *)
let with_context index (blob : File.blob) f =
  try f ()
  with Wire.Malformed msg ->
    let bt = Printexc.get_raw_backtrace () in
    Printexc.raise_with_backtrace
      (Wire.Malformed
         (Printf.sprintf "blob %d at offset %d: %s" index blob.offset msg))
      bt

(* The next OSMData blob, skipping blobs of unknown type. *)
let rec next_data_blob ic =
  match File.read_blob ic with
  | None -> None
  | Some { kind = "OSMData"; _ } as b -> b
  | Some { kind = "OSMHeader"; offset; _ } ->
      Wire.malformed "second OSMHeader blob at offset %d" offset
  | Some _ -> next_data_blob ic

type outcome = (Block.t, exn * Printexc.raw_backtrace) result

let catch f =
  match f () with
  | b -> Ok b
  | exception e -> Error (e, Printexc.get_raw_backtrace ())

let deliver f (r : outcome) =
  match r with
  | Ok b -> f b
  | Error (e, bt) -> Printexc.raise_with_backtrace e bt

let iter_sequential r f =
  let index = ref 0 in
  let rec loop () =
    match next_data_blob r.ic with
    | None -> ()
    | Some blob ->
        let i = !index in
        let b = with_context i blob (fun () -> decode_blob blob) in
        incr index;
        f b;
        loop ()
  in
  loop ()

(* Parallel version.

   The calling domain reads blobs and pushes them on [jobs], as long as
   fewer than [window] blobs are read but not delivered. Workers pop a job,
   decode it and store the outcome in slot [index mod window] of [results].
   The caller waits for the slot of the next blob in file order, delivers
   it and reads more. A read error is stored as the outcome of the next
   index, so that errors surface in file order. *)

type shared = {
  mutex : Mutex.t;
  work : Condition.t;  (** Signalled when a job is pushed, or on [stop]. *)
  ready : Condition.t;  (** Signalled when an outcome is stored. *)
  jobs : (int * File.blob) Queue.t;
  results : outcome option array;
  mutable stop : bool;
}

let worker sh =
  let window = Array.length sh.results in
  let rec loop () =
    Mutex.lock sh.mutex;
    while Queue.is_empty sh.jobs && not sh.stop do
      Condition.wait sh.work sh.mutex
    done;
    if sh.stop then Mutex.unlock sh.mutex
    else begin
      let index, blob = Queue.pop sh.jobs in
      Mutex.unlock sh.mutex;
      let r =
        catch (fun () -> with_context index blob (fun () -> decode_blob blob))
      in
      Mutex.lock sh.mutex;
      sh.results.(index mod window) <- Some r;
      Condition.signal sh.ready;
      Mutex.unlock sh.mutex;
      loop ()
    end
  in
  loop ()

let iter_parallel ~domains ~window r f =
  let sh =
    {
      mutex = Mutex.create ();
      work = Condition.create ();
      ready = Condition.create ();
      jobs = Queue.create ();
      results = Array.make window None;
      stop = false;
    }
  in
  let workers =
    List.init domains (fun _ -> Domain.spawn (fun () -> worker sh))
  in
  let shutdown () =
    Mutex.lock sh.mutex;
    sh.stop <- true;
    Condition.broadcast sh.work;
    Mutex.unlock sh.mutex;
    List.iter Domain.join workers
  in
  let read = ref 0 and delivered = ref 0 and eof = ref false in
  let push index blob =
    Mutex.lock sh.mutex;
    Queue.push (index, blob) sh.jobs;
    Condition.signal sh.work;
    Mutex.unlock sh.mutex
  in
  let store_error index e bt =
    Mutex.lock sh.mutex;
    sh.results.(index mod window) <- Some (Error (e, bt));
    Mutex.unlock sh.mutex
  in
  let take index =
    let slot = index mod window in
    Mutex.lock sh.mutex;
    let rec wait () =
      match sh.results.(slot) with
      | Some r ->
          sh.results.(slot) <- None;
          r
      | None ->
          Condition.wait sh.ready sh.mutex;
          wait ()
    in
    let r = wait () in
    Mutex.unlock sh.mutex;
    r
  in
  Fun.protect ~finally:shutdown (fun () ->
      while not (!eof && !delivered = !read) do
        while (not !eof) && !read - !delivered < window do
          let index = !read in
          (match next_data_blob r.ic with
          | None -> eof := true
          | Some blob -> push index blob
          | exception e ->
              let bt = Printexc.get_raw_backtrace () in
              (* Delivered after the blobs before it; nothing more is read. *)
              store_error index e bt;
              read := index + 1;
              eof := true);
          if not !eof then read := index + 1
        done;
        if !delivered < !read then begin
          let res = take !delivered in
          incr delivered;
          deliver f res
        end
      done)

let iter ?domains ?window r f =
  if r.consumed then invalid_arg "Reader.iter: blocks already read";
  r.consumed <- true;
  let domains =
    match domains with Some d -> max 1 d | None -> default_domains ()
  in
  let domains = min domains 64 in
  let window =
    match window with Some w -> max 1 w | None -> (2 * domains) + 2
  in
  if domains <= 1 then iter_sequential r f
  else iter_parallel ~domains ~window r f

let map_with ~window ~async ~await r prepare consume =
  if r.consumed then invalid_arg "Reader.map_with: blocks already read";
  r.consumed <- true;
  let window = max 1 window in
  if window = 1 then begin
    let index = ref 0 in
    let rec loop () =
      match next_data_blob r.ic with
      | None -> ()
      | Some blob ->
          let i = !index in
          let v = with_context i blob (fun () -> prepare (decode_blob blob)) in
          incr index;
          consume v;
          loop ()
    in
    loop ()
  end
  else begin
    let pending = Queue.create () in
    let index = ref 0 and eof = ref false in
    let fill () =
      while (not !eof) && Queue.length pending < window do
        let i = !index in
        match next_data_blob r.ic with
        | None -> eof := true
        | Some blob ->
            incr index;
            let p =
              async (fun () ->
                  catch (fun () ->
                      with_context i blob (fun () -> prepare (decode_blob blob))))
            in
            Queue.push (`Task p) pending
        | exception e ->
            let bt = Printexc.get_raw_backtrace () in
            Queue.push (`Err (e, bt)) pending;
            eof := true
      done
    in
    let drain () =
      while not (Queue.is_empty pending) do
        match Queue.pop pending with
        | `Task p -> ignore (await p)
        | `Err _ -> ()
      done
    in
    Fun.protect ~finally:drain (fun () ->
        fill ();
        while not (Queue.is_empty pending) do
          let item = Queue.pop pending in
          fill ();
          match item with
          | `Err (e, bt) -> Printexc.raise_with_backtrace e bt
          | `Task p -> (
              match await p with
              | Ok v -> consume v
              | Error (e, bt) -> Printexc.raise_with_backtrace e bt)
        done)
  end
