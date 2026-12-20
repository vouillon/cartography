open Js_of_ocaml
open Map_format

let now () = Js.to_float Performance.performance##now

module Int_tbl = Hashtbl.Make (Int)

type t = {
  m : Map_manifest.t;
  url : string;
  store : Store.t option;
  loading : unit Promise.t Int_tbl.t;
  stale : bool array;
  retry_at : float array;
  failures : int array;
  mutable listeners : (int list -> unit) list;
  mutable requests : int;
  mutable bytes : float;
  mutable store_reads : int;
}

let create ?store (m : Map_manifest.t) ~url =
  let n = Array.length m.paging.pages in
  {
    m;
    url;
    store;
    loading = Int_tbl.create 16;
    stale = Array.make n false;
    retry_at = Array.make n 0.;
    failures = Array.make n 0;
    listeners = [];
    requests = 0;
    bytes = 0.;
    store_reads = 0;
  }

let manifest t = t.m
let on_load t f = t.listeners <- t.listeners @ [ f ]

let key (m : Map_manifest.t) p =
  Store.map_key m.content_hash m.paging.pages.(p).hash

let loaded t p = t.m.paging.loaded.(p)

let loaded_count t =
  Array.fold_left (fun n b -> if b then n + 1 else n) 0 t.m.paging.loaded

let requests t = t.requests
let bytes t = t.bytes

let chunk_keys (m : Map_manifest.t) p =
  let pg = m.paging.pages.(p) in
  List.init pg.count (fun i ->
      Store.map_key m.content_hash m.chunks.(pg.first + i).hash)

let error_text e : string =
  Js.to_string
    (Js.Unsafe.fun_call Js.Unsafe.global##._String [| Promise.error_to_any e |])

(* A JS Error: its message survives String () (an OCaml exception shows as
   "[object WebAssembly.Exception]"). *)
let fail msg =
  Promise.reject
    (Promise.error_of_any
       (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg))))

(* Reads page [p] from [len] bytes at [pos] of [buf] into the manifest. *)
let install t p (buf : Typed_array.arrayBuffer Js.t) ~pos =
  if not (loaded t p) then begin
    let src =
      Container.sub_source
        (Pack_source.of_array_buffer buf)
        ~pos ~len:t.m.paging.pages.(p).length
    in
    Map_manifest.load_page t.m p src
  end

let installed t ps =
  List.iter (fun p -> t.failures.(p) <- 0) ps;
  List.iter (fun f -> f ps) t.listeners

(* One range of the index file holding the pages [ps] (consecutive in it). *)
let fetch_range t (r : int Chunk_policy.range) =
  let pages = t.m.paging.pages in
  t.requests <- t.requests + 1;
  match t.store with
  | Some store ->
      let items =
        List.map
          (fun p -> (key t.m p, pages.(p).offset, pages.(p).length))
          r.items
      in
      fst (Store.fetch store ~url:t.url ~first:r.first ~last:r.last items)
      |> Promise.then_ (fun (res : Store.fetched) ->
          t.bytes <- t.bytes +. float res.bytes;
          let ok = ref [] and err = ref None in
          List.iter2
            (fun p (_, b) ->
              match b with
              | Some buf -> (
                  match install t p buf ~pos:0 with
                  | () -> ok := p :: !ok
                  | exception Container.Format_error msg ->
                      if Option.is_none !err then
                        err := Some (Printf.sprintf "map page: %s" msg))
              | None ->
                  t.stale.(p) <- true;
                  if Option.is_none !err then
                    err :=
                      Some
                        (Printf.sprintf
                           "map page %d: the bytes on the server differ from \
                            the manifest (the map was rebuilt: reload the \
                            page)"
                           p))
            r.items res.chunks;
          if not (List.is_empty !ok) then installed t (List.rev !ok);
          match !err with None -> Promise.resolve () | Some msg -> fail msg)
  | None ->
      let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
      init##.headers :=
        Fetch.headers_of_list
          [ ("Range", Printf.sprintf "bytes=%.0f-%.0f" r.first r.last) ];
      Fetch.fetch_with_init (Js.string t.url) init
      |> Promise.then_ (fun (resp : Fetch.response Js.t) ->
          let status = resp##.status in
          if status <> 206 && status <> 200 then
            fail (Printf.sprintf "%s: HTTP %d" t.url status)
          else Promise.map (fun b -> (b, status = 200)) resp##arrayBuffer)
      |> Promise.then_ (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
          t.bytes <- t.bytes +. float buf##.byteLength;
          let base = if whole then 0. else r.first in
          let ok = ref [] and err = ref None in
          List.iter
            (fun p ->
              match
                install t p buf ~pos:(int_of_float (pages.(p).offset -. base))
              with
              | () -> ok := p :: !ok
              | exception Container.Format_error msg ->
                  if Option.is_none !err then
                    err := Some (Printf.sprintf "map page: %s" msg))
            r.items;
          if not (List.is_empty !ok) then installed t (List.rev !ok);
          match !err with None -> Promise.resolve () | Some msg -> fail msg)

(* A page from the store; [false] when it is not there (evicted meanwhile). *)
let read_stored t store p =
  let pg = t.m.paging.pages.(p) in
  Store.get store (key t.m p) ~length:pg.length
  |> Promise.then_ (function
    | None -> Promise.resolve false
    | Some buf -> (
        t.store_reads <- t.store_reads + 1;
        match install t p buf ~pos:0 with
        | () -> Promise.resolve true
        | exception Container.Format_error msg ->
            fail (Printf.sprintf "map page %d: %s" p msg)))

let back_off t ps =
  List.iter
    (fun p ->
      if (not (loaded t p)) && not t.stale.(p) then begin
        let d = Float.min 30000. (1000. *. (2. ** float t.failures.(p))) in
        t.failures.(p) <- t.failures.(p) + 1;
        t.retry_at.(p) <- now () +. d
      end)
    ps

(* Starts loading the pages of [ps] neither loaded, stale nor loading: those in the
   store from it, the others by range requests (consecutive pages coalesced, up to 1 MB).
   The promises of the loads started. *)
let start t ps =
  let todo =
    List.sort_uniq compare
      (List.filter
         (fun p ->
           (not (loaded t p))
           && (not t.stale.(p))
           && not (Int_tbl.mem t.loading p))
         ps)
  in
  let pages = t.m.paging.pages in
  let network ps =
    if List.is_empty ps then []
    else
      Chunk_policy.coalesce ~max_length:(1024 * 1024) ~max_gap:4096
        (List.map (fun p -> (pages.(p).offset, pages.(p).length, p)) ps)
      |> List.map (fun (r : int Chunk_policy.range) ->
          (r.items, fun () -> fetch_range t r))
  in
  let jobs =
    match t.store with
    | None -> network todo
    | Some store ->
        let stored, rest =
          List.partition (fun p -> Store.has store (key t.m p)) todo
        in
        List.map
          (fun p ->
            ( [ p ],
              fun () ->
                read_stored t store p
                |> Promise.then_ (fun ok ->
                    if ok then Promise.resolve (installed t [ p ])
                    else
                      (* Gone meanwhile: from the network. *)
                      Promise.all
                        (List.map (fun (_, j) -> j ()) (network [ p ]))
                      |> Promise.map ignore) ))
          stored
        @ network rest
  in
  List.map
    (fun (ps, job) ->
      let pr =
        job ()
        |> Promise.map (fun () -> List.iter (Int_tbl.remove t.loading) ps)
        |> Promise.catch (fun e ->
            List.iter (Int_tbl.remove t.loading) ps;
            back_off t ps;
            Promise.reject e)
      in
      List.iter (fun q -> Int_tbl.replace t.loading q pr) ps;
      pr)
    jobs

let load t ps =
  ignore (start t ps);
  Promise.all
    (List.filter_map
       (fun p -> if loaded t p then None else Int_tbl.find_opt t.loading p)
       (List.sort_uniq compare ps))
  |> Promise.then_ (fun _ ->
      match List.filter (fun p -> not (loaded t p)) ps with
      | [] -> Promise.resolve ()
      | p :: _ -> fail (Printf.sprintf "map page %d not loaded" p))

let request t ps ~on_error =
  let time = now () in
  let ps = List.filter (fun p -> t.retry_at.(p) <=. time) ps in
  List.iter
    (fun pr ->
      ignore
        (Promise.catch
           (fun e ->
             on_error (error_text e);
             Promise.resolve ())
           pr))
    (start t ps)

let retry_delay t =
  let time = now () in
  let d = ref infinity in
  for p = 0 to Array.length t.retry_at - 1 do
    let r = t.retry_at.(p) in
    if (not (loaded t p)) && (not t.stale.(p)) && r >. time then
      d := Float.min !d (r -. time)
  done;
  !d
