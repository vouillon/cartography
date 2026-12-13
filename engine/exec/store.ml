module CF = Engine_storage.Column_file

let columns_bytes (cols : Column.any array) =
  Array.fold_left (fun n (Column.Any c) -> n + Column.bytes c) 0 cols

let columns_length (cols : Column.any array) =
  if Array.length cols = 0 then 0
  else
    let (Column.Any c) = cols.(0) in
    Column.length c

(* Chunks on disk: one column file per column, one page per chunk. Dictionaries stay
   in memory, per chunk and column: strings are spilled as codes and read back with
   the same dictionary, never recoded. *)
type disk = {
  dir : string;
  mutable writers : CF.writer array option;
  mutable files : CF.t array option;
  mutable dicts : Dict.t option array list;  (** Per chunk, in reverse. *)
  mutable dicts_arr : Dict.t option array array;
  mutable lengths : int list;
  mutable count : int;
  mutable bytes : int;
}

type t = {
  scratch : Scratch.t;
  types : Type.any array;
  mutable mem : Column.any array list;  (** In reverse. *)
  mutable mem_arr : Column.any array array;  (** [mem] in order, once closed. *)
  mutable mem_bytes : int;
  mutable disk : disk option;
  mutable rows : int;
  mutable closed : bool;
  source : (Table.t * int list) option;  (** A stored table's chunks, for {!of_table}. *)
}

let create scratch types =
  { scratch; types; mem = []; mem_arr = [||]; mem_bytes = 0; disk = None; rows = 0; closed = false; source = None }

let of_table scratch types table columns =
  {
    scratch;
    types;
    mem = [];
    mem_arr = [||];
    mem_bytes = 0;
    disk = None;
    rows = Table.length table;
    closed = true;
    source = Some (table, columns);
  }

let length t = t.rows
let types t = t.types
let spilled t = Option.is_some t.disk || Option.is_some t.source

let table_key_zone t col_pos =
  match t.source with
  | None -> None
  | Some (table, columns) ->
      let table_col = List.nth columns col_pos in
      Some (fun c -> Table.zone table ~chunk:c ~column:table_col)

let disk t =
  match t.disk with
  | Some d -> d
  | None ->
      let dir = Scratch.path t.scratch "run" in
      Unix.mkdir dir 0o755;
      let writers =
        Array.mapi
          (fun j _ -> CF.create ~scratch:true (Filename.concat dir (string_of_int j)))
          t.types
      in
      let d =
        {
          dir;
          writers = Some writers;
          files = None;
          dicts = [];
          dicts_arr = [||];
          lengths = [];
          count = 0;
          bytes = 0;
        }
      in
      t.disk <- Some d;
      d

(* Chunks written to disk hold about this many bytes at most. A reader holding one
   chunk per store, such as the merge of a sort's runs or of a partitioned join's
   outputs, holds that many bytes per run: with batches of 4,096 rows of long lists (the
   member ways of France's multipolygons, 25 MB a batch) and 75 runs, the merge held
   1.9 GB outside the budget. *)
let disk_chunk_bytes = 1 lsl 20

(* Bounded pool of [Words.t] buffers reused across parallel [spill] / [write_piece]
   page encodings (eliminating repeated doubling allocations per spilled column). *)
let words_pool_lock = Mutex.create ()
let words_pool : Engine_storage.Words.t list ref = ref []
let words_pool_count = ref 0
let words_pool_max = 64
let words_max_keep = 262_144

let acquire_words () =
  Mutex.protect words_pool_lock (fun () ->
      match !words_pool with
      | w :: rest ->
          words_pool := rest;
          decr words_pool_count;
          w
      | [] -> Engine_storage.Words.create ())

let release_words w =
  if Bigarray.Array1.dim (Engine_storage.Words.buffer w) <= words_max_keep then
    Mutex.protect words_pool_lock (fun () ->
        if !words_pool_count < words_pool_max then begin
          words_pool := w :: !words_pool;
          incr words_pool_count
        end)

let write_encoded_piece d (cols : Column.any array)
    (pages : (CF.encoded_page * Engine_storage.Words.t) array) =
  let ws = Option.get d.writers in
  Array.iteri
    (fun j (p, buf) ->
      CF.write_encoded ws.(j) p;
      release_words buf)
    pages;
  d.dicts <- Array.map (fun (Column.Any c) -> Column.dict c) cols :: d.dicts;
  d.lengths <- columns_length cols :: d.lengths;
  d.count <- d.count + 1

let write_piece d (cols : Column.any array) =
  let ncols = Array.length cols in
  if Engine_pool.Pool.parallel () && ncols > 1 then begin
    let tasks =
      Array.init (ncols - 1) (fun j ->
          let (Column.Any c) = Array.unsafe_get cols (j + 1) in
          Engine_pool.Pool.async (fun () ->
              let buf = acquire_words () in
              (CF.encode_page ~scratch:true ~buf c, buf)))
    in
    let (Column.Any c0) = Array.unsafe_get cols 0 in
    let buf0 = acquire_words () in
    let p0 = CF.encode_page ~scratch:true ~buf:buf0 c0 in
    let ws = Option.get d.writers in
    CF.write_encoded ws.(0) p0;
    release_words buf0;
    for j = 1 to ncols - 1 do
      let p, buf = Engine_pool.Pool.await (Array.unsafe_get tasks (j - 1)) in
      CF.write_encoded ws.(j) p;
      release_words buf
    done;
    d.dicts <- Array.map (fun (Column.Any c) -> Column.dict c) cols :: d.dicts;
    d.lengths <- columns_length cols :: d.lengths;
    d.count <- d.count + 1
  end
  else begin
    let ws = Option.get d.writers in
    Array.iteri (fun j (Column.Any c) -> CF.add ws.(j) c) cols;
    d.dicts <- Array.map (fun (Column.Any c) -> Column.dict c) cols :: d.dicts;
    d.lengths <- columns_length cols :: d.lengths;
    d.count <- d.count + 1
  end

let split_pieces (cols : Column.any array) =
  let n = columns_length cols and bytes = columns_bytes cols in
  if bytes <= disk_chunk_bytes || n <= 1 then [ cols ]
  else begin
    (* Cut into pieces of equal rows, of about [disk_chunk_bytes] on average. *)
    let pieces = min n ((bytes + disk_chunk_bytes - 1) / disk_chunk_bytes) in
    let per = (n + pieces - 1) / pieces in
    let acc = ref [] and pos = ref 0 in
    while !pos < n do
      let len = min per (n - !pos) in
      acc := Array.map (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:!pos ~len)) cols :: !acc;
      pos := !pos + len
    done;
    List.rev !acc
  end

let write_chunk t (cols : Column.any array) =
  let d = disk t in
  List.iter (write_piece d) (split_pieces cols)

external malloc_trim : unit -> bool = "osmng_malloc_trim"

let spill_trim_counter = Atomic.make 0

(* Moves the chunks held in memory to disk, freeing their reservation. When several
   pieces are spilled on the calling domain, encodes their pages in parallel across the
   domain pool and writes them in strict FIFO order. *)
let spill t =
  if not (List.is_empty t.mem) then begin
    let chunks = List.rev t.mem in
    t.mem <- [];
    let d = disk t in
    if Engine_pool.Pool.parallel () then begin
      let pieces = Array.of_list (List.concat_map split_pieces chunks) in
      let np = Array.length pieces in
      if np > 1 then
        Engine_pool.Pool.map_ordered ~n:np ~window:(2 * Engine_pool.Pool.domains ())
          (fun k ->
            let cols = Array.unsafe_get pieces k in
            Array.map
              (fun (Column.Any c) ->
                let buf = acquire_words () in
                (CF.encode_page ~scratch:true ~buf c, buf))
              cols)
          (fun k pages -> write_encoded_piece d (Array.unsafe_get pieces k) pages)
      else if np = 1 then write_piece d (Array.unsafe_get pieces 0)
    end
    else List.iter (write_chunk t) chunks;
    Scratch.release t.scratch t.mem_bytes;
    t.mem_bytes <- 0;
    match Settings.memory () with
    | Some m
      when Budget.available () < m / 4
           && Atomic.fetch_and_add spill_trim_counter 1 land 255 = 255 ->
        ignore (malloc_trim () : bool)
    | _ -> ()
  end

let add_columns t (cols : Column.any array) =
  if t.closed then invalid_arg "Store.add: closed";
  let n = columns_length cols in
  if n > 0 then begin
    let bytes = columns_bytes cols in
    if Scratch.try_reserve t.scratch bytes then begin
      t.mem <- cols :: t.mem;
      t.mem_bytes <- t.mem_bytes + bytes;
      t.rows <- t.rows + n
    end
    else begin
      spill t;
      if Scratch.try_reserve t.scratch bytes then begin
        t.mem <- cols :: t.mem;
        t.mem_bytes <- t.mem_bytes + bytes;
        t.rows <- t.rows + n
      end
      else begin
        write_chunk t cols;
        t.rows <- t.rows + n
      end
    end
  end

let add t (b : Batch.t) = add_columns t (Keys.compact b).columns

let add_to_disk t (cols : Column.any array) =
  if t.closed then invalid_arg "Store.add_to_disk: closed";
  let n = columns_length cols in
  if n > 0 then begin
    spill t;
    write_chunk t cols;
    t.rows <- t.rows + n
  end

(* Once closed, a store is only read: several domains may read it at once (the chunks
   in memory are an array, the files mapped). *)
let close t =
  if not t.closed then begin
    t.closed <- true;
    t.mem_arr <- Array.of_list (List.rev t.mem);
    match t.disk with
    | None -> ()
    | Some d ->
        Option.iter (Array.iter CF.close) d.writers;
        d.writers <- None;
        let names = Array.mapi (fun j _ -> Filename.concat d.dir (string_of_int j)) t.types in
        d.bytes <- Array.fold_left (fun n f -> n + (Unix.stat f).st_size) 0 names;
        Scratch.account t.scratch d.bytes;
        d.files <- Some (Array.map (CF.open_ ~scratch:true) names);
        d.dicts_arr <- Array.of_list (List.rev d.dicts)
  end

let chunk_lengths t =
  close t;
  match t.source with
  | Some (table, _) ->
      let n = Table.chunk_count table in
      Array.init n (fun i ->
          (if i + 1 < n then Table.chunk_start table (i + 1) else Table.length table) - Table.chunk_start table i)
  | None ->
      let disk = match t.disk with None -> [] | Some d -> List.rev d.lengths in
      Array.of_list (disk @ List.rev_map columns_length t.mem)

let disk_chunks t = match t.disk with None -> 0 | Some d -> d.count
let chunk_count t =
  match t.source with
  | Some (table, _) -> Table.chunk_count table
  | None ->
      close t;
      disk_chunks t + Array.length t.mem_arr

let no_dict = Dict.create ()

let read_disk t d i =
  let files = Option.get d.files in
  Array.mapi
    (fun j (Type.Any ty) ->
      let dict =
        match d.dicts_arr.(i).(j) with Some dict -> dict | None -> no_dict
      in
      Column.Any (CF.read files.(j) ty ~dict i))
    t.types

let read t i =
  match t.source with
  | Some (table, columns) -> Table.read_chunk ~columns table i
  | None ->
      close t;
      let disk = disk_chunks t in
      if i < disk then read_disk t (Option.get t.disk) i else t.mem_arr.(i - disk)

(* Chunk [i] is held in memory by the store (reading it decodes nothing). *)
let resident t i =
  match t.source with
  | Some _ -> false
  | None ->
      close t;
      i >= disk_chunks t

(* Some columns of chunk [i], by position. *)
let read_columns t i positions =
  let positions = Array.of_list positions in
  match t.source with
  | Some (table, columns) ->
      let columns = Array.of_list columns in
      Table.read_chunk ~columns:(Array.to_list (Array.map (fun p -> columns.(p)) positions)) table i
  | None ->
      close t;
      let disk = disk_chunks t in
      if i < disk then begin
        let d = Option.get t.disk in
        let files = Option.get d.files in
        Array.map
          (fun j ->
            let (Type.Any ty) = t.types.(j) in
            let dict = match d.dicts_arr.(i).(j) with Some dict -> dict | None -> no_dict in
            Column.Any (CF.read files.(j) ty ~dict i))
          positions
      end
      else
        let cols = t.mem_arr.(i - disk) in
        Array.map (fun j -> cols.(j)) positions

let iter t f =
  let n = chunk_count t in
  for i = 0 to n - 1 do
    f (read t i)
  done

(* All the rows as one chunk. *)
let to_columns t =
  let n = chunk_count t in
  if n = 1 then read t 0
  else
    let builders =
      Array.map (fun (Type.Any ty) -> Column.Builder.Any (Column.Builder.create ~capacity:t.rows ty)) t.types
    in
    let first = ref true in
    iter t (fun cols ->
        if !first then begin
          (* Builders take the first chunk's dictionaries, so that codes are copied. *)
          first := false;
          Array.iteri
            (fun j (Column.Any c) ->
              builders.(j) <-
                Column.Builder.Any
                  (Column.Builder.create ~capacity:t.rows ?dict:(Column.dict c) (Column.ty c)))
            cols
        end;
        Array.iteri
          (fun j (Column.Builder.Any b) ->
            Column.Builder.append b (Column.cast (Column.Builder.ty b) cols.(j)) ~pos:0
              ~len:(columns_length cols))
          builders);
    Array.map (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b)) builders

let memory_bytes t = t.mem_bytes

let free t =
  Scratch.release t.scratch t.mem_bytes;
  t.mem_bytes <- 0;
  t.mem <- [];
  t.mem_arr <- [||];
  t.closed <- true;
  match t.disk with
  | None -> ()
  | Some d ->
      Option.iter (Array.iter CF.abort) d.writers;
      d.writers <- None;
      d.files <- None;
      Scratch.remove_tree d.dir;
      Scratch.account t.scratch (-d.bytes);
      t.disk <- None
