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
  mutable firsts : Column.any array list;  (** Per chunk 1-row key snapshots, in reverse. *)
  mutable firsts_arr : Column.any array array;
  mutable lengths : int list;
  mutable count : int;
  mutable bytes : int;
}

type t = {
  scratch : Scratch.t;
  types : Type.any array;
  first_keys : int list;
  mutable mem : Column.any array list;  (** In reverse. *)
  mutable mem_arr : Column.any array array;  (** [mem] in order, once closed. *)
  mutable mem_firsts : Column.any array list;  (** Per [mem] chunk, in reverse. *)
  mutable mem_firsts_arr : Column.any array array;
  mutable mem_bytes : int;
  mutable disk : disk option;
  mutable rows : int;
  mutable closed : bool;
  source : (Table.t * int list) option;  (** A stored table's chunks, for {!of_table}. *)
}

let create ?(first_keys = []) scratch types =
  {
    scratch;
    types;
    first_keys;
    mem = [];
    mem_arr = [||];
    mem_firsts = [];
    mem_firsts_arr = [||];
    mem_bytes = 0;
    disk = None;
    rows = 0;
    closed = false;
    source = None;
  }

let of_table scratch types table columns =
  {
    scratch;
    types;
    first_keys = [];
    mem = [];
    mem_arr = [||];
    mem_firsts = [];
    mem_firsts_arr = [||];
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
          firsts = [];
          firsts_arr = [||];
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

let capture_first keys (cols : Column.any array) =
  let copy p = match cols.(p) with Column.Any c -> Column.Any (Column.gather c [| 0 |]) in
  match keys with
  | [] -> [||]
  | k0 :: rest ->
      let a = Array.make (Array.length cols) (copy k0) in
      List.iter (fun p -> a.(p) <- copy p) rest;
      a

let write_encoded_piece t d (cols : Column.any array) (pages : CF.encoded_page array) =
  let ws = Option.get d.writers in
  Array.iteri (fun j p -> CF.write_encoded ws.(j) p) pages;
  d.dicts <- Array.map (fun (Column.Any c) -> Column.dict c) cols :: d.dicts;
  if not (List.is_empty t.first_keys) then
    d.firsts <- capture_first t.first_keys cols :: d.firsts;
  d.lengths <- columns_length cols :: d.lengths;
  d.count <- d.count + 1

let write_piece t d (cols : Column.any array) =
  let ws = Option.get d.writers in
  Array.iteri (fun j (Column.Any c) -> CF.add ws.(j) c) cols;
  d.dicts <- Array.map (fun (Column.Any c) -> Column.dict c) cols :: d.dicts;
  if not (List.is_empty t.first_keys) then
    d.firsts <- capture_first t.first_keys cols :: d.firsts;
  d.lengths <- columns_length cols :: d.lengths;
  d.count <- d.count + 1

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
  List.iter (write_piece t d) (split_pieces cols)

external malloc_trim : unit -> bool = "osmng_malloc_trim"

let spill_trim_counter = Atomic.make 0

(* Moves the chunks held in memory to disk, freeing their reservation. When several
   pieces are spilled on the calling domain, encodes their pages in parallel across the
   domain pool using a spill-scoped buffer queue and writes them in strict FIFO order,
   dropping each piece reference immediately after writing so its Bigarrays can be freed. *)
let spill t =
  if not (List.is_empty t.mem) then begin
    let chunks = List.rev t.mem in
    t.mem <- [];
    t.mem_firsts <- [];
    let d = disk t in
    if Engine_pool.Pool.parallel () then begin
      let pieces = Array.of_list (List.concat_map split_pieces chunks) in
      let np = Array.length pieces in
      if np > 1 then begin
        let ncols = Array.length (Array.unsafe_get pieces 0) in
        let free_lock = Mutex.create () in
        let free_bufs : Engine_storage.Words.t array Queue.t = Queue.create () in
        let acquire () =
          Mutex.protect free_lock (fun () ->
              if Queue.is_empty free_bufs then
                Array.init ncols (fun _ -> Engine_storage.Words.create ())
              else Queue.pop free_bufs)
        in
        let release bufs = Mutex.protect free_lock (fun () -> Queue.push bufs free_bufs) in
        Engine_pool.Pool.map_ordered ~n:np ~window:(Engine_pool.Pool.domains ())
          (fun k ->
            let cols = Array.unsafe_get pieces k in
            let bufs = acquire () in
            let pages =
              Array.mapi
                (fun j (Column.Any c) ->
                  CF.encode_page ~scratch:true ~buf:(Array.unsafe_get bufs j) c)
                cols
            in
            (pages, bufs))
          (fun k (pages, bufs) ->
            let cols = Array.unsafe_get pieces k in
            write_encoded_piece t d cols pages;
            Array.unsafe_set pieces k [||];
            release bufs)
      end
      else if np = 1 then write_piece t d (Array.unsafe_get pieces 0)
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

let push_mem t cols bytes n =
  t.mem <- cols :: t.mem;
  if not (List.is_empty t.first_keys) then
    t.mem_firsts <- capture_first t.first_keys cols :: t.mem_firsts;
  t.mem_bytes <- t.mem_bytes + bytes;
  t.rows <- t.rows + n

let add_columns t (cols : Column.any array) =
  if t.closed then invalid_arg "Store.add: closed";
  let n = columns_length cols in
  if n > 0 then begin
    let bytes = columns_bytes cols in
    if Scratch.try_reserve t.scratch bytes then push_mem t cols bytes n
    else begin
      spill t;
      if Scratch.try_reserve t.scratch bytes then push_mem t cols bytes n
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
    if not (List.is_empty t.first_keys) then begin
      t.mem_firsts_arr <- Array.of_list (List.rev t.mem_firsts);
      t.mem_firsts <- []
    end;
    match t.disk with
    | None -> ()
    | Some d ->
        Option.iter (Array.iter CF.close) d.writers;
        d.writers <- None;
        let names = Array.mapi (fun j _ -> Filename.concat d.dir (string_of_int j)) t.types in
        d.bytes <- Array.fold_left (fun n f -> n + (Unix.stat f).st_size) 0 names;
        Scratch.account t.scratch d.bytes;
        d.files <- Some (Array.map (CF.open_ ~scratch:true) names);
        d.dicts_arr <- Array.of_list (List.rev d.dicts);
        if not (List.is_empty t.first_keys) then begin
          d.firsts_arr <- Array.of_list (List.rev d.firsts);
          d.firsts <- []
        end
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
  match t.source with
  | Some _ ->
      for i = 0 to n - 1 do
        f (read t i)
      done
  | None ->
      let n_disk = disk_chunks t in
      let window =
        if Engine_pool.Pool.parallel () && n_disk > 1 then
          let target = min 16 (max 2 (Engine_pool.Pool.domains () / 2)) in
          match Settings.memory () with
          | Some m when m < 32 * disk_chunk_bytes -> 1
          | Some m -> min target (max 2 (m / (16 * disk_chunk_bytes)))
          | None -> target
        else 1
      in
      if window > 1 then begin
        let d = Option.get t.disk in
        Engine_pool.Pool.map_ordered ~n:n_disk ~window (fun i -> read_disk t d i) (fun _ cols -> f cols);
        for i = 0 to Array.length t.mem_arr - 1 do
          f (Array.unsafe_get t.mem_arr i)
        done
      end
      else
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

let first_keys t ~keys =
  if List.is_empty keys || not (List.equal Int.equal t.first_keys keys) then None
  else begin
    close t;
    let disk = disk_chunks t in
    Some
      (fun i ->
        if i < disk then (Option.get t.disk).firsts_arr.(i)
        else t.mem_firsts_arr.(i - disk))
  end

let memory_bytes t = t.mem_bytes

let free t =
  Scratch.release t.scratch t.mem_bytes;
  t.mem_bytes <- 0;
  t.mem <- [];
  t.mem_arr <- [||];
  t.mem_firsts <- [];
  t.mem_firsts_arr <- [||];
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
