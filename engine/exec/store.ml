module Page = Engine_storage.Page
module Words = Engine_storage.Words

let columns_bytes (cols : Column.any array) =
  Array.fold_left (fun n (Column.Any c) -> n + Column.bytes c) 0 cols

let columns_length (cols : Column.any array) =
  if Array.length cols = 0 then 0
  else
    let (Column.Any c) = cols.(0) in
    Column.length c

let i32_zone = Some (Int64.of_int32 Int32.min_int, Int64.of_int32 Int32.max_int)

let is_i32_col (Column.Any c) =
  match Column.data c with Column.Ints32 _ -> true | _ -> false

(* Chunks on disk: all columns of a store are multiplexed sequentially into ONE run file
   managed by [Scratch.writer] (bounded open-FD pool while writing, single [mmap] VMA and
   zero open FDs while reading). Dictionaries stay in memory per chunk and column so
   strings are spilled as codes and read back with the same dictionary, never recoded. *)
module Int_tbl = Hashtbl.Make (Int)

type dict_ref =
  | Dict_none
  | Dict_mem of Dict.t
  | Dict_spilled of {
      data_off : int;
      data_bytes : int;
      ends_off : int;
      n : int;
    }

type chunk_meta = {
  offsets : int array;
      (** Word offset of each column's page in the run file. *)
  word_lens : int array;  (** Word length of each column's page. *)
  is_i32 : bool array;
      (** Whether the column was stored as [Ints32] (for zero-copy decode). *)
  dicts : dict_ref array;
  rows : int;
}

type disk = {
  path : string;
  writer : Scratch.writer;
  spilled_dicts : (int * dict_ref) Int_tbl.t;
  mutable written : int;  (** Total 64-bit words written to [path]. *)
  mutable words : Engine_buffer.int64s option;
      (** Mapped run file once closed. *)
  mutable chunks : chunk_meta list;  (** Per chunk, in reverse. *)
  mutable chunks_arr : chunk_meta array;
  mutable firsts : Column.any array list;
      (** Per chunk 1-row key snapshots, in reverse. *)
  mutable firsts_arr : Column.any array array;
  mutable count : int;
  mutable bytes : int;
}

type t = {
  scratch : Scratch.t;
  types : Type.any array;
  first_keys : int list;
  mutable mem : Column.any array list;  (** In reverse. *)
  mutable mem_arr : Column.any array array;  (** [mem] in order, once closed. *)
  mutable mem_firsts : Column.any array list;
      (** Per [mem] chunk, in reverse. *)
  mutable mem_firsts_arr : Column.any array array;
  mutable mem_bytes : int;
  mem_dict_ids : unit Int_tbl.t;
  mutable disk : disk option;
  mutable rows : int;
  mutable closed : bool;
  source : (Table.t * int list) option;
      (** A stored table's chunks, for {!of_table}. *)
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
    mem_dict_ids = Int_tbl.create 4;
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
    mem_dict_ids = Int_tbl.create 4;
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

let advise_chunk t c =
  match t.source with
  | None -> ()
  | Some (table, columns) ->
      if c >= 0 && c < Table.chunk_count table then
        Table.advise_chunk ~columns table c

let disk t =
  match t.disk with
  | Some d -> d
  | None ->
      let path = Scratch.path t.scratch "run" in
      let d =
        {
          path;
          writer = Scratch.create_writer t.scratch path;
          spilled_dicts = Int_tbl.create 8;
          written = 0;
          words = None;
          chunks = [];
          chunks_arr = [||];
          firsts = [];
          firsts_arr = [||];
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
  let copy p =
    match cols.(p) with Column.Any c -> Column.Any (Column.gather c [| 0 |])
  in
  match keys with
  | [] -> [||]
  | k0 :: rest ->
      let a = Array.make (Array.length cols) (copy k0) in
      List.iter (fun p -> a.(p) <- copy p) rest;
      a

let spill_dict d oc (buf : Words.t) = function
  | None -> Dict_none
  | Some dict when Dict.persistent dict || Dict.size dict = 0 -> Dict_mem dict
  | Some dict -> (
      let did = Dict.id dict and sz = Dict.size dict in
      match Int_tbl.find_opt d.spilled_dicts did with
      | Some (prev_sz, r) when prev_sz = sz -> r
      | _ ->
          let data, data_bytes, ends, n = Dict.snapshot_buffers dict in
          let ends_off = d.written in
          if n > 0 then begin
            Words.clear buf;
            let dst = Words.reserve buf n in
            Engine_buffer.unsafe_blit_i64 ends 0 (Words.buffer buf) dst n;
            Words.output oc buf;
            d.written <- d.written + n
          end;
          let data_off = d.written in
          if data_bytes > 0 then begin
            let data_words = (data_bytes + 7) lsr 3 in
            let chunk = min data_bytes 65_536 in
            let tmp = Bytes.create chunk in
            let pos = ref 0 in
            while !pos < data_bytes do
              let len = min chunk (data_bytes - !pos) in
              Engine_buffer.unsafe_blit_to_bytes data !pos tmp 0 len;
              Out_channel.output oc tmp 0 len;
              pos := !pos + len
            done;
            let pad = (data_words lsl 3) - data_bytes in
            if pad > 0 then Out_channel.output oc (Bytes.make pad '\000') 0 pad;
            Out_channel.flush oc;
            d.written <- d.written + data_words
          end;
          let r = Dict_spilled { data_off; data_bytes; ends_off; n } in
          Int_tbl.replace d.spilled_dicts did (sz, r);
          r)

let write_encoded_piece t d (cols : Column.any array) (bufs : Words.t array) =
  let ncols = Array.length cols in
  let offsets = Array.make ncols 0 in
  let word_lens = Array.make ncols 0 in
  let dicts = Array.make ncols Dict_none in
  Scratch.with_writer d.writer (fun oc ->
      let dict_buf = ref None in
      for j = 0 to ncols - 1 do
        let (Column.Any c) = Array.unsafe_get cols j in
        let dr =
          match Column.dict c with
          | None -> Dict_none
          | Some dict when Dict.persistent dict || Dict.size dict = 0 ->
              Dict_mem dict
          | Some _ as opt ->
              let b =
                match !dict_buf with
                | Some b -> b
                | None ->
                    let b = Words.acquire () in
                    dict_buf := Some b;
                    b
              in
              spill_dict d oc b opt
        in
        Array.unsafe_set dicts j dr
      done;
      Option.iter Words.release !dict_buf;
      for j = 0 to ncols - 1 do
        let w = Array.unsafe_get bufs j in
        let n = Words.length w in
        Array.unsafe_set offsets j d.written;
        Array.unsafe_set word_lens j n;
        Words.output oc w;
        d.written <- d.written + n
      done);
  let meta =
    {
      offsets;
      word_lens;
      is_i32 = Array.map is_i32_col cols;
      dicts;
      rows = columns_length cols;
    }
  in
  d.chunks <- meta :: d.chunks;
  if not (List.is_empty t.first_keys) then
    d.firsts <- capture_first t.first_keys cols :: d.firsts;
  d.count <- d.count + 1

let write_piece t d buf (cols : Column.any array) =
  let ncols = Array.length cols in
  let offsets = Array.make ncols 0 in
  let word_lens = Array.make ncols 0 in
  let dicts = Array.make ncols Dict_none in
  Scratch.with_writer d.writer (fun oc ->
      for j = 0 to ncols - 1 do
        let (Column.Any c) = Array.unsafe_get cols j in
        Array.unsafe_set dicts j (spill_dict d oc buf (Column.dict c))
      done;
      for j = 0 to ncols - 1 do
        let (Column.Any c) = Array.unsafe_get cols j in
        Words.clear buf;
        ignore
          (Page.encode_with_stats ~fast:true buf c
            : int * (int64 * int64) option);
        let n = Words.length buf in
        Array.unsafe_set offsets j d.written;
        Array.unsafe_set word_lens j n;
        Words.output oc buf;
        d.written <- d.written + n
      done);
  let meta =
    {
      offsets;
      word_lens;
      is_i32 = Array.map is_i32_col cols;
      dicts;
      rows = columns_length cols;
    }
  in
  d.chunks <- meta :: d.chunks;
  if not (List.is_empty t.first_keys) then
    d.firsts <- capture_first t.first_keys cols :: d.firsts;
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
      acc :=
        Array.map
          (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:!pos ~len))
          cols
        :: !acc;
      pos := !pos + len
    done;
    List.rev !acc
  end

let write_chunk t (cols : Column.any array) =
  let d = disk t in
  let buf = Words.acquire () in
  Fun.protect
    ~finally:(fun () -> Words.release buf)
    (fun () -> List.iter (write_piece t d buf) (split_pieces cols))

external malloc_trim : unit -> bool = "osmng_malloc_trim"

let spill_trim_counter = Atomic.make 0
let on_spill_hook : (unit -> unit) Atomic.t = Atomic.make ignore
let set_on_spill f = Atomic.set on_spill_hook f

let destroy_cols (cols : Column.any array) =
  Array.iter (fun (Column.Any c) -> Column.try_destroy c) cols

(* Moves the chunks held in memory to disk, freeing their reservation. When several
   pieces are spilled on the calling domain, encodes their pages in parallel across the
   domain pool using a spill-scoped buffer queue and writes them in strict FIFO order,
   dropping each piece reference immediately after writing so its Bigarrays can be freed. *)
let spill_impl ~destroy t =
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
        let free_bufs : Words.t array Queue.t = Queue.create () in
        let acquire () =
          Mutex.protect free_lock (fun () ->
              if Queue.is_empty free_bufs then
                Array.init ncols (fun _ -> Words.acquire ())
              else Queue.pop free_bufs)
        in
        let release bufs =
          Mutex.protect free_lock (fun () -> Queue.push bufs free_bufs)
        in
        Fun.protect
          ~finally:(fun () ->
            Mutex.protect free_lock (fun () ->
                while not (Queue.is_empty free_bufs) do
                  Array.iter Words.release (Queue.pop free_bufs)
                done))
          (fun () ->
            Engine_pool.Pool.map_ordered ~n:np
              ~window:(Engine_pool.Pool.domains ())
              (fun k ->
                let cols = Array.unsafe_get pieces k in
                let bufs = acquire () in
                for j = 0 to ncols - 1 do
                  let (Column.Any c) = Array.unsafe_get cols j in
                  let buf = Array.unsafe_get bufs j in
                  Words.clear buf;
                  ignore
                    (Page.encode_with_stats ~fast:true buf c
                      : int * (int64 * int64) option)
                done;
                bufs)
              (fun k bufs ->
                let cols = Array.unsafe_get pieces k in
                write_encoded_piece t d cols bufs;
                Array.unsafe_set pieces k [||];
                release bufs))
      end
      else if np = 1 then begin
        let buf = Words.acquire () in
        Fun.protect
          ~finally:(fun () -> Words.release buf)
          (fun () -> write_piece t d buf (Array.unsafe_get pieces 0))
      end
    end
    else List.iter (write_chunk t) chunks;
    if destroy then List.iter destroy_cols chunks;
    Scratch.release t.scratch t.mem_bytes;
    t.mem_bytes <- 0;
    Int_tbl.reset t.mem_dict_ids;
    (* Re-tune GC custom-memory pacing if OCaml heap grew mid-query so dead
       Bigarrays do not overshoot the budget. *)
    (Atomic.get on_spill_hook) ();
    match Settings.memory () with
    | Some m
      when Budget.available () < m / 3
           && Atomic.fetch_and_add spill_trim_counter 1 land 7 = 7 ->
        ignore (malloc_trim () : bool)
    | _ -> ()
  end

let spill t = spill_impl ~destroy:false t
let spill_destroy t = spill_impl ~destroy:true t

let transient_dict_bytes t (cols : Column.any array) =
  let seen = ref [] and total = ref 0 in
  for j = 0 to Array.length cols - 1 do
    let (Column.Any c) = Array.unsafe_get cols j in
    match Column.dict c with
    | Some dict when not (Dict.persistent dict) ->
        let did = Dict.id dict in
        if
          (not (Int_tbl.mem t.mem_dict_ids did))
          && not (List.exists (Int.equal did) !seen)
        then begin
          seen := did :: !seen;
          total := !total + Dict.payload_bytes dict
        end
    | _ -> ()
  done;
  (!total, !seen)

let push_mem t cols bytes dict_ids n =
  t.mem <- cols :: t.mem;
  List.iter (fun did -> Int_tbl.replace t.mem_dict_ids did ()) dict_ids;
  if not (List.is_empty t.first_keys) then
    t.mem_firsts <- capture_first t.first_keys cols :: t.mem_firsts;
  t.mem_bytes <- t.mem_bytes + bytes;
  t.rows <- t.rows + n

let add_columns t (cols : Column.any array) =
  if t.closed then invalid_arg "Store.add: closed";
  let n = columns_length cols in
  if n > 0 then begin
    let base_bytes = columns_bytes cols in
    let dict_bytes, dict_ids = transient_dict_bytes t cols in
    let bytes = base_bytes + dict_bytes in
    if Scratch.try_reserve t.scratch bytes then push_mem t cols bytes dict_ids n
    else begin
      spill t;
      let dict_bytes', dict_ids' = transient_dict_bytes t cols in
      let bytes' = base_bytes + dict_bytes' in
      if Scratch.try_reserve t.scratch bytes' then
        push_mem t cols bytes' dict_ids' n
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

let add_to_disk_destroy t (cols : Column.any array) =
  if t.closed then invalid_arg "Store.add_to_disk_destroy: closed";
  let n = columns_length cols in
  if n > 0 then begin
    spill t;
    write_chunk t cols;
    destroy_cols cols;
    t.rows <- t.rows + n
  end

let map_run path nwords =
  if nwords = 0 then Engine_buffer.create Engine_buffer.int64 0
  else
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        let w =
          Bigarray.array1_of_genarray
            (Unix.map_file fd Bigarray.int64 Bigarray.c_layout false
               [| nwords |])
        in
        Engine_buffer.madvise_sequential w;
        w)

(* Once closed, a store is only read: several domains may read it at once (the chunks
   in memory are an array, the single multiplexed run file is mapped and its FD closed). *)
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
        Scratch.close_writer d.writer;
        Int_tbl.reset d.spilled_dicts;
        d.bytes <- d.written * 8;
        Scratch.account t.scratch d.bytes;
        if d.count > 0 then d.words <- Some (map_run d.path d.written);
        d.chunks_arr <- Array.of_list (List.rev d.chunks);
        d.chunks <- [];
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
          (if i + 1 < n then Table.chunk_start table (i + 1)
           else Table.length table)
          - Table.chunk_start table i)
  | None ->
      let disk =
        match t.disk with
        | None -> [||]
        | Some d -> Array.map (fun (m : chunk_meta) -> m.rows) d.chunks_arr
      in
      let mem = Array.map columns_length t.mem_arr in
      Array.append disk mem

let disk_chunks t = match t.disk with None -> 0 | Some d -> d.count

let chunk_count t =
  match t.source with
  | Some (table, _) -> Table.chunk_count table
  | None ->
      close t;
      disk_chunks t + Array.length t.mem_arr

let no_dict = Dict.create ()

let load_dict d = function
  | Dict_none -> no_dict
  | Dict_mem dict -> dict
  | Dict_spilled { data_off; data_bytes; ends_off; n } ->
      let words = Option.get d.words in
      let ends = Engine_buffer.create Engine_buffer.int64 n in
      if n > 0 then Engine_buffer.unsafe_blit_i64 words ends_off ends 0 n;
      let data =
        Bigarray.Array1.create Bigarray.char Bigarray.c_layout data_bytes
      in
      if data_bytes > 0 then begin
        let chunk = min data_bytes 65_536 in
        let tmp = Bytes.create chunk in
        let pos = ref 0 in
        let base_byte = data_off lsl 3 in
        while !pos < data_bytes do
          let len = min chunk (data_bytes - !pos) in
          Engine_buffer.unsafe_blit_to_bytes words (base_byte + !pos) tmp 0 len;
          if len = chunk then
            Engine_kernels.Active.blit_string_to_chars
              (Bytes.unsafe_to_string tmp)
              data ~dpos:!pos
          else
            for k = 0 to len - 1 do
              Bigarray.Array1.unsafe_set data (!pos + k)
                (Bytes.unsafe_get tmp k)
            done;
          pos := !pos + len
        done
      end;
      Dict.of_buffers ~data ~ends

let decode_col t d (meta : chunk_meta) j =
  let (Type.Any ty) = Array.unsafe_get t.types j in
  let dict = load_dict d (Array.unsafe_get meta.dicts j) in
  let zone = if Array.unsafe_get meta.is_i32 j then i32_zone else None in
  let words = Option.get d.words in
  Column.Any
    (Page.decode ?zone ty ~dict words
       ~pos:(Array.unsafe_get meta.offsets j)
       ~len:(Array.unsafe_get meta.word_lens j)
       ~rows:meta.rows)

let read_disk t d i =
  let meta = d.chunks_arr.(i) in
  Array.init (Array.length t.types) (fun j -> decode_col t d meta j)

let read t i =
  match t.source with
  | Some (table, columns) -> Table.read_chunk ~columns table i
  | None ->
      close t;
      let disk = disk_chunks t in
      if i < disk then read_disk t (Option.get t.disk) i
      else t.mem_arr.(i - disk)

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
      Table.read_chunk
        ~columns:(Array.to_list (Array.map (fun p -> columns.(p)) positions))
        table i
  | None ->
      close t;
      let disk = disk_chunks t in
      if i < disk then begin
        let d = Option.get t.disk in
        let meta = d.chunks_arr.(i) in
        Array.map (fun j -> decode_col t d meta j) positions
      end
      else
        let cols = t.mem_arr.(i - disk) in
        Array.map (fun j -> cols.(j)) positions

let advise_before t chunk last_byte =
  if chunk > 0 then
    match t.disk with
    | Some d when d.bytes >= 8 lsl 20 && chunk <= d.count -> (
        match d.words with
        | Some w ->
            let meta = Array.unsafe_get d.chunks_arr (chunk - 1) in
            let k = Array.length meta.offsets in
            if k > 0 then begin
              let end_byte =
                (Array.unsafe_get meta.offsets (k - 1)
                + Array.unsafe_get meta.word_lens (k - 1))
                lsl 3
              in
              if end_byte - !last_byte >= 8 lsl 20 then begin
                let len = end_byte - !last_byte in
                Engine_buffer.madvise_dontneed w !last_byte len;
                Engine_buffer.fadvise_dontneed_path d.path !last_byte len;
                last_byte := end_byte
              end
            end
        | None -> ())
    | _ -> ()

let iter_impl ~parallel t f =
  let n = chunk_count t in
  match t.source with
  | Some _ ->
      for i = 0 to n - 1 do
        f (read t i)
      done
  | None ->
      let n_disk = disk_chunks t in
      let window =
        if parallel && Engine_pool.Pool.parallel () && n_disk > 1 then
          let target = min 16 (max 2 (Engine_pool.Pool.domains () / 2)) in
          match Settings.memory () with
          | Some m when m < 32 * disk_chunk_bytes -> 1
          | Some m -> min target (max 2 (m / (16 * disk_chunk_bytes)))
          | None -> target
        else 1
      in
      let advise_done =
        match t.disk with
        | Some d when d.bytes >= 8 lsl 20 -> (
            match d.words with
            | Some w ->
                let last_byte = ref 0 in
                let step = 8 lsl 20 in
                fun i ->
                  let meta = Array.unsafe_get d.chunks_arr i in
                  let k = Array.length meta.offsets in
                  if k > 0 then begin
                    let end_byte =
                      (Array.unsafe_get meta.offsets (k - 1)
                      + Array.unsafe_get meta.word_lens (k - 1))
                      lsl 3
                    in
                    if end_byte - !last_byte >= step then begin
                      let len = end_byte - !last_byte in
                      Engine_buffer.madvise_dontneed w !last_byte len;
                      Engine_buffer.fadvise_dontneed_path d.path !last_byte len;
                      last_byte := end_byte
                    end
                  end
            | None -> fun _ -> ())
        | _ -> fun _ -> ()
      in
      if window > 1 then begin
        let d = Option.get t.disk in
        Engine_pool.Pool.map_ordered ~n:n_disk ~window
          (fun i -> read_disk t d i)
          (fun i cols ->
            f cols;
            advise_done i);
        for i = 0 to Array.length t.mem_arr - 1 do
          f (Array.unsafe_get t.mem_arr i)
        done
      end
      else
        for i = 0 to n - 1 do
          f (read t i);
          if i < n_disk then advise_done i
        done

let iter t f = iter_impl ~parallel:true t f
let iter_seq t f = iter_impl ~parallel:false t f

(* All the rows as one chunk. *)
let to_columns t =
  let n = chunk_count t in
  if n = 1 then read t 0
  else
    let builders =
      Array.map
        (fun (Type.Any ty) ->
          Column.Builder.Any (Column.Builder.create ~capacity:t.rows ty))
        t.types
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
                  (Column.Builder.create ~capacity:t.rows ?dict:(Column.dict c)
                     (Column.ty c)))
            cols
        end;
        Array.iteri
          (fun j (Column.Builder.Any b) ->
            Column.Builder.append b
              (Column.cast (Column.Builder.ty b) cols.(j))
              ~pos:0 ~len:(columns_length cols))
          builders);
    Array.map
      (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b))
      builders

let first_keys t ~keys =
  if List.is_empty keys || not (List.equal Int.equal t.first_keys keys) then
    None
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
  Int_tbl.reset t.mem_dict_ids;
  t.mem <- [];
  t.mem_arr <- [||];
  t.mem_firsts <- [];
  t.mem_firsts_arr <- [||];
  t.closed <- true;
  match t.disk with
  | None -> ()
  | Some d ->
      Scratch.close_writer d.writer;
      (match d.words with
      | Some w -> ignore (Engine_buffer.try_destroy w : bool)
      | None -> ());
      d.words <- None;
      (try Sys.remove d.path with Sys_error _ -> ());
      Scratch.account t.scratch (-d.bytes);
      t.disk <- None
