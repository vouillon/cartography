module A = Bigarray.Array1

type level = { first_page : int; count : int }

type tier = {
  explicit : bool;
  entries : int;
  levels : level array;
  ids_page : int;
}

type header = {
  leaf_rows : int;
  fanout : int;
  table_rows : int;
  threshold : int;
  ratio : int;
  tiers : tier array;
  spec : string;
  pages : int;
}

type t = { header : header; words : Boxes.words }

exception Invalid of string

let invalid fmt = Printf.ksprintf (fun s -> raise (Invalid s)) fmt
let no_threshold = 0x7fffffff
let version = 1
let magic0 = 0x4e4d534f (* "OSMN" *)
let magic1 = 0x52545247 (* "GRTR" *)
let max_tiers = 8
let max_levels = 18
let tier_words = 40
let spec_word = 512
let ids_per_page = Boxes.page_words
let pw = Boxes.page_words

(* FNV-1a over words, mixed and truncated to 31 bits. *)
let checksum (w : Boxes.words) ~pos ~len =
  let h = ref 0x4bf29ce484222325 in
  for i = pos to pos + len - 1 do
    h :=
      !h lxor (Int32.to_int (A.unsafe_get w i) land 0xffffffff) * 0x100000001b3
  done;
  (* Multiplication only carries differences upwards: fold the high bits down before
     keeping 31 bits. *)
  let h = !h lxor (!h lsr 29) in
  let h = h * 0x1c4ce5e7 in
  h lxor (h lsr 32) land 0x7fffffff

let get (w : Boxes.words) i = Int32.to_int (A.get w i)
let set (w : Boxes.words) i v = A.set w i (Int32.of_int v)

(* ---- Writing ---- *)

type level_boxes = {
  x0 : int array;
  y0 : int array;
  x1 : int array;
  y1 : int array;
}

type tier_data = {
  tier_explicit : bool;
  tier_levels : level_boxes array;
  ids : int array;
}

let write path ~leaf_rows ~fanout ~table_rows ~threshold ~ratio ~spec tiers =
  if Array.length tiers < 1 || Array.length tiers > max_tiers then
    invalid_arg "Index_file.write: tiers";
  if String.length spec > 4 * (pw - spec_word) then
    invalid_arg "Index_file.write: spec";
  (* Page layout. *)
  let next = ref 1 in
  let layout =
    Array.map
      (fun d ->
        let nlev = Array.length d.tier_levels in
        if nlev > max_levels then
          invalid_arg "Index_file.write: too many levels";
        let firsts = Array.make nlev 0 in
        for l = nlev - 1 downto 0 do
          firsts.(l) <- !next;
          next := !next + Boxes.pages_for (Array.length d.tier_levels.(l).x0)
        done;
        let ids_page = !next in
        if d.tier_explicit then
          next :=
            !next + ((Array.length d.ids + ids_per_page - 1) / ids_per_page);
        {
          explicit = d.tier_explicit;
          entries = (if nlev = 0 then 0 else Array.length d.tier_levels.(0).x0);
          levels =
            Array.mapi
              (fun l f ->
                { first_page = f; count = Array.length d.tier_levels.(l).x0 })
              firsts;
          ids_page;
        })
      tiers
  in
  let pages = !next in
  let tmp = path ^ ".tmp" in
  let fd =
    Unix.openfile tmp [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] 0o644
  in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let w =
        Bigarray.array1_of_genarray
          (Unix.map_file fd Bigarray.int32 Bigarray.c_layout true
             [| pages * pw |])
      in
      A.fill w 0l;
      (* Boxes and ids. *)
      Array.iteri
        (fun t d ->
          let tl = layout.(t) in
          Array.iteri
            (fun l (b : level_boxes) ->
              let page = tl.levels.(l).first_page in
              let n = Array.length b.x0 in
              for i = 0 to n - 1 do
                Boxes.set w ~page i b.x0.(i) b.y0.(i) b.x1.(i) b.y1.(i)
              done;
              (* Padding: empty boxes. *)
              for i = n to (Boxes.pages_for n * Boxes.per_page) - 1 do
                Boxes.set w ~page i Boxes.empty_min Boxes.empty_min
                  Boxes.empty_max Boxes.empty_max
              done)
            d.tier_levels;
          if d.tier_explicit then
            Array.iteri (fun i id -> set w ((tl.ids_page * pw) + i) id) d.ids)
        tiers;
      (* Header. *)
      set w 0 magic0;
      set w 1 magic1;
      set w 2 version;
      set w 3 pw;
      set w 4 leaf_rows;
      set w 5 fanout;
      set w 6 (table_rows land 0x7fffffff);
      set w 7 (table_rows lsr 31);
      set w 8 (Array.length tiers);
      set w 9 threshold;
      set w 10 ratio;
      set w 13 pages;
      set w 14 (String.length spec);
      Array.iteri
        (fun t tl ->
          let b = 16 + (t * tier_words) in
          set w b (if tl.explicit then 1 else 0);
          set w (b + 1) tl.entries;
          set w (b + 2) tl.ids_page;
          set w (b + 3) (Array.length tl.levels);
          Array.iteri
            (fun l lv ->
              set w (b + 4 + (2 * l)) lv.first_page;
              set w (b + 5 + (2 * l)) lv.count)
            tl.levels)
        layout;
      String.iteri
        (fun i c ->
          let k = spec_word + (i / 4) in
          let shift = 8 * (i mod 4) in
          set w k (get w k lor (Char.code c lsl shift)))
        spec;
      set w 11 (checksum w ~pos:pw ~len:((pages - 1) * pw));
      set w 12 (checksum w ~pos:0 ~len:pw));
  Unix.rename tmp path;
  pages * Boxes.page_bytes

(* ---- Reading ---- *)

let map path =
  if Sys.big_endian then invalid "%s: index files are little-endian" path;
  let fd =
    try Unix.openfile path [ Unix.O_RDONLY ] 0
    with Unix.Unix_error (e, _, _) ->
      invalid "%s: %s" path (Unix.error_message e)
  in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let size = (Unix.fstat fd).st_size in
      if size = 0 || size mod Boxes.page_bytes <> 0 then
        invalid "%s: size %d is not a whole number of pages (truncated?)" path
          size;
      Bigarray.array1_of_genarray
        (Unix.map_file fd Bigarray.int32 Bigarray.c_layout false [| size / 4 |]))

let verify w path pages =
  let stored = get w 12 in
  (* The header checksum is computed with its own word as 0. *)
  let copy = A.create Bigarray.int32 Bigarray.c_layout pw in
  A.blit (A.sub w 0 pw) copy;
  set copy 12 0;
  if checksum copy ~pos:0 ~len:pw <> stored then
    invalid "%s: header checksum mismatch" path;
  if get w 3 <> pw then invalid "%s: page of %d words" path (get w 3);
  if get w 13 <> pages then
    invalid "%s: %d pages, the header says %d (truncated?)" path pages
      (get w 13);
  if checksum w ~pos:pw ~len:((pages - 1) * pw) <> get w 11 then
    invalid "%s: checksum mismatch (corrupted)" path;
  let leaf_rows = get w 4 and fanout = get w 5 in
  if leaf_rows < 1 then invalid "%s: leaf_rows %d" path leaf_rows;
  if fanout < 2 || fanout > Boxes.per_page || fanout land (fanout - 1) <> 0 then
    invalid "%s: fanout %d" path fanout;
  if get w 6 < 0 || get w 7 < 0 then invalid "%s: table rows" path;
  let table_rows = get w 6 lor (get w 7 lsl 31) in
  let ntiers = get w 8 in
  if ntiers < 1 || ntiers > max_tiers then invalid "%s: %d tiers" path ntiers;
  let threshold = get w 9 and ratio = get w 10 in
  if threshold < 0 || ratio < 2 then invalid "%s: tier bounds" path;
  let spec_len = get w 14 in
  if spec_len < 0 || spec_len > 4 * (pw - spec_word) then
    invalid "%s: spec length" path;
  let spec =
    String.init spec_len (fun i ->
        Char.chr ((get w (spec_word + (i / 4)) lsr (8 * (i mod 4))) land 0xff))
  in
  let tiers =
    Array.init ntiers (fun t ->
        let b = 16 + (t * tier_words) in
        let kind = get w b
        and entries = get w (b + 1)
        and ids_page = get w (b + 2) in
        let nlev = get w (b + 3) in
        if kind <> 0 && kind <> 1 then
          invalid "%s: tier %d: kind %d" path t kind;
        let explicit = kind = 1 in
        if Bool.equal (t = 0) explicit then
          invalid "%s: tier %d: wrong kind" path t;
        if nlev < 0 || nlev > max_levels then
          invalid "%s: tier %d: %d levels" path t nlev;
        let in_file what first n =
          if first < 1 || n < 0 || first + n > pages then
            invalid "%s: tier %d: %s out of the file" path t what
        in
        let levels =
          Array.init nlev (fun l ->
              let first_page = get w (b + 4 + (2 * l))
              and count = get w (b + 5 + (2 * l)) in
              in_file
                (Printf.sprintf "level %d" l)
                first_page (Boxes.pages_for count);
              { first_page; count })
        in
        (* Counts: level 0 has the entries, each level bounds the one below, the top
           one is a single node. *)
        let expected_entries =
          if explicit then entries else (table_rows + leaf_rows - 1) / leaf_rows
        in
        if entries <> expected_entries || entries < 0 then
          invalid "%s: tier %d: %d entries, expected %d" path t entries
            expected_entries;
        if not (Bool.equal (nlev = 0) (entries = 0)) then
          invalid "%s: tier %d: levels" path t;
        Array.iteri
          (fun l lv ->
            let expected =
              if l = 0 then entries
              else (levels.(l - 1).count + fanout - 1) / fanout
            in
            if lv.count <> expected then
              invalid "%s: tier %d: level %d has %d boxes, expected %d" path t l
                lv.count expected;
            if not (Bool.equal (l = nlev - 1) (lv.count <= fanout)) then
              invalid "%s: tier %d: level %d: wrong number of levels" path t l)
          levels;
        if explicit then begin
          in_file "row ids" ids_page
            ((entries + ids_per_page - 1) / ids_per_page);
          let previous = ref (-1) in
          for i = 0 to entries - 1 do
            let id = get w ((ids_page * pw) + i) in
            if id <= !previous || id >= table_rows then
              invalid "%s: tier %d: invalid row id %d" path t id;
            previous := id
          done
        end;
        { explicit; entries; levels; ids_page })
  in
  {
    header =
      { leaf_rows; fanout; table_rows; threshold; ratio; tiers; spec; pages };
    words = w;
  }

let open_ path =
  let w = map path in
  let pages = A.dim w / pw in
  if get w 0 <> magic0 || get w 1 <> magic1 then
    invalid "%s: not an R-tree index" path;
  if get w 2 <> version then
    invalid "%s: format version %d, expected %d" path (get w 2) version;
  verify w path pages

let id f tier i = get f.words ((tier.ids_page * pw) + i)
let bytes f = f.header.pages * Boxes.page_bytes
