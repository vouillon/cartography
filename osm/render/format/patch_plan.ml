module Set = Patch_set
module Int_tbl = Hashtbl.Make (Int)

type node = {
  step : int;
  item : int;
  patch : Set.patch;
  sources : source list;
  mutable id : int;
  mutable taken : bool;
  mutable mark : int;
  mutable last : int;
  mutable live : bool;
}

and source = Held of int | Made of node

(* Each visit of the nodes has a mark of its own. *)
let marks = ref 0

let new_mark () =
  incr marks;
  !marks

(* ---- Which ---- *)

type t = {
  wanted : int list;
  said : Set.item option Int_tbl.t array;
      (** Per step, of the items of the version it makes: those asked for too.
      *)
  asked : int list array;
  old : unit Int_tbl.t;
}

(* An item of version [v]. *)
let need t v item =
  if v = 0 then Int_tbl.replace t.old item ()
  else
    let s = v - 1 in
    if not (Int_tbl.mem t.said.(s) item) then begin
      Int_tbl.replace t.said.(s) item None;
      t.asked.(s) <- item :: t.asked.(s)
    end

let create ~steps wanted =
  if steps < 1 then invalid_arg "Patch_plan.create";
  let wanted = List.sort_uniq Int.compare wanted in
  let t =
    {
      wanted;
      said = Array.init steps (fun _ -> Int_tbl.create 256);
      asked = Array.make steps [];
      old = Int_tbl.create 256;
    }
  in
  List.iter (need t steps) wanted;
  t

let next t =
  let rec go s =
    if s < 0 then None
    else match t.asked.(s) with [] -> go (s - 1) | items -> Some (s, items)
  in
  go (Array.length t.asked - 1)

let give t s f =
  let items = t.asked.(s) in
  t.asked.(s) <- [];
  List.iter
    (fun item ->
      match f item with
      | None -> ()
      | Some said -> (
          Int_tbl.replace t.said.(s) item (Some said);
          match said with
          | Set.Unchanged i -> need t s i
          | Same_as i -> need t (s + 1) i
          | Patch (p, _) -> List.iter (need t s) p.references))
    items

let old_items t =
  List.sort Int.compare (Int_tbl.fold (fun i () l -> i :: l) t.old [])

(* The bytes of the patches to make a node, one needed twice counted twice. *)
type made = { cost : float; node : node }
type found = Found of made | Lost

let finish t ~held ~whole =
  let steps = Array.length t.said in
  let nodes = Array.init steps (fun _ -> Int_tbl.create 256) in
  let old_held = Int_tbl.create 256 in
  let held i =
    match Int_tbl.find_opt old_held i with
    | Some b -> b
    | None ->
        let b = held i in
        Int_tbl.replace old_held i b;
        b
  in
  let said v item = Option.join (Int_tbl.find_opt t.said.(v - 1) item) in
  (* Where the bytes of an item of version [v] come from, at what cost. *)
  let rec source v item =
    if v = 0 then if held item then Some (Held item, 0.) else None
    else
      match said v item with
      | None -> None
      | Some (Unchanged i) -> source (v - 1) i
      | Some (Same_as i) -> (
          match said v i with Some (Patch _) -> source v i | _ -> None)
      | Some (Patch (p, aside)) -> (
          match made (v - 1) item (p :: aside) with
          | Found m -> Some (Made m.node, m.cost)
          | Lost -> None)
  and made step item patches =
    match Int_tbl.find_opt nodes.(step) item with
    | Some m -> m
    | None ->
        let one (p : Set.patch) =
          let rec all sources cost = function
            | [] ->
                Some
                  {
                    cost;
                    node =
                      {
                        step;
                        item;
                        patch = p;
                        sources = List.rev sources;
                        id = -1;
                        taken = false;
                        mark = 0;
                        last = -1;
                        live = false;
                      };
                  }
            | r :: rest -> (
                match source step r with
                | None -> None
                | Some (s, c) -> all (s :: sources) (cost +. c) rest)
          in
          all [] (float p.length) p.references
        in
        let best =
          List.fold_left
            (fun best p ->
              match (best, one p) with
              | Found a, Some b when a.cost <=. b.cost -> best
              | _, Some b -> Found b
              | _, None -> best)
            Lost patches
        in
        Int_tbl.replace nodes.(step) item best;
        best
  in
  let wanted =
    List.filter_map
      (fun item ->
        match source steps item with
        | Some (Made n, _) -> Some (item, n)
        | Some (Held _, _) | None -> None)
      t.wanted
  in
  (* The bytes of the patches of a node that are not taken yet; [take]s them. *)
  let missing ~take n =
    let mark = new_mark () in
    let rec go total n =
      if n.taken || n.mark = mark then total
      else begin
        n.mark <- mark;
        if take then n.taken <- true;
        List.fold_left
          (fun total s -> match s with Held _ -> total | Made n -> go total n)
          (total +. float n.patch.length)
          n.sources
      end
    in
    go 0. n
  in
  (* An item too dear alone may not be once others have fetched what it shares with them. *)
  let rec choose passes chosen left =
    let now, left =
      List.partition
        (fun (item, n) ->
          let ok = missing ~take:false n <. float (whole item) in
          if ok then ignore (missing ~take:true n : float);
          ok)
        left
    in
    let chosen = now @ chosen in
    if List.is_empty now || List.is_empty left || passes = 1 then chosen
    else choose (passes - 1) chosen left
  in
  List.sort (fun (i, _) (j, _) -> Int.compare i j) (choose 3 [] wanted)

(* ---- In what order ---- *)

type file = { of_step : int; aside : bool; part : int }

type window = {
  requests : (file * node Chunk_policy.range) list;
  nodes : node list;
  items : (int * node) list;
  forget : int list;
}

(* [f] on a node and all that it needs, once each, the sources first. *)
let iter_needed f n =
  let mark = new_mark () in
  let rec go n =
    if n.mark <> mark then begin
      n.mark <- mark;
      List.iter (function Held _ -> () | Made n -> go n) n.sources;
      f n
    end
  in
  go n

let file_of n = { of_step = n.step; aside = n.patch.aside; part = n.patch.part }

let compare_files a b =
  match Int.compare a.of_step b.of_step with
  | 0 -> (
      match Bool.compare a.aside b.aside with
      | 0 -> Int.compare a.part b.part
      | c -> c)
  | c -> c

(* The patches of these nodes, which come in the order in which they are needed. *)
let requests_for ~max_length ~max_gap nodes =
  let rank = Int_tbl.create 256 in
  List.iteri (fun i n -> Int_tbl.replace rank n.id i) nodes;
  let rank n = Int_tbl.find rank n.id in
  let rec by_file = function
    | [] -> []
    | (file, _) :: _ as l ->
        let these, others =
          let rec cut these = function
            | (f, n) :: rest when compare_files f file = 0 ->
                cut (n :: these) rest
            | rest -> (these, rest)
          in
          cut [] l
        in
        List.map
          (fun r -> (file, r))
          (Chunk_policy.coalesce ~max_length ~max_gap
             (List.map
                (fun n -> (float n.patch.offset, n.patch.length, n))
                these))
        @ by_file others
  in
  List.map (fun n -> (file_of n, n)) nodes
  |> List.stable_sort (fun (a, _) (b, _) -> compare_files a b)
  |> by_file
  |> List.map (fun ((_, r) as request) ->
      ( List.fold_left (fun m n -> min m (rank n)) max_int r.Chunk_policy.items,
        request ))
  |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
  |> List.map snd

let windows ?(window = 1 lsl 21) ?(kept = 1 lsl 22) ~max_length ~max_gap items =
  List.iteri (fun i (_, n) -> iter_needed (fun n -> n.last <- i) n) items;
  List.iter (fun (_, n) -> iter_needed (fun n -> n.id <- -1) n) items;
  let ids = ref 0 in
  let length n = n.patch.length in
  let total l = List.fold_left (fun t n -> t + length n) 0 l in
  (* A window: its nodes and items, the last first, its bytes; those of before that are
     still there. *)
  let close ~at (nodes, now, _) before live =
    let nodes = List.rev nodes in
    let gone, live =
      List.partition (fun n -> n.last <= at) (List.rev_append nodes live)
    in
    let gone, live =
      if total live > kept then (live @ gone, []) else (gone, live)
    in
    List.iter (fun n -> n.live <- false) gone;
    ( {
        requests = requests_for ~max_length ~max_gap nodes;
        nodes;
        items = List.rev now;
        forget = List.map (fun n -> n.id) gone;
      }
      :: before,
      live )
  in
  let rec go i ((nodes, now, bytes) as current) before live = function
    | [] ->
        if List.is_empty now then before
        else fst (close ~at:(i - 1) current before live)
    | ((_, n) as item) :: rest as all ->
        let fresh = ref [] in
        iter_needed (fun n -> if not n.live then fresh := n :: !fresh) n;
        let more = total !fresh in
        if (not (List.is_empty now)) && bytes + more > window then
          let before, live = close ~at:(i - 1) current before live in
          go i ([], [], 0) before live all
        else begin
          List.iter (fun n -> n.live <- true) !fresh;
          List.iter
            (fun n ->
              if n.id < 0 then begin
                n.id <- !ids;
                incr ids
              end)
            (List.rev !fresh);
          go (i + 1)
            (List.rev_append (List.rev !fresh) nodes, item :: now, bytes + more)
            before live rest
        end
  in
  List.rev (go 0 ([], [], 0) [] [] items)

let bytes windows =
  List.fold_left
    (fun total w ->
      List.fold_left
        (fun total ((_, r) : _ * _ Chunk_policy.range) ->
          total +. r.last -. r.first +. 1.)
        total w.requests)
    0. windows
