let tier_for_zoom (tiers : Map_manifest.tier array) ~zoom =
  let n = Array.length tiers in
  let rec go k =
    if k = n - 1 || zoom <. tiers.(k).max_zoom then k else go (k + 1)
  in
  if n = 0 then invalid_arg "Chunk_policy.tier_for_zoom: no tier" else go 0

let choose_tier (tiers : Map_manifest.tier array) ~current ~hysteresis ~zoom =
  match current with
  | Some c when c >= 0 && c < Array.length tiers ->
      let t = tiers.(c) in
      let low = if c = 0 then neg_infinity else t.min_zoom -. hysteresis in
      let high = if c = Array.length tiers - 1 then infinity else t.max_zoom in
      if zoom >=. low && zoom <. high then c else tier_for_zoom tiers ~zoom
  | _ -> tier_for_zoom tiers ~zoom

type 'a range = { first : float; last : float; items : 'a list }

let coalesce ?(parts = [||]) ?(max_length = max_int) ~max_gap spans =
  let spans =
    List.stable_sort (fun (a, _, _) (b, _, _) -> Float.compare a b) spans
  in
  let part_of off = fst (Parts.of_offset parts off) in
  let close r = { r with items = List.rev r.items } in
  let rec go acc cur = function
    | [] -> List.rev (match cur with None -> acc | Some r -> close r :: acc)
    | (off, len, item) :: rest -> (
        let last = off +. float len -. 1. in
        match cur with
        | Some r
          when part_of r.first = part_of off
               && off -. r.last -. 1. <=. float max_gap
               && last -. r.first +. 1. <=. float max_length ->
            go acc
              (Some
                 {
                   r with
                   last = Float.max r.last last;
                   items = item :: r.items;
                 })
              rest
        | Some r ->
            go (close r :: acc)
              (Some { first = off; last; items = [ item ] })
              rest
        | None -> go acc (Some { first = off; last; items = [ item ] }) rest)
  in
  go [] None spans

module Lru = struct
  type 'k t = {
    entries : ('k, int * int) Hashtbl.t;
    mutable clock : int;
    mutable total : int;
  }

  let create () = { entries = Poly.Hashtbl.create 64; clock = 0; total = 0 }

  let tick t =
    t.clock <- t.clock + 1;
    t.clock

  let remove t k =
    match Hashtbl.find_opt t.entries k with
    | Some (b, _) ->
        Hashtbl.remove t.entries k;
        t.total <- t.total - b
    | None -> ()

  let add t k ~bytes =
    remove t k;
    Hashtbl.replace t.entries k (bytes, tick t);
    t.total <- t.total + bytes

  let touch t k =
    match Hashtbl.find_opt t.entries k with
    | Some (b, _) -> Hashtbl.replace t.entries k (b, tick t)
    | None -> ()

  let mem t k = Hashtbl.mem t.entries k
  let length t = Hashtbl.length t.entries
  let iter f t = Hashtbl.iter (fun k _ -> f k) t.entries
  let bytes t = t.total

  let victims t ~limit ~keep =
    if t.total <= limit then []
    else
      let candidates =
        Hashtbl.fold
          (fun k (b, stamp) acc -> if keep k then acc else (stamp, k, b) :: acc)
          t.entries []
        |> List.sort (fun (a, _, _) (b, _, _) -> compare a b)
      in
      let rec go excess acc = function
        | (_, k, b) :: rest when excess > 0 -> go (excess - b) (k :: acc) rest
        | _ -> List.rev acc
      in
      go (t.total - limit) [] candidates
end
