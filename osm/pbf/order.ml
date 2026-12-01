type violation = {
  block : int;
  kind : Block.kind;
  id : int;
  previous_kind : Block.kind;
  previous_id : int;
}

type t = {
  mutable block : int;
  mutable started : bool;
  mutable kind : Block.kind;
  mutable id : int;
  mutable violation : violation option;
}

let create () =
  { block = 0; started = false; kind = Node; id = 0; violation = None }

let rank : Block.kind -> int = function Node -> 0 | Way -> 1 | Relation -> 2

let add t (b : Block.t) =
  if t.violation = None then
    Array.iter
      (fun (seg : Block.segment) ->
        let ids =
          match seg.kind with
          | Node -> b.nodes.ids
          | Way -> b.ways.ids
          | Relation -> b.relations.ids
        in
        let i = ref seg.first and stop = seg.first + seg.count in
        while !i < stop && t.violation = None do
          let id = Int64.to_int ids.{!i} in
          if
            t.started
            && (rank seg.kind < rank t.kind || (seg.kind = t.kind && id <= t.id))
          then
            t.violation <-
              Some
                {
                  block = t.block;
                  kind = seg.kind;
                  id;
                  previous_kind = t.kind;
                  previous_id = t.id;
                };
          t.started <- true;
          t.kind <- seg.kind;
          t.id <- id;
          incr i
        done)
      b.segments;
  t.block <- t.block + 1

let violation t = t.violation

let to_string (v : violation) =
  Printf.sprintf "block %d: %s %d after %s %d" v.block (Block.kind_name v.kind)
    v.id
    (Block.kind_name v.previous_kind)
    v.previous_id
