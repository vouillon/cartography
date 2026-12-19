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

type block_check =
  | Empty
  | Valid of {
      first_kind : Block.kind;
      first_id : int;
      last_kind : Block.kind;
      last_id : int;
    }
  | Invalid of {
      first_kind : Block.kind;
      first_id : int;
      kind : Block.kind;
      id : int;
      previous_kind : Block.kind;
      previous_id : int;
    }

let check_block (b : Block.t) : block_check =
  let n = Array.length b.segments in
  let rec go idx state =
    if idx >= n then state
    else
      let seg = Array.unsafe_get b.segments idx in
      if seg.count <= 0 then go (idx + 1) state
      else
        let ids =
          match seg.kind with
          | Node -> b.nodes.ids
          | Way -> b.ways.ids
          | Relation -> b.relations.ids
        in
        let seg_first_id =
          Int64.to_int (Bigarray.Array1.unsafe_get ids seg.first)
        in
        match state with
        | Invalid _ -> state
        | Valid { first_kind; first_id; last_kind; last_id }
          when rank seg.kind < rank last_kind
               || (rank seg.kind = rank last_kind && seg_first_id <= last_id) ->
            Invalid
              {
                first_kind;
                first_id;
                kind = seg.kind;
                id = seg_first_id;
                previous_kind = last_kind;
                previous_id = last_id;
              }
        | _ ->
            let r =
              if seg.count <= 1 then 0
              else
                Engine_kernels.Active.check_sorted_int64 ids ~pos:seg.first
                  ~len:seg.count ~strict:true
            in
            if r <> 0 then
              let i = seg.first + abs r in
              let fk, fi =
                match state with
                | Empty -> (seg.kind, seg_first_id)
                | Valid { first_kind; first_id; _ } -> (first_kind, first_id)
                | Invalid { first_kind; first_id; _ } -> (first_kind, first_id)
              in
              Invalid
                {
                  first_kind = fk;
                  first_id = fi;
                  kind = seg.kind;
                  id = Int64.to_int (Bigarray.Array1.unsafe_get ids i);
                  previous_kind = seg.kind;
                  previous_id =
                    Int64.to_int (Bigarray.Array1.unsafe_get ids (i - 1));
                }
            else
              let last_id =
                Int64.to_int
                  (Bigarray.Array1.unsafe_get ids (seg.first + seg.count - 1))
              in
              let next_state =
                match state with
                | Empty ->
                    Valid
                      {
                        first_kind = seg.kind;
                        first_id = seg_first_id;
                        last_kind = seg.kind;
                        last_id;
                      }
                | Valid v -> Valid { v with last_kind = seg.kind; last_id }
                | Invalid _ -> state
              in
              go (idx + 1) next_state
  in
  go 0 Empty

let add_checked t (c : block_check) =
  (if Option.is_none t.violation then
     let check_first first_kind first_id =
       t.started
       &&
       let r_first = rank first_kind and r_cur = rank t.kind in
       r_first < r_cur || (r_first = r_cur && first_id <= t.id)
     in
     match c with
     | Empty -> ()
     | Invalid { first_kind; first_id; kind; id; previous_kind; previous_id } ->
         if check_first first_kind first_id then
           t.violation <-
             Some
               {
                 block = t.block;
                 kind = first_kind;
                 id = first_id;
                 previous_kind = t.kind;
                 previous_id = t.id;
               }
         else
           t.violation <-
             Some { block = t.block; kind; id; previous_kind; previous_id }
     | Valid { first_kind; first_id; last_kind; last_id } ->
         if check_first first_kind first_id then
           t.violation <-
             Some
               {
                 block = t.block;
                 kind = first_kind;
                 id = first_id;
                 previous_kind = t.kind;
                 previous_id = t.id;
               }
         else begin
           t.started <- true;
           t.kind <- last_kind;
           t.id <- last_id
         end);
  t.block <- t.block + 1

let add t (b : Block.t) = add_checked t (check_block b)

let violation t = t.violation

let to_string (v : violation) =
  Printf.sprintf "block %d: %s %d after %s %d" v.block (Block.kind_name v.kind)
    v.id
    (Block.kind_name v.previous_kind)
    v.previous_id
