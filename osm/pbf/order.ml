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
  if Option.is_none t.violation then
    Array.iter
      (fun (seg : Block.segment) ->
        if seg.count > 0 && Option.is_none t.violation then begin
          let ids =
            match seg.kind with
            | Node -> b.nodes.ids
            | Way -> b.ways.ids
            | Relation -> b.relations.ids
          in
          let r_seg = rank seg.kind in
          let first_id = Int64.to_int (Bigarray.Array1.unsafe_get ids seg.first) in
          if
            t.started
            && (let r_cur = rank t.kind in
                r_seg < r_cur || (r_seg = r_cur && first_id <= t.id))
          then
            t.violation <-
              Some
                {
                  block = t.block;
                  kind = seg.kind;
                  id = first_id;
                  previous_kind = t.kind;
                  previous_id = t.id;
                }
          else begin
            let r =
              if seg.count <= 1 then 0
              else
                Engine_kernels.Active.check_sorted_int64 ids ~pos:seg.first
                  ~len:seg.count ~strict:true
            in
            if r <> 0 then begin
              let idx = seg.first + abs r in
              t.violation <-
                Some
                  {
                    block = t.block;
                    kind = seg.kind;
                    id = Int64.to_int (Bigarray.Array1.unsafe_get ids idx);
                    previous_kind = seg.kind;
                    previous_id =
                      Int64.to_int (Bigarray.Array1.unsafe_get ids (idx - 1));
                  }
            end
            else begin
              t.started <- true;
              t.kind <- seg.kind;
              t.id <-
                Int64.to_int
                  (Bigarray.Array1.unsafe_get ids (seg.first + seg.count - 1))
            end
          end
        end)
      b.segments;
  t.block <- t.block + 1

let violation t = t.violation

let to_string (v : violation) =
  Printf.sprintf "block %d: %s %d after %s %d" v.block (Block.kind_name v.kind)
    v.id
    (Block.kind_name v.previous_kind)
    v.previous_id
