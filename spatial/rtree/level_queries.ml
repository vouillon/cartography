open Engine

let int_col n = col ~ty:Type.int n

let aggregates ~keep x0 y0 x1 y1 =
  let null = E.null Type.int in
  let k e = E.if_ keep ~then_:e ~else_:null in
  Exprs.
    [
      Agg.min (k x0) |> as_ "min_x";
      Agg.min (k y0) |> as_ "min_y";
      Agg.max (k x1) |> as_ "max_x";
      Agg.max (k y1) |> as_ "max_y";
    ]

let leaf_level table ~order ~leaf_rows ~box ~threshold =
  let x0, y0, x1, y1 =
    match (box : Rtree.box_columns) with
    | Box { min_x; min_y; max_x; max_y } ->
        (int_col min_x, int_col min_y, int_col max_x, int_col max_y)
    | Point { x; y } -> (int_col x, int_col y, int_col x, int_col y)
  in
  let keep =
    E.(
      x0 <= x1 && y0 <= y1
      && x1 - x0 <= int threshold
      && y1 - y0 <= int threshold)
  in
  Q.scan table
  |> Q.window ~within:[] ~order_by:order [ Win.index |> as_ "row" ]
  (* The page number, from 1: a running count, which the planner knows to be
     non-decreasing, so that the group_by below needs no sort. *)
  |> Q.window ~within:[] ~order_by:order
       [
         Win.running_count E.(int_col "row" mod int leaf_rows = int 0)
         |> as_ "node";
       ]
  |> Q.group_by [ int_col "node" ] (aggregates ~keep x0 y0 x1 y1)

let parent_level ~fanout q =
  q
  |> Q.window ~within:[]
       ~order_by:[ int_col "node" ]
       [
         Win.running_count E.((int_col "node" - int 1) mod int fanout = int 0)
         |> as_ "parent";
       ]
  |> Q.group_by
       [ int_col "parent" ]
       (aggregates ~keep:(E.bool true) (int_col "min_x") (int_col "min_y")
          (int_col "max_x") (int_col "max_y"))
  |> Q.select
       [
         int_col "parent" |> as_ "node";
         int_col "min_x";
         int_col "min_y";
         int_col "max_x";
         int_col "max_y";
       ]
