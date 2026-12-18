type int32s = Engine_buffer.int32s

module A = Bigarray.Array1

let max (a : int) (b : int) = if a >= b then a else b

external int_array_to_i32_ba : int array -> int32s -> (int[@untagged])
  = "caml_osmg_int_array_to_i32_ba_byte" "caml_osmg_int_array_to_i32_ba"
[@@noalloc]

let buffer_of_array what a =
  let n = Array.length a in
  let ba = Engine_buffer.create Engine_buffer.int32 n in
  if int_array_to_i32_ba a ba = 0 then
    invalid_arg (what ^ ": value out of int32 range");
  ba

module Coords = struct
  type t = { xs : int32s; ys : int32s }

  let make xs ys =
    if A.dim xs <> A.dim ys then invalid_arg "Coords.make: lengths differ";
    { xs; ys }

  let empty =
    make
      (Engine_buffer.create Engine_buffer.int32 0)
      (Engine_buffer.create Engine_buffer.int32 0)

  let length c = A.dim c.xs
  let x c i = Int32.to_int (A.get c.xs i)
  let y c i = Int32.to_int (A.get c.ys i)
  let sub c ~pos ~len = { xs = A.sub c.xs pos len; ys = A.sub c.ys pos len }

  let of_arrays xs ys =
    if Array.length xs <> Array.length ys then
      invalid_arg "Coords.of_arrays: lengths differ";
    {
      xs = buffer_of_array "Coords.of_arrays" xs;
      ys = buffer_of_array "Coords.of_arrays" ys;
    }

  let of_list l =
    of_arrays (Array.of_list (List.map fst l)) (Array.of_list (List.map snd l))

  let to_list c = List.init (length c) (fun i -> (x c i, y c i))
  let to_arrays c = (Array.init (length c) (x c), Array.init (length c) (y c))
end

module Polygon = struct
  type t = { coords : Coords.t; rings : int array }

  let num_rings p = Array.length p.rings - 1
  let num_vertices p = Coords.length p.coords

  let ring p k =
    let pos = p.rings.(k) in
    Coords.sub p.coords ~pos ~len:(p.rings.(k + 1) - pos)

  let of_rings rings =
    let xs =
      Array.concat (List.map (fun r -> fst (Coords.to_arrays r)) rings)
    in
    let ys =
      Array.concat (List.map (fun r -> snd (Coords.to_arrays r)) rings)
    in
    let offsets = Array.make (List.length rings + 1) 0 in
    List.iteri
      (fun k r -> offsets.(k + 1) <- offsets.(k) + Coords.length r)
      rings;
    { coords = Coords.of_arrays xs ys; rings = offsets }

  let of_lists l = of_rings (List.map Coords.of_list l)
  let to_lists p = List.init (num_rings p) (fun k -> Coords.to_list (ring p k))
end

module Multi_polygon = struct
  type t = { coords : Coords.t; rings : int array; polygons : int array }

  let empty = { coords = Coords.empty; rings = [| 0 |]; polygons = [| 0 |] }
  let num_polygons m = Array.length m.polygons - 1

  let polygon m p =
    let r0 = m.polygons.(p) and r1 = m.polygons.(p + 1) in
    let v0 = m.rings.(r0) and v1 = m.rings.(r1) in
    {
      Polygon.coords = Coords.sub m.coords ~pos:v0 ~len:(v1 - v0);
      rings = Array.init (r1 - r0 + 1) (fun k -> m.rings.(r0 + k) - v0);
    }

  let to_lists m =
    List.init (num_polygons m) (fun p -> Polygon.to_lists (polygon m p))
end

module Multi_line = struct
  type t = { coords : Coords.t; parts : int array }

  let num_parts m = Array.length m.parts - 1

  let part m k =
    let pos = m.parts.(k) in
    Coords.sub m.coords ~pos ~len:(m.parts.(k + 1) - pos)

  let to_lists m = List.init (num_parts m) (fun k -> Coords.to_list (part m k))
end

module Ints = struct
  type t = { mutable data : int array; mutable len : int }

  let create ?(capacity = 16) () =
    { data = Array.make (max capacity 1) 0; len = 0 }

  let length v = v.len

  let get v i =
    if i < 0 || i >= v.len then invalid_arg "Ints.get";
    Array.unsafe_get v.data i

  let set v i x =
    if i < 0 || i >= v.len then invalid_arg "Ints.set";
    Array.unsafe_set v.data i x

  let add v x =
    if v.len = Array.length v.data then begin
      let d = Array.make (2 * v.len) 0 in
      Array.blit v.data 0 d 0 v.len;
      v.data <- d
    end;
    Array.unsafe_set v.data v.len x;
    v.len <- v.len + 1

  let clear v = v.len <- 0

  let truncate v n =
    if n < 0 || n > v.len then invalid_arg "Ints.truncate";
    v.len <- n

  let to_array v = Array.sub v.data 0 v.len

  let to_list v =
    let d = v.data in
    let rec go i acc =
      if i < 0 then acc else go (i - 1) (Array.unsafe_get d i :: acc)
    in
    go (v.len - 1) []

  let to_int32s v =
    let ba = Engine_buffer.create Engine_buffer.int32 v.len in
    for i = 0 to v.len - 1 do
      let x = Array.unsafe_get v.data i in
      if x < -0x8000_0000 || x > 0x7fff_ffff then
        invalid_arg "Ints.to_int32s: value out of int32 range";
      A.unsafe_set ba i (Int32.of_int x)
    done;
    ba

  let unsafe_ensure v extra =
    let need = v.len + extra in
    if need > Array.length v.data then begin
      let cap = max need (2 * max 1 (Array.length v.data)) in
      let d = Array.make cap 0 in
      Array.blit v.data 0 d 0 v.len;
      v.data <- d
    end;
    v.data

  let unsafe_set_len v n = v.len <- n
end

module Builder = struct
  type t = {
    xs : Ints.t;
    ys : Ints.t;
    parts : Ints.t (* end offsets of finished parts *);
    polygons : Ints.t (* end offsets (in parts) of finished polygons *);
  }

  let create () =
    {
      xs = Ints.create ();
      ys = Ints.create ();
      parts = Ints.create ();
      polygons = Ints.create ();
    }

  let clear b =
    Ints.clear b.xs;
    Ints.clear b.ys;
    Ints.clear b.parts;
    Ints.clear b.polygons

  let add b x y =
    Ints.add b.xs x;
    Ints.add b.ys y

  let last_end ints =
    if Ints.length ints = 0 then 0 else Ints.get ints (Ints.length ints - 1)

  let part_length b = Ints.length b.xs - last_end b.parts

  let last_x b =
    if part_length b = 0 then invalid_arg "Builder.last_x";
    Ints.get b.xs (Ints.length b.xs - 1)

  let last_y b =
    if part_length b = 0 then invalid_arg "Builder.last_y";
    Ints.get b.ys (Ints.length b.ys - 1)

  let end_part b = if part_length b > 0 then Ints.add b.parts (Ints.length b.xs)

  let discard_part b =
    let n = last_end b.parts in
    Ints.truncate b.xs n;
    Ints.truncate b.ys n

  let end_polygon b =
    if Ints.length b.parts > last_end b.polygons then
      Ints.add b.polygons (Ints.length b.parts)

  let num_parts b = Ints.length b.parts
  let num_polygons b = Ints.length b.polygons

  let with_zero ints =
    let n = ints.Ints.len in
    let a = Array.make (n + 1) 0 in
    Array.blit ints.Ints.data 0 a 1 n;
    a

  let coords b n =
    let xs = Engine_buffer.create Engine_buffer.int32 n in
    let ys = Engine_buffer.create Engine_buffer.int32 n in
    let bx = b.xs.Ints.data and by = b.ys.Ints.data in
    for i = 0 to n - 1 do
      let x = Array.unsafe_get bx i and y = Array.unsafe_get by i in
      if
        x < -0x8000_0000 || x > 0x7fff_ffff || y < -0x8000_0000
        || y > 0x7fff_ffff
      then invalid_arg "Coords.of_arrays: value out of int32 range";
      A.unsafe_set xs i (Int32.of_int x);
      A.unsafe_set ys i (Int32.of_int y)
    done;
    Coords.make xs ys

  let multi_polygon b =
    let polygons = with_zero b.polygons in
    let nparts = polygons.(Array.length polygons - 1) in
    let rings = Array.sub (with_zero b.parts) 0 (nparts + 1) in
    { Multi_polygon.coords = coords b rings.(nparts); rings; polygons }

  let multi_line b =
    let parts = with_zero b.parts in
    { Multi_line.coords = coords b parts.(Array.length parts - 1); parts }

  let multi_polygon_arrays b =
    let polygons = with_zero b.polygons in
    let nparts = polygons.(Array.length polygons - 1) in
    let rings = Array.sub (with_zero b.parts) 0 (nparts + 1) in
    let n = rings.(nparts) in
    (Array.sub b.xs.Ints.data 0 n, Array.sub b.ys.Ints.data 0 n, rings, polygons)

  let multi_line_arrays b =
    let parts = with_zero b.parts in
    let n = parts.(Array.length parts - 1) in
    (Array.sub b.xs.Ints.data 0 n, Array.sub b.ys.Ints.data 0 n, parts)

  let unsafe_xs b = b.xs
  let unsafe_ys b = b.ys
end
