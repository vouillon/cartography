(* Content_cuts: the cuts against a direct statement of the rule, their limits, and what
   they are for: after an edit of one row, only the chunks around it change. *)

module C = Osm_render.Content_cuts

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s%s\n%!" name
      (if detail = "" then "" else ": " ^ detail)
  end

type row = {
  id : int;
  size : int;
  points : int;
  box : float array;  (** min x, min y, max x, max y *)
}

let hash r = C.row_hash ~osm_type:1 ~id:r.id ~piece:0

(* The chunks of rows, each with whether it ends at a jump and its box. *)
let cut ?margin ?max_points ~low ~high rows =
  let out = ref [] and at = ref 0 in
  let t =
    C.create ?margin ?max_points ~low ~high (fun ~rows:n ~jump box ->
        out := (Array.sub rows !at n, jump, Array.copy box) :: !out;
        at := !at + n)
  in
  (* The caller's array of a box is its own again after [add]. *)
  let box = Array.make 4 nan in
  Array.iter
    (fun r ->
      Array.blit r.box 0 box 0 4;
      C.add t ~box ~size:r.size ~points:r.points ~hash:(hash r) ())
    rows;
  C.finish t;
  (List.rev !out, !at)

let union a b =
  [|
    Float.min a.(0) b.(0);
    Float.min a.(1) b.(1);
    Float.max a.(2) b.(2);
    Float.max a.(3) b.(3);
  |]

(* The rule as it is stated, one chunk after the other. *)
let reference ?margin ?(max_points = max_int) ~low ~high rows =
  let n = Array.length rows in
  let rec chunk start =
    if start >= n then []
    else begin
      (* [stop]: the first row that does not fit, a jump, or the end. *)
      let rec extend i bytes points box places =
        if i = n then `End box
        else
          let r = rows.(i) in
          let jump =
            match margin with
            | Some margin ->
                C.jump_coords ~margin box.(0) box.(1) box.(2) box.(3) r.box.(0)
                  r.box.(1) r.box.(2) r.box.(3)
            | None -> false
          in
          if jump then `Jump (i, box)
          else
            let places =
              if bytes >= low then (hash r, i, box) :: places else places
            in
            if bytes + r.size > high || points + r.points > max_points then
              `Full (i, box, places)
            else
              extend (i + 1) (bytes + r.size) (points + r.points)
                (union box r.box) places
      in
      let r = rows.(start) in
      let stop, jump, box =
        match extend (start + 1) r.size r.points r.box [] with
        | `End box -> (n, false, box)
        | `Jump (i, box) -> (i, true, box)
        | `Full (i, box, []) -> (i, false, box)
        | `Full (_, _, places) ->
            let _, i, box =
              List.fold_left
                (fun (h, i, b) (h', i', b') ->
                  if h' < h || (h' = h && i' < i) then (h', i', b')
                  else (h, i, b))
                (List.hd places) places
            in
            (i, false, box)
      in
      (Array.sub rows start (stop - start), jump, box) :: chunk stop
    end
  in
  chunk 0

(* Rows along a line, some large, with gaps from time to time. *)
let random_rows rnd n =
  let x = ref 0. in
  Array.init n (fun id ->
      let size =
        match Random.State.int rnd 200 with
        | 0 -> 2000 + Random.State.int rnd 30000
        | _ -> 20 + Random.State.int rnd 200
      in
      x := !x +. if Random.State.int rnd 300 = 0 then 5000. else 1.;
      { id; size; points = size / 10; box = [| !x; 0.; !x +. 2.; 3. |] })

let test_rule () =
  let rnd = Random.State.make [| 1 |] in
  let differ = ref 0 and jumps = ref 0 and chunks = ref 0 and lost = ref 0 in
  for k = 1 to 200 do
    let rows = random_rows rnd (Random.State.int rnd 2000) in
    let margin = if k land 1 = 0 then Some 100. else None
    and max_points = if k land 2 = 0 then Some 800 else None in
    let low = 1000 * Random.State.int rnd 8 in
    let high = low + Random.State.int rnd 6000 in
    let got, n = cut ?margin ?max_points ~low ~high rows in
    if got <> reference ?margin ?max_points ~low ~high rows then incr differ;
    if n <> Array.length rows then incr lost;
    List.iter
      (fun (_, jump, _) ->
        incr chunks;
        if jump then incr jumps)
      got
  done;
  check
    (Printf.sprintf
       "the rule as stated: 200 random sequences, %d chunks, %d at a jump; \
        every row in one chunk"
       !chunks !jumps)
    (!differ = 0 && !lost = 0 && !jumps > 0)
    (Printf.sprintf "%d sequences differ, %d lose rows" !differ !lost)

let bytes rows = Array.fold_left (fun a r -> a + r.size) 0 rows
let target = 10_000
let low = C.low_of target
let high = C.high_of target

let test_limits () =
  let rnd = Random.State.make [| 2 |] in
  let rows = random_rows rnd 100_000 in
  let max_points = 1100 in
  let chunks, _ = cut ~margin:100. ~max_points ~low ~high rows in
  let over = ref 0 and short = ref 0 and total = ref 0 and usual = ref 0 in
  let rec go = function
    | [] -> ()
    | (c, jump, _) :: rest ->
        let b = bytes c in
        let points = Array.fold_left (fun a r -> a + r.points) 0 c in
        if Array.length c > 1 && (b > high || points > max_points) then
          incr over;
        (match rest with
        | (next, _, _) :: _
          when (not jump) && b < low
               && b + next.(0).size <= high
               && points + next.(0).points <= max_points ->
            incr short
        | _ -> ());
        if b >= low && b <= high then begin
          incr usual;
          total := !total + b
        end;
        go rest
  in
  go chunks;
  check
    (Printf.sprintf
       "limits: %d chunks, none of several rows over %d bytes or %d points, \
        none under %d but before a jump or a row that does not fit"
       (List.length chunks) high max_points low)
    (!over = 0 && !short = 0)
    (Printf.sprintf "%d over, %d short" !over !short);
  let mean = float !total /. float !usual /. float target in
  check
    (Printf.sprintf "the chunks within the window are %.3f of the target" mean)
    (mean > 0.93 && mean < 1.03)
    "";
  let one = cut ~low ~high [| { rows.(0) with size = 10 * high } |] in
  check "a row larger than a chunk is alone"
    (match one with [ (c, false, _) ], 1 -> Array.length c = 1 | _ -> false)
    "";
  check "no row, no chunk" (cut ~low ~high [||] = ([], 0)) ""

(* Chunks filled to the target one after the other, as before. *)
let greedy rows =
  let out = ref [] and cur = ref [] and size = ref 0 in
  Array.iter
    (fun r ->
      if !cur <> [] && !size + r.size > target then begin
        out := Array.of_list (List.rev !cur) :: !out;
        cur := [];
        size := 0
      end;
      cur := r :: !cur;
      size := !size + r.size)
    rows;
  if !cur <> [] then out := Array.of_list (List.rev !cur) :: !out;
  List.rev !out

let test_stability () =
  let rnd = Random.State.make [| 3 |] in
  let n = 50_000 in
  let rows =
    Array.map
      (fun r -> { r with size = 20 + (r.size mod 200) })
      (random_rows rnd n)
  in
  let cdc rows =
    let c, _ = cut ~margin:100. ~low ~high rows in
    List.map (fun (c, _, _) -> c) c
  in
  let held = Hashtbl.create 1000 and held_greedy = Hashtbl.create 1000 in
  let before = cdc rows in
  List.iter (fun c -> Hashtbl.replace held c ()) before;
  List.iter (fun c -> Hashtbl.replace held_greedy c ()) (greedy rows);
  let missing held l =
    List.length (List.filter (fun c -> not (Hashtbl.mem held c)) l)
  in
  let edits = 300 in
  List.iter
    (fun (name, edit) ->
      let total = ref 0 and worst = ref 0 and total_greedy = ref 0 in
      let apart = ref 0 in
      for _ = 1 to edits do
        let at = Random.State.int rnd n in
        let rows' = edit at in
        let after = cdc rows' in
        let d = missing held after in
        total := !total + d;
        worst := max !worst d;
        total_greedy := !total_greedy + missing held_greedy (greedy rows');
        (* The changed chunks follow each other: nothing far from the edit moves. *)
        let k = ref 0 and first = ref (-1) and last = ref (-1) in
        List.iter
          (fun c ->
            if not (Hashtbl.mem held c) then begin
              if !first < 0 then first := !k;
              last := !k
            end;
            incr k)
          after;
        if d > 0 && !last - !first + 1 > d then incr apart
      done;
      let mean t = float !t /. float edits in
      check
        (Printf.sprintf
           "%s (%d times, %d rows, %d chunks): %.2f chunks change on average, \
            at most %d, next to each other (filled to the target: %.0f)"
           name edits n (List.length before) (mean total) !worst
           (mean total_greedy))
        (mean total < 2.5
        && !worst <= 25 && !apart = 0
        && mean total_greedy > 5. *. mean total)
        (Printf.sprintf "%d times apart" !apart))
    [
      ( "one row inserted",
        fun at ->
          let r = rows.(at) in
          Array.concat
            [
              Array.sub rows 0 at;
              [| { r with id = n + at } |];
              Array.sub rows at (n - at);
            ] );
      ( "one row deleted",
        fun at ->
          Array.append (Array.sub rows 0 at)
            (Array.sub rows (at + 1) (n - at - 1)) );
      ( "one row resized",
        fun at ->
          let a = Array.copy rows in
          a.(at) <- { (a.(at)) with size = 20 + Random.State.int rnd 400 };
          a );
    ]

let test_hash () =
  (* A change of these values is a change of every map's chunks: each client then
     fetches everything again. *)
  let h ty id piece = C.row_hash ~osm_type:ty ~id ~piece in
  let got = [ h 0 1 0; h 1 1 0; h 1 123456789 0; h 2 7100000 12 ] in
  Printf.printf "     hashes: %s\n"
    (String.concat "; " (List.map string_of_int got));
  check "row_hash gives the values it always gave"
    (got
    = [
        -38284304492360628;
        593963644191191694;
        4232833227867416914;
        -1405624815420974379;
      ])
    "";
  (* The low, middle and high bits are each spread evenly over close ids. *)
  let n = 64_000 in
  let skew shift =
    let buckets = Array.make 64 0 in
    for id = 1 to n do
      let b = (h 1 id 0 lsr shift) land 63 in
      buckets.(b) <- buckets.(b) + 1
    done;
    Array.fold_left (fun m c -> max m (abs (c - (n / 64)))) 0 buckets
  in
  let worst = List.fold_left (fun m s -> max m (skew s)) 0 [ 0; 28; 57 ] in
  check
    (Printf.sprintf "hashes of close ids spread evenly (1000 +- %d)" worst)
    (worst < 160) ""

let () =
  test_hash ();
  test_rule ();
  test_limits ();
  test_stability ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
