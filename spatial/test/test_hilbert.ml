(* Hilbert.key (four levels per table lookup) against Hilbert.key_reference (one level
   at a time, the code before the table): random coordinates at every order, the
   corners and bit patterns of each order, the extreme OSM coordinates; then both timed
   on order 31, the order of [of_lon_lat]. *)

module H = Spatial.Hilbert

let same order x y =
  let a = H.key ~order x y and b = H.key_reference ~order x y in
  a = b
  || QCheck.Test.fail_reportf "order %d, (%d, %d): %d, reference %d" order x y a
       b

let random_test =
  QCheck.Test.make
    ~name:"Hilbert.key = key_reference (random points, every order)"
    ~count:20_000
    QCheck.(triple (int_range 1 31) int int)
    (fun (order, x, y) ->
      let n = 1 lsl order in
      same order (abs x mod n) (abs y mod n))

let patterns order =
  let n = 1 lsl order in
  let values =
    [
      0;
      1;
      n - 1;
      n - 2;
      n / 2;
      (n / 2) - 1;
      0x5555_5555 land (n - 1);
      0x2AAA_AAAA land (n - 1);
    ]
    @ List.concat
        (List.init order (fun k ->
             [ 1 lsl k; (1 lsl k) - 1; n - 1 - (1 lsl k) ]))
  in
  List.sort_uniq compare (List.filter (fun v -> v >= 0 && v < n) values)

let edge_test =
  QCheck.Test.make
    ~name:"Hilbert.key = key_reference (corners and bit patterns)" ~count:1
    QCheck.unit (fun () ->
      List.for_all
        (fun order ->
          let vs = patterns order in
          List.for_all (fun x -> List.for_all (fun y -> same order x y) vs) vs)
        (List.init 31 (fun i -> i + 1)))

let lon_lat_test =
  QCheck.Test.make
    ~name:"Hilbert.of_lon_lat = the reference at the extreme coordinates"
    ~count:1 QCheck.unit (fun () ->
      let lons =
        [
          -1_800_000_000;
          -1_799_999_999;
          -1;
          0;
          1;
          23_000_000;
          1_799_999_999;
          1_800_000_000;
        ]
      and lats =
        [
          -900_000_000;
          -899_999_999;
          -1;
          0;
          1;
          488_000_000;
          899_999_999;
          900_000_000;
        ]
      in
      List.for_all
        (fun lon ->
          List.for_all
            (fun lat ->
              H.of_lon_lat lon lat
              = H.key_reference ~order:31
                  ((lon + 1_800_000_000) / 2)
                  (lat + 900_000_000))
            lats)
        lons
      && H.of_lon_lat (-1_800_000_001) (-900_000_001)
         = H.of_lon_lat (-1_800_000_000) (-900_000_000)
      && H.of_lon_lat 1_800_000_001 900_000_001
         = H.of_lon_lat 1_800_000_000 900_000_000
      && H.of_lon_lat min_int max_int
         = H.of_lon_lat (-1_800_000_000) 900_000_000)

(* Hilbert.of_mercator: the square world [-pi R, pi R]^2 onto [0, 2^31)^2, clamped. *)
let mercator_test =
  QCheck.Test.make
    ~name:
      "Hilbert.of_mercator: the corners, the centre, clamping beyond the square"
    ~count:1 QCheck.unit (fun () ->
      let h = Float.pi *. 6_378_137. and n = 1 lsl 31 in
      let key x y = H.key_reference ~order:31 x y in
      H.of_mercator (-.h) (-.h) = key 0 0
      && H.of_mercator 0. 0. = key (n / 2) (n / 2)
      && H.of_mercator (h *. (1. -. 1e-12)) (h *. (1. -. 1e-12))
         = key (n - 1) (n - 1)
      && H.of_mercator h h = key (n - 1) (n - 1)
      && H.of_mercator (2. *. h) (-3. *. h) = key (n - 1) 0
      && H.of_mercator (-.infinity) infinity = key 0 (n - 1)
      (* One cell is 2 pi R / 2^31 = 1.866 cm: 1 cm east of the centre is still its cell,
         2 cm is the next one. *)
      && H.of_mercator 0.01 0. = key (n / 2) (n / 2)
      && H.of_mercator 0.02 0. = key ((n / 2) + 1) (n / 2))

let timing () =
  let n = 5_000_000 in
  let st = Random.State.make [| 42 |] in
  let xs =
    Array.init n (fun _ -> (Random.State.bits st * 2) + Random.State.int st 2)
  and ys =
    Array.init n (fun _ -> (Random.State.bits st * 2) + Random.State.int st 2)
  in
  let time f =
    let t = Unix.gettimeofday () and acc = ref 0 in
    for i = 0 to n - 1 do
      acc := !acc lxor f ~order:31 xs.(i) ys.(i)
    done;
    (Unix.gettimeofday () -. t, !acc)
  in
  let tr, ar = time H.key_reference and tk, ak = time H.key in
  if ar <> ak then failwith "timing: different keys";
  Printf.printf
    "ok Hilbert.key at order 31: %.0f ns per key, key_reference %.0f ns (%d \
     keys)\n\
     %!"
    (tk /. float n *. 1e9)
    (tr /. float n *. 1e9)
    n

let () =
  timing ();
  QCheck_base_runner.run_tests_main
    [ random_test; edge_test; lon_lat_test; mercator_test ]
