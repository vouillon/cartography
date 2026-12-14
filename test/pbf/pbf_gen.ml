(* QCheck generators of PBF contents (Pbf_encoder models). *)

module E = Pbf_encoder
module G = QCheck.Gen

let gen_id =
  G.oneof_weighted
    [
      (4, G.int_range 1 1_000_000);
      (2, G.int_range 1 (1 lsl 50));
      (1, G.int_range (-(1 lsl 50)) (-1));
      (1, G.return 0);
    ]

let gen_string ~binary =
  G.oneof_weighted
    [
      ( 4,
        G.oneof_list
          [ "highway"; "name"; "building"; "yes"; ""; "outer"; "inner" ] );
      (1, G.string_size ~gen:G.printable (G.int_range 0 8));
      ((if binary then 1 else 0), G.string_size ~gen:G.char (G.int_range 0 4));
      (1, G.oneof_list [ "Avenue Princesse Grâce"; "日本"; "a=b,c@d%" ]);
    ]

let gen_tags ~binary =
  let gen_string = gen_string ~binary in
  G.oneof_weighted
    [
      (2, G.return []);
      (3, G.list_size (G.int_range 1 5) (G.pair gen_string gen_string));
    ]

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

(* Coordinates: raw values [base + step * m], with [step] such that every
   [offset + granularity * raw] is a multiple of 100, as in real files
   (whatever the granularity and offset). *)
type coord_params = { step : int; lat_base : int; lon_base : int }

let block ?(binary = true) () =
  let gen_string = gen_string ~binary and gen_tags = gen_tags ~binary in
  let open G in
  let* g = oneof_list [ 100; 100; 200; 1000; 10000; 1; 7; 10; 25; 50; 300 ] in
  let step = 100 / gcd g 100 in
  let* lat_base = int_range 0 99 and* lon_base = int_range 0 99 in
  let* k_lat = int_range (-10_000_000) 10_000_000
  and* k_lon = int_range (-10_000_000) 10_000_000 in
  let offset base k =
    let r = ((-(g * base) mod 100) + 100) mod 100 in
    (100 * k) + r
  in
  let p = { step; lat_base; lon_base } in
  let gen_node =
    let* nid = gen_id
    and* mlat = int_range (-100_000) 100_000
    and* mlon = int_range (-100_000) 100_000
    and* ntags = gen_tags in
    return
      {
        E.nid;
        lat = p.lat_base + (p.step * mlat);
        lon = p.lon_base + (p.step * mlon);
        ntags;
      }
  in
  let gen_way =
    let* wid = gen_id
    and* refs = list_size (int_range 0 10) gen_id
    and* wtags = gen_tags in
    return { E.wid; refs; wtags }
  in
  let gen_member =
    let* mtype = int_range 0 2 and* mref = gen_id and* role = gen_string in
    return { E.mtype; mref; role }
  in
  let gen_relation =
    let* rid = gen_id
    and* members = list_size (int_range 0 8) gen_member
    and* rtags = gen_tags in
    return { E.rid; members; rtags }
  in
  let gen_group =
    oneof_weighted
      [
        (3, map (fun l -> E.Dense l) (list_size (int_range 0 30) gen_node));
        (1, map (fun l -> E.Nodes l) (list_size (int_range 0 10) gen_node));
        (2, map (fun l -> E.Ways l) (list_size (int_range 0 20) gen_way));
        ( 1,
          map (fun l -> E.Relations l) (list_size (int_range 0 10) gen_relation)
        );
      ]
  in
  let* groups = list_size (int_range 0 4) gen_group
  and* metadata = bool
  and* compression = oneof_list [ E.Raw; E.Zlib ] in
  return
    {
      E.granularity = g;
      lat_offset = offset lat_base k_lat;
      lon_offset = offset lon_base k_lon;
      groups;
      metadata;
      compression;
    }

(* [block ~binary:false ()] avoids arbitrary bytes in strings (keeping
   text valid UTF-8, for tools such as osmium that print it). *)
