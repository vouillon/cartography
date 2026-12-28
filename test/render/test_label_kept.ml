(* Labels kept from a step to the next among the points of interest (December 15,
   2026: a house number kept against a point of interest, then a point of interest kept
   against one of another class), on built maps, as the client places their labels: the
   label chunks the loader asks for at a view (its tier, the label tiers on from their
   zoom, the view grown by 10% on each side), the two chains of Label_place (the second,
   the points of interest and the house numbers, under the first); texts measured
   approximately (0.55 of the font size per byte, plus the halo and a pixel of margin,
   as Text_atlas's images).

     test_label_kept.exe [MAP.map ...]
       The test, on maps with points of interest (others: SKIP), laptop views (1280 by
       800) at zooms 16.5 to 19 around the densest label chunks of the label sets (and
       Luxembourg-Ville on Luxembourg), at every step from the chain's base: no point of
       interest eligible and not placed whose box meets neither a label of the first
       chain nor a point of interest placed (only house numbers in its way: it would fit
       in their stead); none whose box meets no label of the first chain and only points
       of interest kept from the step below, of lower priority and of another class
       (those are tried after it); the first chain as without the second, none of its
       candidates with an icon (so one band: its order is as before December 15); and
       points of interest placed, house numbers placed, some house numbers dropped at a
       step where a point of interest takes their room.

     test_label_kept.exe trace MAP.map LON LAT WIDTH HEIGHT ZOOMS FROM IDS
       For each view zoom of ZOOMS (comma-separated): the rows of the elements IDS
       (comma-separated OSM node ids; w123: a way; =TEXT: the labels of that text) in
       its label chunks, then, for each step from zoom FROM, whether each is eligible,
       kept from the step below, placed, and if not, the labels placed whose boxes meet
       its box (tried before it, or placed after it).

     test_label_kept.exe dump MAP.map WIDTH HEIGHT VIEWS
       VIEWS: LON:LAT:ZOOM,...; for each view and step, digests of the labels placed by
       the first chain, by the first chain with the house numbers (as without points of
       interest) and by the second chain.

     test_label_kept.exe count MAP.map WIDTH HEIGHT VIEWS
       For each step zoom, over the views: the labels eligible and placed, and those not
       placed whose box meets only boxes of labels tried before them and kept from the
       step below of strictly lower priority (points of interest in the second chain,
       against points of interest kept, by the strongest of them: of the same class, of
       the same group, of another group; point labels in the first chain, against point
       labels kept): they would fit if tried before the labels kept.

     test_label_kept.exe summits MAP.map WIDTH HEIGHT VIEWS
       Over the views, by class: the labels lost and gained by placing the high summits
       in the first pass (Summits); NAMES=1 lists them.

     test_label_kept.exe zoomin MAP.map WIDTH HEIGHT VIEWS
       For each view and step: the points of interest placed, and those placed at the
       step below, still eligible and not placed (dropped while zooming in), with a
       label of the first chain in their way or only points of interest.

     test_label_kept.exe time MAP.map WIDTH HEIGHT VIEWS REPEAT
       The CPU time of the two chains up to each view's step (the best of REPEAT).

   LABEL_ORDER=band (or one) makes trace and count read the order of the chains of an
   earlier date (below) to tell which labels were tried before which. *)

open Map_format
module P = Label_place

let read_file f = In_channel.with_open_bin f In_channel.input_all

type map = {
  m : Map_manifest.t;
  data : (string * int) list;
      (** The file of the chunks, or its parts as published (NAME.chunks,
          NAME.001.chunks, ...), and their sizes. *)
  hn_cls : int;
  cache : (int, (P.candidate * (float * float)) array) Hashtbl.t;
}

let load file =
  let m = Map_manifest.read (Container.source_of_string (read_file file)) in
  let dir = Filename.dirname file in
  if m.paging.index <> "" then
    Map_manifest.load_index ~digest:Osm_render.Map_digest.digest m
      (Container.source_of_string
         (read_file (Filename.concat dir m.paging.index)));
  let data =
    let first = Filename.concat dir m.data in
    let size f = In_channel.with_open_bin f In_channel.length |> Int64.to_int in
    let rec parts k =
      let f =
        Printf.sprintf "%s.%03d%s"
          (Filename.remove_extension first)
          k (Filename.extension first)
      in
      if Sys.file_exists f then (f, size f) :: parts (k + 1) else []
    in
    (first, size first) :: parts 1
  in
  let hn_cls = ref (-1) in
  Array.iteri
    (fun i (s : Map_labels.style) ->
      if String.equal s.name "housenumber" then hn_cls := i)
    m.label_classes;
  { m; data; hn_cls = !hn_cls; cache = Hashtbl.create 1024 }

(* The bytes of a chunk, whole in one part. *)
let read_chunk t ~pos ~len =
  let rec go pos = function
    | [] -> failwith "chunk out of the file"
    | (f, size) :: rest ->
        if pos >= size then go (pos - size) rest
        else
          In_channel.with_open_bin f (fun ic ->
              In_channel.seek ic (Int64.of_int pos);
              Option.get (In_channel.really_input_string ic len))
  in
  Container.source_of_string (go pos t.data)

(* WIDTHS_FILE=FILE: the texts' widths and heights as the browser measures them (lines
   [class, width, height, text]: [widths] of dumps of the client, [__map.labelDump()]);
   the others approximated, counted. Without it, every text approximated: the
   placement then differs from the client's (December 17, 2026: the Opéra Garnier, 80
   pixels wide in the browser, 90 here, placed here at zoom 14.75 and held from there,
   never in the browser below 17.5; the widths here 4 to 12% wider at the median, 20 to
   24% at the 90th percentile). *)
(* Texts in the files of this program and the client's dumps: a newline (between the
   lines of a point of interest's name) written as [\\n]. *)
let unescape text =
  let b = Buffer.create (String.length text) in
  let n = String.length text in
  let i = ref 0 in
  while !i < n do
    if !i + 1 < n && Char.equal text.[!i] '\\' && Char.equal text.[!i + 1] 'n'
    then begin
      Buffer.add_char b '\n';
      i := !i + 2
    end
    else begin
      Buffer.add_char b text.[!i];
      incr i
    end
  done;
  Buffer.contents b

(* A name of several lines on one (a line ending with a hyphen joined to the next). *)
let unwrap t =
  let b = Buffer.create (String.length t) in
  String.iteri
    (fun i ch ->
      if Char.equal ch '\n' then
        begin if not (i > 0 && Char.equal t.[i - 1] '-') then
          Buffer.add_char b ' '
        end
      else Buffer.add_char b ch)
    t;
  Buffer.contents b

(* The points of interest's names wrapped otherwise than {!P.wrap}'s defaults
   (POI_WRAP, POI_LINES). *)
let poi_wrap = ref None
let poi_lines = ref None

let width_table =
  match Sys.getenv_opt "WIDTHS_FILE" with
  | None | Some "" -> None
  | Some f ->
      let h = Hashtbl.create 65536 in
      let ic = open_in_bin f in
      (try
         while true do
           match String.split_on_char '\t' (input_line ic) with
           | cls :: w :: hh :: text ->
               Hashtbl.replace h
                 (int_of_string cls, unescape (String.concat "\t" text))
                 (float_of_string w, float_of_string hh)
           | _ -> ()
         done
       with End_of_file -> close_in ic);
      Some h

let width_misses = ref 0
let width_approximated = ref false

let () =
  at_exit (fun () ->
      if Option.is_some width_table then
        Printf.eprintf "WIDTHS_FILE: %d texts not in it, approximated\n"
          !width_misses
      else if
        !width_approximated
        && Array.length Sys.argv > 1
        && not (Filename.check_suffix Sys.argv.(1) ".map")
      then
        prerr_endline
          "texts measured approximately (no WIDTHS_FILE): the placement is not \
           the client's")

let measure (m : Map_manifest.t) (c : P.candidate) =
  if String.equal c.text "" then c
  else
    match
      Option.bind width_table (fun h -> Hashtbl.find_opt h (c.cls, c.text))
    with
    | Some (width, height) -> { c with width; height }
    | None ->
        if Option.is_some width_table then incr width_misses
        else width_approximated := true;
        let st = m.label_classes.(c.cls) in
        let lines = String.split_on_char '\n' c.text in
        let longest =
          List.fold_left (fun a l -> max a (String.length l)) 0 lines
        in
        let w =
          Float.ceil
            ((0.55 *. st.size_px *. float longest) +. (2. *. st.halo_px) +. 2.)
        and h =
          Float.ceil
            (st.size_px
             *. (1.5 +. (float (List.length lines - 1) *. P.line_em))
            +. (2. *. st.halo_px) +. 2.)
        in
        { c with width = w; height = h }

(* The category of points of interest of a label class ([-1]: none), by its name. *)
let poi_cat (m : Map_manifest.t) cls =
  let n = m.label_classes.(cls).Map_labels.name in
  if String.length n > 4 && String.equal (String.sub n 0 4) "poi_" then
    match Osm_render.Poi_style.index (String.sub n 4 (String.length n - 4)) with
    | k -> k
    | exception Not_found -> -1
  else -1

(* POI_SIZE=A,B,C, on a map built before December 17, 2026 (to weigh size terms without
   building the map again): the priority of each point of interest with its size term of
   then, [min 499 (16 log2 area)] (area in square Mercator metres; 0 for a node),
   replaced by [clamp (A log2 (g / B)) 0 C], [g] the area on the ground (the area
   recovered from the term: to 4%). The term since is 1000,1000,6000 (Poi_style). Wrong
   on a later map. *)
let size_remap =
  match Sys.getenv_opt "POI_SIZE" with
  | None | Some "" -> None
  | Some s -> (
      match List.map float_of_string (String.split_on_char ',' s) with
      | [ a; b; c ] -> Some (a, b, c)
      | _ -> failwith ("POI_SIZE: " ^ s))

let remap_priority (m : Map_manifest.t) cls ~lat p =
  match size_remap with
  | None -> p
  | Some (a, b, cap) ->
      let cat = poi_cat m cls in
      if cat < 0 then p
      else
        let module S = Osm_render.Poi_style in
        let group = S.categories.(cat).group in
        let base = S.priority ~cat ~group ~named:false ~ground_m2:0. in
        let rest = p - base in
        let named = rest >= 500 in
        let size = rest - if named then 500 else 0 in
        let area =
          if size > 0 then Float.pow 2. ((float size +. 0.5) /. 16.) else 0.
        in
        let c = Float.cos (lat *. Float.pi /. 180.) in
        let g = area *. c *. c in
        let s =
          if g <= 0. then 0
          else
            max 0
              (min (int_of_float cap) (int_of_float (a *. Float.log2 (g /. b))))
        in
        base + (if named then 500 else 0) + s

(* The candidates of a label chunk (every class), measured, with their zoom ranges. *)
let chunk_cands t i =
  match Hashtbl.find_opt t.cache i with
  | Some a -> a
  | None ->
      let m = t.m in
      let c = m.chunks.(i) in
      let l =
        Map_labels.read_any
          ?icons:(Map_manifest.icons_of_classes m)
          ~inflate:Osm_render.Deflate.inflate_raw
          (read_chunk t ~pos:(int_of_float c.offset) ~len:c.length)
      in
      let a =
        Array.map
          (fun (b : Map_labels.label) ->
            let st = m.label_classes.(b.cls) in
            let line = st.placement = Map_labels.Line && b.point_count >= 2 in
            let n = if line then b.point_count else 1 in
            let icon =
              match Map_manifest.class_icon m b.cls with
              | -1 -> 0.
              | k -> m.extras.icons.(k).icon_px
            in
            let lat =
              if Option.is_none size_remap || b.point_count < 1 then 0.
              else
                Mercator.lat_of_y
                  (l.origin_y
                  +. l.points.{(2 * b.point_first) + 1}
                  +. m.frame.origin_y)
            in
            ( measure m
                {
                  P.priority = remap_priority m b.cls ~lat b.priority;
                  osm_type = b.osm_type;
                  id = b.id;
                  piece = b.piece;
                  cls = b.cls;
                  text =
                    (if icon > 0. then
                       P.wrap ?chars:!poi_wrap ?lines:!poi_lines b.text
                     else b.text);
                  line;
                  width = 0.;
                  height = 0.;
                  padding = st.padding_px;
                  repeat = st.repeat_px;
                  max_angle = st.max_angle;
                  icon;
                  offset = st.offset_px;
                  shield = Option.is_some st.shield;
                  corners = [||];
                  note = "";
                  xs =
                    Array.init n (fun q ->
                        l.origin_x +. l.points.{2 * (b.point_first + q)});
                  ys =
                    Array.init n (fun q ->
                        l.origin_y +. l.points.{(2 * (b.point_first + q)) + 1});
                },
              (b.min_zoom, b.max_zoom) ))
          l.labels
      in
      Hashtbl.replace t.cache i a;
      a

type view = {
  chunks : int list;
  base : float;
  first : P.candidate array * (float * float) array;
  second : P.candidate array * (float * float) array;
  hn : P.candidate array * (float * float) array;
      (** The house numbers of the second pass. *)
}

(* Whether the high summits are placed in the first pass, as by the client. *)
let summits = ref true

(* The loader's label chunks at a view (fresh: no hysteresis), and the candidates of the
   two passes. *)
let view t ~lon ~lat ~zoom ~width ~height =
  let m = t.m in
  let ntiers = Array.length m.tiers in
  let k =
    Chunk_policy.choose_tier m.tiers ~current:None ~hysteresis:0.3 ~zoom
  in
  let label_tiers =
    List.filter
      (fun j ->
        let z = Map_manifest.label_tier_min_zoom m j in
        z <= 0. || zoom >= z)
      (Map_manifest.label_tiers_of m ~tier:k)
  in
  let f = m.frame in
  let cx = Mercator.x_of_lon lon -. f.origin_x
  and cy = Mercator.y_of_lat lat -. f.origin_y in
  let s = Mercator.pixels_per_unit ~zoom in
  let hw = width /. 2. /. s *. 1.2 and hh = height /. 2. /. s *. 1.2 in
  let box =
    {
      Map_chunk.min_x = cx -. hw;
      min_y = cy -. hh;
      max_x = cx +. hw;
      max_y = cy +. hh;
    }
  in
  let chunks =
    List.concat_map
      (fun j -> Map_manifest.search_labels m ~tier:j box)
      label_tiers
  in
  let pick keep =
    let l =
      List.concat_map
        (fun i ->
          let pass =
            if Map_manifest.label_tier_of_chunk m i < ntiers then 0 else 1
          in
          List.filter
            (fun ((c : P.candidate), _) -> keep pass c)
            (Array.to_list (chunk_cands t i)))
        chunks
    in
    let a = Array.of_list l in
    (Array.map fst a, Array.map snd a)
  in
  let base =
    match chunks with
    | i :: _ -> m.tiers.(Map_manifest.tier_of_chunk m i).min_zoom -. 0.5
    | [] -> 0.
  in
  let high (c : P.candidate) =
    !summits
    && Summits.is_high m.label_classes ~cls:c.cls ~priority:c.priority
         ~text:c.text
  in
  let first, first_zooms =
    pick (fun pass c ->
        (pass = 0 && Map_manifest.class_pass m c.cls = 0) || (pass = 1 && high c))
  in
  {
    chunks;
    base;
    first =
      ( Array.map
          (fun (c : P.candidate) ->
            if high c then { c with priority = Summits.priority c.priority }
            else c)
          first,
        first_zooms );
    second =
      pick (fun pass c ->
          pass = 1 && Map_manifest.class_pass m c.cls = 1 && not (high c));
    hn = pick (fun pass c -> pass = 1 && c.cls = t.hn_cls);
  }

let go ch k = Option.get (P.advance ch k ~continue:(fun () -> true))

let overlap (a0, b0, a1, b1) (x0, y0, x1, y1) =
  a0 < x1 && x0 < a1 && b0 < y1 && y0 < b1

(* The boxes a point label would take at [ppu]. *)
let point_boxes ppu (c : P.candidate) =
  let x = c.xs.(0) *. ppu and y = -.c.ys.(0) *. ppu in
  if c.icon > 0. then P.poi_boxes c x y
  else
    let hw = (c.width /. 2.) +. c.padding
    and hh = (c.height /. 2.) +. c.padding in
    [ (x -. hw, y -. hh, x +. hw, y +. hh) ]

(* One of the boxes [bs] meets one of [l]. *)
let meets bs l = List.exists (fun b -> List.exists (overlap b) l) bs

(* The order a chain tries its candidates at a step (Label_place's [step_order]), by
   another way than it (a sort by key): by band (labels with an icon, then the others);
   in the band with an icon, by priority, but a point label kept from the step below
   just before the best label of its class not kept when that one outranks it (else at
   its own place); in the other band
   (and in the first chain), the point labels kept first, then by priority. LABEL_ORDER
   reads the order of an earlier date: [band] (December 15, 2026: in each band, the
   labels kept first), [one] (before: one band, the labels kept first). It changes only
   that reading, not the chains: true answers only in this program built with the
   Label_place of that date. [rank.(i)]: the position of [i] in [P.sorted]; the result:
   the position of each candidate in the order of the step at zoom [z], -1 for those
   not eligible. *)
type rule = One | Band | Class

let rule =
  match Sys.getenv_opt "LABEL_ORDER" with
  | Some "one" -> One
  | Some "band" -> Band
  | None | Some "" | Some "class" -> Class
  | Some s -> failwith ("LABEL_ORDER: " ^ s)

let positions (cs : P.candidate array) zooms rank kept z =
  let n = Array.length cs in
  let eligible i =
    let lo, hi = zooms.(i) in
    lo < z +. P.step && hi > z
  in
  let kept_point i = kept.(i) && not cs.(i).line in
  let band i = if rule = One || cs.(i).icon <= 0. then 1 else 0 in
  (* The best rank of an eligible candidate with an icon not kept, by class. *)
  let best = Hashtbl.create 64 in
  for i = 0 to n - 1 do
    if eligible i && band i = 0 && not (kept_point i) then
      match Hashtbl.find_opt best cs.(i).cls with
      | Some r when r <= rank.(i) -> ()
      | _ -> Hashtbl.replace best cs.(i).cls rank.(i)
  done;
  let key i =
    if band i = 0 && rule = Class then
      if kept_point i then
        match Hashtbl.find_opt best cs.(i).cls with
        | Some r when r < rank.(i) -> (0, r, 0, rank.(i))
        | _ -> (0, rank.(i), 0, rank.(i))
      else (0, rank.(i), 1, rank.(i))
    else (band i, (if kept_point i then 0 else 1), 0, rank.(i))
  in
  let l = List.filter eligible (List.init n Fun.id) in
  let l = List.map (fun i -> (key i, i)) l in
  let l = List.sort (fun (a, _) (b, _) -> compare a b) l in
  let pos = Array.make n (-1) in
  List.iteri (fun p (_, i) -> pos.(i) <- p) l;
  pos

let tried_before pos q i = pos.(q) >= 0 && pos.(q) < pos.(i)

(* The group of a point of interest, from its class. *)
let group m cls =
  match poi_cat m cls with
  | -1 -> 0
  | k -> Osm_render.Poi_style.categories.(k).group

let ranks cs =
  let order = P.sorted cs in
  let r = Array.make (Array.length cs) 0 in
  Array.iteri (fun pos i -> r.(i) <- pos) order;
  r

let kept_of n prev =
  let k = Array.make n false in
  Array.iter (fun (q : P.placed) -> k.(q.cand) <- true) prev;
  k

(* ---- trace ---- *)

let trace t ~lon ~lat ~width ~height ~zooms ~from ~ids =
  let m = t.m in
  let cname c = m.label_classes.(c).Map_labels.name in
  let tracked (c : P.candidate) =
    List.exists
      (function
        | `Id (ty, id) -> ty = c.osm_type && Float.equal id c.id
        | `Text s -> String.equal s (unwrap c.text))
      ids
  in
  List.iter
    (fun zoom ->
      let v = view t ~lon ~lat ~zoom ~width ~height in
      Printf.printf "\n=== view zoom %g: %d label chunks\n" zoom
        (List.length v.chunks);
      List.iter
        (fun i ->
          Array.iter
            (fun ((c : P.candidate), (lo, hi)) ->
              if tracked c then
                Printf.printf
                  "row: chunk %d (label tier %d), %s %.0f, class %s (pass %d), \
                   priority %d, zooms [%g, %g), text %S\n"
                  i
                  (Map_manifest.label_tier_of_chunk m i)
                  (if c.osm_type = 0 then "node" else "way")
                  c.id (cname c.cls)
                  (Map_manifest.class_pass m c.cls)
                  c.priority lo hi c.text)
            (chunk_cands t i))
        v.chunks;
      let c0, z0 = v.first and c1, z1 = v.second in
      Printf.printf "first chain %d candidates, second %d; base %g\n"
        (Array.length c0) (Array.length c1) v.base;
      let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
      let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
      let rank1 = ranks c1 in
      let prev1 = ref [||] in
      for k = 0 to P.level ~base:v.base zoom do
        let z = P.step_zoom ~base:v.base k in
        let p0 = go ch0 k and p1 = go ch1 k in
        let kept = kept_of (Array.length c1) !prev1 in
        let pos1 = positions c1 z1 rank1 kept z in
        if z >= from -. 1e-9 then begin
          Printf.printf
            "-- step %d, zoom %g: first chain %d placed, second %d\n" k z
            (Array.length p0) (Array.length p1);
          let ppu = Mercator.pixels_per_unit ~zoom:z in
          Array.iteri
            (fun i (c : P.candidate) ->
              if tracked c then begin
                let lo, hi = z1.(i) in
                let eligible = lo < z +. P.step && hi > z in
                let placed =
                  Array.exists (fun (q : P.placed) -> q.cand = i) p1
                in
                Printf.printf "   %s %S (%s %.0f, priority %d): %s%s%s\n"
                  (cname c.cls) c.text
                  (if c.osm_type = 0 then "node" else "way")
                  c.id c.priority
                  (if eligible then "eligible" else "not eligible")
                  (if kept.(i) then ", kept from the step below" else "")
                  (if placed then ", PLACED" else ", not placed");
                if eligible && not placed then begin
                  let b = point_boxes ppu c in
                  Array.iter
                    (fun (q : P.placed) ->
                      if meets b q.boxes then
                        let d = c0.(q.cand) in
                        Printf.printf
                          "      refused by (first chain) %s %S (%s %.0f, \
                           priority %d)\n"
                          (cname d.cls) d.text
                          (if d.osm_type = 0 then "node" else "way")
                          d.id d.priority)
                    p0;
                  Array.iter
                    (fun (q : P.placed) ->
                      if meets b q.boxes then
                        let d = c1.(q.cand) in
                        Printf.printf
                          "      %s (second chain) %s %S (%s %.0f, priority \
                           %d%s)\n"
                          (if tried_before pos1 q.cand i then "refused by"
                           else "meets (placed after it)")
                          (cname d.cls) d.text
                          (if d.osm_type = 0 then "node" else "way")
                          d.id d.priority
                          (if kept.(q.cand) then ", kept from the step below"
                           else ""))
                    p1
                end
              end)
            (P.candidates ch1)
        end;
        prev1 := p1
      done)
    zooms

(* ---- replay ---- *)

(* The client's placement ([Label_layer.dump], [__map.labelDump()]) placed again here:
   the same candidates as measured in the browser, the same base; at each step, the
   labels placed by one and not the other. With [WIDTHS=native] the texts measured
   as this program does ([measure]); with the map, the label chunks of a fresh view
   here at [zoom] compared with the client's, and its first and second chains placed
   with the client's widths where a label is in both. *)
let replay ?map ?view_at file =
  let ic = open_in_bin file in
  let base = ref 0. and shown = ref (-1) and key = ref [] in
  let cands = [| ref []; ref [] |] and placed = Hashtbl.create 64 in
  (try
     while true do
       let l = input_line ic in
       match String.split_on_char '\t' l with
       | [ "job"; b; k; ks ] ->
           base := float_of_string b;
           shown := int_of_string k;
           key :=
             List.filter_map int_of_string_opt (String.split_on_char ',' ks)
       | "c" :: n :: pr :: ty :: id :: piece :: cls :: line :: w :: h :: pad
         :: rep :: ang :: icon :: lo :: hi :: fw :: fh :: xs :: ys :: rest ->
           let fl l =
             Array.of_list
               (List.map float_of_string (String.split_on_char ',' l))
           in
           let full = Sys.getenv_opt "WIDTHS" = Some "full" in
           let c : P.candidate =
             {
               priority = int_of_string pr;
               osm_type = int_of_string ty;
               id = float_of_string id;
               piece = int_of_string piece;
               cls = int_of_string cls;
               text = unescape (String.concat "\t" rest);
               line = bool_of_string line;
               width = float_of_string (if full then fw else w);
               height = float_of_string (if full then fh else h);
               padding = float_of_string pad;
               repeat = float_of_string rep;
               max_angle = float_of_string ang;
               icon = float_of_string icon;
               offset = 0.;
               shield = false;
               corners = [||];
               note = "";
               xs = fl xs;
               ys = fl ys;
             }
           in
           let r = cands.(int_of_string n) in
           r := (c, (float_of_string lo, float_of_string hi)) :: !r
       | [ "p"; n; k; l ] ->
           Hashtbl.replace placed
             (int_of_string n, int_of_string k)
             (List.filter_map int_of_string_opt (String.split_on_char ',' l))
       | _ -> ()
     done
   with End_of_file -> close_in ic);
  let arr n = Array.of_list (List.rev !(cands.(n))) in
  let a0 = arr 0 and a1 = arr 1 in
  let native = Sys.getenv_opt "WIDTHS" = Some "native" in
  let t = Option.map load map in
  let remeasure (c : P.candidate) =
    match t with
    | Some t when native -> measure t.m { c with width = 0.; height = 0. }
    | _ -> c
  in
  let c0 = Array.map (fun (c, _) -> remeasure c) a0
  and c1 = Array.map (fun (c, _) -> remeasure c) a1 in
  let z0 = Array.map snd a0 and z1 = Array.map snd a1 in
  Printf.printf
    "client: base %g, step %d, %d label chunks; %d and %d candidates\n" !base
    !shown (List.length !key) (Array.length c0) (Array.length c1);
  let label (c : P.candidate) = Printf.sprintf "%S (%d)" c.text c.priority in
  let compare_steps name ch0 ch1 c0 c1 =
    let differ = ref 0 in
    for k = 0 to !shown do
      List.iter
        (fun (n, ch, cs) ->
          let mine =
            List.sort compare
              (List.map
                 (fun (q : P.placed) -> q.cand)
                 (Array.to_list (go ch k)))
          and theirs =
            List.sort compare
              (Option.value ~default:[] (Hashtbl.find_opt placed (n, k)))
          in
          if mine <> theirs then begin
            incr differ;
            let only a b = List.filter (fun i -> not (List.mem i b)) a in
            let show l =
              String.concat ", "
                (List.filteri
                   (fun j _ -> j < 8)
                   (List.map (fun i -> label cs.(i)) l))
            in
            Printf.printf
              "%s: step %d (zoom %g), chain %d: only the client: %s; only \
               here: %s\n"
              name k
              (P.step_zoom ~base:!base k)
              n
              (show (only theirs mine))
              (show (only mine theirs))
          end)
        [ (0, ch0, c0); (1, ch1, c1) ]
    done;
    Printf.printf "%s: %d steps and chains differ\n" name !differ
  in
  (* The widths measured here against the browser's (with WIDTHS=full: all texts). *)
  (match t with
  | Some t when Sys.getenv_opt "WIDTHS" = Some "full" ->
      let r =
        Array.of_list
          (List.filter_map
             (fun (c : P.candidate) ->
               if c.width > 0. && not (String.equal c.text "") then
                 Some
                   ((measure t.m { c with width = 0.; height = 0. }).width
                  /. c.width)
               else None)
             (Array.to_list c0 @ Array.to_list c1))
      in
      Array.sort Float.compare r;
      let n = Array.length r in
      if n > 0 then
        Printf.printf
          "widths here / the browser's, %d texts: 10%% %.2f, median %.2f, 90%% \
           %.2f\n"
          n
          r.(n / 10)
          r.(n / 2)
          r.(n * 9 / 10)
  | _ -> ());
  let ch0 = P.chain ~one_band:true ~base:!base c0 z0 in
  let ch1 = P.chain ~under:ch0 ~base:!base c1 z1 in
  compare_steps
    (if native then "replay, widths here" else "replay")
    ch0 ch1 c0 c1;
  (* TRACE=TEXT: that point of interest at each step, and the labels over its box. *)
  (match Sys.getenv_opt "TRACE" with
  | Some text ->
      for k = 0 to !shown do
        let z = P.step_zoom ~base:!base k in
        let ppu = Mercator.pixels_per_unit ~zoom:z in
        let p0 = go ch0 k and p1 = go ch1 k in
        Array.iteri
          (fun i (c : P.candidate) ->
            if String.equal c.text text then begin
              let lo, hi = z1.(i) in
              let placed = Array.exists (fun (q : P.placed) -> q.cand = i) p1 in
              Printf.printf "trace step %d (zoom %g): %s %s (width %g)%s\n" k z
                (label c)
                (if lo < z +. P.step && hi > z then "eligible"
                 else "not eligible")
                c.width
                (if placed then ", PLACED" else "");
              if not placed then begin
                let b = point_boxes ppu c in
                let show n cs a =
                  Array.iter
                    (fun (q : P.placed) ->
                      if meets b q.boxes then
                        Printf.printf "      over it: chain %d %s %s\n" n
                          (match t with
                          | Some t -> t.m.label_classes.(cs.(q.cand).P.cls).name
                          | None -> "")
                          (label cs.(q.cand)))
                    a
                in
                show 0 c0 p0;
                show 1 c1 p1
              end
            end)
          c1
      done
  | None -> ());
  match (t, view_at) with
  | Some t, Some (lon, lat, zoom, width, height) ->
      let v = view t ~lon ~lat ~zoom ~width ~height in
      let mine = List.sort compare v.chunks
      and theirs = List.sort compare !key in
      let only a b = List.filter (fun i -> not (List.mem i b)) a in
      Printf.printf
        "label chunks: here %d (base %g), client %d; only here %s; only the \
         client %s\n"
        (List.length mine) v.base (List.length theirs)
        (String.concat "," (List.map string_of_int (only mine theirs)))
        (String.concat "," (List.map string_of_int (only theirs mine)))
  | _ -> ()

(* ---- dump ---- *)

let digest (cs : P.candidate array) (a : P.placed array) =
  let b = Buffer.create 4096 in
  Array.iter
    (fun (q : P.placed) ->
      let c = cs.(q.cand) in
      Printf.bprintf b "%d %.0f %d %d %S %h %h %h %b;" c.osm_type c.id c.piece
        c.cls c.text q.x q.y q.s q.reversed;
      List.iter
        (fun (x0, y0, x1, y1) -> Printf.bprintf b "%h %h %h %h," x0 y0 x1 y1)
        q.boxes)
    a;
  Digest.to_hex (Digest.string (Buffer.contents b))

let dump t ~width ~height views =
  List.iteri
    (fun n (lon, lat, zoom) ->
      let v = view t ~lon ~lat ~zoom ~width ~height in
      let c0, z0 = v.first and c1, z1 = v.second and h, hz = v.hn in
      let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
      let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
      let cb = Array.append c0 h in
      let chb = P.chain ~base:v.base cb (Array.append z0 hz) in
      for k = 0 to P.level ~base:v.base zoom do
        Printf.printf
          "view %d (%g, %g, %g) step %d: first %s %d, with house numbers %s \
           %d, second %s %d\n"
          n lon lat zoom k
          (digest c0 (go ch0 k))
          (Array.length (go ch0 k))
          (digest cb (go chb k))
          (Array.length (go chb k))
          (digest c1 (go ch1 k))
          (Array.length (go ch1 k))
      done)
    views

(* ---- count ---- *)

(* Per step zoom: eligible, placed, blocked only by labels kept of lower priority; the
   points of interest so blocked by the strongest of their blockers: of their class
   (category), of another class of their group, of another group. *)
type tally = {
  mutable eligible : int;
  mutable placed : int;
  mutable blocked : int;
  mutable same_class : int;
  mutable same_group : int;
  mutable other_group : int;
  mutable hn_blocked : int;
      (** Points of interest refused only by house numbers kept. *)
}

let tally0 () =
  {
    eligible = 0;
    placed = 0;
    blocked = 0;
    same_class = 0;
    same_group = 0;
    other_group = 0;
    hn_blocked = 0;
  }

let count t ~width ~height views =
  let first = Hashtbl.create 64 and second = Hashtbl.create 64 in
  let tally tbl z =
    match Hashtbl.find_opt tbl z with
    | Some x -> x
    | None ->
        let x = tally0 () in
        Hashtbl.replace tbl z x;
        x
  in
  List.iter
    (fun (lon, lat, zoom) ->
      let v = view t ~lon ~lat ~zoom ~width ~height in
      let c0, z0 = v.first and c1, z1 = v.second in
      let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
      let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
      let rank0 = ranks c0 and rank1 = ranks c1 in
      let prev0 = ref [||] and prev1 = ref [||] in
      for k = 0 to P.level ~base:v.base zoom do
        let z = P.step_zoom ~base:v.base k in
        let ppu = Mercator.pixels_per_unit ~zoom:z in
        let p0 = go ch0 k and p1 = go ch1 k in
        let kept0 = kept_of (Array.length c0) !prev0
        and kept1 = kept_of (Array.length c1) !prev1 in
        let pos0 = positions c0 z0 rank0 kept0 z
        and pos1 = positions c1 z1 rank1 kept1 z in
        let on0 = kept_of (Array.length c0) p0
        and on1 = kept_of (Array.length c1) p1 in
        (* First chain: point labels. *)
        let t0 = tally first z in
        Array.iteri
          (fun i (c : P.candidate) ->
            let lo, hi = z0.(i) in
            if (not c.line) && lo < z +. P.step && hi > z then begin
              t0.eligible <- t0.eligible + 1;
              if on0.(i) then t0.placed <- t0.placed + 1
              else if c.width > 0. then begin
                let b = point_boxes ppu c in
                let blockers =
                  List.filter
                    (fun (q : P.placed) ->
                      tried_before pos0 q.cand i && meets b q.boxes)
                    (Array.to_list p0)
                in
                if
                  (not (List.is_empty blockers))
                  && List.for_all
                       (fun (q : P.placed) ->
                         kept0.(q.cand) && (not c0.(q.cand).line)
                         && c0.(q.cand).priority < c.priority)
                       blockers
                then t0.blocked <- t0.blocked + 1
              end
            end)
          c0;
        (* Second chain: points of interest. *)
        let t1 = tally second z in
        Array.iteri
          (fun i (c : P.candidate) ->
            let lo, hi = z1.(i) in
            if c.icon > 0. && lo < z +. P.step && hi > z then begin
              t1.eligible <- t1.eligible + 1;
              if on1.(i) then t1.placed <- t1.placed + 1
              else begin
                let b = point_boxes ppu c in
                let under =
                  Array.exists (fun (q : P.placed) -> meets b q.boxes) p0
                in
                let blockers =
                  List.filter
                    (fun (q : P.placed) ->
                      tried_before pos1 q.cand i && meets b q.boxes)
                    (Array.to_list p1)
                in
                if (not under) && not (List.is_empty blockers) then begin
                  let kept_lower (q : P.placed) =
                    kept1.(q.cand) && c1.(q.cand).priority < c.priority
                  in
                  if
                    List.for_all
                      (fun (q : P.placed) ->
                        kept_lower q && c1.(q.cand).icon > 0.)
                      blockers
                  then begin
                    t1.blocked <- t1.blocked + 1;
                    let s =
                      List.fold_left
                        (fun (s : P.candidate) (q : P.placed) ->
                          let d = c1.(q.cand) in
                          if d.priority > s.priority then d else s)
                        c1.((List.hd blockers).cand)
                        blockers
                    in
                    if s.cls = c.cls then t1.same_class <- t1.same_class + 1
                    else if group t.m s.cls = group t.m c.cls then
                      t1.same_group <- t1.same_group + 1
                    else t1.other_group <- t1.other_group + 1
                  end
                  else if
                    List.for_all kept_lower blockers
                    && List.exists
                         (fun (q : P.placed) -> c1.(q.cand).icon <= 0.)
                         blockers
                  then t1.hn_blocked <- t1.hn_blocked + 1
                end
              end
            end)
          c1;
        prev0 := p0;
        prev1 := p1
      done)
    views;
  let print name tbl =
    let zs =
      List.sort Float.compare (Hashtbl.fold (fun z _ l -> z :: l) tbl [])
    in
    let sum = tally0 () in
    let gaps x =
      if x.same_class + x.same_group + x.other_group > 0 then
        Printf.sprintf
          " (strongest blocker of its class %d, of its group %d, of another \
           group %d)"
          x.same_class x.same_group x.other_group
      else ""
    in
    List.iter
      (fun z ->
        let x = Hashtbl.find tbl z in
        if x.eligible > 0 then
          Printf.printf
            "%s zoom %5.2f: %6d eligible, %6d placed, %4d blocked only by kept \
             labels of lower priority%s%s\n"
            name z x.eligible x.placed x.blocked (gaps x)
            (if x.hn_blocked > 0 then
               Printf.sprintf " (and %d by kept house numbers)" x.hn_blocked
             else "");
        sum.eligible <- sum.eligible + x.eligible;
        sum.placed <- sum.placed + x.placed;
        sum.blocked <- sum.blocked + x.blocked;
        sum.same_class <- sum.same_class + x.same_class;
        sum.same_group <- sum.same_group + x.same_group;
        sum.other_group <- sum.other_group + x.other_group;
        sum.hn_blocked <- sum.hn_blocked + x.hn_blocked)
      zs;
    Printf.printf
      "%s in all: %d eligible, %d placed, %d blocked only by kept labels of \
       lower priority%s, %d by kept house numbers\n"
      name sum.eligible sum.placed sum.blocked (gaps sum) sum.hn_blocked
  in
  print "first chain, point labels:" first;
  print "second chain, points of interest:" second

(* ---- zoomin ---- *)

(* For each view and step: the points of interest placed, and those placed at the step
   below, eligible and not placed (dropped while zooming in): a label of the first
   chain in their way, or else only points of interest. *)
let zoomin t ~width ~height views =
  let by_zoom = Hashtbl.create 64 in
  List.iteri
    (fun n (lon, lat, zoom) ->
      let v = view t ~lon ~lat ~zoom ~width ~height in
      let c0, z0 = v.first and c1, z1 = v.second in
      let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
      let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
      let prev = ref [||] in
      for k = 0 to P.level ~base:v.base zoom do
        let z = P.step_zoom ~base:v.base k in
        let ppu = Mercator.pixels_per_unit ~zoom:z in
        let p0 = go ch0 k and p1 = go ch1 k in
        let on = kept_of (Array.length c1) p1
        and before = kept_of (Array.length c1) !prev in
        let placed = ref 0 and by_first = ref 0 and by_poi = ref 0 in
        Array.iteri
          (fun i (c : P.candidate) ->
            if c.icon > 0. then begin
              if on.(i) then incr placed;
              let lo, hi = z1.(i) in
              if before.(i) && (not on.(i)) && lo < z +. P.step && hi > z then
                let b = point_boxes ppu c in
                if Array.exists (fun (q : P.placed) -> meets b q.boxes) p0 then
                  incr by_first
                else incr by_poi
            end)
          c1;
        Printf.printf
          "zoomin view %d %g %g %g step %d zoom %g placed %d dropped %d first \
           %d poi %d\n"
          n lon lat zoom k z !placed (!by_first + !by_poi) !by_first !by_poi;
        let a, b, c, d =
          Option.value ~default:(0, 0, 0, 0) (Hashtbl.find_opt by_zoom z)
        in
        Hashtbl.replace by_zoom z
          (a + !placed, b + !by_first + !by_poi, c + !by_first, d + !by_poi);
        prev := p1
      done)
    views;
  List.iter
    (fun z ->
      let a, b, c, d = Hashtbl.find by_zoom z in
      Printf.printf
        "zoomin zoom %5.2f: placed %d, dropped %d (first chain %d, points of \
         interest %d)\n"
        z a b c d)
    (List.sort Float.compare (Hashtbl.fold (fun z _ l -> z :: l) by_zoom []))

(* ---- vanish ---- *)

(* Points of interest of a group that are placed at a zoom and not at a higher one while
   in view: for each centre, a view (fresh, as [view]) at each zoom of ZOOMS; a point of
   interest counts when its anchor is in the viewport and it is placed at a zoom, and at
   a higher zoom its anchor is in the viewport, it is eligible and not placed. Prints
   each with its zooms (P placed, - eligible in view and not placed, . out of view or
   not eligible) and, at the first zoom where it is missing, what is in its way. *)
let vanish t ~width ~height ~zooms ~grp centres =
  let m = t.m in
  let cname c = m.label_classes.(c).Map_labels.name in
  let f = m.frame in
  let total = ref 0 and gone = ref 0 and gone_first = ref 0 in
  let by_cause = Hashtbl.create 16 in
  (* Per zoom: in view and eligible, placed, not placed with a label of the first chain
     in the way, not placed with only points of interest in the way. *)
  let per_zoom = Array.make (List.length zooms) (0, 0, 0, 0) in
  (* Per zoom: the labels of the first chain placed in view (line labels, point
     labels). *)
  let first_in_view = Array.make (List.length zooms) (0, 0) in
  let line_classes =
    Array.init (List.length zooms) (fun _ -> Hashtbl.create 16)
  in
  List.iter
    (fun (lon, lat) ->
      let cx = Mercator.x_of_lon lon -. f.origin_x
      and cy = Mercator.y_of_lat lat -. f.origin_y in
      (* Per zoom: the state of each point of interest of the group seen, by key. *)
      let seen = Hashtbl.create 256 in
      let nz = List.length zooms in
      List.iteri
        (fun zi zoom ->
          let v = view t ~lon ~lat ~zoom ~width ~height in
          let c0, z0 = v.first and c1, z1 = v.second in
          let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
          let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
          let k = P.level ~base:v.base zoom in
          let z = P.step_zoom ~base:v.base k in
          let p0 = go ch0 k and p1 = go ch1 k in
          let ppu = Mercator.pixels_per_unit ~zoom:z in
          let s = Mercator.pixels_per_unit ~zoom in
          let on = kept_of (Array.length c1) p1 in
          Array.iter
            (fun (q : P.placed) ->
              if
                Float.abs (q.x -. cx) *. s <= width /. 2.
                && Float.abs (q.y -. cy) *. s <= height /. 2.
              then (
                let l, pt = first_in_view.(zi) in
                first_in_view.(zi) <-
                  (if c0.(q.cand).line then (l + 1, pt) else (l, pt + 1));
                if c0.(q.cand).line then begin
                  let h = line_classes.(zi) and n = cname c0.(q.cand).cls in
                  Hashtbl.replace h n
                    (1 + Option.value ~default:0 (Hashtbl.find_opt h n))
                end))
            p0;
          let prev = if k > 0 then go ch1 (k - 1) else [||] in
          let kept = kept_of (Array.length c1) prev in
          Array.iteri
            (fun i (c : P.candidate) ->
              if c.icon > 0. && group m c.cls = grp then begin
                let lo, hi = z1.(i) in
                let inview =
                  Float.abs (c.xs.(0) -. cx) *. s <= width /. 2.
                  && Float.abs (c.ys.(0) -. cy) *. s <= height /. 2.
                in
                if inview && lo < z +. P.step && hi > z then begin
                  let key = (c.osm_type, c.id, c.cls) in
                  let st, why, info =
                    match Hashtbl.find_opt seen key with
                    | Some x -> x
                    | None ->
                        let x =
                          ( Bytes.make nz '.',
                            Array.make nz "",
                            (c.text, c.cls, c.priority) )
                        in
                        Hashtbl.replace seen key x;
                        x
                  in
                  ignore info;
                  let a, b, c', d = per_zoom.(zi) in
                  per_zoom.(zi) <- (a + 1, (b + if on.(i) then 1 else 0), c', d);
                  if on.(i) then Bytes.set st zi 'P'
                  else begin
                    Bytes.set st zi '-';
                    let b = point_boxes ppu c in
                    let l0 =
                      List.filter_map
                        (fun (q : P.placed) ->
                          if meets b q.boxes then
                            let d = c0.(q.cand) in
                            Some
                              (Printf.sprintf "first chain %s %S" (cname d.cls)
                                 d.text)
                          else None)
                        (Array.to_list p0)
                    and l1 =
                      List.filter_map
                        (fun (q : P.placed) ->
                          if meets b q.boxes then
                            let d = c1.(q.cand) in
                            Some
                              (Printf.sprintf "%s %S %d%s" (cname d.cls) d.text
                                 d.priority
                                 (if kept.(q.cand) then " kept" else ""))
                          else None)
                        (Array.to_list p1)
                    in
                    let a, b, c', d = per_zoom.(zi) in
                    per_zoom.(zi) <-
                      (if l0 <> [] then (a, b, c' + 1, d)
                       else if l1 <> [] then (a, b, c', d + 1)
                       else (a, b, c', d));
                    why.(zi) <- String.concat "; " (l0 @ l1)
                  end
                end
              end)
            c1)
        zooms;
      Hashtbl.iter
        (fun _ (st, why, (text, cls, prio)) ->
          let s = Bytes.to_string st in
          incr total;
          match String.index_opt s 'P' with
          | None -> ()
          | Some i0 -> (
              match String.index_from_opt s i0 '-' with
              | None -> ()
              | Some j ->
                  incr gone;
                  let w = why.(j) in
                  let cause =
                    if
                      String.length w >= 11
                      && String.equal (String.sub w 0 11) "first chain"
                    then "first chain"
                    else if String.equal w "" then "none"
                    else "point of interest"
                  in
                  if String.equal cause "first chain" then incr gone_first;
                  Hashtbl.replace by_cause cause
                    (1
                    + Option.value ~default:0 (Hashtbl.find_opt by_cause cause)
                    );
                  Printf.printf "vanish %g,%g %s %S %d %s at %g: %s\n" lon lat
                    (cname cls) text prio s (List.nth zooms j) w))
        seen)
    centres;
  List.iteri
    (fun zi z ->
      let a, b, c, d = per_zoom.(zi) in
      let l, pt = first_in_view.(zi) in
      Printf.printf
        "vanish zoom %g: %d in view and eligible, %d placed, not placed: %d \
         with the first chain in the way, %d with only points of interest; \
         first chain in view: %d line labels, %d point labels\n"
        z a b c d l pt;
      Printf.printf "vanish lines %g:%s\n" z
        (String.concat ""
           (List.map
              (fun (n, k) -> Printf.sprintf " %s %d" n k)
              (List.sort compare
                 (Hashtbl.fold (fun n k l -> (n, k) :: l) line_classes.(zi) [])))))
    zooms;
  Printf.printf
    "vanish in all: %d points of interest of group %d in view and placed or \
     not, %d placed at a zoom and not at a higher one in view (%s)\n"
    !total grp !gone
    (String.concat ", "
       (Hashtbl.fold (fun k n l -> Printf.sprintf "%s %d" k n :: l) by_cause []));
  ignore gone_first

(* ---- summits ---- *)

(* The labels of both passes in view at the view's step, with the high summits placed as
   points of interest (before December 28, 2026) and in the first pass: those lost and
   gained, by class; a point of interest with its icon alone counts as "(icon)". *)
let count_summits t ~width ~height views =
  let tally = Hashtbl.create 64 in
  let add name k =
    let a =
      match Hashtbl.find_opt tally name with
      | Some a -> a
      | None ->
          let a = Array.make 3 0 in
          Hashtbl.add tally name a;
          a
    in
    a.(k) <- a.(k) + 1
  in
  let placed (lon, lat, zoom) with_summits =
    summits := with_summits;
    let v = view t ~lon ~lat ~zoom ~width ~height in
    let c0, z0 = v.first and c1, z1 = v.second in
    let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
    let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
    let k = P.level ~base:v.base zoom in
    let s = Mercator.pixels_per_unit ~zoom in
    let cx = Mercator.x_of_lon lon -. t.m.frame.origin_x
    and cy = Mercator.y_of_lat lat -. t.m.frame.origin_y in
    let h = Hashtbl.create 1024 in
    let take cands =
      Array.iter (fun (p : P.placed) ->
          let c : P.candidate = cands.(p.cand) in
          if
            Float.abs (p.x -. cx) *. s < width /. 2.
            && Float.abs (p.y -. cy) *. s < height /. 2.
          then
            Hashtbl.replace h
              ( c.osm_type,
                c.id,
                c.piece,
                c.cls,
                P.instance p,
                p.icon_only && c.text <> "" )
              c)
    in
    let pl1 = go ch1 k in
    take c0 (go ch0 k);
    take c1 pl1;
    h
  in
  List.iter
    (fun ((lon, lat, zoom) as at) ->
      let before = placed at false in
      let after = placed at true in
      let diff a b k sign =
        Hashtbl.iter
          (fun ((_, _, _, cls, _, icon_only) as key) (c : P.candidate) ->
            let name =
              t.m.label_classes.(cls).name ^ if icon_only then " (icon)" else ""
            in
            if k = 1 then add name 0;
            if not (Hashtbl.mem b key) then begin
              add name k;
              if Option.is_some (Sys.getenv_opt "NAMES") then
                Printf.printf "%g:%g:%g %s %s %S\n" lon lat zoom sign name
                  c.text
            end)
          a
      in
      diff before after 1 "-";
      diff after before 2 "+")
    views;
  Printf.printf "%-26s %7s %6s %6s\n" "class" "before" "lost" "gained";
  Hashtbl.fold (fun n a l -> (n, a) :: l) tally []
  |> List.sort compare
  |> List.iter (fun (n, a) ->
      if a.(1) + a.(2) > 0 then
        Printf.printf "%-26s %7d %6d %6d\n" n a.(0) a.(1) a.(2));
  Printf.printf "in all, before: %d\n"
    (Hashtbl.fold (fun _ a n -> n + a.(0)) tally 0)

(* ---- time ---- *)

(* CPU time of the chains up to the view's step, each view [repeat] times (fresh chains,
   candidates decoded and measured beforehand): the first chain, then the second. *)
let time t ~width ~height ~repeat views =
  let total0 = ref 0. and total1 = ref 0. in
  List.iter
    (fun (lon, lat, zoom) ->
      let v = view t ~lon ~lat ~zoom ~width ~height in
      let c0, z0 = v.first and c1, z1 = v.second in
      let top = P.level ~base:v.base zoom in
      let best0 = ref infinity and best1 = ref infinity and n1 = ref 0 in
      for _ = 1 to repeat do
        let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
        let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
        let t0 = Sys.time () in
        ignore (go ch0 top : P.placed array);
        let t1 = Sys.time () in
        n1 := Array.length (go ch1 top);
        let t2 = Sys.time () in
        best0 := Float.min !best0 (t1 -. t0);
        best1 := Float.min !best1 (t2 -. t1)
      done;
      total0 := !total0 +. !best0;
      total1 := !total1 +. !best1;
      Printf.printf
        "view (%g, %g, %g): %d steps, first chain %.2f ms, second %.2f ms (%d \
         candidates, %d placed)\n"
        lon lat zoom (top + 1) (1000. *. !best0) (1000. *. !best1)
        (Array.length c1) !n1)
    views;
  Printf.printf "in all: first chain %.1f ms, second %.1f ms\n"
    (1000. *. !total0) (1000. *. !total1)

(* ---- The test ---- *)

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let test_map file =
  if not (Sys.file_exists file) then Printf.printf "SKIP %s: absent\n%!" file
  else
    let t = load file in
    let m = t.m in
    let ntiers = Array.length m.tiers in
    let sets =
      List.filter
        (fun j -> j >= ntiers)
        (Map_manifest.label_tiers_of m ~tier:(ntiers - 1))
    in
    if
      List.is_empty sets || t.hn_cls < 0
      || Map_manifest.class_pass m t.hn_cls <> 1
    then Printf.printf "SKIP %s: no house numbers in a second pass\n%!" file
    else begin
      let name = Filename.remove_extension (Filename.basename file) in
      let f = m.frame in
      let lonlat (x, y) =
        ( Mercator.lon_of_x (x +. f.origin_x),
          Mercator.lat_of_y (y +. f.origin_y) )
      in
      (* The centres of the two densest label chunks of each label set. *)
      let dense =
        List.concat_map
          (fun j ->
            let lt = m.label_tiers.(j) in
            List.init lt.label_count (fun q -> lt.label_first + q)
            |> List.map (fun i -> (-m.chunks.(i).features, i))
            |> List.sort (fun (a, i) (b, j) ->
                let c = Int.compare a b in
                if c <> 0 then c else Int.compare i j)
            |> List.filteri (fun r _ -> r < 2)
            |> List.map (fun (_, i) ->
                let b = m.chunks.(i).box in
                lonlat ((b.min_x +. b.max_x) /. 2., (b.min_y +. b.max_y) /. 2.)))
          sets
      in
      let centres =
        (if String.equal name "luxembourg" then [ (6.1300, 49.6110) ] else [])
        @ dense
      in
      let views = ref 0
      and steps = ref 0
      and pois = ref 0
      and hns = ref 0
      and dropped = ref 0
      and in_stead = ref 0
      and first_differ = ref 0
      and first_icons = ref 0
      and cases = ref []
      and other_class = ref 0
      and own_class = ref 0
      and other_cases = ref [] in
      List.iter
        (fun (lon, lat) ->
          List.iter
            (fun zoom ->
              incr views;
              let v = view t ~lon ~lat ~zoom ~width:1280. ~height:800. in
              let c0, z0 = v.first and c1, z1 = v.second in
              Array.iter
                (fun (c : P.candidate) ->
                  if c.icon > 0. && c.priority >= 450_000 then incr first_icons)
                c0;
              let alone = P.chain ~one_band:true ~base:v.base c0 z0 in
              let ch0 = P.chain ~one_band:true ~base:v.base c0 z0 in
              let ch1 = P.chain ~under:ch0 ~base:v.base c1 z1 in
              let prev = ref [||] in
              for k = 0 to P.level ~base:v.base zoom do
                incr steps;
                let z = P.step_zoom ~base:v.base k in
                let ppu = Mercator.pixels_per_unit ~zoom:z in
                let p1 = go ch1 k in
                let p0 = go ch0 k in
                if p0 <> go alone k then incr first_differ;
                let on = kept_of (Array.length c1) p1
                and before = kept_of (Array.length c1) !prev in
                let is_poi i = c1.(i).icon > 0. in
                let poi_boxes =
                  List.concat_map
                    (fun (q : P.placed) ->
                      if is_poi q.cand then q.boxes else [])
                    (Array.to_list p1)
                and first_boxes =
                  List.concat_map
                    (fun (q : P.placed) -> q.boxes)
                    (Array.to_list p0)
                in
                Array.iter
                  (fun (q : P.placed) ->
                    if is_poi q.cand then incr pois else incr hns)
                  p1;
                (* Per class, the best priority of the points of interest eligible
                   and not kept: a kept one of that class is tried just before it. *)
                let best_new = Hashtbl.create 64 in
                Array.iteri
                  (fun i (c : P.candidate) ->
                    let lo, hi = z1.(i) in
                    if is_poi i && lo < z +. P.step && hi > z && not before.(i)
                    then
                      match Hashtbl.find_opt best_new c.cls with
                      | Some p when p >= c.priority -> ()
                      | _ -> Hashtbl.replace best_new c.cls c.priority)
                  c1;
                Array.iteri
                  (fun i (c : P.candidate) ->
                    let lo, hi = z1.(i) in
                    if is_poi i && lo < z +. P.step && hi > z && not on.(i) then begin
                      let b = point_boxes ppu c in
                      if not (meets b first_boxes || meets b poi_boxes) then begin
                        incr in_stead;
                        if List.length !cases < 5 then
                          cases :=
                            Printf.sprintf "%S at zoom %g (view %g, %g, %g)"
                              c.text z lon lat zoom
                            :: !cases
                      end;
                      (* Only points of interest kept from the step below, of lower
                         priority, in its way (whatever the order: those of its class,
                         tried before it, may hold their room; those of another class
                         are tried after it, unless one of their class not kept
                         outranks it: since December 17, 2026, the size term lets the
                         categories' priorities interleave). *)
                      if not (meets b first_boxes) then begin
                        let meet =
                          List.filter
                            (fun (q : P.placed) ->
                              is_poi q.cand && meets b q.boxes)
                            (Array.to_list p1)
                        in
                        let kept_lower (q : P.placed) =
                          before.(q.cand) && c1.(q.cand).priority < c.priority
                        in
                        if
                          (not (List.is_empty meet))
                          && List.for_all kept_lower meet
                        then
                          if
                            List.for_all
                              (fun (q : P.placed) -> c1.(q.cand).cls = c.cls)
                              meet
                          then incr own_class
                          else if
                            List.for_all
                              (fun (q : P.placed) ->
                                let cq = c1.(q.cand).cls in
                                cq <> c.cls
                                &&
                                match Hashtbl.find_opt best_new cq with
                                | Some p -> p <= c.priority
                                | None -> true)
                              meet
                          then begin
                            incr other_class;
                            if List.length !other_cases < 5 then
                              other_cases :=
                                Printf.sprintf "%S at zoom %g (view %g, %g, %g)"
                                  c.text z lon lat zoom
                                :: !other_cases
                          end
                      end
                    end)
                  c1;
                (* House numbers placed at the step below and not at this one, where a
                   point of interest not placed at the step below now is. *)
                Array.iteri
                  (fun i (c : P.candidate) ->
                    if (not (is_poi i)) && before.(i) && not on.(i) then begin
                      let b = point_boxes ppu c in
                      if
                        Array.exists
                          (fun (q : P.placed) ->
                            is_poi q.cand
                            && (not before.(q.cand))
                            && meets b q.boxes)
                          p1
                      then incr dropped
                    end)
                  c1;
                prev := p1
              done)
            [ 16.5; 17.; 17.5; 18.; 19. ])
        centres;
      check
        (Printf.sprintf
           "%s: no point of interest refused with only house numbers in its \
            way (%d views, %d steps: %d points of interest, %d house numbers \
            placed)"
           name !views !steps !pois !hns)
        (!in_stead = 0 && !pois > 0 && !hns > 0)
        (Printf.sprintf "%d refused: %s" !in_stead
           (String.concat ", " (List.rev !cases)));
      check
        (Printf.sprintf
           "%s: no point of interest refused with only points of interest kept \
            from the step below, of lower priority and of another class, in \
            its way (%d with only kept ones of its class)"
           name !own_class)
        (!other_class = 0)
        (Printf.sprintf "%d refused: %s" !other_class
           (String.concat ", " (List.rev !other_cases)));
      check
        (Printf.sprintf
           "%s: house numbers dropped at a step where a point of interest \
            takes their room (%d)"
           name !dropped)
        (!dropped > 0) "";
      check
        (Printf.sprintf
           "%s: the first chain as without the second, none of its candidates \
            with an icon"
           name)
        (!first_differ = 0 && !first_icons = 0)
        (Printf.sprintf "%d steps differ, %d icons" !first_differ !first_icons)
    end

let () =
  (* POI_WRAP=N (0: one line), POI_LINES=N (0: no limit): the points of interest's names
     wrapped otherwise. *)
  poi_wrap := Option.map int_of_string (Sys.getenv_opt "POI_WRAP");
  poi_lines := Option.map int_of_string (Sys.getenv_opt "POI_LINES");
  let a = Sys.argv in
  let views s =
    List.map
      (fun v ->
        match String.split_on_char ':' v with
        | [ lon; lat; z ] ->
            (float_of_string lon, float_of_string lat, float_of_string z)
        | _ -> invalid_arg v)
      (String.split_on_char ',' s)
  in
  match if Array.length a > 1 then a.(1) else "" with
  | "trace" ->
      let t = load a.(2) in
      trace t
        ~lon:(float_of_string a.(3))
        ~lat:(float_of_string a.(4))
        ~width:(float_of_string a.(5))
        ~height:(float_of_string a.(6))
        ~zooms:(List.map float_of_string (String.split_on_char ',' a.(7)))
        ~from:(float_of_string a.(8))
        ~ids:
          (List.map
             (fun s ->
               let rest () = String.sub s 1 (String.length s - 1) in
               if String.length s > 0 && Char.equal s.[0] '=' then
                 `Text (rest ())
               else if String.length s > 0 && Char.equal s.[0] 'w' then
                 `Id (1, float_of_string (rest ()))
               else `Id (0, float_of_string s))
             (String.split_on_char ',' a.(9)))
  | "dump" ->
      let t = load a.(2) in
      dump t
        ~width:(float_of_string a.(3))
        ~height:(float_of_string a.(4))
        (views a.(5))
  | "count" ->
      let t = load a.(2) in
      count t
        ~width:(float_of_string a.(3))
        ~height:(float_of_string a.(4))
        (views a.(5))
  | "summits" ->
      let t = load a.(2) in
      count_summits t
        ~width:(float_of_string a.(3))
        ~height:(float_of_string a.(4))
        (views a.(5))
  | "zoomin" ->
      let t = load a.(2) in
      zoomin t
        ~width:(float_of_string a.(3))
        ~height:(float_of_string a.(4))
        (views a.(5))
  | "vanish" ->
      let t = load a.(2) in
      vanish t
        ~width:(float_of_string a.(3))
        ~height:(float_of_string a.(4))
        ~zooms:(List.map float_of_string (String.split_on_char ',' a.(5)))
        ~grp:(int_of_string a.(6))
        (List.map
           (fun v ->
             match String.split_on_char ':' v with
             | [ lon; lat ] -> (float_of_string lon, float_of_string lat)
             | _ -> invalid_arg v)
           (String.split_on_char ',' a.(7)))
  | "classes" ->
      (* classes MAP: the names of the label classes, one a line. *)
      let t = load a.(2) in
      Array.iter
        (fun (s : Map_labels.style) -> print_endline s.name)
        t.m.label_classes
  | "wraps" -> (
      (* wraps MAP N WIDTHS: the names of points of interest of the table WIDTHS
         wrapped at N characters, those of several lines: [class, text] (escaped). *)
      let t = load a.(2) in
      let n = int_of_string a.(3) in
      let ic = open_in_bin a.(4) in
      try
        while true do
          match String.split_on_char '\t' (input_line ic) with
          | cls :: _ :: _ :: text ->
              let cls = int_of_string cls
              and text = unescape (String.concat "\t" text) in
              if Map_manifest.class_icon t.m cls >= 0 then begin
                let w = P.wrap ~chars:n ?lines:!poi_lines text in
                if P.line_count w > 1 then
                  Printf.printf "%d\t%s\n" cls
                    (String.concat "\\n" (String.split_on_char '\n' w))
              end
          | _ -> ()
        done
      with End_of_file -> close_in ic)
  | "widths" ->
      (* widths DUMP...: the table of WIDTHS_FILE from dumps of the client. *)
      let seen = Hashtbl.create 65536 in
      for i = 2 to Array.length a - 1 do
        let ic = open_in_bin a.(i) in
        try
          while true do
            match String.split_on_char '\t' (input_line ic) with
            | "c" :: _ :: _ :: _ :: _ :: _ :: cls :: rest -> (
                match List.filteri (fun j _ -> j >= 9) rest with
                | fw :: fh :: _ :: _ :: text ->
                    let text = String.concat "\t" text in
                    if
                      (not (String.equal text ""))
                      && float_of_string fw > 0.
                      && not (Hashtbl.mem seen (cls, text))
                    then begin
                      Hashtbl.replace seen (cls, text) ();
                      Printf.printf "%s\t%s\t%s\t%s\n" cls fw fh text
                    end
                | _ -> ())
            | _ -> ()
          done
        with End_of_file -> close_in ic
      done
  | "replay" ->
      (* replay DUMP [MAP [LON LAT ZOOM WIDTH HEIGHT]] *)
      let map = if Array.length a > 3 then Some a.(3) else None in
      let view_at =
        if Array.length a > 8 then
          Some
            ( float_of_string a.(4),
              float_of_string a.(5),
              float_of_string a.(6),
              float_of_string a.(7),
              float_of_string a.(8) )
        else None
      in
      replay ?map ?view_at a.(2)
  | "time" ->
      let t = load a.(2) in
      time t
        ~width:(float_of_string a.(3))
        ~height:(float_of_string a.(4))
        ~repeat:(int_of_string a.(6))
        (views a.(5))
  | _ ->
      List.iter test_map (List.tl (Array.to_list a));
      if !failures > 0 then begin
        Printf.printf "%d failures\n" !failures;
        exit 1
      end
