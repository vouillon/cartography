(* What [name:xx] would cost (M9, second round): over the features that get a label
   (place nodes, named roads, rivers and streams, named water, parks and woods, as
   {!Osm_render.Labels} selects them), the bytes of [name] and of every [name:xx], the
   languages present, and the bytes a client choosing among the texts would need per
   extra language (a [name:xx] stored only where it differs from [name]).

     name_sizes DB

   Counts are per labelled feature (a road of several ways counts every way: an upper
   bound on what joined label chains would store). *)

open Engine
module F = Osm_geometry.Feature_tables
module Rules = Osm_geometry.Rules
module Style = Osm_render.Style
module LS = Osm_render.Label_style

let () =
  match Sys.argv with
  | [| _; path |] ->
      let db = Db.open_ path in
      let t = Osm_render.Build.tables_of_db db in
      let features = ref 0 and name_bytes = ref 0 and all_bytes = ref 0 in
      let langs : (string, int * int * int) Hashtbl.t = Hashtbl.create 64 in
      let take tags =
        match List.assoc_opt "name" tags with
        | None -> ()
        | Some name ->
            incr features;
            name_bytes := !name_bytes + String.length name;
            List.iter
              (fun (k, v) ->
                let l =
                  if String.length k > 5 && String.sub k 0 5 = "name:" then
                    String.sub k 5 (String.length k - 5)
                  else ""
                in
                (* Languages only: [name:etymology:wikidata] and the like are not
                       names (they were a third of the bytes of [name:*]). *)
                if
                  l <> ""
                  && String.length l <= 8
                  && String.for_all
                       (fun c -> (c >= 'a' && c <= 'z') || c = '-')
                       l
                then begin
                  let n, b, d =
                    Option.value (Hashtbl.find_opt langs l) ~default:(0, 0, 0)
                  in
                  all_bytes := !all_bytes + String.length v;
                  Hashtbl.replace langs l
                    ( n + 1,
                      b + String.length v,
                      d + if v <> name then String.length v else 0 )
                end)
              tags
      in
      let scan table keys values select =
        Q.scan table
        |> Q.select [ keys; values ]
        |> Q.iter_rows (fun r ->
            let tags = Rules.zip (Row.get r keys) (Row.get r values) in
            if select tags then take tags)
      in
      scan t.points F.Points.tag_keys F.Points.tag_values (fun tags ->
          LS.place_class tags <> None);
      scan t.lines F.Lines.tag_keys F.Lines.tag_values (fun tags ->
          let c = Style.classify Line tags in
          c >= 0 && LS.line_class c <> None);
      scan t.polygons F.Polygons.tag_keys F.Polygons.tag_values (fun tags ->
          let c = Style.classify Area tags in
          c >= 0 && LS.area_class c <> None);
      Printf.printf
        "labelled features with a name: %d, name bytes %d, name:xx bytes \
         (languages) %d (%.1fx)\n"
        !features !name_bytes !all_bytes
        (float !all_bytes /. float (max 1 !name_bytes));
      let l =
        Hashtbl.fold (fun k v acc -> (k, v) :: acc) langs []
        |> List.sort (fun (_, (a, _, _)) (_, (b, _, _)) -> compare b a)
      in
      Printf.printf "languages: %d\n%-10s %8s %10s %16s\n" (List.length l)
        "lang" "features" "bytes" "bytes differing";
      List.iteri
        (fun i (k, (n, b, d)) ->
          if i < 25 then Printf.printf "%-10s %8d %10d %16d\n" k n b d)
        l
  | _ ->
      prerr_endline "usage: name_sizes DB";
      exit 2
