(* Map_view, for a test that only speaks JavaScript: what the map tells is kept as text. *)

open Js_of_ocaml
open Cartography

let position lon lat = { Map_view.lon = Js.to_float lon; lat = Js.to_float lat }

let element = function
  | Map_view.Node -> "node"
  | Way -> "way"
  | Relation -> "relation"

let target = function
  | Map_view.Place { element = e; id; name; _ } ->
      Printf.sprintf "place %s %Ld %s" (element e) id name
  | Alternative rank -> Printf.sprintf "alternative %d" rank
  | Ground { lon; lat } -> Printf.sprintf "ground %.5f %.5f" lon lat

let profile name =
  match Js.to_string name with
  | "walking" -> Map_view.Foot
  | "fast" -> Bicycle Fast
  | "balanced" -> Bicycle Balanced
  | "quiet" -> Bicycle Quiet
  | "driving" -> Car
  | name -> invalid_arg ("profile: " ^ name)

let theme name =
  match Js.to_string name with
  | "general" -> Map_view.General
  | "dark" -> Dark
  | "calm" -> Calm
  | name -> invalid_arg ("theme: " ^ name)

let path { Map_view.path; _ } =
  Array.map
    (fun { Map_view.lon; lat } -> Js.array [| Js.float lon; Js.float lat |])
    path
  |> Js.array

let marker ~on_click =
  let marker = Dom_html.createA Dom_html.document in
  marker##.className := Js.string "marker";
  marker##.href := Js.string "#marker";
  marker##.onclick :=
    Dom_html.handler (fun _ ->
        on_click ();
        Js._true);
  (marker :> Dom_html.element Js.t)

let interface map =
  let events = new%js Js.array_empty in
  let tell kind text = ignore (events##push (Js.string (kind ^ text))) in
  Map_view.on_view map (fun _ -> tell "view" "");
  let touched = ref None in
  Map_view.on_tap map (fun it ->
      (match it with
      | Place place -> touched := Some place
      | Alternative _ | Ground _ -> ());
      tell "" (target it));
  Map_view.on_long_press map (fun _ -> tell "long press" "");
  let shown = ref None in
  let marker = marker ~on_click:(fun () -> tell "marker" "") in
  object%js
    val ready = Js._true
    method events = events##splice 0 events##.length

    method view =
      let { Map_view.zoom; south_west; north_east; _ } = Map_view.view map in
      [| zoom; south_west.lon; south_west.lat; north_east.lon; north_east.lat |]
      |> Array.map Js.float |> Js.array

    method theme name = Map_view.set_theme map (theme name)

    method fly lon lat zoom =
      Map_view.fly_to map ~zoom:(Js.to_float zoom) (position lon lat)

    method go lon lat = Map_view.fly_to map (position lon lat)

    method fit west south east north =
      Map_view.fit map [ position west south; position east north ]

    method zoomBy levels = Map_view.zoom_by map (Js.to_float levels)

    method coverLeft left =
      Map_view.set_insets map
        { top = 0.; right = 0.; bottom = 0.; left = Js.to_float left }

    method mark lon lat =
      Map_view.set_markers map [ (position lon lat, marker) ]

    method unmark = Map_view.set_markers map []

    (* The last place touched. *)
    method hide = Map_view.hide_name map !touched
    method unhide = Map_view.hide_name map None

    method itinerary name west south east north =
      Map_view.itinerary map (profile name) ~origin:(position west south)
        ~destination:(position east north)
      |> Promise.map (function
        | Ok ({ Map_view.route; alternatives } as itinerary) ->
            shown := Some itinerary;
            Js.string
              (Printf.sprintf "%.0f s %.0f m, %d others" route.duration
                 route.length (List.length alternatives))
        | Error Map_view.No_route -> Js.string "no route"
        | Error Data_unavailable -> Js.string "unavailable")

    method show = Map_view.show_itinerary map !shown
    method unshow = Map_view.show_itinerary map None

    method colourRoutes inside =
      let colours inside = { Map_view.inside; edge = 0x202020 } in
      Map_view.set_route_colours map
        { first = colours inside; others = colours 0x808080 }

    method paths =
      match !shown with
      | None -> Js.array [||]
      | Some { Map_view.route; alternatives } ->
          Js.array (Array.of_list (List.map path (route :: alternatives)))
  end

(* ?font=FILE *)
let font () =
  List.assoc_opt "font" Url.Current.arguments
  |> Option.map (fun file -> { Map_view.regular = [ file ]; bold = [] })

let () =
  let set value = Js.Unsafe.set Js.Unsafe.global (Js.string "__map") value in
  Map_view.create ?font:(font ()) ~data:"data/monaco.map" ~assets:"."
    ~theme:General
    ~insets:{ top = 0.; right = 0.; bottom = 0.; left = 0. }
    ~centre:{ lon = 7.4275; lat = 43.7392 }
    ~zoom:15.5
    (Dom_html.getElementById_coerce "map" Dom_html.CoerceTo.div |> Option.get)
  |> Promise.map (fun map -> set (interface map))
  |> Promise.catch (fun error ->
      Console.console##error (Promise.error_to_any error);
      set
        object%js
          val failed = Js.string "no map"
        end;
      Promise.resolve ())
  |> ignore
