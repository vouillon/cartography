(** Search of the map's places by name ([<stem>.places.json], written by
    [osmq render-chunks] or [osmq map-extras]), in the browser: nothing typed is
    sent anywhere. The file is read when the search first opens. Coordinates
    (latitude, longitude) are understood too. *)

type place = {
  name : string;
  kind : string;
  lon : float;
  lat : float;
  zoom : float;
}

val install : map_url:string -> on_open:(place -> unit) -> unit
(** The button and the search box, if the map has the file. *)
