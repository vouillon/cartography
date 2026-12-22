(** Named administrative regions extracted from [geometry/polygons]
    ([boundary=administrative], [admin_level] in [2, 4, 6]) for offline region
    selection and polygon-clipped chunk downloads. *)

open Map_format

type region = {
  id : int;
  name : string;
  level : int;
  min_lon : float;
  min_lat : float;
  max_lon : float;
  max_lat : float;
  rings : (float * float) array list;
      (** Simplified outer rings in [(lon, lat)] degrees. *)
}

val extract : frame:Map_pack.frame -> Build.tables -> region list
(** Scans [tables.polygons] for named administrative regions meaningfully
    contained within [frame] (at least 40% of their bounding box inside [frame],
    avoiding clipped edge slivers of neighbouring regions). *)

val write_json : frame:Map_pack.frame -> Build.tables -> string -> int
(** Extracts regions and writes them as compact JSON to [path], returning the
    number of regions written. *)

val json_escape : string -> string
(** The contents of a JSON string (without its quotes). *)
