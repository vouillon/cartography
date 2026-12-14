(** Web Mercator (EPSG:3857): the projection of the map pack and of the client's
    view.

    Coordinates are metres on the spherical Mercator plane of radius {!radius}:
    [x] grows east, [y] grows north. They are not ground metres: at latitude
    [phi], one ground metre is [1 / cos phi] Mercator metres. *)

val radius : float
(** 6,378,137 m (the WGS84 semi-major axis, as EPSG:3857). *)

val x_of_lon : float -> float
(** Longitude in degrees to [x]. *)

val y_of_lat : float -> float
(** Latitude in degrees to [y] (latitudes beyond +-85.0511 give values beyond
    the square world). *)

val lon_of_x : float -> float
val lat_of_y : float -> float

val units_per_metre : float -> float
(** [units_per_metre lat]: Mercator metres per ground metre at latitude [lat]
    (degrees), [1 / cos lat]. *)

val pixels_per_unit : zoom:float -> float
(** Pixels per Mercator metre at a zoom level, with the usual web-map
    convention: the world is [256 * 2{^zoom}] pixels wide. *)

val zoom_of_pixels_per_unit : float -> float
