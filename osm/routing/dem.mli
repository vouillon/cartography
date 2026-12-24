(** Heights of the ground, from DEMPACK2 terrain packs (web/README.md, "Relief
    and contours"), smoothed for the travel times ({!Slope}).

    The heights are those of zoom 12 (a point every 25 m at 49 degrees of
    latitude, 34 at 28), or of the finest zoom below it where a pack has no tile
    at 12, averaged with a Gaussian of {!sigma_m}: a function of the place only.
    The tiles are decoded by the filter [dem --decode-stream] of dem-rs, a
    subprocess; the last used ones are kept, in bounded memory. The results
    depend neither on the order of the calls nor on the domains. *)

type t

val sigma_m : float
(** Standard deviation of the average, in metres on the ground. *)

val open_packs : ?tool:string -> string list -> t
(** The packs, in order of preference (split packs: their first part). [tool]:
    the [dem] binary (default: [$OSM_NG_DEM], else dem-rs/target/release/dem,
    else [dem] in the path).
    @raise Failure if a file is no such pack. *)

val of_tiles : (z:int -> x:int -> y:int -> (int -> int -> float) option) -> t
(** For tests: the tiles as functions of the column and row of a sample, -2 to
    257. *)

val close : t -> unit

val reader : t -> lon:int -> lat:int -> float
(** [reader t] is the height at a place (in 1e-7 degree), in metres; nan where
    the packs have none. Each reader is to be used by one domain at a time. *)

val decoded : t -> int
(** The number of tiles decoded so far. *)
