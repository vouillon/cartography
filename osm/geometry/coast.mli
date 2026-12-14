(** Sea polygons from the extract's own coastlines: the queries behind
    {!Feature_tables.Sea_assembly} and {!Feature_tables.Sea}.

    {1 The rectangle}

    Water is built inside a rectangle, the region the extract claims to cover:
    the bounding box of the PBF header ({!extract_of_header}), exactly, when the
    caller gives it. It is the only rectangle that matches what the extract
    contains: the bounding box of the data reaches far beyond it (complete ways
    crossing the extract's boundary: for Monaco, 7.21..7.62 x 43.30..43.76
    against the header's 7.41..7.60 x 43.48..43.75), and a box around the bulk
    of the data (the render frame) leaves out the open sea of a maritime
    extract. Inside it, the coastline of an extract is cut where the extract's
    polygon crosses it, usually strictly inside the box: these dangling ends are
    closed by the fallback of {!Spatial_geom.Coastline} (a straight segment to
    the nearest side), which may cover a little land or sea outside the
    extract's polygon. The loader keeps the header in the table [base/header]
    ({!extract_of_db}); the caller passes the rectangle, and without it there is
    no sea (the assembly row says ["no-rectangle"]).

    {1 Engine shape}

    The water is built cell by cell of a grid (the grid assembly of
    {!Spatial_geom.Coastline}), so that no step holds the whole coastline:
    + {!ends}: two passes over the coastlines table, keeping a summary of each
      way (its end vertices, a few integers), then the extensions of the
      dangling ends (with the coastline segments they would cross); held: a few
      integers per way and per end;
    + {!cells} ([geometry/sea_cells]): every way (and extension) cut into its
      runs in each grid cell ({!Engine.Q.flat_map}), sorted by cell (spilling
      beyond the memory budget), and each cell's water computed by an aggregate
      holding that cell's coastline only;
    + {!assembly} ([geometry/sea_assembly], one row): the fill of the cells
      without coastline, from the sides of the crossed cells (three booleans and
      two integers per cell with coastline: a [group_by] without key, but over
      cells, not coordinates), the totals and the diagnostics;
    + {!pieces} ([geometry/sea]): the water of the cells with coastline and the
      whole cells of the runs of the fill (one row per run, unnested).

    The cells of a planet are about 26 million at the default step; the fill
    keeps runs, not cells. *)

open Engine
open Spatial_geom

val default_cell : int
(** The grid step of {!pieces}: 0.05 degree ([500_000] units), so a piece is at
    most about 5.6 x 5.6 km (less away from the equator). *)

val extract_of_header :
  left:int -> bottom:int -> right:int -> top:int -> Clip.rect
(** The rectangle of a PBF header bounding box (nanodegrees), rounded outwards
    to units of 1e-7 degree. *)

val extract_of_db : Db.t -> Clip.rect option
(** The rectangle of the header bounding box kept in the database
    ([base/header], see {!Osm_base.header}); [None] if the database has no
    header table (loaded before it existed) or the file's header has no bounding
    box. *)

type ends
(** The result of the global step. *)

val ends : ?extract:Clip.rect -> ?cell:int -> coastlines:Table.t -> unit -> ends
(** Runs the global step over the coastlines table
    ({!Feature_tables.Coastlines}) for the grid of step [cell] (default
    {!default_cell}). Without a rectangle (or with an empty one), nothing is
    built. *)

val cells : ends -> coastlines:Table.t -> Q.t
(** The rows of {!Feature_tables.Sea_cells}. *)

val assembly : ends -> cells:Table.t -> Q.t
(** One row ({!Feature_tables.Sea_assembly}) from the
    {!Feature_tables.Sea_cells} table. *)

val pieces : ends -> cells:Table.t -> assembly:Table.t -> Q.t
(** The rows of {!Feature_tables.Sea}: the water of each cell, [osm_id] a
    function of the cell (see {!Feature_tables.Sea}). Reads the assembly row and
    the cells not crossed first. *)
