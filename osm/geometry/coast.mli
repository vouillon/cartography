(** Sea polygons from the extract's own coastlines: the queries behind
    {!Feature_tables.Sea_assembly} and {!Feature_tables.Sea}.

    {1 The rectangle}

    Water is built inside a rectangle, the region the extract claims to cover: the
    bounding box of the PBF header ({!extract_of_header}), exactly, when the caller
    gives it. It is the only rectangle that matches what the extract contains: the
    bounding box of the data reaches far beyond it (complete ways crossing the
    extract's boundary: for Monaco, 7.21..7.62 x 43.30..43.76 against the header's
    7.41..7.60 x 43.48..43.75), and a box around the bulk of the data (the render
    frame) leaves out the open sea of a maritime extract. Inside it, the coastline of
    an extract is cut where the extract's polygon crosses it, usually strictly inside
    the box: these dangling ends are closed by the fallback of
    {!Spatial_geom.Coastline} (a straight segment to the nearest side), which may cover
    a little land or sea outside the extract's polygon. The loader keeps the header in
    the table [base/header] ({!extract_of_db}); the caller passes the rectangle, and
    without it there is no sea (the assembly row says ["no-rectangle"]).

    {1 Engine shape}

    The stitching is global: one aggregate over the whole coastlines table (a [group_by]
    with no key feeding {!Spatial_geom.Coastline.sea}), giving one row. The grid split
    then makes one row per cell: a row function ({!Engine.Q.flat_map}) over that row,
    numbered by its ordinal. A planet-scale version would need a stitching that does not
    hold every coastline in one group: chains stitched by a recursive self-join on
    endpoint nodes (or per-partition stitching then a merge of the open chains, which
    are few), the walk done per grid cell from the cell's border crossings, and a
    cell-to-cell flood fill for the cells without coastline (what osmcoastline does with
    its land polygons over the planet). *)

open Engine
open Spatial_geom

val default_cell : int
(** The grid step of {!pieces}: 0.05 degree ([500_000] units), so a piece is at most
    about 5.6 x 5.6 km (less away from the equator). *)

val extract_of_header : left:int -> bottom:int -> right:int -> top:int -> Clip.rect
(** The rectangle of a PBF header bounding box (nanodegrees), rounded outwards to units
    of 1e-7 degree. *)

val extract_of_db : Db.t -> Clip.rect option
(** The rectangle of the header bounding box kept in the database ([base/header], see
    {!Osm_base.header}); [None] if the database has no header table (loaded before it
    existed) or the file's header has no bounding box. *)

val assembly : ?extract:Clip.rect -> coastlines:Table.t -> unit -> Q.t
(** One row ({!Feature_tables.Sea_assembly}) from the coastlines table
    ({!Feature_tables.Coastlines}). *)

val pieces : ?cell:int -> assembly:Table.t -> unit -> Q.t
(** The rows of {!Feature_tables.Sea}: the water of the assembly ({!Feature_tables.Sea_assembly}
    table) split on the grid of step [cell] ({!Spatial_geom.Coastline.split}), [osm_id]
    numbering the pieces from 1 in the order of the split. *)
