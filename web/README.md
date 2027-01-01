# Map viewer (M6a "first pixels", M6b chunked maps) and routing (M7)

A WebGL2 viewer written in OCaml, compiled to WebAssembly with `wasm_of_ocaml`
(`main.bc.wasm.js` and `main.bc.wasm.assets/`) and, from the same sources, to JavaScript
with `js_of_ocaml` (`main.bc.js`, loaded with `?target=js`). It draws either one map
pack built by `osmq render-pack` (M6a, the whole extract in one file), or a chunked map
built by `osmq render-chunks` (M6b: a manifest, then only the chunks the view needs,
fetched by HTTP range; see "Chunked maps" below), with pan and zoom. With a routing pack built
by `osmq routing-pack`, it routes between clicked points (car, foot, three profiles by bicycle) with the
Rust routing runtime (`routing-rs/cch`, compiled to `wasm32`), all from static files.

## Build a pack and open the map

From the repository root:

```sh
dune build --build-dir _build-web ./tools/osmq.exe @web/site
OSMQ=_build-web/default/tools/osmq.exe
$OSMQ load data/monaco-latest.osm.pbf /tmp/monaco.db       # base tables
$OSMQ assemble /tmp/monaco.db                              # geometry/ tables
$OSMQ render-pack /tmp/monaco.db --out web/data/monaco.pack
web/serve.sh                                               # builds, serves on port 8000
```

Then open <http://127.0.0.1:8000/?pack=data/monaco.pack>, or the chunked map:
`$OSMQ render-chunks /tmp/monaco.db --out web/data` writes `web/data/monaco.map` and
`web/data/monaco.chunks`, opened with <http://127.0.0.1:8000/?map=data/monaco.map>.
Liechtenstein the same way
(`data/liechtenstein-latest.osm.pbf`, `--out web/data/liechtenstein.pack`). `web/serve.sh`
serves `_build-web/default/web/` with `web/serve.py` (a threaded static server with
HTTP range requests; `LATENCY=MS` delays every answer), where the `site` alias gathers
`index.html` and both builds. The packs and maps are served from `web/data/` itself: the
build does not copy them, and a new one needs no build. `PORT=8123
web/serve.sh` changes the port. The page must be served over HTTP: `file://` breaks
both the fetch and the wasm loader.

URL parameters: `pack=` (default `data/monaco.pack`) or `map=` (a chunked map's
manifest), `view=lon,lat,zoom` (default: fit the extent), `target=js` (the js_of_ocaml
build), `hud=0` (hide the overlay), `msaa=0` (no multisampling), `dpr=X` (draw at
this device pixel ratio instead of the device's, e.g. `dpr=1` on a phone). Chunked maps
also take `decoder=ocaml` (the coded triangles decoded by `Map_format.Tri_codec`
instead of the Rust decoder) or `decoder=bytes` (the same, through OCaml bytes), `tier=K`
(draw tier K at every zoom), `cache=MB` (the cache limit, default 96), `layering=0`
(ignore the bridge layers: the M6a drawing order), `depth=0` (draw fills in painter's
order without a depth buffer), `multidraw=0` (disable `WEBGL_multi_draw` batching for
opaque fills), `smooth=0` (do not smooth the lines and route overlays of format 3 maps),
`cycleroutes=0|1` and `hikingroutes=0|1` (marked routes hidden or shown in any map style;
by default cycle routes in Cycling and hiking routes in Outdoor), `textscale=K` (labels K
times larger, 0.5 to 3; the Layers menu and the settings set these too, and remember them;
picking or leaving Cycling or Outdoor there resets the routes of that style), `casing=0` (no road casings: to
measure their cost), `dash=0` (dashed layers drawn solid, their ornaments left out), `dashfit=0` (no whole number of dash
periods per line: the pattern starts at each line's first point; below, "Dashed
strokes"), `labels=0` (no labels: none fetched
nor drawn), `labelworker=0` (place and draw labels on the main thread instead of the
label worker, which is on by default), `labelatlas=ROWS` (a smaller label atlas, to test it full),
`chunkbudget=MS` (ms of chunk reading and uploading per frame, the rest queued for the
next frames in the order of the requests, the geometry in the view first; default 8;
0: none, every chunk of an answer at once;
`chunk_loader.mli`, "Budget"), `uploadcheck=1` (`getError` after each chunk uploaded, to
tell which upload made a WebGL error; off by default: each call waits for the GPU
process, about 2 ms per chunk on a phone and 8 to 9 ms right after a frame, and errors
are found anyway by the renderer's periodic check and `__map.errors()`),
`rangemax=BYTES` (the longest request of coalesced chunks, default 1048576), and `bench=PATH` with `benchmode=warm|cold`, `frames=N` and
`benchdetail=1` (the benchmark mode, below). Inertia (below): `inertia=0` (none: a
release stops the map dead and a wheel notch zooms at once, as before),
`flingdecay=MS` (the time constant of a pan fling, default 300), `pinchdecay=MS` (of a
pinch's, default 200), `wheelease=MS` (a wheel notch's ease, default 150; 0: none).

**Line and route smoothing** (`smooth=0` disables it). Run `tricodec-rs/build-wasm.sh` before
building the site to update the decoder. Existing maps work unchanged. The decoder
interpolates gentle bends with centripetal Catmull–Rom curves once per chunk at
full detail (normally z14+). It retains original vertices, leaves sharp turns alone,
and subdivides each segment into at most four pieces, targeting half a CSS pixel
at z19 (z21 on closed loops). Dashes and one-way arrows use distance along the
resulting line. Footways include sidewalks, alpine paths, shared cycle paths and
the tunnel footway class. The separate steps layer keeps its original shape. Smoothing
stops at the ends of independently stored lines.

Railways, trams, subways, rivers, streams and running track lines also use
the smoother. Rail ties and intermittent waterway dashes follow the curves. So
do street and river names: `Line_smooth` applies the same interpolation to their
paths, in the page and in the label worker.
Filled areas, including track polygons and riverbanks, retain their original
geometry so that their outlines and fills stay aligned.

Rebuild a format 3 map with `osmq render-chunks --format-v3` to align marked
bicycle and hiking routes with the underlying ways. In the full-detail tier,
Cycling and Outdoor reuse the ways’ exact GPU points and distances, including
at forks, class changes and bridges. A change of route membership starts a new
line and resets the dash pattern. Coarser tiers retain independent route lines
so routes remain visible when the underlying ways are omitted. Older maps
continue to draw their independent lines at every zoom.

In the coarser tiers the routes have a class for each network
(`Route_sign.line_class`), and a way that of its widest one, so that the many local
loops do not hide the long routes. Hiking routes appear from zoom 8 (international
and national), 10 (regional) and 12.5 (local); cycle routes from 7, 9 and 11.5. A
section of a long route counts as the route it is part of. The lines are thin at first
and the local ones lighter. A viewer older than these classes only draws the first below
zoom 14.

**Signs of the marked routes** (`osm/render/format/route_sign.mli`). Along the paths,
with the hiking routes: their waymarks, drawn from `osmc:symbol` (white over red for a
French GR), else their `ref`; with the cycle routes: their `ref` on a sign with round
ends, coloured by network (blue international, red national, purple regional, grey
local), else their waymark. At most three side by side, the wider networks first; from
zoom 10 those of the international and national routes, from 11 also the regional ones,
from 14 all. A symbol
with a shape or colour not known gives no sign (then the `ref`), and the `ref` of a link
of a node network ("12-34") is not shown. They are labels of classes of their own,
whose text says what to draw, so the file format is the same; `osmq render-chunks` joins
the ways having the same signs and routes. The text also has the names of the routes of
each sign (`name`, after the `ref` unless it says it; else the `ref`, or the two ends):
tapping a sign opens the card of its route, with the others along the path.
Luxembourg's data file grows by 3% (36.6 MB, 0.1 of it for the names). A map must
be rebuilt to have them, and a viewer older than them would show their text.

For planned car, bike and walking routes, `smooth=1` starts with a smoothed
planner line. As full-detail chunks become visible, the viewer matches each
segment to road and path vertices in either direction, allowing 12 cm per
coordinate in Mercator space for map rounding. Matching segments use the
displayed curves. Markers partway along a segment follow its curve too.
Unmatched segments retain the planner line, for example when a chunk boundary
cuts an edge or the map and routing extracts differ. Chevrons are
pinned to the ground: they stand at multiples of a power of two (in Mercator
metres) along the planner line, and keep these distances when segments are
matched. Zooming never moves them: every other one fades out when they get
too close, or in when there is room, for 50 to 100 pixels between two. Snapping, routing, elevation
and distance calculations keep the original geometry. The chunk cache budget
includes the retained road points. This works with older format 3 maps too.

Controls: drag to pan, wheel or pinch to zoom around the cursor, double-click to zoom
in, twist or right-drag to turn. The overlay shows the zoom, draw calls, triangles and segments drawn, the mean CPU
time to issue a frame (last 60 frames), and the load timings.

**Inertia** (December 15, 2026; `web/inertia/inertia.mli`, the physics, pure and tested
natively by `test/inertia/`; `web/motion.mli`, applied to the camera). On release, a
drag keeps going at the pointer's velocity (a least-squares slope over the last 100 ms
of events, coalesced events included, with their timestamps) and slows down: the speed
decays exponentially (time constant 300 ms) towards -50 px/s and the fling ends when
it reaches 0, so that a release at v px/ms travels v·300 - 15·ln(1 + v/0.05) px: 254 px
in 0.9 s at 1 px/ms, 1134 px in 1.3 s at the cap of 4 px/ms. No fling under 0.15 px/ms,
after the pointer stood still for 50 ms before the release, after a click (press and
release within 4 pixels: it places a routing point as before), a marker drag, or a
`pointercancel`. A pinch flings the same way, its pan and its zoom rate (from 0.8 to 6
levels per second), with a 200 ms time constant, the zoom about the pinch's last centre;
two fingers lifted within 100 ms of each other count as the pinch's end, and when one
finger stays the samples restart (no jump, no fling at the pinch's velocity). A wheel
notch eases the zoom to its target in 150 ms (ease-out cubic), the point under the
cursor fixed; notches during the ease add to the target, which is exactly the zoom a
direct step would reach (and the view too, for one notch). A wheel event is a notch when
it is a line or page delta, or a pixel delta of at least 50 px or a multiple of
4.000244140625 px (Chrome on macOS's wheel, from memory; the deltas of real wheels were
not measured here, only CDP's synthetic events: a high-resolution wheel with smaller
deltas stays direct); it is
applied at once (as before) when ctrlKey is set (a trackpad pinch), when it has a
horizontal delta, when it is a smaller pixel delta (a trackpad's stream), or within 200
ms of such an event (a trackpad's momentum). The motion is integrated in closed form
from the frames' timestamps (the same distance and end at any frame rate), each step
capped at 50 ms (a stall slows it rather than teleports it). A press stops it at once
(and is then no click); so do a wheel event (a fling), a window resize, a hidden tab and
every scripted move (`__map.setView`, `bench`, the benchmark mode), which therefore stay
exact. A fling stops on an axis where the view centre would leave the map's extent, and
its zoom at the zoom limits. Frames are requested only while something moves: the page
is idle again once the motion ends.

## Deploying the code

`web/deploy.py` builds the release profile and uploads the viewer's code to
Cloudflare R2, leaving the map data alone. It needs boto3, an AWS credentials
profile for R2 and the bucket's endpoint (`R2_ENDPOINT` or `endpoint_url` in
the profile). It refuses uncommitted changes to tracked files, skips files
whose checksum is unchanged, and checks the public site afterwards. Files are
stored compressed (Brotli at its highest level: Cloudflare's own is faster but a
quarter larger). `build.json`, uploaded last, lists the files with their SHA-256: browsers
keep whole builds, and use a new one from the next page they open ("Service worker").

`routing.wasm`, `tricodec.wasm` and `dem.wasm` are published under names with a hash of
their contents (`data/routing-0123456789abcdef.wasm`), which caches keep for ever: a page
never gets one of another build. The scripts that load them begin with a line that gives
their names (`osmNgFiles`); without it, on a site that is not deployed, they load the plain
names. `python3 web/test/deploy_test.py` publishes two builds in a directory and opens them
in a browser.

```sh
python3 web/deploy.py --profile cloudflare --dry-run
python3 web/deploy.py --profile cloudflare
```

## Publishing a map and its routing

`web/deploy_map.py` uploads a map, its routing cell pack, or both. Their data files get a dated
name and are cached for ever; the manifests, `data/france.map` and `data/france.rcells`, small
and uploaded last, name them. Replacing these switches the site to the new version at once,
while open pages and the manifests that browsers have stored still find the previous files.

A release of both, from the new map and cell pack to the cleanup (`NEW` and `OLD` are
directories, one per release; `OLD` is that of the version on the site):

```sh
# 1. The packs, the routing from the partition of the one before ("Updating a pack" below).
osmq routing-pack NEW.db --map NEW/france.map --out NEW/france.routing --cells \
  --previous OLD/france.partition --partition-out NEW/france.partition
# 2. As published: dated names, parts of at most 480 MB. NEW/france.* are not needed after,
#    but the partition.
osmq map-split NEW/france.map --out NEW --name france-20261222 --icons-file
cch cell-split NEW/france NEW --name france-20261222
# 3. The patches from the version on the site, and the chains.
osmq map-patch OLD/france-20261201.map NEW/france-20261222.map
osmq map-patch OLD/france-20261201.rcells NEW/france-20261222.rcells
# 4. The viewer first, if the version of a manifest is new to it (with routing.wasm, which
#    deploy.py does not build), then the data.
routing-rs/build-wasm.sh
python3 web/deploy.py --profile cloudflare
python3 web/deploy_map.py NEW/france-20261222.map NEW/france-20261222.rcells \
  --as france --profile cloudflare --dry-run        # then without --dry-run
# 5. Later: what is no longer used.
python3 web/clean_map.py --map france --profile cloudflare           # only lists
python3 web/clean_map.py --map france --profile cloudflare --delete
```

When only the map or only the routing changes, leave out the lines of the other; for the first
release, those with `OLD`.
A cell pack on the site without a name (before `cell-split --name`) is updated in the same way:
its manifest is `OLD/france.rcells`, as it was uploaded.

**Keep here**, until the next release: the directory of the last version published, whole, as it
was published: its manifests above all, its data files, its two `*.patchchain`, and the partition
of its routing. Nothing from before. Without a `.patchchain`, the chain begins again there, and
`map-patch` says so: browsers that hold a version before that one fetch whole chunks. Without the
partition, the new pack is cut afresh and its patches are large.

**The patches.** Each release makes them from the version published just before it, and from no
other: a browser several versions behind applies those of each release in turn ("Offline" below).
The map and its routing have separate chains. Between two files with the same content `map-patch`
makes no patches, and says so. No file of patches is larger than 480 MB (`--max-mb`), for the CDN
to cache it: beyond that they are cut as the data is. The names of the files of patches are never
used twice: they are cached for ever. That of a chain is, if a version is published again after
another one: it is cached as the manifest, for an hour.

**What `deploy_map.py` does**, in this order, so that nothing is named before it is there:

1. the data, then the patches, then their indexes (`NAME.OLD.patchidx`), by which clients find
   the patches. Those already in the bucket are skipped, so a run cut short goes on where it was;
2. the icons, and the lists of regions, places and metro lines;
3. the chains (`NAME.NEW.patchchain`), by which they find the indexes;
4. the manifest of the routing, then the map's. The update of the regions reads the map's first:
   when it finds the new map, it finds the new routing too, and there is one update, not two. A
   page opened in between gets the old map with the new routing, which is no worse than a day
   when only one of them changed: each names its own files, which are all there, and both are in
   their own coordinates. The caches of the CDN make such pairs, in either order, for up to an
   hour anyway;
5. a copy of each manifest, `data/versions/france/NAME.map`, for `clean_map.py`. Nothing else
   reads it. After the manifest, as it tells that the version was served, and since when: it is
   written again when a version is published again. That of the version replaced is written
   before step 4 if it is missing.

It refuses, before uploading anything: a name without a date, a manifest that does not name its
data, a file missing or of another length, one of 512 MB or more (Cloudflare would not cache it),
other contents under a name already used, a chain that does not end at the manifest, or whose
last step lacks a file. It only warns when no patches lead from the version on the site to the
new one, or when those of an earlier step have gone: browsers then fetch whole the chunks that
changed in their regions, by themselves only if that is a small update. `--dry-run` reads the
bucket and says each file that would be written. The manifests, the chains and the JSON files are
stored compressed (Brotli), those of the map and of the routing alike.

**What `clean_map.py` removes**: the data files (chunks, their parts, indexes, icons) of the
versions of one map, and separately of its routing, which are not

- the current one, or the one before;
- published after the current one (which then came back, or is about to be replaced);
- served or uploaded in the last 30 days (`--days`): open pages and stored manifests may still
  use them. The bucket has the dates of the uploads only; nothing says when a file was last used.

The order of the versions and the time each was served come from the copies of the manifests and
their dates; for those from before the copies, from the names and the dates of their files.

**Check the first cleanups**: without a copy, the files of an upload that was given up look like
those of a version that was served. They can then be taken for the version before, and the real one
be listed for deletion. Before confirming, check that the line "the version before" names the
version that was really on the site before the current one. This cannot happen once both were
published with their copies.

The patches stay, unless `--patches-older-than MONTHS` is given: then the steps
older than that go, from the old end of the chain, never the last one; browsers with an older
version than what remains fetch whole chunks. It never touches what another manifest of the bucket
names (maps can share files), nor what it does not know to be of this map, which it lists. It
stops if a manifest cannot be read, or if the current version is not whole. It always prints
everything first; it deletes only with `--delete`, and once the sentence it asks for is typed in
the terminal.

## Turning the map

Two fingers turn the map as they twist, once they have turned by 12 degrees (so that a
pinch does not), about the point between them; a map left within 7 degrees of north goes
back to it. With a mouse, drag with the right button, or with Ctrl held: 0.5 degrees per
pixel, about the centre. A right click without a drag still opens the card of the place,
when the button is released. On a turned map a compass shows the north; a press on it goes
back. Links and the saved view keep the angle: `#view=LON,LAT,ZOOM,BEARING`, the bearing
being the direction at the top of the screen, in degrees clockwise from north, left out
when it is 0.

`Camera` holds the bearing, with its cosine and sine; `to_screen`, `of_screen`, `offset`
and `turn` are the only places where it is applied outside the shaders. The chunks are
looked up by the box around the view (`view_box`), then those outside the view itself are
left out (`sees`). The light of the relief stays at the top left of the screen: lit from
below, hills look like hollows. Labels are placed for a bearing (`Label_place`'s
`rotation`), as they are laid out on the screen. While the map turns they only follow it,
upright, those that meet being hidden; they are placed again when it stops, or once it has
turned by 35 degrees (`Camera.label_bearing`).

## Trees

From zoom 16.5 to 17 the dots of the lines of trees give way to trees seen from above
(`Tree_layer`): crowns of about 4.5 metres, at their size on the ground, with a shadow, lit
from the top left of the screen as the relief is. The size, shade and outline vary from
one tree to another and are always the same for a tree. They are over the map and under
the labels; their shadows are not drawn on buildings (a mask in the stencil buffer).

Conifers are stars of a bluer green, the others round. They are told apart by `leaf_type`,
else by the `genus` or `species`. A crown has its mapped diameter (`diameter_crown`), else
one estimated from the `circumference` (or `diameter`) of the trunk and the `height`, else
about 4.5 metres. The map file has both in the priority of the tree's label, the rest of its
division by 500 (`Trees.code`): the format is the same, and with an older map all the trees
are round and of about the same size. Lines of conifers are a class of their own,
`tree_row_conifer`.

The trees mapped one by one are points of interest of the map file. Those without a name
are no longer placed as labels, so that no text hides them: the label worker (or the page)
gives their positions to the layer. Those of a line of trees are put 8 metres apart along
it when its chunk is uploaded, but within 5 metres of a tree mapped alone
(`Map_format.Trees`). The layer's buffer is made again when the chunks in view change.
`__map.trees()` gives the number of trees and the longest time that took. In the densest
place of Île-de-France (5,000 trees in the buffer), a frame takes 0.3 ms more at most.

A tree with a name has it on its crown, without an icon, placed before the other small
points of interest (`Trees.label_priority`). The hedges are strokes of the map drawn as
leaves by the line shader (`Line_program.draw ~hedge`), at their size on the ground, with
the colour and the shadow of the trees.

## Shadows of the buildings

A building has one of seven heights when OSM gives it (`height`, else `building:levels`:
`Building_height`), in the bucket of its group in the map file; else one of three, by its
class: light, ordinary and major ones. A shadow falls on the ground and on the roofs of
lower buildings, as long as the difference of height; two buildings of the same height have
none between them. Between a building whose height is known and one whose height is not,
there is none either, except from a major building on a low one and from a high building on
a light one: a street where a few heights are missing would have false steps
(`shadow_on_roof`). In Paris 57% of the buildings have a height, much fewer elsewhere. `Chunk_renderer` first
puts the height seen at each pixel in the stencil buffer, then draws, for the ground and
for each height, the higher buildings moved away from the light where that height is seen.
The light comes from the top left of the screen however the map is turned.

These are the shadows of the flat buildings.

## Buildings with their height

From zoom 15.5 the buildings are drawn with their height (`Extrude`), over the map and the
trees and under the names and the routes, fully from zoom 16.2. *3D buildings* in the
Layers menu goes back to flat ones; the choice is kept (`tall=0` in the URL is the same).
The vertex shaders read the points of the fills, and the height is that of the shadows
above, one of seven or else by class; only the parts below are added to the map files.

- **Perspective**: the map is seen from above its centre, so a roof moves away from the
  centre and nothing outside the view leans into it. Beyond zoom 18 the roofs lean no
  more: a tower would hide its street.
- **Roofs** are opaque. At first they let the paths under them show, but the ground
  and the outline of the building seen through the edge of a roof looked like a ledge. So a
  passage under a building, an ordinary path drawn over it, is only seen with flat ones.
- **Paper**: the grain of a roof moves with it and keeps its size on the screen.
- **Walls** are darker the higher the building, so that towers keep their shape and
  ordinary streets stay light.
- **On the ground**: ambient occlusion along the walls and a short cast shadow, composited
  together once. The shadows are drawn in a target of half the resolution (maximum
  blending). For the occlusion, the fills of the buildings are drawn at a quarter of the
  resolution of a phone and blurred (`Blur`, as the shade of the shores). Shadows do not
  fall on roofs or walls.

- **Flicker**: of two walls at the same place, a tower on the front of its building, the
  higher one is drawn in front, and recesses of a few pixels share one shade.

- **Draw calls**: the raised buildings of a chunk are drawn together. A texture gives the
  row of each point in a table (`Extrude.set_styles`) with the metres of the foot and of the
  roof, the colour, and the rank that decides between two roofs at the same place; the
  shaders derive the rest. The groups out of the view are left out (`spans`). While the
  roofs fade in (zoom 15.5 to 16.2), those that overlap may blend in another order than the
  layers'.

`tall=LETTERS` keeps only some of this, to time it: `a` ambient occlusion, `c` cast
shadows, `r` sunlit rims of the roofs, `e` their edges. On an Android phone (1079x1922, a dense
street of Paris at zoom 16.5, median of three runs; roofs then slightly translucent), the
GPU takes 6.5 ms per frame with flat buildings, 8.8 with `tall=ac` and 10.0 with all of
it, at 60 frames per second; the 95th percentile with all of it is about 15 ms.

### Parts of buildings, roofs, glass

`Building_parts` reads the parts (`building:part`) when the map is built, for the last
tier. A building at least 75% covered by its parts, or tagged `building:part=no`, is
drawn by them: its class becomes `building_with_parts` (or `_major`, `_light`), which is
only drawn flat, and the parts are only drawn with their height. The others keep both. A
part without height takes that of its building.

- **Heights** (`Building_height`): 24 levels, up to 330 m. The class of a part gives its base and
  the bucket its top, so the format of the maps is the same. Above 60 m the heights
  are drawn at 40%, or the Eiffel Tower would cover its gardens.
- **Roofs**: `roof:shape` `pyramidal`, `cone`, `dome`, `onion` and, with a
  `roof:direction`, `skillion`, of the parts and of the whole buildings, when their outline
  is a single ring. They are cut by level into faces (`building_slope_*`), whose first edge is the low
  one: the viewer finds the height of the other corners from their distance to that edge
  when it loads the chunk (`Slopes`), and lights them by their slope. All the pieces of a
  roof are at one place in the map (`Building_parts.place`), for the light only blends
  within a chunk. Faces turned
  about the same way are lit as a round surface, and an outline that is a circle gets up to
  48 sides. The other shapes, gabled and hipped roofs among them, are flat.
- **Glass**: `building:material` or `building:facade:material` `glass` or `mirror`,
  and `roof:material` for the roofs that are not flat.
- **Gold and copper**, for the roofs that are not flat, up to 115 m: `roof:material`, or
  more often `roof:colour`, a golden yellow or the pale green of old copper
  (`Building_parts.metal_roof`). The other materials are too rarely mapped: they would make
  spots.
- **Domes without height** (nor levels), on a building that is drawn too: they stand on
  its roof, one level high at least.

On the same phone and street (median of three runs, 80 frames), a frame takes 10.3 ms of GPU with the parts
and 9.8 without (95th percentiles 15.5 and 12.7), at 60 frames per second. The map of
Île-de-France is less than 1% larger. **Publish the application before such
maps**: an older one draws the parts as flat buildings over the others.

Those times are with a draw call for each class and height. Drawn together, in the same
street (median of four runs, one version after the other), with the parts and without:

| | with parts, before | after | without, before | after |
|---|---|---|---|---|
| CPU, 95th percentile | 7.7 ms | 5.9 ms | 6.8 ms | 6.1 ms |
| GPU, median | 10.8 ms | 11.1 ms | 9.9 ms | 10.3 ms |
| GPU, 95th percentile | 15.2 ms | 14.8 ms | 13.1 ms | 13.9 ms |

The differences of the GPU are about those between two runs. What counted most there was the
ambient occlusion, then a band around each segment, which overlap: one more value read by its
fragment shader, and the groups out of the view drawn too, cost 1.5 to 2 ms (see "120 frames
per second").

## Crossings, pitches, forests

`Markings` makes three kinds of lines when the map is built, for the last tier only:

- pedestrian crossings (class `crossing`), at the nodes `highway=crossing` whose tags say
  that there are stripes, on roads at ground level and not at junctions: a segment of 4
  metres along the road, whose bucket gives the width of the road
  (`Style.crossing_widths`). The line shader draws the stripes over the width at which the
  road is drawn, less a margin on each side (14% of its half width, at least a pixel: the
  stripes were partly over the casing where the road bends) (`Line_program.draw
  ~crossing`), from zoom 17.5 to 18, with darker ground between them so that they show on
  white roads;
- the lines of the pitches (class `pitch_marking`), from zoom 16.5: tennis, football,
  basketball, handball, rugby, volleyball and padel, at the size of the rules, in the
  rectangle of the pitch. Nothing is drawn when the outline is not a rectangle, when its
  size does not suit the sport, or when the direction of the courts is not known (two
  tennis courts side by side make a square);
- the dykes (`man_made=dyke`) that a road runs on, more than half of them in France: the
  way has the class of the road, and once more the class `dyke`, whose ticks, from zoom
  14, start at the edges of the road. Those without a road have
  that class by themselves.

The borders at sea are not drawn (`Borders`): they follow the limit of the territorial
waters. The outline of a country, a region or a commune loses the edges that a way with
`maritime=yes` also has, and what is left is stored as lines of the same class.

The forests of conifers (`leaf_type=needleleaved`) are slightly bluer, the mixed ones in
between (`wood_conifer`, `wood_mixed`): a change of tint more than of brightness, so that
the relief stays readable.

## Places, sharing, keyboard

The card of a place (tap a label, or press long or right-click anywhere) marks it with a
pin; Share gives a link `#view=LON,LAT,ZOOM&pin=LON,LAT&name=NAME` that opens the same card. The
arrow keys pan, `+` and `-` zoom, Shift with the left or right arrow turns the map by 15
degrees, and `N` puts north back at the top.

Save adds the place to the favourites (`favourites.ml`): starred on the map, and listed
by "Favourite places" in the menu. They are kept in this browser only (`localStorage`), so clearing the
site's data deletes them.

## Panels and language

Back (Android's too) closes what is open over the map, the last opened first
(`back.ml`: one more entry in the history while something is open). On a phone the
route and trace panels are at the bottom, with a handle to shrink or close them
(`sheet.ml`).

The interface is in French when the browser prefers it, else in English; `lang=fr` or
`lang=en` chooses. The English texts in the code are the keys of the table of `tr.ml`:
`Tr.s "Text"`, `Tr.f "Download %s" [ name ]`. `web/test/translations.py` finds those
without a translation.

## Elevation profile

With a terrain pack, the route panel charts the heights along the route
(`elevation_profile.ml`); pointing at the chart, or the arrow keys on it, marks the place
on the map. Heights are read from the terrain tiles in memory, at the level of the view:
a long route seen whole has coarse heights, refined where it is zoomed in. Every sample
keeps the finest height seen while the route lasts.

On foot and by bike, the climbs are in colour, on the map and in the chart, with a key below
it: from 3%, 6% and 10% by bike, from 10%, 20% and 30% on foot
(`Elevation_profile.climb_scale`); the flat, the descents and what has no known height keep the colour
of the route (`slopes=0`: all of it). A stretch shorter than a fortieth of the route (250 m
to 1 km) is merged with its neighbour of the closest slope, and the colour of a block is that
of its slope from end to end: a short wall in a gentle climb does not show, pointing at the
chart gives the slope there. The colours are a row of texels stretched along the line drawn,
by the distances that place the chevrons (`Line_program`, `~ramp`), so that they follow it
where it is smoothed or moved onto the roads. The chart of a GPX trace is coloured too, on
the scale on foot when its times give less than 7 km/h, stops included, else on that by
bike; its line on the map keeps the colour of the trace.

## Search

The button at the top right (or `/`) searches the map's places by name
(`place_search.ml`): cities to hamlets, neighbourhoods and railway stations, without
regard for accents, case or hyphens, with the department to tell namesakes apart ("saint
denis reunion"). Coordinates ("48.85, 2.35") work too. The search runs in the browser, on
`NAME.places.json` (`osm/render/places.ml`), read when the box first opens; the button is
hidden for a map without that file. Streets and addresses are not in it.

## Metro and tram lines

"Metro and tram lines" in the Layers menu (`metro=1`) draws each line in its own colour,
its number at its ends (`transit_layer.ml`), from `NAME.transit.json`
(`osm/render/transit.ml`: the `route=subway|light_rail|tram` relations). Lines that share
a track are drawn over each other: only the last is seen there.

`osmq render-chunks` writes both files; `osmq map-extras DB --out DIR --name NAME` adds
them to a map already built, from the same database.

## GPX tracks

"GPX traces" in the menu lists the traces (`track.ml`), adds files and shows, hides,
recolours or deletes each; files dropped on the page are added too. A trace has its line,
waypoints, length, time, climb and elevation profile, with the file's heights or else the
terrain's; tapping it on the map opens its panel. Traces are kept in this browser
(IndexedDB, `trace_store.ml`, which also reads the files, in a worker) until deleted;
nothing is sent anywhere. The installed app
also takes GPX files shared by other apps (Android) or opened from the file manager
(`manifest.webmanifest`, `sw.js`). "Save GPX" in the route panel downloads the route.

Each trace is stored in several simplified versions (`polyline_lod.ml`: Douglas-Peucker
within blocks of 256 segments), one after the other in a texture. A frame draws the
simplest one within 0.3 pixel of the trace, and only its blocks near the view. The start,
the end and the waypoints are discs, left out while the trace is under 80 pixels wide.
With 200 traces of 3,000 points in view at z8.5, a frame went from 150 to 8 ms (4 to 8
without any trace; desktop GPU, 412x850 at 2.6).

## Choosing a region to download

"Offline maps" in the menu names the region in view and says whether it is downloaded;
its panel lists the regions in view, those downloaded, and searches the others.
"Download <region>" shows at the top of the map for 12 seconds a visit, until a region is
downloaded or the button is closed.

## Downloaded regions on the map

Regions kept for offline use are tinted and outlined up to z8.5, fading out by z9.5
(`region_overlay.ml`), once where they overlap. A named region shows its boundary from `NAME.regions.json`, which
the service worker keeps for offline reloads; other downloads show their box.

## Shaded relief and contours (regional prototype)

Add `&dem=data/liechtenstein.dempack` to a chunked map URL. Repeat
[`dem=` for multiple packs](#combining-terrain-packs). The layer is
optional. Without it, the viewer makes no terrain requests. With it, the
viewer streams visible tiles, draws hillshade and contours between landcover
and water, and reuses the highest available grid at closer zooms. Minor
intervals are 100 m from z9, 50 m from z11, 20 m from z13 and 10 m from z15.
Every fifth contour is heavier and carries occasional elevation numbers
in metres. Below z9 only hillshade is drawn. Use `contourlabels=0` to hide
just the numbers, or `labels=0` to hide all labels.

Atmospheric shading gives low slopes bluer shadows and high slopes
warmer, brighter highlights. The transition uses absolute elevation from
300 to 2,600 metres, so a high valley receives the same treatment as a ridge
at the same elevation. Flat ground stays transparent. From z9 to z15,
hillshade contrast rises smoothly from 75% to 100% while vertical exaggeration
decreases continuously from 1.5× to 1×. Contour ink follows the same light
as the hillshade, with a lighter brown on sunlit slopes and a deeper brown
in shadow. In dark mode the light on a slope makes the ground as bright as that
brown: the ink goes to a pale sand there, and is brown and fainter in the shade
(`line_ink`, also used for the lines drawn on the steep sides of the tilted
view). Line positions, widths and label gaps do not depend on it. Append
`&atmosphere=0` for the original lighting, uniform contour ink and stepped
exaggeration.

The shader estimates spacing from the local height gradient. It fades minor
lines as their spacing drops from 8 to 4 CSS pixels. Major lines remain
until their own spacing falls from 6 to 3 CSS pixels. A high-DPI screen
uses the same spacing thresholds, with antialiasing in device pixels.

For each decoded tile the Wasm worker looks for 50 m crossings along two
short transects per 8×8 patch. It projects each candidate onto the
shader's cubic B-spline with two Newton steps and rejects sharp bends.
It follows the contour up to 20 texels on either side of the best candidate
in each patch, recording the shorter straight span in a 28 KiB buffer.
The viewer favours longer straight runs, allowing bends near the rounded
ends of a label. It leaves at least 110 CSS pixels between numbers, or 250
for the same elevation, and avoids previously placed map labels.

Numbers use the map's text atlas. Once the images are available, the viewer
marks their rotated positions in a small texture with one texel per 32×32
CSS pixels. The shader interrupts the contour strokes under each number,
preserving the underlying hillshade. Disabling labels restores the lines.

Placement samples contours sparsely. Small loops and
highly overzoomed views can have no numbers. A manifest already using all
96 shader classes also leaves no room for contour text.

### Liechtenstein example

Start with `web/data/liechtenstein.map` and `.chunks` built as above, and
`web/data/tricodec.wasm` from `tricodec-rs/build-wasm.sh`. The terrain
builder needs Python 3, NumPy, GDAL's Python bindings and Cargo. The decoder
needs the Rust `wasm32-unknown-unknown` target. From the repository root,
with the two Copernicus GLO-30 GeoTIFFs in `$DEM`, run

```sh
DEM="$HOME/mountains/data"
cargo build --offline --release --manifest-path dem-rs/Cargo.toml
dem-rs/build-wasm.sh
python3 dem-rs/build.py --bbox 9.40 47.035 9.68 47.29 \
  --out web/data/liechtenstein.dempack \
  "$DEM/Copernicus_DSM_COG_10_N46_00_E009_00_DEM.tif" \
  "$DEM/Copernicus_DSM_COG_10_N47_00_E009_00_DEM.tif"
web/serve.sh
```

Open [the Rhine valley](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/liechtenstein.dempack&view=9.553,47.135,12.5&routing=0)
or [the slopes near Steg](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/liechtenstein.dempack&view=9.568,47.119,14.4&routing=0).
The default profile (`--step rough`) produced 48 tiles across z10–12
and 1,711,172 bytes. It split 45 tiles and preserved all 73 shared edges.
For comparison, `--step 0.25` produced 2,280,742 bytes. With that fixed
spacing, on a cold load at Steg (800×600 CSS pixels), the header, directory and two
adjacent tiles took three requests and 92,258 bytes in total.

To reproduce the previous whole-tile default, use `--step adaptive` and set
`--out web/data/liechtenstein-adaptive.dempack`. The [adaptive Steg view](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/liechtenstein-adaptive.dempack&view=9.568,47.119,14.4&routing=0)
took 76,659 bytes on a cold load. The pack used 1,785,025 bytes, with
14 tiles at 0.25 m, five at 0.5 m and 29 at 1 m. All 73 shared edges
matched exactly, including 33 between tiles with different steps.

Map © OpenStreetMap contributors. Elevation produced using Copernicus
WorldDEM-30 © DLR e.V. 2010–2014 and © Airbus Defence and Space GmbH
2014–2018 provided under COPERNICUS by the European Union and ESA. All
rights reserved.

### Format and limits

- `dem-rs/build.py` accepts west, south, east and north in degrees and
  single-band heights in metres on a common datum. Supply enough coverage
  for complete tiles at `--min-zoom` (default 10) including filter margins.
  It warps one mosaic to Web Mercator with Lanczos at `--max-zoom` (default
  12), low-pass filters before each 2× reduction, and cuts 260×260 tiles
  with core vertices at 2..258. It rejects missing samples. Water masking
  uses the map's vector fills. Source datum conversion and water flattening
  are left to data preparation.
- The default `--step rough` uses hybrid selection with a 2 m cap and
  valley protection. At z12 it also raises the minimum spacing to 0.5 m
  in rough blocks. The maximum rounding error is 1 m.
- `--step adaptive` measures the gradient of the cubic spline
  at 256×256 core vertices per tile at each zoom. It chooses 1 m spacing
  if at least 80% of these vertices have a gradient magnitude of at least
  4 m per texel. Otherwise it chooses 0.5 m if at least 80% reach 2 m
  per texel, and 0.25 m elsewhere. At those thresholds a half-step
  height error shifts a locally straight contour by about 1/8 texel.
  This estimate does not bound displacement across the whole tile.
- Adaptive builds read the pyramid once. The first pass selects steps
  and saves the requested float32 tiles. The second pass replays those
  samples and rounds the four shared samples on each side to the coarsest
  step among all incident tiles, including diagonal neighbours at corners.
  Every finer step can represent these heights exactly. Use `--step 0.5`
  for a single pass with fixed half-metre spacing. Fixed steps range from
  0.125 to 4 m in increments of 1/64 m. Rebuild from source to change steps.
- The native filter rounds elevations before subtracting each tile's
  base elevation. D1 is lossless on this grid. Four 5/3 levels use horizontal
  then vertical lifting, MED prediction of LL4, and dense or sparse Rice
  coding of detail blocks. The last byte is zero-padded. The builder writes
  uncompressed DEMPACK1 leaves in Hilbert order, deduplicates identical
  blobs and stores constant elevations inline.
- Choose any contiguous range within z0–15 using `--min-zoom` and
  `--max-zoom`. The defaults remain z10–12. The builder reads a virtual
  GDAL warp in windows of up to 32 million samples, including filter
  margins. When one coarse tile exceeds that budget, it processes its
  children in turn, joins their unrounded float32 grids and applies the
  same low-pass filter to produce the parent. Each child includes the
  extra samples needed by the parent filter. Only the requested tiles
  are encoded. A lower minimum zoom can require more source files,
  even for a small bounding box. The warp extends 256 samples past
  the world edges at the finest zoom. Builds spanning more than six
  zoom steps can exceed that margin near an edge. Missing heights
  remain an error.
- `dem-rs/mapterhorn.py` holds its source tiles in memory, and reads all those of
  `--max-zoom` under each tile of `--min-zoom` that the box touches, and under the tiles
  around it. Build a wide range of zooms in several runs and join them: z6-14 at once for
  the Canary Islands took in the coast of Africa, 491,520 source tiles instead of about
  7,000, and ran out of memory at 10 GB. `--shard-dir` alone does not avoid this, a shard
  being at least one tile of `--min-zoom`.
  ```sh
  M="python3 dem-rs/mapterhorn.py --bbox -18.4 27.4 -13.2 29.6 --cache-dir CACHE"
  $M --min-zoom 6 --max-zoom 9 --shard-dir s9 --out z9.dempack
  $M --min-zoom 10 --max-zoom 12 --shard-dir s12 --shard-size 32 --out z12.dempack
  $M --min-zoom 13 --max-zoom 14 --sparse-zoom 14 --sparse-tol 4 --sparse-cliff-tol 7 \
     --shard-dir s14 --shard-size 16 --out z14.dempack
  python3 dem-rs/merge.py --out canary-islands.dempack z9.dempack z12.dempack z14.dempack
  ```
- For each pack with up to 16,384 tiles, the viewer loads the
  full directory (at most 525,376 bytes). Larger packs use a paged
  directory with up to 65,535 leaves of 256 runs. The builder caps the
  region at 16,776,960 tiles across all zooms, even when runs compress
  well. This is a format limit. Builder RAM for metadata and available
  disk space can impose lower practical limits.
- A five-page test with the six GLO-30 sources at N46–47 and E008–010,
  bounds `8.19 46.14 10.80 47.84` and default zooms, produced 1,174 tiles.
  Switching from 0.25 m to adaptive reduced the pack from 53,213,217 to
  41,076,866 bytes and the three Steg ranges from 128,322 to 112,723 bytes.
  All 2,234 neighbouring pairs of non-flat tiles agreed across the four
  overlapping rows or columns, including 323 pairs with different steps.

### Parallel and resumable builds

Rebuild the release encoder before using the updated builder. By default
it runs up to four persistent Rust processes. Set `--jobs N` to choose
the number of encoders, including `--jobs 1` for serial encoding. The
builder queues at most two tiles per encoder and writes the final
archive in Hilbert order.

GDAL reads run on the main thread by default. Try `--warp-jobs 2` for
a large region on a multicore machine. Each reader owns a private warp
and fills a separate group of block rows in the same float32 window.
The builder waits for every group before filtering or choosing precision.
Extra readers require more memory for GDAL datasets and caches. Small
regions may spend more time opening the sources than they save on reads.
Use `--warp-jobs 1 --jobs 1` for serial reads and encoding.

For resumable builds add `--shard-dir` to the build command. For example,
with the same inputs as above, run

```sh
python3 dem-rs/build.py --bbox 9.40 47.035 9.68 47.29 \
  --jobs 4 --shard-dir _build-relief/checkpoints \
  --out web/data/liechtenstein.dempack \
  "$DEM/Copernicus_DSM_COG_10_N46_00_E009_00_DEM.tif" \
  "$DEM/Copernicus_DSM_COG_10_N47_00_E009_00_DEM.tif"
```

Rerun the command after an interruption. Completed shards are reused
after a checksum check. Changing either worker count or the output file
preserves reuse. The cache key includes each shard's tile bounds,
precision profile, ordered local inputs and their GDAL sidecars, builder
and encoder contents, and GDAL and NumPy versions. Input files are hashed
on every run. Only the final `.dempack` is needed by the viewer.

The builder targets 16×16 tiles at the finest zoom per checkpoint.
Each checkpoint includes at least one complete coarsest tile and all
its requested descendants. For example, a z6–12 checkpoint can cover up
to 64×64 z12 tiles. Missing shards share the GDAL readers
for the duration of a build. As the builder moves east and then south,
it keeps the precision choices along the next shard boundaries. It can
skip a strip of neighbouring tiles once it knows the entire strip,
including the corners. A reused checkpoint supplies encoded tiles only.
If a plan is missing after a restart, the builder reads the required
neighbours again. Every requested tile still needs complete height data.

The float32 sample buffer spills to a temporary file above 128 MB,
using 270,400 bytes per requested tile. With checkpoints this buffer
only needs to hold one shard at a time.

The 1,174-tile Alpine example above used six shards, one GDAL reader,
four encoders, a 512 MiB GDAL cache and the default `rough` profile.
Two runs in opposite order produced the following results. Memory is
the peak RSS of the Python builder, excluding the Rust workers.

| Build | Elapsed, first and second runs | Peak RSS | Precision decisions | Windows |
| --- | ---: | ---: | ---: | ---: |
| Direct | 24.7 s / 21.3 s | 906–909 MiB | 1,312 | 4 |
| New checkpoints, separate readers per shard | 50.6 s / 35.9 s | 714 MiB | 1,668 | 16 |
| New checkpoints, shared readers and plans | 22.6 s / 19.3 s | 976–981 MiB | 1,312 | 9 |

All archives matched byte for byte. Replaying all six checkpoints took
0.41 s without creating a warp. A separate recovery test used two readers
with three valid shards, two absent and one truncated. It rebuilt only
the three affected shards and reproduced the same 39,735,755 bytes.

### Archive assembly

The builder streams each unique compressed tile to a temporary file on
the output filesystem. It compares bytes on matching hash and length,
stores flat heights directly in the directory, then writes the directory,
content keys and unique payloads in Hilbert order. The first occurrence in
that order determines the offset, regardless of worker or shard order.
The output replaces the previous pack only after the write succeeds.

Allow about twice the new pack size in free space beside the output
for staged payloads and the new file, plus any checkpoints and temporary
height samples. Assembly keeps tile metadata and bounded buffers in RAM.
Checkpoint validation reads up to 1 MiB at a time before replaying records.

On the 1,174-tile example, reassembling the six existing shards reduced
peak process memory from 216 MiB to 88 MiB. A separate assembly test
used 16,384 distinct synthetic 32 KiB payloads in shuffled order. Peak
process memory fell from 1,622 MiB to 86 MiB. Both outputs matched their
previous versions byte for byte. These measurements exclude terrain
generation, which still needs memory for the GDAL windows.

### Switzerland and neighbouring regions

This benchmark covers 3.6–13.1° E and 43.6–50.6° N at z10–12. All 88
Copernicus GLO-30 rasters (N43–50, E003–013) are real inputs, including
the margins for planning and filtering. The rectangular pack includes
parts of several countries.

The [Copernicus COG documentation](https://copernicus-dem-30m.s3.amazonaws.com/readme.html)
explains the sample spacing and removal of the shared south and east
edges. N50 has 2,400 columns per degree, while N43–49 have 3,600.
Every input has 3,600 rows. GDAL's default mosaic would average the
pixel widths and change the sampling throughout the region.

Pass the original GeoTIFFs together. The builder recognises one-degree
EPSG:4326 point grids by the GLO-30 dimensions for their latitude,
pixel spacing and position of the north-west sample centre. If the
entire set matches and has several spacings, the finest grids stay
unchanged. For each coarser latitude row the builder first joins the
files across longitude boundaries, then uses a virtual Lanczos warp to
align that row to the finest input spacing. In this example only N50
needs interpolation. Gaps remain missing and the builder still rejects
missing heights in requested tiles. Single-spacing sets and other source
formats continue through the ordinary GDAL mosaic path.

With all 88 GeoTIFFs in `$DEM`, run the following in Bash after building
the release encoder and Wasm decoder. Keep roughly 6 GB free for the
temporary samples, staged payloads and archive, in addition to the inputs
and the copy served by Dune.

```bash
work=_build-relief/swiss
mkdir -p "$work"
TMPDIR="$PWD/$work" GDAL_CACHEMAX=512 python3 dem-rs/build.py \
  --bbox 3.6 43.6 13.1 50.6 --step rough --jobs 4 --out web/data/swiss-region.dempack \
  "$DEM"/Copernicus_DSM_COG_10_N{43..50}_00_E0{03..13}_00_DEM.tif
node dem-rs/tests/regional.mjs web/data/swiss-region.dempack
node dem-rs/tests/paging.mjs web/data/swiss-region.dempack
dune build --build-dir _build-web @web/site
node web/test/relief.mjs _build-web/default/web data/swiss-region.dempack
```

The regional check verifies page and payload hashes, decodes every
non-flat run with the viewer's Wasm module and compares all 4×260
samples across each join, including inline constant heights. Only
unpaired strips need to stay in memory. The first run exposed one
mismatch on the z11 boundary between columns 1071 and 1072 in row 703.
GDAL returned 119.12501 and 119.12499 m for the same position in two
large windows. The builder now reads each virtual warp block with
fixed bounds so both windows see the same value before rounding.

Using the 88 original files produced a byte-for-byte match with the
archive built using a manually aligned N50 strip. A six-tile test across
50° N (`--bbox 7.98 49.98 8.02 50.02`) also gave identical bytes with
manual alignment, automatic alignment, checkpointing and checkpoint replay.

| Full regional build | Elapsed | Peak summed RSS |
| --- | ---: | ---: |
| Original GeoTIFFs, one reader | 301 s | 1,792 MiB |
| Original GeoTIFFs, two readers | 272 s | 2,161 MiB |
| Manually prepared N50 strip, one reader | 239 s | 1,765 MiB |

These are single runs with GDAL 3.13 and four encoder workers. They
exclude downloading inputs and, for the manual case, preparing the strip.
The timing difference does not isolate the cost of alignment. Memory
was sampled every 100 ms across the builder and its workers, counting
shared pages once per process.

The two-reader archive also matched byte for byte. To check the timing
gap, a smaller 69-tile build crossing 50° N (`--bbox 7.89 49.85 8.35 50.2`)
ran in the order prepared, automatic, automatic with two readers, then
in reverse. All six archives matched. Mean elapsed times were 8.90 s,
8.13 s and 7.94 s respectively. The two automatic runs with one reader
spent 7.45 s on average opening the warp and reading its window, including
0.10 s to set up the warp. The earlier slowdown with automatic alignment
did not repeat here. A second reader raised mean CPU time from 9.13 s
to 13.29 s for little elapsed time benefit on this small region.

All eight payloads from an independent build at
`--bbox 8.42 48.97 8.46 48.99` matched the larger pack.

| Zoom | Tiles | Inline constants | Split tiles | Exact joins | Across pages |
| --- | ---: | ---: | ---: | ---: | ---: |
| 10 | 840 | 21 | 346 | 1,622 | 104 |
| 11 | 3,245 | 100 | 1,062 | 6,376 | 443 |
| 12 | 12,980 | 462 | 5,615 | 25,732 | 2,018 |
| Total | 17,065 | 583 | 7,023 | 33,730 | 2,565 |

The archive used 561,031,143 bytes, including a 597,764-byte directory
with 65 leaves. This is 3.89 bits per 260×260 grid sample or 4.11×
smaller than raw uint16 grids. A tighter rectangle around Switzerland
(`5.9 45.8 10.5 47.9`) repacked the same 2,561 tiles into 88,638,119
bytes. Neither rectangle clips to national boundaries.

The Steg view at 800×600 fetched 75,625 bytes in four requests (64-byte
header, 2,144-byte prefix, one 9,216-byte leaf and 64,201 bytes for two
adjacent tiles). With a local server and headless Chrome using SwiftShader,
36 jumps to different z12 pages took 107 ms median and 162 ms p95 from
`setView` to `settled`. This measures view changes with terrain and the
Liechtenstein vector fixture, including time waiting for the worker.
It does not measure continuous frame rate or a full regional vector map.
With four GPU slots and 32 cached leaves, returning to Steg needed no
network request. Pinning three pages and four blobs preserved the same
pixels after reducing the cache budget to zero and stopping the server.

### Swiss overview at z6–12

The tighter Swiss rectangle fits in a single z6 tile. That tile covers
5.625–11.25° E and approximately 45.09–48.92° N before filter margins.
At z12 resolution the full window would be 16,893×16,893 samples,
over 1 GiB for the float32 grid alone. The builder splits this tile
twice, generating the z8–12 levels in 16 smaller windows and reducing
them to z7 and z6. Planning neighbours can require additional windows.

With the same 88 input files as above, run

```bash
GDAL_CACHEMAX=512 python3 dem-rs/build.py \
  --bbox 5.9 45.8 10.5 47.9 --min-zoom 6 --max-zoom 12 \
  --jobs 4 --warp-jobs 2 --out web/data/swiss-wide.dempack \
  "$DEM"/Copernicus_DSM_COG_10_N{43..50}_00_E0{03..13}_00_DEM.tif
python3 dem-rs/extract.py web/data/swiss-wide.dempack \
  --bbox 5.9 45.8 10.5 47.9 --sizes
dune build --build-dir _build-web @web/site
node web/test/relief.mjs _build-web/default/web data/swiss-wide.dempack
```

| Stored zooms | Tiles | Pack bytes |
| --- | ---: | ---: |
| z10–12 | 2,561 | 88,638,119 |
| z6–12 | 2,613 | 91,184,749 |

The four overview levels added 2,546,630 bytes (2.87%). Extracting
z10–12 reproduced the original Swiss pack byte for byte. All 5,042
tile joins matched, including those with inline heights. The wider
build took 269 s in one run with a peak builder RSS of 1,526 MiB,
excluding encoder processes. The adaptive sample buffer used about
707 MB of temporary disk space.

At 800×600 centred on 8.2° E, 46.84° N with the default GPU cache,
the z10–12 pack hid relief at z6, z7 and z8. The wider pack showed
one, four and twelve terrain tiles respectively. At z6 the terrain
covers only the single tile in the pack. The browser test uses the
Liechtenstein vector fixture and checks terrain while zooming in and
back out. The Steg offline download pinned eight DEM payloads.

### Extracting a smaller offline pack

Once you have a regional pack, use Python 3 alone to copy the tiles
covering a smaller rectangle. For example, to reproduce the Swiss
rectangle above, run

```sh
python3 dem-rs/extract.py web/data/swiss-region.dempack \
  --bbox 5.9 45.8 10.5 47.9 --out web/data/swiss-core.dempack
```

By default the extract keeps every zoom in the source. Use `--min-zoom`
and `--max-zoom` to narrow that range. The bounds select whole tiles
at each zoom, just as in `build.py`. The extractor preserves inline
heights and copies each distinct compressed payload once, including its
original overlap samples. It needs no GeoTIFFs, GDAL or encoder.

To compare storage requirements before extracting, replace `--out FILE`
with `--sizes`. For example, run

```sh
python3 dem-rs/extract.py web/data/swiss-region.dempack \
  --bbox 5.9 45.8 10.5 47.9 --sizes
```

Each row gives the exact size of a complete pack from the selected
minimum zoom through the indicated maximum. For this rectangle, all
three totals matched the files written by the extractor.

| Zooms | Tiles | Unique payloads | Directory bytes | Terrain bytes | Pack bytes |
| --- | ---: | ---: | ---: | ---: | ---: |
| z10 | 140 | 140 | 4,560 | 5,733,764 | 5,738,324 |
| z10–11 | 653 | 653 | 21,008 | 24,163,883 | 24,184,891 |
| z10–12 | 2,561 | 2,556 | 82,080 | 88,556,039 | 88,638,119 |

The preview uses the same layout calculation as the writer, including
inline heights, shared payloads, and the change to a paged directory
above 16,384 tiles. It reads only directory data and creates no files.
Payload checksums are verified when writing the extract.

Both current directory formats are supported. The extractor reads the
full directory of a small pack. For a paged pack it reads the root and
only the leaves intersecting the requested tile IDs. It verifies those
leaves and the copied payloads against their stored hashes. Legacy packs
without hashes are unsupported. Missing tiles, failed checks and write
errors leave any previous output in place. Allow space for the new pack
beside the output while it is being written.

Extracting the entire 17,065-tile region reproduced the original file
byte for byte. An eight-tile extract at `8.42 48.97 8.46 48.99` also
matched the independent build from the original GeoTIFFs.

### Combining terrain packs

Repeat `dem=` in the viewer URL to combine a coarse base with local
detail. At the selected zoom each pack contributes at its finest level
up to that zoom. Packs starting above it are skipped. The finest tile
covering each cell wins, with ties going to the first URL. An inline
constant height masks lower layers without using a texture slot.

For example, the following fixture splits `swiss-wide.dempack` into
a z6–11 base and two overlapping z12 extracts around Liechtenstein.
It also writes a northern extract for an inside corner test and a
one-tile constant overlay.

```sh
PYTHONPATH=dem-rs python3 dem-rs/tests/stack.py web/data
dem-rs/build-wasm.sh
dune build --build-dir _build-web @web/site
web/serve.sh
```

Open [Steg with both extracts](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/swiss-west.dempack&dem=data/swiss-east.dempack&dem=data/swiss-base.dempack&view=9.568,47.119,14.4&routing=0)
or [the edge of the western extract](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/swiss-west.dempack&dem=data/swiss-base.dempack&view=9.568,47.119,14.4&routing=0).
The second view draws z12 terrain on the west and a quadrant of a
z11 tile on the east. Each cell draws once. Contour numbers are drawn
only in the cell containing their anchor.

Where detail ends over a continuous coarser layer, the shader blends
elevations over 12 base texels (24, 48 or 96 detail texels for zoom
gaps of one, two or three). This is about 620 m for a z11 base near
Steg. The width is capped at 128 detail texels for larger gaps so
opposite ramps cannot overlap. A cubic smoothstep reaches the base
with zero weight derivative.
Hillshade and contour widths use the derivative of the blended surface,
including the slope introduced by the changing weight. The shader
samples the base only inside the transition. Equal-resolution neighbours
from separate packs keep their original detail, as do boundaries without
an underlying surface. Each cell blends with at most one coarser level.
This assumes compatible elevations and aligned grids across packs.

For contour numbers the worker repeats the crossing search on boundary
tiles once both surfaces arrive. Projection, tangents and straight spans
use the same blended spline and derivatives as the shader. Placement and
collision checks are unchanged. With contour labels enabled, stacks with
different maximum zooms retain the compressed bytes of resident tiles so
the worker can reconstruct both grids without extra network requests.
The viewer caches the results by detail payload, parent payload, parent
coordinates, scale and edge mask. Panning or overzooming the same tile
reuses these candidates. Rebuild `dem.wasm` for the new label exports.

The viewer checks all eight neighbours, including those outside the
viewport, so the transition stays fixed while panning. A diagonal contact
rounds an inside corner. `__map.demStats().blended` counts cells drawn with
a transition mask, even when its feathered strip is off screen.
`blendedLabels` counts displayed numbers inside the strip and `blendJobs`
counts cumulative worker requests for blended candidates.

Each pack opens its own directory and worker. The GPU cache, upload
budget and request limit are shared. Blob indices are local to a pack,
so equal numbers in different directories cannot overwrite each other.
On a zoom-in, a resident parent from another pack can cover a cell
while its detail loads.

Run `node dem-rs/tests/blended.mjs web/data` to check anchor positions,
gradients and tangents against an independent double-precision spline.
Append the scalar Wasm path to compare both builds.
Run `node web/test/terrain_stack.mjs _build-web/default/web` with these
fixtures and the paged `swiss-region.dempack`. At Steg the western and
eastern extracts share one visible z12 tile. In either URL order the
two extracts together reproduce the original pack's pixels. The
offline download needs eight distinct terrain payloads across the
three packs, including the six coarser levels.

### Steg LiDAR overlay

The [2026 swissALTI3D release](https://www.swisstopo.admin.ch/en/height-model-swissalti3d-update-20260928)
includes Liechtenstein. This fixture uses the [2 m bare-earth model](https://www.swisstopo.admin.ch/en/height-model-swissalti3d)
from the Federal Office of Topography swisstopo (©swisstopo), with the
Copernicus credits above. Keep the [source attribution](https://www.swisstopo.admin.ch/en/terms-of-use-free-geodata-and-geoservices)
with the derived pack and any published maps.

Start with the Liechtenstein map, the Swiss z6–12 pack above and the
release encoder. The first command needs Python 3.11+, NumPy, GDAL with
PROJ and curl. It caches 40 GeoTIFFs from the federal STAC catalogue
and two [PROJ grids](https://cdn.proj.org/) under the build directory.
The source checksums come from STAC and the grid checksums are pinned.
The script converts LV95/LN02 heights to EGM2008 on the original 2 m
grid. The measured correction was −0.434 to −0.108 m. The resulting
GeoTIFF carries the horizontal CRS only so the warp in `build.py` leaves
the corrected heights alone.

```sh
cargo build --offline --release --manifest-path dem-rs/Cargo.toml
python3 dem-rs/tests/steg.py _build-relief/lidar
python3 dem-rs/build.py --min-zoom 13 --max-zoom 15 \
  --bbox 9.537 47.101 9.579 47.159 --out web/data/steg-lidar.dempack \
  _build-relief/lidar/steg-egm2008.tif
python3 dem-rs/overlay.py web/data/swiss-wide.dempack web/data/steg-lidar.dempack \
  --bbox 9.537 47.101 9.579 47.159 --out web/data/steg-overlay.dempack
dem-rs/build-wasm.sh
dune build --build-dir _build-web @web/site
node dem-rs/tests/pack.mjs web/data/steg-overlay.dempack
node dem-rs/tests/lidar.mjs web/data
node web/test/lidar.mjs _build-web/default/web _build-relief/lidar/overrides
```

Open [the interior](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/steg-overlay.dempack&dem=data/swiss-wide.dempack&view=9.55810546875,47.123,16.3&routing=0)
or [the eastern boundary](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/steg-overlay.dempack&dem=data/swiss-wide.dempack&view=9.580078125,47.119,16.3&routing=0).
The two z13 tiles, eight z14 tiles and 32 z15 tiles cover the same
rectangle, about 3.3 × 6.7 km. All 63 shared edges matched exactly,
including 22 with different precision. The original detail pack
occupies 1,077,174 bytes. Adding three overrides increased it to
1,230,204 bytes (+14.2%). All 42 detail payloads remain byte-identical.

**Lower-zoom overrides.** `overlay.py` reads the exact base heights
from the archive and reduces the lowest detail grid with the builder's
binomial filter. The new pack holds both the original detail and one to
three lower zooms (`--levels`, default 3). The detail share increases
quadratically towards full strength, with weights 5/9, 8/9 and 1 at
z10, z11 and z12 in this example. The spatial transition is applied
inside the detail rectangle. Beyond it and along each outer four-sample
overlap the base samples remain exact, including the uncovered western
half of Steg's z12 parent. The converter requires a common rectangular
footprint at all detail levels, a base ending immediately below them,
and base heights representable on the 0.25 m grid.

Mount the extended pack **first** to win equal-zoom ties. Regenerate it
if the underlying base changes. The z13–15 shader and label worker
both use 12 base texels, about 312 m at Steg, so the strip stays in the
same place as detail increases. Only one detail tile on each side of the
rectangle is needed. Opening the detail pack alone omits this runtime
blend.

The 960 × 640 browser check verified URL priority at z12 and pixel-exact
detail inside the z15 overlay. Pinning the boundary view took 15 terrain
payloads and reproduced the same pixels with the server stopped.
At the eastern boundary the mean absolute RGB difference from the base
on the final detail column fell from 15.50 to 0.13 on a 0–255 scale
with feathering enabled. This comparison uses zoom 16.3 with labels off.

**Changes between zooms.** The test compares decoded cubic surfaces
at 131,072 fixed z13 texel centres. The baseline uses the detail-only
pack over Copernicus and the original 24-detail-texel ramp. The updated
stack uses the three overrides and a fixed ground width. These values
measure changes in the rendered elevation at the same ground positions.
They do not measure error against surveyed elevations.

| Level change | Median absolute, before → after (m) | 95th percentile absolute, before → after (m) |
| --- | ---: | ---: |
| z9 → z10 | 10.83 → 11.92 | 37.22 → 35.54 |
| z10 → z11 | 4.80 → 5.68 | 18.69 → 19.47 |
| z11 → z12 | 2.47 → 2.44 | 9.33 → 10.18 |
| z12 → z13 | 4.98 → 0.79 | 23.16 → 4.53 |
| z13 → z14 | 0.55 → 0.37 | 6.17 → 2.45 |
| z14 → z15 | 0.26 → 0.18 | 3.35 → 1.35 |

The median change increases at the two lowest transitions. Using full
strength from z10 raised the z9 → z10 median to 13.65 m. A linear ramp
kept that median at 11.35 m but raised the z11 → z12 median to 3.27 m.
The current curve favours continuity at the higher zooms.

**Blending before reduction.** The Steg experiment below changes only
the three overrides. It starts with either the same decoded z13 samples
as `overlay.py` or the unquantized z15 warp of the 2 m source. Both use
the centred binomial filter and the same 312 m spatial ramp. The viewer
still blends the original 42 detail tiles once at z13–15.

The height variant filters the blended heights. Full uses the same
heights without the quadratic zoom ramp. Residual filters the weighted
difference from the z12 Copernicus spline and adds it to each archived
parent. Weighted filters the coverage and the coverage times LiDAR
height separately, filling the remaining share with the parent.

These are p95 absolute changes in metres. The last column isolates the
34,560 positions inside the spatial ramp at the z12 → z13 transition.

| Method and input | Pack bytes | 9 → 10 | 10 → 11 | 11 → 12 | 12 → 13 | 12 → 13 edge |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Current, z13 | 1,230,204 | 35.54 | 19.47 | 10.18 | 4.53 | 3.44 |
| Height, z13 | 1,229,905 | 35.52 | 19.41 | 9.96 | 4.71 | 4.35 |
| Height, z15 | 1,229,883 | 35.51 | 19.39 | 9.94 | 4.73 | 4.45 |
| Full, z13 | 1,229,914 | 36.71 | 19.51 | 9.69 | 4.71 | 4.35 |
| Full, z15 | 1,229,893 | 36.70 | 19.50 | 9.66 | 4.73 | 4.45 |
| Residual, z13 | 1,232,731 | 35.93 | 20.42 | 11.24 | 3.66 | 2.72 |
| Residual, z15 | 1,232,862 | 35.96 | 20.52 | 11.37 | 3.73 | 2.80 |
| Weighted, z13 | 1,230,203 | 35.51 | 19.49 | 10.20 | 4.54 | 3.47 |
| Weighted, z15 | 1,230,189 | 35.51 | 19.49 | 10.19 | 4.54 | 3.51 |

With the same z13 input, filtering blended heights changes the edge
p95 by +0.91 m and leaves the interior p95 at 4.83 m. The residual
improves both zones but increases the p95 at all three earlier zoom
changes. Keep the existing overrides for this rectangular fixture.
This experiment does not cover irregular masks or holes.

```sh
bench=_build-relief/lidar/first
python3 dem-rs/tests/blend_first.py web/data _build-relief/lidar/steg-egm2008.tif "$bench"
for pack in web/data/steg-overlay.dempack "$bench"/*.dempack; do
  echo "$pack"
  node dem-rs/tests/lidar.mjs web/data "$pack"
  node dem-rs/tests/pack.mjs "$pack"
done
cp "$bench/steg-height-15.dempack" "$bench/steg-residual-13.dempack" web/data/
dune build --build-dir _build-web @web/site
for pack in steg-height-15 steg-residual-13; do
  node web/test/lidar.mjs _build-web/default/web "$bench/$pack" "$pack"
done
```

### LiDAR coverage with holes

Use `dem-rs/masked.py` when the original elevation rasters have irregular
coverage. Supply single-band DEMs in metres with the base's height datum
and mark missing elevations as NoData. Zero is a valid height. The mask
comes from finite samples after the finest GDAL warp, so gaps smaller
than that sampling grid can disappear. The ordinary `build.py` still
rejects missing data.

The archive covers whole tiles at the first zoom above the base and
all their descendants through `--max-zoom` (one to three detail levels,
up to z15). It includes one to three lower overrides (`--levels`).
Mount it first, alongside the exact base used to build it. By default,
fully uncovered detail tiles inside the rectangle store a fallback
surface. Use `--sparse` to leave those cells to the base pack.

The builder computes Euclidean distance to missing vertices with a halo
around each processing window. The smoothstep fade uses `--feather` in
first-detail texels (1–32, default 24, about 312 m at Steg). Every zoom
samples this same distance field. The low-pass filter averages only
valid heights. At a missing vertex the lower overrides keep the archived
parent coefficient. Higher zooms use cubic subdivision of the base
coefficients to reproduce its spline before quantization. The internal
fade is baked into the heights used by both shading and labels. The
viewer still handles the outer rectangle. No extra mask downloads are
needed.

Reproduce the test by cutting a circular hole and an irregular western
notch in a copy of the Steg source prepared above.

```sh
python3 dem-rs/tests/steg_gaps.py _build-relief/lidar/steg-egm2008.tif _build-relief/lidar/steg-gaps.tif
python3 dem-rs/masked.py web/data/swiss-wide.dempack _build-relief/lidar/steg-gaps.tif \
  --bbox 9.537 47.101 9.579 47.159 --max-zoom 15 --feather 24 --out web/data/steg-masked.dempack
node dem-rs/tests/pack.mjs web/data/steg-masked.dempack
node dem-rs/tests/lidar.mjs web/data steg-masked --gaps
dune build --build-dir _build-web @web/site
node web/test/lidar.mjs _build-web/default/web _build-relief/lidar/masked steg-masked
```

The [hole](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/steg-masked.dempack&dem=data/swiss-wide.dempack&view=9.55810546875,47.12995075666305,16.3&routing=0)
crosses four tiles at z14 and z15. At 5,148 positions safely inside
the two gaps, the decoded detail splines differed from the archived
z12 spline by 1.80–1.88 cm RMS across z13–15, with a maximum of
4.73 cm. These are fallback reproduction errors. The test makes no
claim about survey accuracy. All 63 shared edges matched exactly,
including 26 between different steps. The pinned hole, overview and
outer boundary reproduced their online pixels with the server stopped.

Using 0.125 m precision throughout every tile touched by the fade took
1,325,888 bytes. Applying that precision to 65 × 65 blocks containing
missing vertices and 0.25 m to other blocks in the ramp reduced the
same fixture to 1,223,323 bytes. With the intact source all 42 detail
payloads matched the original pack. The overrides can differ slightly
because this builder reduces the unquantized source.

#### Sparse overlays

`masked.py --sparse` omits detail tiles whose 256 × 256 core contains
no covered vertex. It also skips lower overrides with no contribution
or changes smaller than half a 0.25 m step everywhere. The test applies
independently at each zoom. An empty child still contributes its filter
margins to nearby parents. A wholly empty build fails without replacing
the previous output.

The viewer fills omitted cells directly from the mounted base. Along
their edges the shader and contour worker use a two-detail-texel
smoothstep to match the base height and slope after quantization. This
keeps the existing wide distance fade in the terrain. The outer pack
perimeter still gets the usual 12-base-texel transition.

Sparse DEMPACK1 archives use bytes 56–63 of the header for four
little-endian unsigned 16-bit integers. They give the original left,
top, exclusive right and exclusive bottom tile coordinates at the
maximum zoom. All zeros retain the previous behaviour. Both resident
and paged directories carry this field. `extract.py` clips the rectangle
to the requested area and adjusts it for a lower maximum zoom. Older
readers reject nonzero values here, so rebuild the viewer and Wasm
before enabling sparse output. The default dense format is unchanged.

To compare identical terrain with and without omitted tiles, enlarge
the synthetic gaps in the Steg fixture.

```sh
python3 dem-rs/tests/steg_gaps.py --large _build-relief/lidar/steg-egm2008.tif _build-relief/lidar/large.tif
python3 dem-rs/masked.py web/data/swiss-wide.dempack _build-relief/lidar/large.tif \
  --bbox 9.537 47.101 9.579 47.159 --out web/data/steg-dense.dempack
python3 dem-rs/masked.py web/data/swiss-wide.dempack _build-relief/lidar/large.tif \
  --bbox 9.537 47.101 9.579 47.159 --sparse --out web/data/steg-sparse.dempack
dem-rs/build-wasm.sh
node dem-rs/tests/pack.mjs web/data/steg-sparse.dempack
node dem-rs/tests/lidar.mjs web/data steg-sparse --sparse
dune build --build-dir _build-web @web/site
node web/test/lidar.mjs _build-web/default/web _build-relief/lidar/sparse steg-sparse
```

The sparse fixture omitted one z14 and eight z15 cells. It took
983,643 bytes versus 1,149,706 bytes for the dense version (14.4% less).
All 36 retained payloads were byte-identical and all 41 shared edges
matched exactly. Across the 14 new contacts with the base the maximum
height difference before the short transition was 5.31 cm.

At the [north rim](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/steg-sparse.dempack&dem=data/swiss-wide.dempack&view=9.55810546875,47.137424646293844,16.3&routing=0)
the retained side outside the transition matched the dense render
pixel for pixel with labels disabled. The omitted side differed from
a standalone base draw by 0.073 on average per RGBA channel on a
0–255 scale. With labels enabled, the overview, perimeter, rim and
hole all reproduced their online pixels with the server stopped.

#### Full Steg source coverage

The following build uses all 40 km² of the original 2 m raster. Its
edges fall inside a 3 × 4 rectangle of z13 tiles, so this test exercises
the source boundary without cutting any artificial holes. Both output
packs use the same rectangle and inputs.

```sh
cargo build --offline --release --manifest-path dem-rs/Cargo.toml
dir=_build-relief/lidar
python3 dem-rs/masked.py web/data/swiss-wide.dempack "$dir/steg-egm2008.tif" \
  --bbox 9.52 47.09 9.60 47.17 --warp-jobs 2 --jobs 4 --out "$dir/region-dense.dempack"
python3 dem-rs/masked.py web/data/swiss-wide.dempack "$dir/steg-egm2008.tif" \
  --bbox 9.52 47.09 9.60 47.17 --warp-jobs 2 --jobs 4 --sparse --out "$dir/region-sparse.dempack"
node dem-rs/tests/pack.mjs "$dir/region-sparse.dempack" "$dir/region-dense.dempack"
```

| Output | Tiles | Pack bytes | Exact shared edges |
| --- | ---: | ---: | ---: |
| Dense | 261 | 5,487,412 | 463/463 |
| Sparse | 115 | 3,037,223 | 186/186 |

Omitting 24 z14 and 122 z15 tiles saved 44.7% on this extent. All
retained payloads matched the dense build byte for byte. The saving
depends on how much of the tile rectangle the source covers.

The masked builder uses the same persistent encoders and optional
parallel GDAL readers as `build.py`. For radii above four finest-grid
texels the native encoder computes exact squared Euclidean distances
in two linear passes. The builder still applies the same smoothstep.
Rebuild the release binary before using this path.

On the local test machine, three alternating sparse builds took a
median 8.84 s with the previous builder and 5.35 s with two readers
and four encoders. Peak resident memory across the runs rose from
291 to 310 MiB. The default uses one reader to limit memory use.
One, two and four readers produced identical archives.

#### Resuming a regional LiDAR overlay

Pass `--shard-dir` to `masked.py` and rerun the same command after an
interruption or a source update. Worker counts can change between runs.
The builder replaces the output only after the new archive is complete.
Both dense and sparse builds support checkpoints.

This example uses 183 km² of 2 m swissALTI3D 2026 data ©swisstopo in the
Rhine Valley. The preparation step needs Python 3.11+ and the same GDAL
and PROJ setup as the Steg example. It verifies the downloads, converts
LN02 to EGM2008 and writes one corrected GeoTIFF per square kilometre.

```sh
cargo build --offline --release --manifest-path dem-rs/Cargo.toml
dir=_build-relief/lidar
python3 dem-rs/tests/steg.py "$dir" --rhine
python3 dem-rs/masked.py web/data/swiss-wide.dempack "$dir"/rhine/*.tif \
  --bbox 9.40 47.06 9.62 47.20 --sparse --warp-jobs 2 --jobs 4 \
  --shard-dir "$dir/rhine-cache" --out "$dir/rhine-resume.dempack"
node dem-rs/tests/pack.mjs "$dir/rhine-resume.dempack"
python3 dem-rs/tests/rhine.py web/data/swiss-wide.dempack "$dir"
```

The last command checks interruption and incremental updates in a
temporary directory. It raises the valid heights of a copy of source
2756-1221 by 2 m and compares the result with a fresh build of that
modified dataset. Local timings from one run exclude source preparation.

| Build | Elapsed | z13 patches reused | Encoded tiles reused |
| --- | ---: | ---: | ---: |
| Clean | 13.60 s | 0 | 0 |
| Resume after eight patches, time remaining | 13.22 s | 8 | 0 |
| Unchanged | 1.51 s | 36 | 424 |
| One source updated | 4.80 s | 32 | 410 |
| Clean after update | 14.75 s | 0 | 0 |

Both resumed and unchanged outputs matched the original 9,932,115-byte
pack byte for byte. All 767 shared edges were exact. The incremental
output matched the 9,933,599-byte clean rebuild of the changed inputs.
Building the eastern and western halves separately at longitude
9.4921875° and then requesting the full bounds reused all 36 patches
and 409 encoded tiles. The assembled archive also matched the clean build.
Separate command-line runs peaked at 553 MiB resident memory for a clean
build and 119 MiB for an unchanged build.

Use a dedicated local directory per dataset. This run used 154 MB of
checkpoints in addition to temporary build space. Only the `.dempack`
is needed by the viewer. Old coordinates are retained until you remove
the cache. Each record is replaced atomically and checked on read.
Missing or damaged records are rebuilt.

* Each first-detail patch stores the unrounded grids, precision plans
  and filter inputs for that patch and its descendants. To prepare a
  region in pieces, keep the same ordered sources and cache, then run
  once with the full bounds. The builder recomputes shared-edge rounding
  across the assembled region.
* Lower zoom overrides depend on the base payload, bounds and nearby
  filter inputs. Encoded tiles are reused only when the rounded samples
  and precision settings still match.
* Every run hashes the input files, including sidecars reported by GDAL.
  Aligned north-up GeoTIFFs in EPSG:2056, 3857 or 4326 support local
  invalidation with a margin for filtering and feathering. Other layouts
  use the entire ordered source list as a dependency. A change to the
  mosaic geometry, builder or encoder can invalidate every patch.
  Splitting the source into files limits the cost of a local edit.

### Building adjoining regions

Use the same ordered source mosaic, maximum zoom, encoder settings and
GDAL version for all regions. Split on tile boundaries at the minimum
zoom to avoid duplicate tiles. The builder anchors the virtual warp to
the world grid so that changing the bounds leaves the resampling grid
and GDAL blocks unchanged.

The planning pass automatically includes a one-tile ring at every zoom.
Each side of a join can see the other side's precision, including the
diagonal neighbours of a four-way corner. Only requested tiles count
towards the archive limit and appear in the output. Missing samples in a
requested tile remain an error. The planner skips incomplete neighbours
outside the requested area. If cropping the source files separately,
retain enough data for the full neighbouring tiles and filter margins
along each join. Without that coverage the two sides can disagree.

The 1,174-tile example above was split at longitude `9.4921875` and
latitude `47.04018214480666` (z10 column 539 and row 360). Before the
change, 72 of 106 cross-region edges differed, by up to 1 m. With the
same six inputs for each build, all 1,174 tile payloads matched the
single build byte for byte, including the two inline constant tiles.
All 2,242 overlaps matched. To check a disjoint partition against its
reference pack, run

```sh
node dem-rs/tests/regions.mjs all.dempack nw.dempack ne.dempack sw.dempack se.dempack
```

### Precision within a tile

Use `--step blocks` to select spacing independently for each of 16
disjoint 65×65 blocks. The threshold is four steps of rise per texel
at 85% of each block's core vertices, with steps of 0.25, 0.5 or 1 m.
For `--step blocks2`, the threshold rises to 90% and the choices include
2 m. The outer four samples use the coarsest spacing of all touching
blocks, including diagonal neighbours at tile corners. Half a step
bounds the rounding error using that shared spacing.

For example, replace the output argument in the Liechtenstein
build with `--step blocks --out web/data/liechtenstein-blocks.dempack`
and open [Steg with block precision](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/liechtenstein-blocks.dempack&view=9.568,47.119,14.4&routing=0).
Rebuild `dem.wasm` before using these modes. The updated decoder also
reads existing packs. Tiles using a single step retain the original
D1 encoding.

Mixed tiles use a local D1 extension (flags `0x44`). The header step is
the finest spacing. The base is the rounded minimum floored to a multiple
of the coarsest spacing. Bytes 6–7 store the minimum sample relative to
that base in fine units. Bytes 20–23 hold 16 two-bit shifts in little-endian
order, starting with the top-left block in the low bits and moving across
rows. Each local step is the header step times two raised to its shift.

Each block starts with a bit. Zero introduces a constant 16-bit sample
in local units. One introduces a 13-bit band mask followed by ordinary
D1 bands with a bias of `tile_bias >> shift`. Each transform operates on
local integers and reduces 65 → 33 → 17 → 9 → 5. Only the end of the tile
is byte-padded. Decoding reuses 4,225 scratch integers per block, shifts
the output back to fine units and writes directly into the same 260×260
texture. The Wasm arena retains capacity for whole-tile decoding.

### Hybrid selection

`--step hybrid` uses the 1 m block rule and `--step hybrid2` uses the
2 m rule. Both compare the 16 target steps with the whole-tile adaptive
step during the first pass. A uniform target always uses one transform
at that spacing. For mixed targets, choose a `--hybrid-policy` from
the following table. One doubling means one block moving from 0.25 to
0.5 m, for example. A move from 0.25 to 1 m counts twice.

| Policy | When to split a mixed tile |
| --- | --- |
| `balanced` (default for hybrid modes) | At least four doublings across coarser blocks |
| `size` | At least one net doubling after subtracting refinements |
| `valleys` | Same as balanced, plus any 1 m tile containing a 0.25 m block |

The first pass records 16 effective steps for every tile, repeating the
whole-tile spacing when necessary. The second pass rounds each shared
65×4 strip and each 4×4 corner using all incident steps, then encodes
once. This uses the existing D1 formats.

`--step rough` starts with `--step hybrid2 --hybrid-policy valleys`.
Before rounding overlaps, it applies the [lowland roughness rule](#lowland-precision-and-contour-changes)
to each z12 block, even in a tile initially assigned a single step.
Other zooms keep the hybrid plan. To change the selection policy, use
`--step hybrid` or `--step hybrid2` explicitly. Neither applies roughness.

To preview the four-doubling rule, use `--step hybrid2` and
`--out web/data/liechtenstein-hybrid2.dempack` in the example above.
The [Steg view](http://127.0.0.1:8000/?map=data/liechtenstein.map&dem=data/liechtenstein-hybrid2.dempack&view=9.568,47.119,14.4&routing=0)
took 66,365 bytes in three cold requests. For the 0.5 m peak error
bound with valley protection use `--step hybrid --hybrid-policy valleys`.

### D1 compression benchmark

Run the following on an existing pack with Node 22+ after building the Wasm
decoder. The benchmark reports payload sizes, warm decoding time including
both JS copies, and contour candidate extraction time. The pack test checks
the actual local steps, all shared samples between non-flat neighbours,
and label placement on the reconstructed spline.

```sh
node dem-rs/bench.mjs web/data/liechtenstein-blocks.dempack
node dem-rs/tests/pack.mjs web/data/liechtenstein-blocks.dempack
```

The Wasm build uses SIMD128 by default. For a scalar-only deployment
run `SIMD=0 dem-rs/build-wasm.sh`. To compare both builds and check
sample and label parity, first build the native release encoder and run

```sh
SIMD=0 dem-rs/build-wasm.sh dem-rs/target/scalar.wasm
dem-rs/build-wasm.sh
node dem-rs/tests/decoders.mjs web/data/liechtenstein-blocks.dempack \
  dem-rs/target/scalar.wasm web/data/dem.wasm
```

### Comparing vertical steps against the source

Run this from the repository root with the two example GeoTIFFs. The
comparison encodes and decodes each tile from the same unrounded float32
pyramid. It includes all 260×260 samples in the height errors and checks
every 4×260 overlap. Spline RMS compares both surfaces at the 257×257
core vertices. Gentle RMS uses the subset where the original spline
gradient is below 2 m per texel. The script also reports the RMS magnitude
of the difference between gradients in metres per texel.

```sh
cargo build --offline --release --manifest-path dem-rs/Cargo.toml
python3 dem-rs/compare.py --bbox 9.40 47.035 9.68 47.29 \
  --sweep --shape --extra-step 0.625 \
  "$DEM/Copernicus_DSM_COG_10_N46_00_E009_00_DEM.tif" \
  "$DEM/Copernicus_DSM_COG_10_N47_00_E009_00_DEM.tif"
```

| Step or mode | Mean bytes | Bits/sample | RMS (m) | Peak (m) | Spline RMS (m) | Gentle RMS (m) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 0.25 m | 47,482 | 5.619 | 0.072 | 0.125 | 0.036 | 0.036 |
| 0.50 m | 39,575 | 4.683 | 0.144 | 0.250 | 0.072 | 0.072 |
| 0.625 m | 37,129 | 4.394 | 0.181 | 0.3125 | 0.091 | 0.095 |
| 0.75 m | 35,191 | 4.165 | 0.217 | 0.375 | 0.109 | 0.113 |
| 1.00 m | 32,255 | 3.817 | 0.289 | 0.500 | 0.146 | 0.153 |
| adaptive | 37,154 | 4.397 | 0.234 | 0.500 | 0.117 | 0.082 |
| blocks | 37,078 | 4.388 | 0.236 | 0.500 | 0.118 | 0.048 |
| blocks2 | 35,738 | 4.229 | 0.350 | 1.000 | 0.175 | 0.048 |
| hybrid | 35,598 | 4.213 | 0.253 | 0.500 | 0.127 | 0.082 |
| hybrid + valleys | 36,859 | 4.362 | 0.239 | 0.500 | 0.120 | 0.050 |
| hybrid2 | 35,175 | 4.163 | 0.351 | 1.000 | 0.175 | 0.058 |
| hybrid2 + size | 34,800 | 4.118 | 0.332 | 1.000 | 0.166 | 0.077 |
| hybrid2 + valleys | 35,680 | 4.222 | 0.350 | 1.000 | 0.175 | 0.049 |
| rough (default) | 35,615 | 4.215 | 0.350 | 1.000 | 0.175 | 0.050 |

All 73 edges matched. On the 14 tiles where whole-tile adaptive selected
0.25 m, `blocks` reduced mean payload from 41,730 to 36,922 bytes. On the
29 tiles originally at 1 m it increased mean payload from 34,936 to 37,422
bytes. Most of the benefit across this region is better accuracy on
gentle terrain. In the Steg cold-load test, `blocks` took 68,538 bytes
across three requests.

The optional `--sweep` compares additional combinations of coverage and
maximum step. For example, at 2 m and 80% coverage the mean fell to
33,260 bytes at 0.417 m RMS. At 2 m and 95% it rose to 38,013 bytes at
0.293 m RMS. The separate `--shape` experiment adjusts alternate interior
samples by the opposite of their four neighbours' mean rounding error.
At 0.5 m, spline RMS fell to 0.062 m and peak error rose to 0.479 m.

On the 1,174-tile example, `compare.py --adaptive-only` found exact
agreement on all 2,242 edges, including those touching constant tiles.
The following sizes include the directory and hashes.

| Mode | Pack bytes | RMS (m) | Peak (m) | Gentle RMS (m) |
| --- | ---: | ---: | ---: | ---: |
| adaptive | 41,076,866 | 0.235 | 0.500 | 0.0675 |
| blocks | 41,498,102 | 0.232 | 0.500 | 0.0482 |
| blocks2 | 40,067,351 | 0.349 | 1.000 | 0.0506 |
| hybrid + valleys | 41,222,694 | 0.234 | 0.500 | 0.0505 |
| hybrid2 | 39,334,327 | 0.348 | 1.000 | 0.0582 |
| hybrid2 + size | 39,107,346 | 0.343 | 1.000 | 0.0666 |
| hybrid2 + valleys | 39,801,636 | 0.347 | 1.000 | 0.0523 |
| rough (default) | 39,735,755 | 0.348 | 1.000 | 0.0535 |

In a local Node run on the first three packs, median SIMD decode times
including JS copies were 0.643, 0.665 and 0.674 ms per tile respectively.
Separate runs measured 0.670 ms for hybrid with valley protection and
0.727 ms for balanced hybrid2. Scalar and SIMD decoding produced identical
samples and contour candidates for all 1,172 distinct non-flat tiles in
each of these five packs. Balanced hybrid2 split 569 tiles. The pack test
checked 608 boundaries between split and whole tiles.

### Plains, woodland and foothills

These are z12-only samples. Run `dem-rs/compare.py --min-zoom 12` with
the indicated `--bbox` and GLO-30 raster. Before roughness adjustment,
every hybrid policy used a
single 0.25 m grid on all 61 tiles. All 96 shared edges agreed. Mean
bytes below exclude the directory. The fixed 0.5 m column shows the
size tradeoff of allowing twice the rounding error.

| Sample | GLO-30 | Bounds | Tiles | Hybrid bytes | Fixed 0.5 m bytes | Gentle vertices |
| --- | --- | --- | ---: | ---: | ---: | ---: |
| Po plain | N45 E009 | `9.18 45.11 9.87 45.36` | 45 | 28,558 | 22,288 | 92.2% |
| Fontainebleau | N48 E002 | `2.48 48.355 2.735 48.455` | 8 | 37,817 | 30,505 | 57.6% |
| Chaux | N47 E005 | `5.57 47.057 5.84 47.129` | 8 | 38,689 | 31,248 | 53.8% |

The Po sample was 84.8% agricultural. Fontainebleau and Chaux were
68.0% and 61.1% forested. These are area shares of the complete z12
tile footprints intersected with CORINE Land Cover 2018 in EPSG:3035
(classes 2xx and 31x). Generated using European Union's Copernicus Land
Monitoring Service information. The two small forest samples also include
other land uses. Land cover plays no role in step selection.

Across 115 mixed plain and foothill tiles at z10–12 (bounds
`9.16 45.45 9.86 45.93`, N45–46 E009–010), adaptive averaged 34,237
bytes and balanced hybrid2 averaged 33,331 bytes. The latter split 38
tiles and preserved all 196 overlaps.

### Lowland precision and contour changes

The standard comparison includes `rough`. Add `--lowlands` to compare
experimental thresholds and contour guards at z12. Other zooms keep
`hybrid2+valleys`. For example, to repeat the Po plain run, use

```sh
python3 dem-rs/compare.py --lowlands --adaptive-only --min-zoom 12 \
  --bbox 9.18 45.11 9.87 45.36 \
  "$DEM/Copernicus_DSM_COG_10_N45_00_E009_00_DEM.tif"
```

`rough` evaluates all 16 blocks independently, even when the initial
hybrid plan chose a single step. Each 65×65 block uses its share of the
256×256 unique core vertices. The metric measures how far each raw
sample lies from the mean of its four immediate neighbours.
In blocks with at least 40% gentle vertices,
it raises the minimum spacing to 0.5 m if the median absolute difference
on those gentle vertices reaches 0.375 m. `rough-strict` uses 0.5 m as
the threshold. `rough-1m` adds a second threshold at 0.625 m for 1 m
spacing. No samples are smoothed before encoding.

| Sample | Baseline bytes/tile | Rough bytes/tile | Saved | Gentle RMS, baseline → rough |
| --- | ---: | ---: | ---: | ---: |
| Po plain | 28,558 | 28,447 | 0.4% | 3.59 → 3.68 cm |
| Fontainebleau | 37,817 | 33,500 | 11.4% | 3.61 → 5.86 cm |
| Chaux | 38,689 | 35,336 | 8.7% | 3.61 → 5.58 cm |

The decoded `rough` packs mixed steps on 8/45 Po tiles, 8/8 Fontainebleau
tiles and 7/8 Chaux tiles. Intersecting the 976 block footprints with
CORINE after encoding showed that 730 of 732 blocks with over 50%
agricultural cover kept 0.25 m. Of 171 blocks with over 50% forest cover,
130 used 0.5 m. In 10 tiles a fine agricultural block shared a side with
a coarse forest block. In the 730 fine agricultural blocks, 20 of
2,989,708 vertices changed 10 m band relative to uniform 0.25 m, all
within three vertices of a block edge. The spline samples neighbouring
blocks and the four-sample tile overlap can use coarser spacing.

The benchmark counts unique z12 vertices where the decoded spline and
the unrounded spline fall in different 10 m elevation bands. This can
detect shifts across a vertex but misses changes between vertices.
For `guard16`, a block keeps its baseline spacing if at least 16 vertices
lie within 0.4 m of a 10 m contour and have a gradient below 0.75 m per
texel. Other blocks get a 0.5 m minimum. The number in each guard name
gives the threshold. `rough+guard16` requires both rules to allow the
increase and saved no bytes on these three samples.

| Po plain | Bytes/tile | Saved | Vertices in a different band out of 2,949,120 |
| --- | ---: | ---: | ---: |
| hybrid2+valleys | 28,558 | — | 9,917 |
| guard1 | 28,246 | 1.1% | 9,938 |
| guard16 | 27,051 | 5.3% | 10,184 |
| guard64 | 26,053 | 8.8% | 10,644 |
| floor-0.5 | 22,288 | 22.0% | 21,173 |

All variants preserved the 96 shared edges. In two 960×540 WebGL views
centred on Po tiles 12/2160/1469 and 12/2155/1471 at z15, raising the
floor to 0.5 m changed hillshade by at most 2/255 per RGB channel.
With contours enabled, a small loop detached from a line in the first
view. The centre of that tile stayed pixel-identical under `guard16`.

On the 1,174-tile Alpine sample all variants preserved all 2,242 overlaps.
Switching from `hybrid` to `hybrid2` with valley protection raised the
count of z12 vertices in a different band from 498,844 to 610,554 out
of 57,016,320 (0.87% to 1.07%). In two z17 views of tiles 12/2145/1450
and 12/2145/1452 the strokes shifted without obvious kinks. All visual
checks used a neutral background without labels or vector features.

### Cost of splitting a tile

An offline encoder experiment forced 16 transforms on the same decoded
adaptive samples at unchanged precision. Restricting that comparison
to the 728 tiles split by `blocks` isolated 187,019 bytes of the
421,236-byte increase. The remaining 234,217 bytes came from changes
in precision and shared rounding. For `blocks2`, splitting cost 236,425
bytes and the new grids saved 1,245,940 bytes across the pack.

A second experiment folded 1×8 and 8×1 Rice strips into adjacent blocks.
Re-encoding the same split tiles saved 73,905 bytes for `blocks` and
97,821 for `blocks2`, under 0.25% of either pack. The shipped codec keeps
the existing 8×8 partition for compatibility.

### Streaming and offline use

The viewer reads the 64-byte DEMPACK1 header, then fetches the resident
part of the directory, including the header again. The builder selects
the layout automatically. Both layouts use the first 16 bytes of SHA-256
for content keys and store blob offsets relative to `data_offset`.

- **Small packs** keep flags `0x02` and the existing byte layout. Each
  16-byte root entry contains the first Hilbert ID, relative leaf offset,
  byte length and run count. The resident prefix extends to `data_offset`
  and includes the leaves followed by one key per distinct blob.
- **Large packs** use flags `0x06` and require the updated viewer. Only
  the header and root stay resident across all views. Each 32-byte root
  entry contains four little-endian uint32 values (first Hilbert ID,
  exclusive end ID, relative leaf offset and byte length) and the leaf
  key. Each 36-byte run contains the usual 16 bytes (first ID, run
  length, 64-bit blob reference or inline height), a uint32 blob index
  and a key. Inline heights use a zero index and zero key. Repeated blob
  references carry the same index and key across pages. No separate key
  table is needed.
- The worker converts visible XYZ rectangles into Hilbert intervals and
  requests intersecting leaves in batches of up to six. It keeps the 32
  most recently used leaves (up to 288 KiB encoded) and checks their
  hashes when Web Crypto is available. The renderer keeps one recent
  rectangle per zoom and tracks requested and resident blobs by index.

Adjacent visible blobs share ranges up to 1 MiB. On localhost or HTTPS
the default offline store checks blob hashes and caches the resident
prefix by URL, with pages and blobs stored by content. Visited tiles
share the map's eviction budget. **Offline region downloads** pin the
required leaves and terrain at every stored zoom of each mounted pack.
Stacks with different maximum zooms also pin directory pages for one
extra cell around the region to reconstruct the boundary offline. This
adds no neighbouring terrain payloads. Identical content keys are
counted and pinned once across packs. Distinct versions of the same
tile are both included. Reopen with the same `dem=` URLs in the same
order. With `store=0`, terrain loads directly from the network without
persistence or payload hash checks. Older packs without keys
and servers that ignore HTTP Range require a whole-file download.
Use a Range-capable server for large packs.

The Wasm worker decodes on demand. A frame uploads up to four R16UI
slices before drawing, keeping visible tiles in a GPU LRU. A resident
ancestor can fill a quad until the finer tile arrives. `demslots=N`
sets the capacity (1–256, default 256 or 34.6 MB, capped by the number of
unique blobs). The viewer steps down to a coarser level if needed to fit
the visible tiles and their blend partners. Paged and multi-pack views
also step down above 1,024 cells to bound work when zoomed far out.
If even the lowest level exceeds capacity the layer is hidden.
`__map.demStats()` reports visible tiles, resident slices, cumulative
evictions, contour numbers in the label buffer, gaps in the contour lines
and quads drawn with transitions or fallback ancestors in the last
frame. `directoryPages` counts
cached leaves and `pageRequests` counts cumulative leaf loads, including
loads from the offline store. `__map.regionPlan()` reports `demPages` and
`demChunks` separately.

Run the checks from the repository root with the Liechtenstein example
above, Node 22+ and headless Chrome. The second fixture surrounds the
48 real tiles with synthetic inline heights to exercise 105 pages.
On the 26,880-tile fixture, the initial Steg view read one 9,216-byte
leaf, a 3,424-byte prefix, the initial 64-byte header and two payloads.
That used 103,282 bytes in four requests with the original 0.25 m pack.
The full directory would have been 971,104 bytes before any payload.

```sh
cargo test --offline --manifest-path dem-rs/Cargo.toml
python3 dem-rs/test_build.py
python3 dem-rs/test_extract.py
node dem-rs/tests/pack.mjs web/data/liechtenstein.dempack
PYTHONPATH=dem-rs python3 dem-rs/tests/paged.py web/data/liechtenstein.dempack web/data/liechtenstein-large.dempack
node dem-rs/tests/pack.mjs web/data/liechtenstein-large.dempack
node dem-rs/tests/paging.mjs web/data/liechtenstein-large.dempack
dune build --build-dir _build-web @web/site
node web/test/relief.mjs _build-web/default/web
node web/test/relief.mjs _build-web/default/web data/liechtenstein-large.dempack data/liechtenstein.dempack
```

## Chunked maps (M6b)

`osmq render-chunks DB --out DIR [--name NAME] [--chunk-kb 128] [--no-join-lines] [--chain-px 256] [--no-labels] [--label-kb 32]`
writes `NAME.map` (the manifest, `osm/render/format/map_manifest.mli`) and `NAME.chunks`
(the data file: chunks, `map_chunk.mli`, each at a multiple of 64 bytes), and the tier
tables `render/tier<k>` to the database. Manifest version 6 (version 5 plus the chunk
format, below; version 5 is still read), or 7 for a map of chunk format 3 (below);
version 5 (M10: version 4, with
coded triangles only, the labels of M9, and from its second round one-way buckets, an
arrows pass and fade zooms, plus the pages below): maps built before are refused with
a message saying to rebuild them (version 4: or to convert them, `osmq map-index`;
version 3: no arrows nor fades; version 2: no labels; version 1: explicit indices,
stencil rings or coded triangles).

**Pages** (format 5, M10): the chunk records of a tier (or label tier) of more than
256 chunks are not in the manifest but in pages of an index file, `NAME.mapidx` next
to it, one page per node of level 2 of the tier's tree (256 chunks at fanout 16): the
page's chunk records and hashes and the tree levels below it. The manifest keeps the
tree from the page level up, each page's byte range and content hash (BLAKE2b-128, or
SHA-256/128 in a manifest of version 8), and the records of the small tiers. France's manifest went from 7.13 MB (86,656 chunk records, fetched
whole before the first frame) to 54.7 kB plus 341 pages of about 21 kB; Luxembourg's
from 81 kB to 42 kB plus 2 pages; a map without a large tier has no index file. The
client (`map_pages.mli`) fetches the pages the view needs by range (consecutive ones
coalesced), before the chunks they name; until they are in, that tier counts as
incomplete there and tier 0 (always in the manifest) is drawn under it. With the
offline store, a page is a content unit like a chunk (key `m` or `s` + its hash,
checked by the worker, kept for offline reloads, part of a downloaded region).

`osmq map-index NAME.map --out DIR [--name NAME] [--page-chunks 256]` converts a
version 4 or 5 manifest to version 6 (or re-pages a version 6, 7 or 8 one, keeping its
version, hence its content hash) without touching the data file, which
must sit next to the written manifest. `osmq map-sizes NAME.map [--every K] [--limit
N]` breaks a map's bytes down per tier, category and class (points, triangles, feature
arrays, overheads, duplicated, closing and break points, and the bytes of the points as
quantised deltas): see `bench/m10-france.md`, "Map size"; for format 3 (as stored, or a
format-2 map converted in memory), the bytes of every part of its chunks and of their
geometry prefixes. With `--variants` it also
measures other codings of format 3's points and its container (the layout before the
container change computed from the same sections; measurements, not formats:
`bench/m10-france.md`, "Map chunk v3, phase 1" and "Container change").

**Chunk format 3** (experimental, `osmq render-chunks ... --format-v3`; the user's
document "Map Chunk Format v3", phases 1 and 2): the geometry chunks are `OSMCHUNK` version 4 or 5
(`osm/render/format/map_chunk_v3.mli`): points on a grid of the tier's quantum
(10 m for tiers 0 and 1, 1 m for tier 2, 0.1 m for tier 3, in chunk-local integers;
since 2026-12-08 the builder snaps to it before shattering and triangulating, `tiers.mli`,
"The grid of format v3"; since 2026-12-09 it shatters on square cells of the tier's
`grid_px` screen pixels at its detail zoom, whatever the latitude, where format 2's cells
in degrees are 1 / cos lat times taller than wide), one
anchor per feature and zigzag deltas, in split-stream Rice (`rice32.mli`: per block of
32 values a parameter k, the k-bit remainders packed as BP32 packs a block, the
quotients in unary in a stream of their own, the rare quotients of 16 or more in a
third; the first format-3 maps had BP32 points, and their chunks are now refused: rebuild
them); the part lengths BP32-packed (`bp32.mli`); the closing vertex and
the breaks between parts are not stored (each group's layout says how to rebuild them:
`Raw`, `Open`, `Closed`); triangles as in format 2; the feature metadata (OSM type,
piece, id) RLE- and delta-coded, decoded only when asked
(`Map_chunk_v3.read_metadata`). Luxembourg's data file is 30.1 MB instead of 93.3 MB.

*Chunk layout* (since the container change of 2026-12-08; the spec's §4.1): not the
section container of the other files, but a 76-byte header (magic, version 4 or 5, the 8
`f64` of the chunk header), the groups as varints (count; per group the class, bucket
and layout in a byte, the point, index and feature counts: the firsts are running
sums), a varint length per section, and the sections back to back, unpadded, in a fixed
order: `part_lens`, `multi_parts`, `pt_anchors_rice`, `pt_deltas_rice`,
`tri_topology`, `tri_bits`, plus `routes` in version 5. This last section uses
two bits per feature (bicycle 1, hiking 2), four features per byte from the
low bits up. Only open line groups can carry route flags. Chunks without
marked ways use version 4. These sections form the **geometry prefix**, which describes itself and
decodes alone — then the **tail**: the length of `feat_info_rle`, `feat_info_rle`,
`feat_id_delta`, the metadata, never fetched for drawing. Chunks of the earlier layout
(version 3, in the section container) are refused by every decoder, and their maps with a
message saying to rebuild them.

*Manifest*: a map of format 3 is version 7 (one of format 2 is still version 6, byte for
byte as before); its chunk records have a ninth value, `prefix`, the length of the
geometry prefix (a label chunk's length), `chunk_hash` is the hash of the prefix and a
`tail_hash` section holds that of the tail (of `""` for a label chunk), in the pages
too. A version 6 manifest of format 3 is refused (rebuild); version 5 is still read, as
format 2, and a client refuses a chunk format it does not know.

*Content hashes* (since 2026-12-11; the spec's §7): `osmq render-chunks --format-v3`
writes version 8, version 7 with every hash (chunks, tails, index pages) the first 16
bytes of SHA-256 ("SHA-256/128") instead of BLAKE2b-128, computed at build time by a
Rust SHA-256 in `kernels-rs` (`kernels-rs/src/sha256.rs`, with the x86-64 SHA
extensions when the CPU has them) and checked by the store worker with
`crypto.subtle.digest('SHA-256', …)`; the version is what says which hash a map uses.
Format-2 maps stay version 6 with BLAKE2b-128, byte for byte as before; version 7 maps
built before (BLAKE2b-128) are still read and checked with BLAKE2b, and `osmq
map-index` keeps a map's hash (it does not rehash the data file). Routing chunks keep
their hash64. A hash of a chunk can be checked against `sha256sum` of its bytes (its
first 32 hex digits).

*Label chunks of format 3* (since 2026-12-11; the spec's §6): `OSMLABEL` version 2
(`osm/render/format/map_labels.mli`): the magic, the version, the body's length (a
varint), then the body in raw deflate (level 6, camlzip at build time). The body is
columns: the tier, the quantum, an origin on the tier's grid, then per label its class,
priority, zoom codes, text length, point count, OSM type and piece, the ids as plain
varints, the points on the grid in two Rice streams (each label's first point from the
previous one's, then the deltas along the label), and the texts. Points move by at most
half a quantum (0.05 m at tier 3). Format 3 also cuts label chunks where the next labels'
box jumps away (`Chunk_build.jump`), as it cuts geometry chunks. Luxembourg's label chunks
take 0.96 MB instead of 3.07 MB. The manifest is unchanged: its record's length is the
stored (deflated) length, its `prefix` that length too, and the chunk's version says the
format, so a format-3 map built before still loads (label chunks of version 1). The client
inflates synchronously with `Map_format.Zlib_inflate.raw` (which refuses a
stream longer or shorter than the length in the header), then reads the body in OCaml
(`Map_labels.read_body_v2`, strict). The offline store keeps the deflated bytes (the hash is
theirs). See `bench/m10-france.md`, "Label chunks in format 2".

The client fetches a chunk's first `prefix` bytes only (ranges of several chunks are
still coalesced across gaps of up to 32 kB, so a tail between two wanted chunks is
usually fetched and ignored: on the test views 7% fewer bytes than before the change,
where the prefixes alone are 17% fewer; `bench/m10-france.md`, "Container change"). It
checks the prefix against its record (its own length, points and features) and
dispatches on the manifest's chunk format: with the wasm decoder, the head
(`Map_chunk_v3.read_head`: header, groups, section lengths, no stream decoded), then one
`td_decode` that writes its points and its indices into the module's memory, both
uploaded from there (`Chunk_renderer.upload_v3`; `zeroCopy` then means that); with
`decoder=ocaml` (the fallback and the oracle), the prefix is decoded
(`Map_chunk_v3.read_geometry`) and converted to format 2 (`Map_chunk_v3.to_chunk`,
without the metadata) and uploaded as one. Both give the same points bit for bit and
the same indices, hence the same pixels. The metadata would be a second range request,
`[offset + prefix, offset + length)`, checked against `tail_hash` and decoded by
`Map_chunk_v3.read_metadata` (nothing asks for it yet).

**Lines joined end to end** (`osm/render/line_merge.mli`), before the tiers: lines,
paths, railways, waterways and coastlines split into several ways become one polyline
where two ways of the same style class, layering bucket and layer, bridge and tunnel
tags meet at a node that ends both (complete, not closed ways); at a node where three or
more such ends meet, they are paired by straightest continuation (ties by way id), so a
through road continues and a branch ends. Never across a change of class, layer,
bridge or tunnel, nor at a node in the middle of a way. The joined line is named by its
smallest way; `render/line_chains` maps every way to its line, position and direction
(`render/lines` lists them too). `--no-join-lines` keeps one feature per way. One-way
roads (M9, second round) are in buckets of their own and joined head to tail only, in
their direction of travel (`oneway=-1` ways reversed first), so that their arrows point
the right way: Luxembourg 74,388 lines in 22,898 chains, 106,213 rows (before: 74,939 in
22,445, 105,209 rows); Ile-de-France 548,763 lines in 158,472 chains, 633,702 rows
(before: 617,820 rows). That is for the full tier only, which draws the arrows: the
coarse tiers take lines joined a second time without one-way keys (`render/lines_undirected`,
as before: 105,209 and 617,821 rows), and their buckets drop the one-way bit, and the
bridge levels where no casing is drawn (below zoom 11) or clamp them to 1 (below zoom
14), `Layering.tier_bucket`: a bucket is a draw call per chunk that has it.
Measured (Luxembourg; Ile-de-France): 157,703 lines become 105,209 (1,023,993 become
617,820); in tiers 1 and 2, the stroke-only classes lose 67% and 37% of their features (56%, 36%)
and 3% (tier 2) to 17% (tier 1) of their segments, as junctions are no longer kept by
the simplification; in the full tier, cut into runs (below), they lose 21% of their
features (31%) and 4% of their points (8%: a junction saves a repeated vertex and a
break point), with the same segments. The whole map: 88.79 to 85.97 MB (478.6 to 459.2
MB), -3.2% (-4.0%), 57.5 to 56.8 MB gzipped chunk by chunk (291.7 to 286.6 MB); 723 to
701 chunks (3,919 to 3,765). Drawing is the same up to antialiasing, except at the
joints of bridges (no more square ends there).

**Runs.** Whole joined lines are longer than their ways, and a chunk's box is the union
of its features' boxes, so in the full tier they stretched the boxes of the street-level
chunks and a view met more of them (Luxembourg street view: 11 chunks and 1.84 MB
instead of 8 and 1.48 MB; averaged over views around the city centres, 1 to 6% more
bytes at zoom 16.5 and 5 to 9% more at zoom 17.5). So the full tier cuts a joined line
at its ways' junctions into runs of at most 256 pixels at zoom 16 (611 Mercator metres;
a run of one way may be larger; bridges are left whole), each a feature named by its
smallest way (`--chain-px PX` changes the bound, 0 keeps whole lines); the coarse tiers
keep the whole lines, for simplification, and are unchanged by it. The runs give back
0.5 MB of the 3.3 MB that joining saves on Luxembourg (2.1 of 21.5 MB on Ile-de-France),
and street-level views fetch no more than with unjoined ways: Luxembourg street view
5 chunks, 1.11 MB, 210 draw calls (unjoined 8, 1.48 MB, 316); at 1280 x 813, 11 chunks,
1.36 MB, 397 draw calls (13, 1.60 MB, 489); Paris street view 16 chunks, 2.27 MB, 445
draw calls (17, 2.28 MB, 484). Single views depend on where chunk boundaries fall: over a
grid of views around the two city centres (zooms 14.5, 16.5 and 17.5, 800 x 600 and
1280 x 813), the runs fetch 3 to 9% fewer bytes than unjoined ways in every case, and 9
to 14% fewer than whole lines at zooms 16.5 and 17.5 (about as many at 14.5), computed
from the manifests' boxes; moving chunk boundaries alone changes such figures by up to
about 5%.

**Tiers** (`osm/render/tiers.mli`): the map is stored four times, for zooms [0, 7),
[7, 11), [11, 14) and [14, inf). A tier holds the classes whose smallest style
`min_zoom` is below its upper zoom; the last one holds everything, unchanged. Coarser
tiers are simplified (Douglas-Peucker, 0.5 pixel at the tier's upper zoom, on projected
coordinates), drop filled areas under 8 square pixels (not sea pieces) and lines under 1
pixel. Fill polygons valid in OSM stay valid (`osm/render/topology.mli`, since December
9): holes sharing a stretch of edge, which OSM allows, are first merged into one hole
(in every tier), and a polygon that Douglas–Peucker leaves invalid gets the dropped
vertices farthest from the offending segments back until it is valid (Saalfeld's
approach; every dropped vertex still within the tolerance). Features larger than 1024 pixels (at the upper zoom; at zoom 16 for the last
tier: 2.4 km) are cut on a grid (`Spatial_geom.Clip`); outline-only areas (boundaries)
are cut as lines. Each tier is sorted by a Hilbert key in Web Mercator (of the centre
of each row's box, so that the curve's cells are square on the screen at every latitude)
and cut into chunks of about 128 kB (a chunk is a contiguous run of features: a leaf of
the tier's packed R-tree, whose upper levels are in the manifest). In format 3, where a
chunk ends depends on the OSM ids of the features around its end, not on what comes
before, and the coordinates are relative to a round origin (the centre of the data to 100
km), so that two builds of a map from OSM data some weeks apart have chunks in common,
which the offline store does not fetch again ("Offline" below); `osmq map-diff OLD.map
NEW.map` tells how many (`osmq map-patch` makes patches of the others), and
`render-chunks --origin X,Y` keeps the origin of the previous build if it ever moves (`osm/render/content_cuts.mli`; `bench/m10-france.md`, "Chunks
shared between two builds"). A chunk is also cut
short before a row across a gap of the curve, when its box grown to that row and by a
square of 2048 pixels at the tier's detail zoom would double in area
(`bench/m10-france.md`, "Chunk order in Mercator and cuts at jumps").

**Chunks**: points as float32 relative to the chunk's origin (polylines and closed rings
separated by break points, as M6a's `line_xy`), the triangles of the filled areas coded
(below, decoded to u16 indices, u32 above 65,535 points), per-feature offsets, class and
OSM id, and one range per draw group (class, layering bucket).

**Client** (`chunk_loader.mli`, `chunk_renderer.mli`, policies in
`osm/render/format/chunk_policy.mli`, shared with the native tests): the tier from the
zoom with 0.3 levels of hysteresis when zooming out; the chunks of the view (plus 10% on each side) by a
walk of the manifest's tree, and those of tier 0; missing ones fetched by HTTP range,
adjacent ones coalesced (gaps up to 32 kB, up to 1 MB per request), tier 0 first, then
the geometry in the view, its label chunks, the geometry of the margin and its label
chunks, nearest first within each (the map of the view before its labels: at zoom 14 over
Paris, 445 label chunks delayed the map of a reload by 0.6 s), 6 requests at a
time, aborted when none of their chunks is wanted any
more; each chunk read in place from the response and uploaded (points texture, element
buffer), then the response dropped; an LRU of uploaded chunks bounded in GPU bytes
(default 96 MB, `cache=MB`), never evicting what is wanted or drawn. Until all the
visible chunks of the tier are loaded, the nearest tier whose visible chunks are all
loaded is drawn underneath (tier 0 at worst), so frames are never blank once tier 0 is
in. Drawing goes layer by layer (the style's z-order, bridges above, see
`osm/render/layering.mli`), and within a layer chunk by chunk, each with the view
centre relative to its origin. Polygon fills are the build-time triangles (M6c chose
them over stencil-then-cover and explicit indices, measured on a Pixel 8a; both were
removed).

The HUD adds the tier (and the fallback tier drawn under it), chunks visible, loaded,
in flight and drawn, the cache, the bytes fetched and requests (aborted), the
main-thread time to read and upload a chunk, and the GPU (`WEBGL_debug_renderer_info`,
which tells a real GPU from SwiftShader).

## Roads and fades (M9, second round)

**Casing** (`osm/render/style.ml`): roads are drawn twice, a wider darker casing then
the inline, every casing of a level below every inline of that level (so junctions
merge: no casing line across a crossing). Bridges (`osm/render/layering.mli`): levels
1 and 2 are drawn above level 0, with a darker casing (0.55 of the colour) and square
ends, so a bridge reads as a deck over what it crosses. Tunnels of vehicle roads have
classes of their own (`tunnel_major`, `tunnel_minor`, and `tunnel_rail`): pale casing
and inline under the buildings, the casing (and the railway) dashed since December 15
(below, "Dashed strokes"). Casings are 2.5 pixels wider than
the inline. Why two passes: a single pass drawing each road once with its border in the
fragment shader halves the segments, but the border of one road then covers the inline
of the road it meets, unless a depth or stencil test orders them; the cost of the second
pass is measured below (`casing=0`).

**One-way arrows**: roads of the classes motorway to service that are one-way
(`oneway=yes`, `-1`, implied by `junction=roundabout` and by motorways) get a bucket of
their own, the line runs in the direction of travel, and the class's `Arrows` layer is
drawn on those buckets from zoom 16 (not on motorways, as on the standard map): the
line shader in arrow mode draws arrows along each segment, sized from the road's drawn
width `w` (CSS pixels): 10 + (w − 4) / 4 long, from 10 to 15 (about the standard style's
10 to 12 on most streets), a head 0.42 of the length long and 0.64 of it wide but at most
1 pixel narrower than the road (half a pixel of road on each side), a shaft of 0.16 of
the length (1.6 to 2.2 pixels). They keep their place on the ground at every zoom: the
first is at the middle of the line, the next ones at its quarters, its eighths and so on.
Each time the arrows get 1.2 spacings apart, new ones fade in halfway between them, over
0.2 of a zoom level; the spacing is 100 pixels, or 8 lengths if that is more, so arrows
are 0.6 to 1.2 spacings apart. Before, their number was the most that fitted the line, so
that each new one moved all the others. None on lines shorter than 0.4 spacing or than
the arrow and 4 pixels; the arrow of a short line fades in too. In the smoothed
full-detail tier the line is the whole polyline; elsewhere (`smooth=0`, the OCaml
decoder) it is each segment, so a curve of short segments, a roundabout in particular,
gets few or none. No arrows on roads drawn narrower than 5 pixels
(`Chunk_renderer.arrow_min_px`: minor roads at zoom 16, service and pedestrian roads at
16 to 16.5), where the head, under 4 pixels, reads as a dash at dpr 1; at device pixel
ratios of 2 or more, none under 4 pixels (a head of 3 CSS pixels is 8 device pixels at
2.625, an arrow: minor roads at zoom 16 keep theirs). Until December 17, 2026,
the head was at most 1.5 pixels wider than the road and arrows were drawn from 3.5
pixels: on the narrowest roads drawn (minor roads at zoom 16, 4.1 pixels) the head
overflowed the road by 0.75 pixels on each side. Until December 16 the arrows were 8 to
12 pixels long every 90 pixels with a head at most 0.8 of the road's half width wide and
a shaft of 1.3 pixels: at dpr 1 the shaft faded to a pale line and an arrow read as a dot
of 3 or 4 pixels (its head) on the narrower roads of d55c831. Sizes in CSS pixels (length
× head width), at 48.86° N (roads 4.1 to 7.6 pixels wide at zoom 16, 5.1 to 15.3 at 17,
10.2 to 27 at 18), computed from the formulas above and the road widths of the style:

| class | z16 | z17 | z18 | z19 |
| :-- | :-- | :-- | :-- | :-- |
| trunk, primary, secondary, tertiary | 10.4–10.9 × 4.6–6.6 (5.6–7.6 px) | 11.7–12.8 × 7.5–8.2 | 14.4–15 × 9.2–9.6 | 15 × 9.6 |
| minor (residential...) | none (4.1 px); 10 × 3.1 at dpr ≥ 2 | 11.1 × 7.1 | 13.1 × 8.4 | 13.2 × 8.5 |
| pedestrian | none (3.2 px) | 10.6 × 5.4 | 12.2 × 7.8 | 13.2 × 8.5 |
| service | none (2.5 px) | 10.3 × 4.2 | 11.5 × 7.4 | 11.8 × 7.5 |

No geometry is added; the price is one more draw group per road class
in the full tier's chunks that have both kinds, and slightly fewer joins there (above).
The renderer draws a class's one-way and two-way groups of a level (same paint) chunk by
chunk, as one call when they are adjacent (no bridge group between).

**Fades** (`Map_pack.paint.fade_zoom`, `Map_pack.opacity`): a style layer may fade in
from its `min_zoom` to its `fade_zoom`, the client scaling the colour's alpha from the
camera's zoom (no geometry, no work per feature). Buildings: fill from 14 to 14.5,
outline from 16 to 16.5.

Building shadows fade in from z15.5 to z16.2; their length is described in "Shadows of
the buildings". Roof highlights keep the same width whatever the height.

**Appearing (December 23, 2026).** The other layers appeared at once at their `min_zoom`:
zooming over Paris, 57% of the pixels changed at 10.3 (the change of tier), 36% at 8
(woods, railways), 27 and 36% at 12 and 13 (the casings). They now appear over half a
level around that zoom (`Map_format.Appear`), or from where the map has them if that is
later (the least zoom of the first tier of the class). The areas fade in; the strokes grow
from nothing, as a translucent stroke costs a pass of the whole screen per class; the
casings come out from under their road. For this the tier changes at its least zoom when
zooming in (0.3 later before) and still 0.3 below it when zooming out. At most 12% change
now, at 14, all roads and tracks moving by a fraction of a pixel; no difference measured
in the time to draw.

**Roofs and minor roads (December 23, 2026).** The buildings of a block were all of one
colour. Each now has one of four tones, drawn from its OSM id by the map's build
(`Style.roof_tone`) and kept with its height in its bucket (`Building_height.bucket`). The
format has 16 buckets at most: 4 tones for the unknown heights (95% of the buildings of
Île-de-France), 2 for the levels 1 to 5, 1 for the two highest. `Map_theme.roof` goes from
warmer and darker to lighter, and makes the high ones a little darker. The spread stays
below the difference with `building_major`. An older map has only the first tone. The grey casings of the minor roads (tertiary and below)
are warmer and as light as before (`Map_theme.warm_casing`), except in the dark style;
those of the major roads are unchanged. Île-de-France: +0.9% in size; no difference
measured in the time to draw Paris.

### Dashed strokes (December 15, 2026)

A stroke layer may carry a dash pattern (`Map_pack.dash`: dash and gap lengths in CSS
pixels at an integer zoom, each with an optional least length in widths of the stroke,
square or round ends, and an "ornament" flag), stored in the manifest (version 10: the
paint's slots 10 and 11 and the layer's flags; version 11, December 15: the least lengths
in widths in the layer's slots 6 and 7, `map_manifest.mli`); the chunks are unchanged.
A version 10 manifest is still read, its dashes in pixels alone. Format-2 maps and map packs have no
dashes: their style table is the style's without them (`Style.undashed`: dashed layers
solid, ornaments left out), so they are byte-identical to before.

**Distance along the line** (`osm/render/format/dash.mli`): computed by the client when
it uploads a chunk, only for the groups (class, bucket) with a dashed layer: per point,
the distance from its polyline's first point and the polyline's length, summed in
float64 from the points drawn, in a small RG32F texture (8 bytes a point, as wide as
the least power of 2 whose square holds them, so a row of padding at most) read by the
line shader at each segment's first point (`Line_program`, mode 2), as the points are.
The fragment shader then places the pattern along the segment's quad from the segment's
start distance, clamped to the segment (the round joins and caps of the capsules stay
covered by the dash or gap of the end they belong to).

**Dashes in widths** (December 15, later): a pattern fixed in pixels turns into squares
or dots on a wide stroke (footways of 4 pixels at zoom 18 drew rows of salmon dots along
every pavement of Paris). So a dash and a gap may each have a least length in widths of
the stroke (`dash_w`, `gap_w`): the dash is `max dash_px (dash_w × width)`, the gap
likewise (`Dash.lengths`), the width being the stroke's drawn width (`Map_pack.width_px`,
extra pixels included). The pixel lengths stay the pattern of thin strokes; with
`dash_w = gap_w = 0` the pattern and its arithmetic are those of before, bit for bit
(tunnel casings, boundaries, ferries, steps, railway ties and aerialway ticks are in
pixels alone). Rather than a ratio applied to a pixel pattern (one number), two least
lengths let the gap follow the width at its own rate (a gap of 2 widths, a dash of 3.5)
while the thin pattern keeps its own proportions.

**Scale while zooming**: the pattern's lengths are those of the nearest integer zoom
(the width included: `width (round zoom)`, `Dash.pattern`), drawn `2^(zoom - round zoom)`
times their size (0.71 to 1.41), so its length on the ground is fixed within each zoom
step: dashes stay put while zooming and split in two (or merge) at the half levels
instead of sliding along the lines. Where the width follows the ground (metres, between
its least and greatest pixels) a pattern in widths is the same on both sides of a half
level, so nothing pops there; where the width is capped in pixels, a dash in widths is
between 0.71 and 1.41 times `dash_w` widths long (exactly `dash_w` at integer zooms),
and pops at the half levels as a pattern in pixels does.

**Fitting** (default; `dashfit=0` off): each polyline gets a whole number of periods,
the period stretched or shrunk to its length (`n = max 1 (round (L / P))`), with dashes
centred on the multiples of the period: every polyline starts and ends with half a
dash. Lines are drawn in pieces (cut on the shattering cells of their tier, and in the
full tier into runs at way junctions), so a dash spans each cut whole, with no phase
jump; a line's ends at junctions are drawn. Without fitting the pattern starts at each
piece and is cut at its end (a half dash or odd gap at each cut). The price: periods
vary from piece to piece (at most a factor 1.5 for a piece of 1.5 periods, a few
percent for long pieces), and a boundary between two areas (two communes) is stroked
twice, once per ring: in phase where both rings' pieces run between the same cuts, out of
phase where they do not (not seen in the views examined: commune and national
boundaries at zooms 13 to 16 show a single regular pattern).

**The style** (December 15): tracks long dashes (6 + 3 px, at least 3.5 + 1.5 widths;
the track 2.5 m wide up to 4 px), footways, paths, bridleways and corridors short dashes
(3 + 2 px, at least 3.5 + 2 widths; 1.5 m wide up to 2.2 px, reached at zoom 17.2),
cycleways solid (1.5 m up to 2.2 px), steps short heavy dashes (2 + 1.5, rungs across
the stroke, their width unchanged), ferries 6 + 4, national and regional boundaries
8 + 3, local boundaries 4 + 3, tunnels: the casing of roads and the railway 4 + 3.
Ornaments, drawn only dashed: railway ties (light dashes 6 + 6 inside the grey line
from zoom 17) and aerialway ticks (dashes 1 px long, 6 px wide, every 16 px, from zoom
14). The footways and cycleways were 4 px at zoom 18 and 19 (and tracks 5), tuned
against roads to scale; with the roads capped (minor roads 17 px, service roads 11 px
from zoom 18) they are capped at 2.2 px, a little above the standard OpenStreetMap
style's 1.3 to 1.6 px (whose footways are dotted, over a light casing), so that a dash
pattern stays readable without a casing.

**Cycleways over the roads** (December 29): cycleways and the paths signed for bicycles are
drawn over every road of their level (z 77, with the motorways and after them), no longer
under them with the other paths, where each road they cross cut them and a road drawn
wider than it is hid those along it. They stay under the railways, the pedestrian
crossings and the bridges above; the edges of their own bridges stay with those of the
paths. The order is in the manifest: maps must be built again, their chunks are the same.

**Pavements** (December 16): in dense cities every pavement is mapped as a way of its
own (`highway=footway` or `path` with `footway=sidewalk`, the crossings between them
`footway=crossing`, their bits on traffic islands `footway=traffic_island`): 108,000,
69,000 and 4,000 ways in Île-de-France against 155,000 other footways (Luxembourg:
3,400 and 2,900 against 16,000), so at zoom 17 central Paris was covered with dashes
along both sides of every street. They have a class of their own, `sidewalk` (before
`footway`; same stroke and dashes), drawn from zoom 18, and without a label (a named
pavement or crossing repeats its street's name). Other footways and paths (parks,
pedestrian links, hiking paths) are drawn from 14 as before. Tried and not kept: the
pavements faded in from 16.5 to 18 (a third of their colour at 17, two thirds at 17.5):
at 17 a faint pink texture along the streets, at 17.5 most of the clutter back; and
faded in from 17.5 to 18 (as buildings, so that they do not pop in): a dashed stroke at
partial opacity draws a darker bead at every bend (the round joins of consecutive
segments overlap and blend twice: 0.87 of the colour there against 0.54 along the dash
at 17.75). The class is read by the compiled line classifier
(`Style.compile_classifier`, the `footway` key) and has bridge levels (`Layering`). The tiers do not change (footways were already only in
the last, from zoom 14); the chunks change a little (pavements are a draw group and a
line-joining key of their own, and their labels are gone): Île-de-France 140,580,964 →
140,666,916 bytes of chunks, Luxembourg 30,473,848 → 30,479,672 (`bench/m10-france.md`,
"Pavements and one-way arrows"). Routing reads its own tables (`osm/routing`, no use of
`Style`): unchanged.

### Shade along the shores

From zoom 7 (in full from 8.5), the water darkens softly towards its shores (`web/shore.ml`;
`shore=0` turns it off). The water polygons in view, swimming pools apart, are drawn as a
mask, a texel for 1.5 CSS pixels (at least 2 device pixels), and blurred in two passes
(standard deviation 6 to 10 CSS pixels): at a straight shore the result is a half, and it
tends to 1 away from it. A last pass turns it into a strength, a quarter as much where there
is no open water around, or a river would be dark from bank to bank. The water is then drawn
again with that strength, after the centrelines of the rivers.

There is one mask for all the tiers drawn: with one for each, a chunk not loaded yet looked
like land, with a shade along its border. For the same reason the mask stops at the border of
the screen, and the blur repeats its last texels: the shade of a shore just off the screen is
missing, and changes a little as it enters.

The blue line of the coast, 1.5 pixels wide and over everything else, gives way to the
shade: it fades from zoom 10 and is gone at 13 (kept with `shore=0`), but for 40% of it in
the dark theme, where the land is hardly lighter than the sea. The local and regional
boundaries that follow the coast, which it covered, stay hidden: it is still drawn in the
depth buffer, 6 pixels wide, before them.

On a Pixel 8a (medians of three rounds, December 23, 2026) the shade takes 0.3 to 0.7 ms
of GPU time a frame over Paris, at zooms 13 and 16.5, and with the fade of the line 1.0 ms
over Las Palmas at zoom 11.5 (3.6 to 4.7 ms), nothing measurable at 14.6. Nothing is drawn
without water in view. What stays of the line in the dark theme is opaque, mixed with the
colour of the sea: translucent, it took 0.7 ms more at zoom 14.6 (a translucent stroke
takes a pass over the whole screen).

### Paper grain and land cover

The chunked viewer draws paper grain on the background and opaque fills.
The same fill pass adds rounded canopy patches to woodland, broken fracture
lines to bare rock, angular fragments to scree, fine rounded pebbles to
shingle and short horizontal ripples to water and sea polygons. The textures
follow the paper's Mercator coordinates across chunk
boundaries and fade in smoothly between these zoom levels. The strength of
the paper grain itself stays unchanged. Canopy patches are kept smaller and
fainter than small hills, so that hillshade stays legible under woodland.

| Surface | z10 and below | z11 | z12 | z13 | z14 | z15 and above |
|---|---:|---:|---:|---:|---:|---:|
| Woodland, bare rock and water | 0% | 10% | 30% | 60% | 85% | 100% |
| Scree and shingle | 0% | 0% | 10% | 30% | 65% | 100% |

The noise comes from a texture of 256 by 256 hashes made at start-up
(`Chunk_renderer.noise_texture`), a cell of the lattice per fetch. Hashing in the
fragment shader, as before December 23, 2026, took over a third of the GPU time: on a
Pixel 8a (1079 x 1922, median of three rounds) a frame went from 8.4 to 5.4 ms over
Paris at zoom 13 (4.8 with `grain=0`) and from 5.1 to 2.9 ms over Luxembourg at zoom 9.3
(2.6).

River and canal centrelines use the same grain and ripples as the surrounding
water, so a line crossing a water polygon leaves its texture continuous.
They use a separate solid stroke shader in the existing line pass. Streams,
intermittent water and swimming pools have no ripples. Swimming pools use
half the usual shoreline shadow offset and opacity, keeping the outline
and sunlit edge unchanged. Older maps that group pools with ordinary water
need a rebuild with `osmq render-chunks` to distinguish `swimming_pool`.

Older maps group all three stone surfaces under `rock` and display the
bare-rock texture for them. Rebuild with `osmq render-chunks` to distinguish
`natural=scree` and `natural=shingle`. Use `grain=0` to disable paper grain
and terrain textures together. The viewer also disables them with
`pattern=0` or `shadows=0`.

### Area patterns (December 16, 2026)

A fill layer may carry a pattern instead of a flat colour (`Map_pack.pattern`): marks of
the layer's colour (its alpha the pattern's opacity, its `min_zoom` and fade those of
the pattern) drawn over the fill of its class, a layer just before it at the same z. Four
kinds, procedural, in CSS pixels at an integer zoom: a hatch (lines `size_px` thick,
`spacing_px` apart across them, at `angle` degrees), and on a grid of `spacing_px` by
`row_px` (odd rows shifted half a column when staggered) dots (`size_px` across), bars
(`size_px` by `thickness_px`, along `angle`: wetland tufts) and Latin crosses. Stored in
the manifest (version 13: an optional section `patterns`, 8 values per layer with a
pattern, `map_manifest.mli`), 568 bytes for the four patterns of existing classes, whose
chunks are unchanged byte for byte. A pattern layer is an ornament (`Style.ornament`):
map packs and format-2 maps leave it out. The three classes split out to carry one
(below) change the chunks as any new class does: Luxembourg +9 kB (0.03%),
Île-de-France +11 kB (0.008%), the manifests +1.2 kB (`bench/m10-france.md`, "Area
patterns").

**Drawing** (`web/chunk_renderer.ml`, reference `osm/render/format/pattern.mli`): a
pattern layer draws its class's triangles again with a program of its own (the fill's
vertex shader, a fragment shader of about 30 lines); plain fills keep their one-line
shader, so a map without patterns draws exactly as before. The fragment shader takes the
pixel's offset from the viewport's centre (`gl_FragCoord`), divides it by k (device pixels
per pattern pixel: dpr × 2^(zoom − step)) and adds the view centre's position in the
pattern, computed on the CPU in float64 from its Mercator position and reduced by a
period of the pattern: the marks are anchored on the Mercator plane itself (lines where
`n·q` is a multiple of the spacing, grid marks at the multiples of the spacing and the
row), with no data per chunk, so a pattern is continuous across chunks, cells and
separate polygons, and stays put while panning.

**Zoom.** As dashes: within a zoom step (half a level around an integer) the pattern is
fixed on the ground, drawn 0.71 to 1.41 times its size; from one step to the next it keeps
its size on the screen, and since its lattice is anchored at the plane's origin the marks
of a step are among those of the next (the period on the ground halves): at a half level
half of them stay put, the others appear between them. Within 0.1 level of a half level
both steps are drawn, mixed (a crossfade over 0.2 level, `patband=B` to change it, 0 for
a jump); there the shader evaluates the pattern twice. GPU time: no difference measurable
with and without patterns (`pattern=0`) nor against the site before them, rounds of one
site varying more (Père-Lachaise at zoom 16, crosses over most of the view, 4.99 ms
against 4.97 ms).

**Antialiasing**: each line, bar or disc is covered by a pixel's box filter across it, in
device pixels (`band(h, d) = clamp(h + 0.5 − d) − clamp(0.5 − h − d)`, the line shader's
rule): a mark thinner than a pixel is fainter rather than dropped or aliased, and a
pattern draws alike at dpr 1 and 2.625 (the same share of the area). `pattern=0` leaves
the pattern layers out (to measure their cost).

**The style** (`osm/render/style.ml`): military areas red diagonal hatching (45°, 8 px,
1 px, 45% opacity, from zoom 12; drawn over the woods, grass and fields inside the area,
under water), wetland rows of blue bars (6 × 1 px
every 12 px, rows 6 px apart, staggered, 70%, from 12), glaciers light blue horizontal
lines (7 px apart, 1 px, 50%, from 12), sand and beaches a stipple of fine dots (1.2 px,
6 × 5 px staggered, 60%, from 14). Three classes split out of others to get a pattern
(and OSM Carto's colours): `cemetery` (`landuse=cemetery`, `amenity=grave_yard`, from
`park`; #aacbaf, small crosses 7 px tall every 16 × 14 px, staggered, from 15), `orchard`
and `vineyard` (from `farmland`; #aedfa3; orchards dots of 3.5 px in a quincunx of 12 ×
10 px, vineyards dots of 2 px in rows 8 px apart, 5 px along them, from 14). The new
classes are at the end of the style table, so the class ids before them do not change,
and at an equal z they are drawn over the classes they came from (a cemetery in a park).
Their labels are those of before (`Label_style.area_class`). Bare mud (`mud`:
`natural=mud`, and `wetland=tidalflat`, split from `wetland`; #e0d3c3) has sparse brown
dots (1.6 px, 10 × 7 px staggered, 60%, from 12) instead of the bars; `shoal`
(`natural=shoal`) looks as sand, but over the water. Maps built before them need a rebuild with `osmq render-chunks`. Each pattern fades in over
half a level from its least zoom, below which the areas are small and their marks noise.

**Areas told apart** (December 26, 2026; for maps built since): salt ponds (`salt_pond`,
paler than the water, tagged `natural=water` too or not), aquaculture (vertical lines, over
the mud), sports centres and stadiums (`sports_centre`, paler than their pitches, which keep
the class `sport`), `apron` (and helipads), `farmyard`, `golf_fairway`, `golf_green` (and
tees; bunkers are `sand`), `camp_site` (and caravan sites) and `dam_area`. Narrow-gauge
railways and funiculars are drawn as `rail`, from zoom 8, no longer as metro lines.
`swamp` and `wet_meadow` (values of `wetland`) are green as woods and grass, under the bars
of the marshes. `landfill` is brown with dots; wastewater plants are `industrial`,
`natural=rock` is `rock`, `blockfield` is `scree` and `fell` is `heath`.

**Tracks in a road**: a way mapped as both a road and a track (`highway=tertiary` and
`railway=tram`; about 200 in France, mostly trams) has the class of the road, and its
track is stored as a second line, of the class it would have without the road
(`Style.track_class`, id `Line_merge.track_id`): it is drawn over the road and joined to
the track beyond it. Not in the packs of `render-pack`.

**Long rivers** (for maps built since December 28, 2026): far too many ways have
`waterway=river` to draw them all below zoom 10 (14,600 rivers in France, 83,000 km). The
rivers of 200 km or more are drawn from zoom 6, of 100 km from zoom 8, of 50 km from
zoom 9 (42, 127 and 362 rivers). `River_length` adds up the ways of a river: the members
of its relation `type=waterway`, canalised stretches included, but for the side channels
and the relations of canals; without a relation, the ways of one name that meet end to
end. The lines are second lines of the ways, of the classes `river_200km`, `river_100km`
and `river_50km` (`Style.long_river`, id `Line_merge.long_river_id`), only in the tiers
below zoom 10: from there on, nothing changes. Only the length within the extract counts.

**Tunnels at low zooms** (for maps built since December 28, 2026): `tunnel_major` starts at
zoom 12, so the motorways had gaps below, under the signs of their numbers. The tunnels of
the motorways, trunk, primary and secondary roads (not of the slip roads) have second lines
of the classes `motorway_tunnel` and so on (`Style.low_tunnel`, id
`Line_merge.low_tunnel_id`), drawn as the roads, only in the tiers below zoom 12.

**Signs of the road numbers**: their boxes are drawn with their text, so the atlas is
emptied when the dark theme is chosen or left (`Text_atlas.set_theme`). Their colours are
those of `Map_theme.shield_colours`: darker boxes in the dark theme, junctions included, and
a darker orange for the primary roads in the others (white had a contrast of 2.9 on it).

**Low zooms** (December 28, 2026): the roads have no edges below zoom 12 (13 for the minor
ones), and their pale colours were lost under the railways and the borders of the regions.
There the light themes draw the roads and rivers darker, the railways and these borders
lighter, blending into the colours of the map by the zoom of the edges
(`Map_theme.layer_colour`: the app only, no new map).
The dark theme (December 28, 2026) does the opposite with what is in the way of the large
roads: primary and secondary roads and railways are duller there, the rivers lighter.
Motorways lead at every zoom, and water, woods, grass, glaciers, rock and sand each have a
dark colour of their own (`Map_theme.dark_paint`).

**Private ways** (for maps built since December 26, 2026): paths, footways and cycleways
(`path_private`), tracks (`track_private`) and steps (`steps_private`) are grey with longer
gaps, a zoom level later, when the routing refuses them both on foot and by bicycle: the two
share the rule of the access tags (`osm/base/access.mli`). So `access=no` with `foot=yes` is
drawn as usual (more than half of the paths with `access=no`). Roads are drawn as
`minor_private` or `service_private` when `access` closes them and nothing opens them to
cars; not with `motor_vehicle=no` alone.

### Strokes beside their line (December 17, 2026)

A stroke layer may be drawn beside its line instead of on it (`Map_pack.offset`): at
`ref_k × w + px` CSS pixels to the left of the line's direction (negative: to the right),
`w` the width (in metres, clamped to pixels) of a reference stroke, so that a stroke can
follow the edge of a road whose width changes with the zoom. Stored in the manifest
(version 13 as patterns: an optional section `offsets`, 6 values per layer with an
offset, `map_manifest.mli`; versions 11 and 12 read without offsets), on the strokes of
the passes Outline, Casing and Inline only. An offset layer is an ornament
(`Style.ornament`): map packs and format-2 maps leave it out.

**Drawing** (`web/line_program.ml`, reference `osm/render/format/offset.mli`): the line
shader moves each segment by the offset along its normal, and its ends onto the joins
with its neighbours in the same polyline: on the bisector of the two normals (a miter),
at most tan 60° offsets along each segment (so at most 2 offsets from the vertex) and
half the shorter segment (a tight inner corner of short segments ends in a bevel, no
spike); a U-turn keeps the vertex. Both segments at a vertex compute the same point from
the same three points, so the offset polyline stays joined, whatever the chunk or the
draw. The segment's length on the line over its drawn length scales the distance along
it, so dashes beside a line keep the line's phase (continuous across segments and
chunks, as on the line). Where a polyline ends with no neighbour (its end, or a cut),
the offset segment ends square to its own direction: a cut on a bend would leave a notch
of about offset × tan(turn / 2), so the build keeps these lines whole (below). At a
join, both segments are cut on the miter line through the joined point, so that a
translucent stroke is not drawn twice where their caps would overlap (the darker dots of
a first version at every vertex of the reserves' bands). `offset=0` leaves these
strokes out.

**Direction.** Left and right only mean something along the way's direction, which the
build loses where it joins lines without it (`Line_merge`). A line class with a stroke
beside it on one side only is *sided* (`Layering.sided`; lanes on both sides of a road
draw alike reversed, so are not): its features get the sided bit (8; buckets are 16
now) in every tier, so they are joined head to tail only, as one-way roads are, and
ways tagged against their direction (`oneway=-1`) are reversed first, as before. A
sided class has only the buckets with the bit: its layers are as many as another
class's. The lines of every class with a stroke beside it (`Layering.beside`: sided or
on both sides) are not cut into runs at their ways' junctions either (`Tiers`, like
bridges), so the notch above appears only where their chains end (a junction of three
ways, a change of class or bucket) and where a cell border of the shattering passes
through a vertex (elsewhere both pieces of the cut segment are in line). Area outlines
need no bit: rings are
counter-clockwise outside, clockwise around holes, so their inside is on their left.

**The style** (`osm/render/style.ml`):
- Cycle lanes: `cycleway=lane|track` (both sides of a two-way road, the right of a
  one-way road), `cycleway=opposite_lane|opposite_track` (the left of a one-way road),
  `cycleway:right|left|both=lane|track` (`opposite_*` too on the left), as seen along the
  line drawn (a road against its way's direction, drawn reversed, has its `:right` lanes
  on the left). A blue line (#2a6ad4) 1.5 px wide inside the road's inline, along its
  edge (half the road's width less 0.75 px from its centre), fading in from zoom 16 to
  16.5 (the road is 6 to 9 px wide there), over the inline (same z, drawn after it).
  Primary, secondary, tertiary and minor roads (and
  their links) with lanes are classes of their own (`primary_lanes`, `primary_lane_right`,
  `primary_lane_left`, ...): the road's layers plus its lanes, appended to the style
  table (the ids before them unchanged), layered and labelled as their road
  (`Style.road_of_lanes`): on a bridge, at the bridge's level; one-way roads keep their
  arrows. In tunnels, no lane (the tunnel classes are drawn alike). The build's fast
  line classifier (`Style.compile_classifier`, by the `highway` value) hands the ways
  of these roads that have a `cycleway` key to the whole predicate.
- Cliffs (`natural=cliff`, whose foot is on the right of the way): ticks from zoom 15,
  square dashes 1.5 px every 5 px, 3.5 px long across the line, 2.5 px to its right.
- Nature reserves and national parks (`leisure=nature_reserve`,
  `boundary=national_park`; a new class `protected_area` without a fill): a green band
  (#3f8f45 at 30%) 6 px wide inside the boundary, from zoom 8. Not
  `boundary=protected_area` alone: it also marks cultural heritage (`protect_class=22`,
  the old town of Luxembourg drew a green band through its streets), and the build's
  fast area classifier cannot exclude the values of a second key.

The lanes' distance from the road's centre, and their side, are measured by the suite
`offsets` of `web/test/chunks.sh` (below); the cliffs' ticks and the reserves' bands
were only looked at, on screenshots.

## Labels (M9)

Place names, road names along the roads, water and park names, stored at build time in
the chunked map and placed by the client; points of interest (an icon and a name) only in
maps of format 3, below ("Points of interest"). Each class's look (size, weight, colours, halo, spacing) is in the
manifest, from `osm/render/label_style.ml`, so the client has no style of its own.

**Build** (`osm/render/labels.mli`, with the engine; part of `osmq render-chunks`,
`--no-labels` to skip, `--label-kb 32` the size of a label chunk): places (nodes with
`place` and `name`; priority by class, population and capital), named water, park and
wood areas (at the pole of inaccessibility of their largest polygon, from the zoom where
they are about 80 by 80 pixels) and named roads, rivers and streams (motorways by `ref`),
whose ways of one class and text are joined end to end (`Line_merge`, keyed by the text,
across bridges) so that a street is one label path. Per tier, the labels whose zooms
meet the tier's, line paths simplified at a pixel of the tier's detail zoom (exact in the
last tier, as its roads are: a pixel at z16 is 64 at z22), dropped when
shorter than their text, and cut into pieces of 1024 pixels; sorted by the tiers' key
(Hilbert in Web Mercator) and stored as label chunks (cut by size only; in format 3 also
at jumps, and deflated: above) (`osm/render/format/map_labels.mli`) after the geometry chunks
of the data file, with their own tree per tier in the manifest. Only `name` is shipped:
`name:xx` would need a choice of language at build time (one map per language) or
several texts per label (larger chunks, and the client choosing); neither is done.
Measured (`test/render/name_sizes.exe DB`, per labelled way: an upper bound): every
`name:xx` of a language is 87 kB in Luxembourg (`lb` 49 kB, `fr` 18 kB, `de` 11 kB; `name`
is 526 kB), 3% of its label chunks (2.92 MB), and 237 kB in Ile-de-France (`zh` 78 kB, `br`
25 kB, `ru` 22 kB; `name` 4.83 MB), 1.4% of its label chunks (16.8 MB); `name:etymology:*`
keys, about 40% of the raw `name:*` bytes, are not languages.

**Label halos**. In the General, Outdoor and Cycling themes, water names have pale
blue halos, parks and protected areas pale green, settlements ivory, roads,
squares and pedestrian areas warm grey. The palette tints only white halos and
keeps their original opacity. Dark mode uses its own palette. The same text atlas
serves all themes.

**Text** (`web/text_atlas.mli`): each label's whole text is drawn by the browser's 2D
canvas (shaping, bidi, font fallback: Arabic, Hebrew, Devanagari, Thai, CJK and the
rest come out right with no font shipped) into an atlas texture, the halo in one channel
and the glyphs in another, at the device pixel ratio, and drawn 1:1 (point labels
snapped to the pixel grid; line labels warped along their path, `Label_place.ribbon`).
Chosen over a glyph atlas with SDF after a spike: per-glyph atlases lose Arabic joining
and right-to-left order, and an SDF is softer than the canvas's own antialiasing at a
constant pixel size. The atlas is 2048 x 1024 pixels (2048 x 2048 above a pixel ratio
of 1.5): 8 or 16 MB on the GPU and as much in the canvas; texts are drawn there for the
labels near the view only. When full, it empties its least recently used shelf of the
right height (one not used by the current pass); only when none can be emptied is the
whole atlas emptied.

**Placement** (`osm/render/format/label_place.mli`, pure, run by the client and by the
native tests): in world pixels, greedily by priority then OSM id, on a 64-pixel
collision grid; line labels centred along their path, repeated every few hundred pixels
on long roads, skipped where the path bends too much under the text or is too short,
upright; the same text kept apart. Not at the camera's zoom but by a chain of steps of a
quarter zoom from the tier's least zoom (less 0.5), each step trying first the point
labels of the step below, then its line labels, then the rest: zooming in only adds
point labels and zooming out only removes them (hysteresis), and labels change only when
a quarter step is crossed. The invariant: once settled, the labels shown are the chain's
step of the zoom for the set of label chunks of the view, a function of these two only
(not of the order chunks arrived in, the views and zooms visited before, nor of how the
work was cut across frames; but within 0.3 zoom below a tier, the tier drawn, hence the
label chunks, depends on whether the view came from above, the loader's hysteresis); `test_labels` checks the chain, `smoke.sh` a view reached
directly and after a detour. The work (texts measured, then steps) runs on the main
thread in slices of 4 ms per frame (12 ms while no label is shown), only once all the
label chunks of the view are loaded, never while panning: a pan only changes uniforms,
so labels do not move nor flicker. A new set of label chunks is taken in the same
slices (December 15, 2026), the labels shown staying meanwhile: each chunk's candidates
are decoded and sorted once and kept while the chunk stays in the set, and the set's
order is the previous one without the chunks that left, with those that arrived merged
in (`Label_place.rank`): exactly a full sort (`test_label_order`). Before, the whole set
was decoded and sorted in the frame that took it: 50 to 280 ms at zoom 14 over Paris
(130,000 candidates), and a pan there takes a new set every two frames or so
(`bench/m10-france.md`, "Label order on a change of chunks"). Steps computed are kept,
so zooming back costs nothing. Labels fade in (200 ms) and out (150 ms). Everything is one draw call.

**Zooming out below the step shown** (December 17, 2026). The labels of a step are
placed apart at its zoom and stay apart above it; below it, until the view's step is
shown, their anchors converge while they keep their size, and a fast zoom-out piled them
up (Paris 18 to 14 in a third of a second: up to 886 labels drawn, 19,000 overlapping
pairs a frame on average). So each layout below the step's zoom (by more than 0.02)
takes the labels shown in the step's order and hides one whose box (as placed, with its
padding) meets that of a label taken before it, or a line label whose path became
shorter than its text: it fades out (150 ms), stops blocking the others and stays
hidden until the next step replaces it, or fades in again if the zoom comes back above
the step's. Icons go with their text. At or above the step's zoom nothing changes, so
what a step shows settled is as before (`smoke.sh`: the detours, and a zoom-out of a
two levels in one frame with no two labels drawn overlapping, not a test of the hiding
itself: the new step may be shown within the two frames it waits). Both paths (it is the page's
layout); the pass takes 0.05 to 0.65 ms a frame on average on the laptop, 0.15 to 0.65
on the phone viewport throttled 4×, up to 2.3 to 2.9 ms in its worst frames there
(`bench/m10-france.md`): not always under a millisecond. `labelhide=0`: not
hidden; `__map.labelOverlaps()`: the pairs of labels drawn that overlap on screen.

**Labels near the view** (December 15, 2026). Only the labels of the step shown that are
near the view have an item (what a drawn label needs: its fade, its image, its place in
the vertex buffer): those centred within twice their half width of the box the images
are rasterised for (the view grown by a quarter on each side). Showing a step makes the
items for a new box around the view; when the view leaves the box, they are made again
from the step kept (its labels tested against the box without allocating), the labels
still near keeping their fades. What is drawn in and around the view is what the list
of every label placed drew (`smoke.sh`, and Paris compared with the build before). At
zoom 19 over Paris a set of label chunks places about 4,500 labels (a street's name
repeats along it) for about 120 in the view; showing a step took 70 to 290 ms in one
frame, mostly a table of every label whose hash (from `Int64.bits_of_float` of the OSM
id) put most of them in one bucket, and now about 2 ms (at most 7). A label keeps its fade by
its instance (`Label_place.instance`: the same object, piece and class at the same arc
length along its path, to the centimetre); before, the arc length was rounded to 32
slots of the path, and from zoom 20 instances of a long street shared one (52 and 461
labels at Châtelet at zooms 20.5 and 21.75). `labelStats().placed` and `pois` still
count the labels placed in the set; `near` counts those with an item; `drawn`,
`vertices` and `labels()` cover the labels near the view only (before, every repeat of
a name whose image was in the atlas: thousands off-screen at zoom 19). Measured in
`bench/m10-france.md`, "Label items limited to the view".

**Density** (`osm/render/label_style.mli`, `labels.mli`): each place has a floor zoom
by class (city 4, capitals 3, town 7, village 9, suburb 10, hamlet 12, ...) and is shown
from the least zoom at or above it where no place of higher priority shown then is
within 110 pixels, at the latest from its class's last zoom (village 12, town 9): so
villages appear progressively from zoom 9, the largest and most isolated first.

**At the view's edge**: the manifest's box of a label chunk is grown by each label's
reach (half its text, at the least zoom the tier draws it), so a label whose anchor is
outside the view but whose text reaches into it is loaded and placed; its image is
rasterised when its text meets the box around the view.

**Measured** (release build, headless Chrome on the laptop's Intel GPU, the benchmark
mode, warm; `labelCpuMs`, `placeMs` and the others in its result): label chunks are 3.2%
of Luxembourg's data file (2.87 MB raw, 1.87 MB gzipped chunk by chunk; 16.6 MB, 9.2
MB gzipped, of Ile-de-France's 476 MB); a street view fetches 4 to 6 label chunks (about 30 kB each).
Panning: labels cost 0.2 ms of main-thread time per frame on average (p95 0.2 to 1.1
ms; a placement when a label chunk comes into the view, 5 to 8 ms). Zooming: 0.4 to 1
ms per frame at the median (every line label laid out again each frame), placements
every 120 ms of 3 to 5 ms at the median and up to 25 to 37 ms at their worst (Paris at
a pixel ratio of 2.625: 2 frames dropped in 480; texts are rasterised 4 ms per frame at
most). First placement of a page (texts measured, placement, the first 4 ms of
rasterising): 40 to 60 ms at street level in the wasm build (8 to 25 ms for small
views), 73 to 107 ms in the js build. Panning a third of a view and back: the labels in
view are the same, at the same places, and none of those in both views appears or
disappears (Luxembourg and Paris, street and city zooms). Draw calls: one more. The getError of every frame
(1 to 5 ms of waiting for the GPU process while label images were uploaded) is now
done every 64 frames.

**Measured, second round** (`_build-carto-rel`, the same benchmarks against round one's
release build and maps, run within half an hour of each other, the laptop loaded by
other jobs, load average 5 to 9: medians hold, maxima are noisy). The worst slice of label work (`placeMs` max) is 4 to
14 ms in all twelve runs (Luxembourg and Paris; pan, zoom, mid; 1280 x 813 and 412 x
915 at 2.625), against up to 74 ms before (Paris zoom at 2.625: 54 to 13 ms); labels'
worst main-thread time in a frame 8 to 21 ms (8 to 82). Two overruns found on the way:
the 2D canvas draws its texts only when read, so the rasteriser's 4 ms counted the calls
and the drawing came at once in the upload (35 to 45 ms after a pan); it now uploads
every four texts. And the chain read its clock every 16 candidates (slices of 8 to 14
ms); now after each. Atlas: no reset at a pixel ratio of 1, one at 2.625 (the ratio set
at start), the LRU evicting 0 to 40 shelves per run instead. A new set of label chunks
(the job, loaded to shown): 20 to 150 ms at the median, 280 ms at worst, 7 to 75 ms of
work over at most 17 frames.

Draw calls (measured after the review, quiet laptop, load average 1.3 to 2.2, `_build-carto-rel`,
round one's build and maps alternating with this one; median per frame). The second
round first drew 3,701 calls on Paris at zoom 12 (1280 x 813) against 2,795, GPU-bound
under load (96 frames dropped in one run), mostly for the one-way buckets in every tier.
Now the coarse tiers have none, nor a second bridge level (there since M6b; dropped
too, for margin: `Layering.tier_bucket`, above), and the renderer draws a class's
one-way and two-way groups together. Paris mid zoom: 2,763
calls (round one 2,795), 1,497 at 2.625 (1,530); Luxembourg mid 1,574 (1,554) and 880
(894); zoom paths 580 to 909 (524 to 902). Street level (the full tier) still draws more:
pan 487 and 557 (369 and 441) at 1280 x 813, 385 and 361 (278 and 299) at 2.625: the
arrows pass and the one-way groups split by a bridge group of their class. No frame
dropped in any of the twelve runs (round one: one, Paris zoom at 2.625). GPU per frame at
the median: Paris mid 8.70 ms (8.36), street pan 8.08 (7.05); Luxembourg within 0.35
ms of round one. `casing=0` (no casing pass): Paris mid 2,058 calls, GPU 8.12 ms; Paris pan
440 calls, 7.25 ms; Luxembourg pan 377, 5.18 ms (casing on: 487, 5.75 ms): the casing
pass costs -0.4 to +0.9 ms of GPU (at that scale, noise) and 0 to 0.6 ms of CPU per
frame at the median.
Pixels: the full tier's are unchanged by the new maps (0 pixels differ at four street
views); the renderer's merging changes 0 to 313 pixels of a view by 1 or 2 of 255
(blending rounding); the coarse tiers differ where their lines are now joined without
one-way keys (Paris zoom 12: 1.7% of the pixels by more than 8 of 255, 0.01% by more
than 96) and at crossings of bridges (levels dropped below zoom 11, clamped to 1 below
14).

## Points of interest (first milestone, December 12, 2026)

Maps built with `osmq render-chunks --format-v3` (not format 2, unchanged) carry points of
interest: an icon and the name below it (on its right before December 17, 2026; "Name
below the icon" below), or the icon alone for a few unnamed kinds.
`--no-pois` builds the map as before (manifest version 8, byte-identical);
`--poi-label-kb 8` is the size of their label chunks: stored (compressed) bytes since
manifest version 12 (December 16, 2026, "Label sets merged" below); before, the size
before compression, as `--label-kb`, about 1.2 to 2.4 kB stored.

**What** (`osm/render/poi_style.mli`, 58 categories in three groups): group 1, landmarks
and major transport (stations, airports, hospitals, universities, museums, castles,
attractions, stadiums, peaks, viewpoints, town halls, monuments), from zoom 14; group 2,
civic and major everyday places (metro entrances, tram stops, bus stations, ferries,
schools, police, fire stations, post offices, pharmacies, clinics, supermarkets, hotels,
libraries, theatres, cinemas, places of worship, fuel, community and civic centres, camp
sites, sports centres, parkings, tourist information, galleries, manors, memorials,
towers, springs, caves and waterfalls, shelters), from zoom 15.5; group 3, everyday
amenities (restaurants, cafés, fast food, bars, food shops, banks, ATMs, doctors, bus
stops, toilets, drinking water, kindergartens, bicycle and car rental, charging stations,
holiday rentals, fitness), from zoom 17. A point of interest needs a name, but for ATMs,
toilets, drinking water and public parkings (`access` not private, customers, no, permit
nor delivery) mapped as areas of at least 2,500 m² on the ground: those have the icon
alone. Place nodes (labelled as places) and named water, park and wood areas (labelled as
areas) are not repeated.

**Build** (`osm/render/pois.mli`): nodes and areas (an area at the pole of inaccessibility
of its largest polygon), then duplicates: a node of a category inside the box (grown by
30 m) of an area of the same category is dropped when their names are equal or one is
unnamed; bus and tram stops of one name within 100 m of the group's first are one stop
(at their mean position). Priority: the group, then the category's rank, then named
before unnamed, then the area's size; then the OSM id. One label class per category
(`poi_<name>`, its colour for the icon and the text), placed as points.

**Where** (manifest version 9, `osm/render/format/map_manifest.mli`): in two **label
sets** of the last tier, label chunks of their own after the tiers' label chunks: groups
1 and 2 (loaded with the tier, as its labels) and group 3 (loaded from zoom 16.5, kept
down to 16.2). A label set is a label tier with a tier and a least zoom (`label_sets`);
the tiers' own label chunks are byte for byte those of the map without points of
interest, but the last tier's, which lack the house numbers (below). Each label class has
an icon or none and a pass (`label_icons`: the points of interest and the house numbers
are the second pass, only in label sets); a label of a class with an icon may have an
empty text (`Map_labels.check`).

**Landmarks** (December 28, 2026): until then no point of interest showed below zoom 14,
the last tier's first zoom, whatever a theme asked. The summits, passes, railway stations
and airports are now also in two more label sets, of the tiers of zooms 10 to 12 and 12 to
14 (`Pois.landmarks`, table `render/landmarks`; no change of format: a set names its tier).
Each shows from the zoom where it stands 220 pixels clear of those of its kind that go
before it (`Labels.isolate`, as the names of places at 110): the highest summits and
passes (a `mountain_pass` before the other saddles), the stations and airports with a
Wikidata item, an IATA or an ICAO code and the most tags. At the earliest
(`Poi_style.landmark_zooms`): a summit from 10.5 (11.5 under about 1,000 m, 12.5 under
500), a pass half a zoom later, an airport with an IATA code from 10, others from 12 or
13, a station from 12 or 13; without an elevation, or for a halt or a terminal, 14 as
before. The elevation is part of the priority too, by steps of 18 m (24 for the passes):
the highest first where not all fit. The set of zooms 12 to 14 also holds every point of
interest of the categories that a theme shows below 14 (`Pois.early_expr`, from
`Map_theme.label_zoom`: the huts, viewpoints and camp sites of Outdoor), with its usual
zoom: the other themes do not show it. Without these, on an extract of France with its places and
landmarks only, the two sets take 0.78 MB (37,060 labels).

**High summits** (`Summits`, December 28, 2026): the points of interest being placed in
the room the other labels leave (below), a summit lost its name to that of the park or
reserve around it, centred next to it: Teide (3,715 m) had none below zoom 16. The named
peaks and volcanoes from 980 m up are now placed in the first pass, in one band with the
other labels (`Label_place.chain ~one_band`), the highest first: after the towns,
villages, suburbs and roads, before the parks, waters, landforms, hamlets and localities.
These have one place each: what a summit covers is not shown at that zoom. The elevation
is read from the priority: a map built before the landmarks is drawn as before. Over 12
places in the mountains of France (`test_label_kept summits`, 1280 by 800, zooms 12 to 16,
texts measured approximately): Mont Blanc, the Barre des Écrins, the Pic Long, the Puy de
Sancy, the Puy de Dôme and the Mont Ventoux gain their names; no name of a road, town or
village is lost, nor anything in Paris (zooms 13 and 16).

**House numbers** (December 15, 2026): with points of interest, the house numbers (class
`housenumber`, from zoom 17, priority 100,000, below every point of interest's) are in
the label set of zoom 16.5 with group 3, out of the last tier's own label chunks, and are
placed in the second pass, after every point of interest: a house number never takes the
room of a point of interest. Their class is the one class of the second pass without an
icon (manifest version 9 unchanged; a client from before this date refuses such a map:
"label class 18: second pass without an icon"). Without points of interest (format 2,
`--no-pois`) they stay in the tier's own label chunks, in the first pass, byte for byte as
before. Luxembourg: the last tier's own label chunks 2.54 → 1.15 MB, and the set of zoom 16.5
grows from 80 to 1,276 chunks; a view at zoom 14.5 or 15.5 fetches 35 to 51% fewer label
bytes (Luxembourg-Ville and Châtelet, 1280×800 and 411×788). The viewer shows them from
zoom 18.5 only (`Map_theme.housenumber_zoom`, December 23, 2026): from 17, they filled a
dense street, for buildings some 15 pixels wide.

**Label sets merged** (manifest version 12, December 16, 2026): the chunks of the label
sets were far below `--poi-label-kb`: the builder cut them at 8 kB of its format-1
estimate (48 bytes a row plus text and points, about 58 bytes for a house number: 141
rows), while a row stores in about 9 bytes (format 2, deflated): Luxembourg's set of zoom
16.5 had 1,276 chunks of 1.2 kB on average. The rows of a set are still cut into the same
pieces (same estimate, same cuts at jumps in the chunk-id order), then consecutive pieces
are merged, in that order, while the sum of their stored lengths stays within
`--poi-label-kb` (8 kB; since December 23, 2026 up to 1.1 times it, the end chosen as that
of the other chunks, "Chunked maps" above) and the next piece does not start with a jump; the merged rows are
encoded again (never longer than the target so far; else the pieces would be written
alone). Luxembourg: set 0 50 → 19 chunks, set 1 1,276 → 217 (6.4 kB on average), the
index file 192 → 55 kB; Île-de-France: 481 → 159 and 8,719 → 1,517, index 1.47 → 0.64 MB.
The geometry chunks and the tiers' own label chunks are byte for byte the same (the data
file is identical up to the first chunk of a set). The manifest's `label_sets` gains a
third value per set, its `set_chunk_bytes` (8192; information only): version 12. A client
reads versions 11 and 12 alike (records and chunks unchanged; a version 11 map reads with
0). Labels are found, loaded, decoded and cached per chunk as before; a view now loads
more label bytes of the sets (a merged chunk reaches further outside it), fewer chunks
(measured: `bench/m10-france.md`, "Label sets merged up to a stored size").

**Icons**: SVG path data in the manifest, or since version 16 (December 22, 2026; `osmq
map-split --icons-file`) in a file it names (`icons_file`), 40 % of the compressed
manifest: the map starts without it, the icons appear when it arrives (`icon_names`,
`icon_paths`, `icon_boxes`: the
view box, the side on the map, 15 CSS pixels, and a halo of 1.5), 48 icons, 21 kB: no
request of their own, and offline with the manifest. Checked by the reader
(`Map_manifest.check_path`: SVG path commands, argument counts, finite numbers). From
Maki (`github.com/mapbox/maki`) and Temaki (`github.com/rapideditor/temaki`), both CC0 1.0
(their licence files read), rounded to 2 decimals by `tools/gen_poi_icons.py`; each
icon's source in `osm/render/poi_icons.tsv`. The client draws each icon once into the
label atlas with the canvas's `Path2D` (`Text_atlas.get_icon`: coverage in red, the halo
in green, as texts), shared by every class with that icon and coloured by the shader with
the class's colours (96 classes at most).

**Placement**: a second chain over the labels' (`Label_place.chain ~under`): at each
step, the points of interest are placed in the room the labels of that step left on the
same collision grid, with their own hysteresis (those of the step below tried first). The
labels are placed exactly as without points of interest (tested on Monaco, Liechtenstein
and Luxembourg at every step of views from zoom 14.5 to 18, `test_chunks`, and on random
candidates, `test_labels`). A point of interest shown at a step may disappear at the next when a label takes its room. Texts are measured when the chain first tries them (only
the candidates eligible up to the step placed), the same placement as measuring first.
The chain of the labels is kept when only the label sets change (group 3 arriving at
16.5). A point of interest whose icon alone, or the least text below it, does not fit is
not measured (its boxes hold those). The house numbers of the second chain come after the points of interest
(lower priority), with the chain's hysteresis within their band only (December 15, 2026,
`Label_place.step_order`): at each step the chain tries the labels with an icon, those
of the step below first, then the labels without, those of the step below first. Before,
the hysteresis covered the whole chain: a house number placed at a step where a point of
interest at its place was refused (a label of the first chain in its way at that step
only) was tried first at the next, and kept the room at every step above (the Carrefour
Market of 37 rue de Lyon, Paris, hidden by its "37" from zoom 17.25 up). Now a house
number can disappear while zooming in, at the step where a point of interest takes its
room; the first chain, without icons, is one band, placed exactly as before (checked on
Paris and Luxembourg, every step of 29 views). Among the points of interest, a label of
the step below keeps its privilege only against those of its class (one class a
category, `poi_<name>` in the manifest; December 15, 2026): the band is tried by
priority, but a kept label just before the best label of its class not kept when that
one outranks it. A kept café is still tried before the other cafés, no longer before a
museum or a pharmacy that outranks it (before, zooming in at the Louvre, the kept
supermarket "Carrousel du Louvre" hid the "Musée du Louvre" at zooms 16 to 16.5). A point
of interest can then disappear
while zooming in for one of another category of higher priority (in 24 views of Paris
and Luxembourg, 2,022 such drops over their steps, for 5,552 by labels of the first
chain). Since December 17, 2026, the categories' bands of priority (1,000 each)
interleave within a group (the size term, below): a kept label goes ahead of a better one
of another class only when a label of its own class not kept outranks that one. Tested by `test_labels` (the cases above,
synthetic) and `test_label_kept` (on maps with points of interest given as arguments: at
every step of views at zooms 16.5 to 19, no point of interest refused with only house
numbers in its way, nor with only points of interest kept of another class and lower
priority but for that case; the default run reads `web/data/luxembourg.map`, SKIP
without it); the latter property also by `test_chunks` on Monaco and Liechtenstein.

**Landmarks** (December 17, 2026): the Opéra Garnier was not shown below 17.5 in the
browser, Notre-Dame de Paris below 16.25 (reported as disappearing when zooming out). In
the client's placement (dumped with `__map.labelDump()` and placed again natively with
the browser's widths, `test_label_kept replay`: the same at every step) the Opéra never
fits below 17.5: at 14 and 14.25 the neighbourhood "Opéra" and the boulevard Haussmann
are in its way, at 14.5 and 14.75 the Paradox Museum (kept), at 15 and 15.25 the station
Auber, at 15.5 the rue Halévy and the Hôtel Moreau, from 15.75 the rue Halévy, with the
rue Scribe to 16.25, then Paris Story. Kept:

- The size term of a point of interest's priority (`Poi_style.priority`) is 1,000 a
  doubling of its area on the ground from 1,000 square metres, at most 6,000, in place of
  `16 log2` of its area in square Mercator metres, at most 499 (within its rank): a large
  building passes up to six ranks of its group, never a group (group 1 spans 782,000 to
  806,500, group 2 669,000 to 706,500). The Opéra (10,200 square metres) comes before the
  "Bibliothèque-Musée de l'Opéra", a node inside it; still after the station nodes
  (Auber); a supermarket of 4,000 square metres stays after a pharmacy node. The
  1,500·log2(area / 250) term up to 9,000 proposed gave about the same drops with four
  times as many points of interest refused by a kept label of another class, and puts
  most large areas of group 1 before the station nodes. Maps must be built again (no
  format change; manifest version unchanged).

Dropped the same day: a hold of the landmarks' room (from zoom 15.75 the roads' names
avoided the boxes of the points of interest of priority 795,000 or more placed at the
step below). Measured with the browser's widths (18 views of central Paris,
`test_label_kept vanish` with `WIDTHS_FILE`), it cost 4% of the street names at zoom 16
and brought neither the Opéra nor the cathedral earlier in the browser (it keeps only a
landmark placed at the step below; the Opéra never is); holding every eligible landmark,
placed or not, showed both from 15.75 but cost 13 to 30% of the street names at zoom 16.
A first measure, with the texts' widths approximated (several percent too wide), had
wrongly found the Opéra fixed (`bench/m10-france.md`, "Landmarks: measured with the
browser's widths").

**Name below the icon** (December 17, 2026): the name of a point of interest is centred
below its icon (no gap: the text's image has its own margin), on several lines
(`Label_place.wrap`): lines of at most 12 code points where it can, cut at spaces and
after hyphens, never within a word (a longer word is a line of its own); at most 3 lines,
the lines widened as needed to keep the whole name (no ellipsis). The lines are 1.15 font
sizes apart, each centred, in one image of the atlas (key: class and text with its
newlines). The rule is applied once, where the candidates are made
(`Label_place.poi_text`, in the page and in the worker), so everything after it (widths:
the widest line; heights; the images; the dump, where a newline is written `\n`) sees the
wrapped text; `__map.labels()` gives it with its newlines;
`__map.labelMeasure([[cls, text], ...])` gives the sizes of texts as the page measures
them, CSS pixels, for the native tools. A point of interest has two
boxes, the icon's and the text's, each with its padding (one box spanning both placed
10 to 15% fewer), and is placed with both or not at all (no icon alone when its name does not
fit). House numbers, places, streets and areas are unchanged. Measured with the
browser's widths on 18 views of central Paris (`bench/m10-france.md`, "Points of interest:
the name below the icon"): 6% more points of interest of group 1 placed than with the name
on the right and 1.5% more of group 2, for 1.5% fewer drop-outs in group 1 and 4% more in
group 2; the Opéra Garnier from
16.25 (17.5 before), Notre-Dame de Paris from 17 (16.25 before: its three lines reach the
quay below it).

**Balanced multiline labels** (December 22, 2026). The page and label worker use
the same line breaks for points of interest, areas and other styles with a positive
`wrap_chars`. At the narrowest width that respects the style and line limit,
`Label_place.wrap` chooses the fewest lines, then minimises the sum of their
squared lengths, including the last line. For example, `Palais de Justice de Paris`
wraps as `Palais de\nJustice\nde Paris`. The wrapper counts Unicode code points
so it needs no extra font measurements. Placement still uses the measured width
of the widest line.

**Tests and benchmarks**: `__map.labelStats()` and the benchmark's results add
`poiCandidates` and `pois` (points of interest eligible and placed, those with an icon;
`placed` and `candidates` count the labels only, the house numbers of the second pass
included); the benchmark adds `textsMeasureMs`. `offline.sh`
takes `OFFLINE_POIS=Z` (check f: after the region download nothing of the region is left
to store, and every offline view at zoom Z or more places points of interest, with as
many eligible as online, so their label chunks, the set of zoom 16.5 included, came from
the store) and
`OFFLINE_REGION_VIEWS=x,y,z;...` (check f's offline views).

**Measured** (bench/m10-france.md, "Points of interest, first milestone"): Luxembourg
13,045 points of interest, label chunks +30.5%, data file +1.06%; Île-de-France 136,702,
label chunks +55.5% (+21.8% with groups 1 and 2 only), data file +2.36%, build 51.6 to
58.7 s. Label bytes per view at zoom 14.5 and 15.5 (1,000 views weighted by the data):
+20% (Luxembourg) and +29 to 31% (Île-de-France); from 16.5 (group 3 loaded) +37 to 49%.
At the desktop, the labels' work per new set of chunks grows from about 50 to 60–90 ms
(Paris, a street at 16.5), spread over 2 to 3 more frames of at most 4 ms.

## Label placement in a worker (prototype, December 16, 2026)

`labelworker=1` (on by default; pass `labelworker=0` to run on the main thread) moves the label chunks' fetching, decoding, ranking and both placement
chains to a dedicated worker (`label_worker.ml`, built by `web/dune` as a second
executable, `label_worker.bc.js` and `label_worker.bc.wasm.js` with its
`label_worker.bc.wasm.assets/`, the same build as the page's: `target=js` starts the js
one). With `labelworker=0` (or automatic fallback if the worker fails), the page runs
`Label_layer.update` on the main thread with identical placements.

**Split.** The page's loader still chooses the view's label chunks (`label_view`: the
tier, with its hysteresis, and the index pages), but does not fetch them
(`Chunk_loader.set_remote_labels`; `label_request` gives the set and whether its pages
are in). `Label_remote` (page side) sends the set when it changes, with the records of
chunks the worker does not know yet (offset, length, store key, whether stored), the zoom,
the bearing to place for,
the device pixel ratio and the atlas height. The worker reads each chunk once (by HTTP
range, coalesced with gaps up to 32 kB into ranges up to 1 MB, at most 6 requests in
flight; or from the offline
store, below), keeps up to 32 MB of read chunks (least recently used out), decodes and
ranks them as `Label_layer` does (the same code, kept chunk by chunk with its sorted run),
runs `Label_place.chain` then `chain ~under`, and posts the labels placed at the step of
the current zoom. The page keeps the text atlas, the items, their fades and the drawing.

**Measuring.** The worker measures texts with an `OffscreenCanvas` 2D context, the font
string `Text_atlas` uses (the page loads no web font: system fonts, which a worker sees
too). Its widths are those of the page: `labelworkercheck=1` measures every width the
worker sends again on the page and counts the differences (0 in every run). The worker
tells whether a label fits the atlas by its size alone (at most 2,048 pixels wide and a
quarter of the atlas high, as `Text_atlas.fits`); the atlas's room is the page's affair:
the page seeds its width table with the worker's widths and rasterises as for its own
placements.

**Messages.** A result is one message: the labels placed (6 floats each: chunk, row, x,
y, scale, reversed), in a `Float64Array`, and for the candidates the page does not hold
yet, 16 floats each (their fields and measured width) with their texts and points; the
typed arrays are transferred, not copied. The worker forgets a chunk's rows when it drops
the chunk and tells the page (`dropped`). A view message is sent only when the set, the
zoom, the bearing, the pages, the ratio or the atlas height change. A result tells the
bearing it was placed for.

**Staleness.** Each view message bumps a generation (sent back with each result); the
worker works in slices of 8 ms,
yielding with a `MessageChannel` message to itself so the page's messages are read
between slices. A result is for a set and a step: the page shows it if its step is the
view's (and its ratio), whatever its set, as the main thread keeps showing the old set's
labels until the new set's are placed; it counts as settled only once the view's set is
shown at the view's step. The worker starts a new set once all its chunks are read, and
places the step of the latest zoom. Requests none of whose chunks the set still wants are
aborted. The page keeps only the latest result: one replaced before a frame takes it costs
its candidates' registration only (the labels are looked up when taken); a result of
before a change of ratio or atlas height is dropped (`stale`).

**Within the frame.** A result's candidates are read lazily (only those near the view
become `Label_place` candidates); the step is applied as on the main thread. The text
atlas's images are drawn by the worker (`Text_atlas.set_drawer`): the page packs them,
marks them by pass and evicts as before, asks the worker for each new image (its place
taken), and uploads the pixels that come back (`texSubImage2D`, at most 1 MB a frame);
an image appears once uploaded (the label fades in then). The worker draws on an
`OffscreenCanvas` with the same calls and font strings. Measured on Paris and
Luxembourg zooms (phone viewport, 2.625): the canvas draws a text when it is read, 2 to
8 ms each, and that was nearly all the page's label time in its long frames (up to 30 ms
in a frame against a 4 ms budget: the budget is checked between texts, and the drawing
happens at the read every four texts). With the worker drawing, the page's label time per
frame is at most 2.6 to 5 ms (unthrottled), and its frames no longer drop more than the
main thread's (`bench/m10-france.md`). `labelworkerdraw=0` keeps the drawing on the page
(then the raster budget is the frame's and the canvas is read after each image). The
worker's images differ from the page's in a few pixels (14 to 174 of a 1080×2400
screenshot, by at most 34 of 255; with `labelworkerdraw=0`, none): the same calls, so
probably the worker's canvas antialiasing some glyph edges differently (not investigated
further); the labels and their places are the same.

**Images with the result** (December 17, 2026). The worker does not wait to be asked for
the images of a result: with the result it announces those of its labels near the view
(the page's box, the view grown by a quarter, sent with the view messages, again when the
view leaves it; those not sent since the page's atlas was last emptied), then draws them,
those of the labels on screen first, and sends them in batches of about 1 MB (the first
256 kB), keyed by text and class or icon (`Text_atlas.offer`). The page then takes a
place for an announced image without asking for it, and uploads it when it comes (in the
frame that applies the result if it is already there); an image announced but not come
within 1 s is asked. The upload cap stays 1 MB a frame and the frame budget is
unchanged: a result whose images exceed the cap is drawn in parts, each label appearing
(fading in) once its image is uploaded, as before. Eviction and resets are as before (an
evicted image is asked again); the images are the same pixels as those asked for (0
pixels differ at four views). `labelworkerpre=0`: only when asked, as before.

**A full atlas (December 23, 2026).** When no shelf can be reused (the labels shown have
images in all of those of the height wanted), the atlas was emptied: every label vanished
until its image was sent and uploaded again. Panning over Paris on a phone (pixel ratio
2.625, the 2048 x 2048 atlas) did it 3 or 4 times in 6 s with the largest text, and
now and then with the normal one. The images of the labels near the view are now packed
again into a second texture (`Text_atlas.make_room`), by one draw of instanced quads, and
stay on the screen; the two textures are then swapped each time. The second one (16 MB)
is made the first time it is needed. `labelStats()`: `atlasCompactions`, and `atlasResets`
for the atlas emptied (still the case on the page's own drawing, without a worker).

**Fallback.** If the worker cannot start (no `Worker`, its script fails to load or its
`init` throws; 5 s to start), throws later (an `error` event), or stops answering (the
page pings it after 1 s of silence while it waits for labels or images, and gives up 2 s
later), the page terminates it, reports it (`Gl.report`), and places the labels itself from then
on: the loader fetches the label chunks again, the atlas is emptied (the page draws its
images again) and what was shown stays until the page's own placement replaces it.
`labelworkerfail=start|init|crash|silent[:N]` (tests) makes the worker fail at start, at
init, by throwing at the N-th result's next set, or by going silent after N results (it
still draws the images asked for); the hook
`labelWorkerKill()` terminates it as if it had died (`web/test/chunks.sh`, suite
`fallback`: on-screen labels then those of a page without the worker).

**Loader order.** The page sends the view's label chunks once the view's geometry is
requested (its pages loaded, every geometry chunk of the view and of tier 0 requested or
loaded: `Chunk_loader.label_request`), and the worker reads them once the page has the
view's geometry (`mapOk`), or 500 ms after the page lost it (`labelworkerhold=MS`), so
that a chunk that fails or a long pan does not keep the labels away. The main thread's
loader does the same (`Chunk_loader`): the view's label chunks are requested once its
geometry is loaded, or 500 ms after it stopped being; on a fresh page it also waits
for the pages of the view's geometry (the label sets' chunk records are in the manifest
since manifest 12, known before the geometry's pages).

**Start-up.** The worker is started with the page (`labelworkerearly=0`: when the map
starts), in parallel with the manifest's fetch; `labelworkerjs=1` starts the js build
of the worker under the wasm page. Placing the view's labels takes the worker about as
long as the main thread's slices add up to (the same code, measuring the same texts):
from the network, where the page's main thread is busy with the map, the worker's
complete set of labels is on screen 25 to 100 ms sooner at three of four views (two
runs of 3 rounds; at Paris z14 the same, or 60 ms sooner in one run); from the store, where the main thread is idle and its slices run
back to back, 80 to 120 ms later at three of four views (the same at Paris z14): the
worker is initialised when the page's own reads are done, then reads, prepares and
places in turn what the page overlaps (`bench/m10-france.md`, December 17). On a
jump to a fresh view of a warm page, the worker's complete set comes 25 to 40 ms sooner
at Paris, 14 ms later at Luxembourg.
`__map.labelWorker().timeline` (and `worker.timeline`) gives the first time of each step
of the start (epoch ms): the page's `create`… `ready`, `inited`, `view`, `result`,
`apply`, `images`, `upload`, the worker's `view`, `fetch`, `read`, `allRead`, `prep`,
`job`, `sending`.

**Offline.** The worker gets a `MessagePort` to the store worker (`Store.port`, the
store worker's `port` operation): it reads stored chunks there (16 at a time) and fetches
the others through it (`store: true`), so they are written to the store as the page's
loader would. Without the store (`store=0`), plain range requests. Neither kind
goes through the browser's own cache (`range_request.ml`): Chrome would send the ranges
of a file one at a time, each a round trip after the one before.

**Hysteresis.** The chains live in the worker, so does their state: kept from one step
to the next as on the main thread, and the first chain kept when only the sets change.
A change of ratio or atlas height drops everything there (as `Text_atlas.set_dpr` does on
the page).

In a tilted view, "the box" is not the upright one around the ground seen (over a hundred
screens at 60°, whose labels filled the atlas: those on the screen were refused) but the
ground where a label may show, with a margin (`Camera.region`, four half-planes); the
images of the labels on the screen come first when the atlas is full. A page that waits
for labels asks for no frame: it looks at the worker by a timer, less and less often. The
labels of a place not stored are waited for as long as there is no network
(`web/test/idle.mjs`).

**Measured** (`bench/m10-france.md`, "Label placement in a worker"): the same labels
placed as the main thread at four views (wasm and js, network and store) and on screen at
the end of pans and a zoom, the widths identical; the main thread's label work on a load
66–132 ms → 9–21 ms, its label CPU per frame while panning 0.4–1.4 → 0.07–0.18 ms; the
worker's start-up 55–83 ms (wasm), so the first labels come up to 90 ms later on small
views. Its code: 178 kB of js or 240 kB of wasm (release). `__map.labelWorker()` gives
the worker's start-up, its messages, the page's time handling them and the worker's own
counters (`labelWorkerResetMax()` restarts the largest handling time); the benchmark
result counts `framesOver` (frame intervals over 1.05 refresh periods) and `cpuOver16`
(frames of more than 16 ms of CPU).

**Not done.** Chrome's CPU throttling does not apply to workers, so throttled runs slow
the page only. The page still lays out the items (the instance buffer, every frame of a
zoom: curved labels follow the zoom) and handles the fades: measured, at most 1 to 5 ms in
a frame of the zooms above. Contour labels stay on the page (their cost in
`bench/m10-france.md`).

## Coded triangles (M6c)

`osmq render-chunks` stores the triangles of the filled areas
without indices: per feature, its boundary walk as runs of the chunk's points, and two
bits per triangle (`osm/render/format/tri_codec.mli`, ported from the connectivity part
of `~/mountains/Corine/clc_codec.ml`: a triangulation with no interior vertex is a
binary tree hanging from a boundary edge; rings are joined by cutting along one
interior edge per extra ring, which earcut's bridges are). The chunk sections
`tri_topology` and `tri_bits` hold them; the client decodes the index buffer at upload,
then draws indexed triangles. A feature the codec cannot take (a triangle repeating
a point, a directed edge in two triangles, a point inside, a boundary that is not a
disc: earcut's fallbacks on degenerate rings) keeps explicit indices inline (0 of
402,123 features of Luxembourg's full tier, 13 of 158,555 in its coarser tiers; 3 of
3.68 million in Ile-de-France's full tier); `osmq render-chunks` prints the count by
reason. Each feature is decoded again right after it is coded and compared with its
triangulation at build time.

Decoding runs on the main thread when a chunk arrives. By default it is the Rust
decoder `tricodec-rs` (`data/tricodec.wasm`, 30.2 kB, 12.2 kB gzipped, built by
`tricodec-rs/build-wasm.sh` with SIMD128, `SIMD=0` without; `no_std`, no dependency, no
allocation: the page copies the chunk's bytes into its input arena and reads the
indices, and for format 3 the points, from its output arenas; interface version 3:
`td_reserve(chunk_bytes, max_points, max_indices, max_features)`, which refuses counts
the bytes cannot hold (more than 8 points, 4 features or 12 indices per byte; the OCaml
wrapper checks the same first), `td_decode`, `td_points`, `td_point_count`, see
`tricodec-rs/src/ffi.rs`), loaded with the page; `decoder=ocaml` uses
`Map_format.Tri_codec` instead (also the fallback when the module does not load).
Measured (M6c) on Luxembourg's coded map at four views, release builds, headless Chrome on
this laptop (load average 2 to 4), per chunk of about 7,800 triangles: Rust 0.15 ms
(20 ns per triangle; 31 ns from the js_of_ocaml build), OCaml 0.64 ms (82 ns; 97 ns in
js_of_ocaml), against 0.1 ms to read a chunk and 0.2 to 0.3 ms to upload it: the OCaml
decoder would double or triple a chunk's main-thread cost. Both decoders give the
same indices in the same order (`cargo test` in `tricodec-rs/` with
`TRICODEC_REFERENCE_DIR` holding dumps of `test/render/dump_decoded.exe MAP OUT`, and
`node tricodec-rs/wasm-smoke.mjs web/data/tricodec.wasm DATA.chunks DUMP`; for format 3
the dump is `NAME.ref3.bin` and the points are compared bit for bit too).

Sizes per tier, raw and gzipped chunk by chunk, and of the stroke-only classes (lines):
`python3 web/test/sizes.py web/data/luxembourg.map DIR/luxembourg-unjoined.map` (a map
built with `--no-join-lines --name luxembourg-unjoined`).

## Benchmark mode (M6c)

`?map=data/luxembourg.map&bench=lux-pan` (or
`__map.bench('lux-pan')` / `__map.bench({ name, path: [[lon, lat, zoom], ...], frames,
mode })`, a promise) runs a scripted path (`web/bench.mli`: `lux-zoom` country to
street, `lux-pan` street level across the city centre, `lux-mid` zoom 12, the fixed
views `lux-country`, `lux-region`, `lux-city`, `lux-street`; the same for Paris,
`paris-*`, on the Ile-de-France maps; `monaco-pan`), one frame per animation frame, the
camera a function of the frame number. `benchmode=warm` (default) first walks the path
loading and drawing everything (cache limit raised to 1000 MB), then measures drawing
only (a run that had to load is marked invalid); `benchmode=cold` empties the cache and
measures with the loading. The result (frame-time percentiles from the
`requestAnimationFrame` timestamps, frames dropped against the refresh period measured
first, CPU time to issue a frame, GPU time per frame by one
`EXT_disjoint_timer_query_webgl2` query when the device has it, draw calls, per-chunk
read/decode/upload times, bytes fetched, GPU bytes cached, time to settled, canvas size,
pixel ratio, GPU, decoder, build and profile, visibility) is shown at the bottom of the
page and left in `window.__map.benchResult`. With `benchdetail=1` the result also holds
the run's timeline (`web/bench.mli`): every frame (`frameLog`: rAF stamp, callback entry,
CPU ms, labels CPU ms), every main-thread task that handled chunks (`deliveryLog`: start, chunks, bytes,
source, receive/evict/refill/total ms), every chunk read (`chunkLog`: start, chunk,
position in its task, bytes, triangles, read/decode/upload ms and the `getError` part of
the upload), the HTTP requests of the run (`requestLog`) and
the browser's long animation frames and long tasks over 50 ms (`longFrames`, from a
`PerformanceObserver`, with the scripts of each); `bench/m10-france.md`, "The cold-zoom
stall", reads them.

## Release build

```sh
dune build --build-dir _build-release --profile release @web/site   # or PROFILE=release web/serve.sh
```

The release profile is what to measure: wasm_of_ocaml then runs Binaryen's
optimisations and emits one module without source maps, js_of_ocaml minifies. Sizes
(this tree, M6c): release `main.bc.wasm.assets/` 232 kB (78 kB gzipped) plus a 28 kB
loader, `main.bc.js` 187 kB (65 kB gzipped); dev 1.11 MB of wasm in 23 modules (364 kB
gzipped) plus 1.77 MB of source maps and a 75 kB loader, `main.bc.js` 3.9 MB (905 kB
gzipped). A dev build also runs slower. The benchmark result says which profile it ran
(`profile`). Building both profiles in one dune build directory rebuilds the site at
each switch: use a directory per profile.

## Measuring on a phone

What you need: the phone (Pixel 8a) with Chrome, a USB cable, `adb` on this machine
(`/usr/bin/adb`), the maps in `web/data/` (`luxembourg`; for Paris, the Ile-de-France
map `paris` in a directory of their own, e.g. `web/data/idf/`; other variants, such as
`luxembourg-unjoined` and `paris-unjoined`, in that directory too).

1. On the phone, once: Settings > About phone > tap "Build number" seven times
   (developer options); Settings > System > Developer options > "USB debugging" on.
   Also "Stay awake" (screen on while charging) helps.
2. Plug the phone in, accept the "Allow USB debugging?" prompt (tick "Always").
3. `adb devices` must list the phone as `device` (not `unauthorized`).
4. Open Chrome on the phone (any page), keep the phone unlocked, screen up, and leave
   it alone while it runs (lock the rotation: the canvas size is recorded per run).
5. Run, from the repository root:

   ```sh
   EXTRA_DATA=web/data/idf web/test/phone.sh                 # the full matrix (long: about 1.5 h)
   web/test/phone.sh --paths lux-pan,lux-zoom --reps 3       # a part of it
   CHROME=beta web/test/phone.sh ...                         # Chrome Beta instead
   ```

   It builds the release site, serves it on port 8790, makes it reachable from the
   phone as `http://127.0.0.1:8790/` (`adb reverse`), attaches to the phone's Chrome
   (`adb forward tcp:9222 localabstract:chrome_devtools_remote`), keeps the screen awake,
   and runs every variant (`--variants`: `coded`, the map with the Rust decoder,
   default; `ocaml`, the same map with `decoder=ocaml`; any other `NAME`, the map
   `<base>-NAME`, e.g. `unjoined`; `DIR/`, with a trailing slash, the map `<base>` of
   the subdirectory `DIR` of `EXTRA_DATA`, e.g. `v3/` for the same maps in format 3:
   a manifest names its chunk and index files without a directory, so two maps built
   under one name need a directory each; any of these followed by `?K=V&...`, URL
   parameters for that variant's runs only, e.g. `v3/,v3/?chunkbudget=8` to compare a
   parameter of the page, interleaved) on every path at the native pixel ratio and at 1, three rounds in rotating order. Before each
   run it checks that the screen is on, Chrome is in front (else the run is refused) and
   `dumpsys thermalservice` says status 0 (else it waits up to 3 minutes and flags the
   row `throttled`). Options are those of `web/test/phone.mjs` (`--variants`, `--paths`,
   `--dpr native,1`, `--modes warm,cold`, `--reps`, `--frames`, `--target js`,
   `--out DIR`, `--query K=V&...`: more URL parameters for every run); `THERMAL_MAX=1`
   accepts light throttling. `EXTRA_DATA`'s `.map`, `.chunks` and `.mapidx` files are
   linked into `data/`, its subdirectories as they are. Cold runs: pass `--query
   storeclear=1`, else the offline store of the origin (every run is a tab of the same
   profile) serves the chunks an earlier run fetched.
6. Output (printed, and in the `--out` directory, by default a new `/tmp/osm-ng-phone-*`):
   `runs.tsv` (one row per run: frame-time percentiles, dropped frames, CPU and GPU
   time per frame, draw calls, chunk decode and upload times, MB fetched, canvas,
   thermal status before and after, `gl_errors`: the WebGL error flags, context loss
   and `__map.errors()` read after the run, `browser_log`: the browser's warnings and
   errors from the CDP Log domain, where WebGL errors appear), `runs.jsonl` (the full
   results, these two lists included) and `table.md`
   (medians over the rounds per mode, path, pixel ratio and variant; with the device,
   Android and Chrome versions). The decision rule of PLAN.md M6c reads the `p95`
   column of the pans (`lux-pan`, `paris-pan`): the best one, unless two are within
   noise (compare the rounds in `runs.tsv`), then the smaller download (`sizes.py`).
   On the phone, frame times are quantised to the display's period (`refresh_ms`): two
   variants that both keep up tie there, and the GPU column (one timer query per frame;
   per-pass queries mean nothing on Mali) separates them.

Without a phone `web/test/phone.sh` prints `SKIP` and exits 0. `DESKTOP=1
web/test/phone.sh --emulate 412x915x2.625 ...` runs the same matrix against this
machine's Chrome (launched headless on the GPU, attached the same way), with a
Pixel-sized viewport.

Manual fallback, without USB: serve on the network (`PROFILE=release BIND=0.0.0.0
web/serve.sh`; anyone on that network can then read the site: use a trusted network,
stop it afterwards), and open on the phone
`http://LAPTOP-IP:8000/?map=data/luxembourg.map&bench=lux-pan`
(`&dpr=1` for the pixel ratio 1, `&benchmode=cold` with the loading). The result appears
at the bottom of the page after about 20 seconds; read the `frame p95` and `GPU` lines,
reload for another round, and change `map=` for the other variants.

## Routing (M7)

Build the CCH tool and the runtime, then a routing pack per extract (after the steps
above; the routing graph is extracted from the base tables if needed):

```sh
(cd routing-rs && cargo build --offline --release)        # routing-rs/target/release/cch
routing-rs/build-wasm.sh                                   # web/data/routing.wasm
$OSMQ routing-pack /tmp/monaco.db --map web/data/monaco.pack --out web/data/monaco.routing
dune build --build-dir _build-web @web/site                # copies them into the site
```

Then open
<http://127.0.0.1:8000/?pack=data/monaco.pack&routing=data/monaco.routing>. Liechtenstein
the same way. `osmq routing-pack` runs `cch build` (option `--cch BINARY`, default
`$OSM_NG_CCH`, else `routing-rs/target/release/cch`, else `cch` from the `PATH`); `--map`
takes the frame (the Mercator origin) from the map pack, so that routes overlay the map
exactly; without it the frame is computed from the geometry tables as `render-pack`
does (same result). The client refuses a routing pack whose origin differs from the map's.
The pack is streamed to the file as it is built (the graph and the topologies pass
through `FILE.routing.tmp.*` next to it), so that a country's pack (gigabytes) does not
sit in memory; `--reuse` takes `routing/vertices`, `routing/edges` and
`routing/restrictions` as `osmq routing-graph` left them instead of extracting the graph
again.

**Updating a pack.** Each build cuts the graph afresh, and a few new roads are enough to
move cells and separators elsewhere. To keep two successive packs alike where the roads
are the same, write the partition of a build and give it to the next one:

```sh
$OSMQ routing-pack NEW.db --map NEW.map --out NEW.routing --cells \
  --previous OLD.partition --partition-out NEW.partition
```

(the first time without `--previous`). The partition file holds the separator tree, the
order of the vertices, by OSM node id, and the cells of each profile group; about a tenth
of the size of `.rchunks`, it stays with the builds and is not published
(`routing-rs/cch-build/src/partition.rs`). The vertices of both graphs keep their place,
the new ones are fitted in, and the parts whose separators have grown too much are cut
again (`routing-rs/cch-build/src/reuse.rs`); a cell is split when it exceeds the target
size by a quarter, and merged with a neighbour when both take less than three quarters of
it. The build prints what it kept. A damaged file, or the one of another map, is an error.
A group that the file does not have, or made with other options, is cut afresh with a
message; other cell options cut the cells afresh and keep the tree. Without `--previous`
the pack is the same as before, to the byte. Pass the same `--map` frame (origin) as the
old build, or all shapes move. Measurements: `bench/m10-france.md`, "Routing: reusing
the partition".

**Slopes.** Given a terrain pack (or several, the first one that has a tile gives it; the
packs of "Relief and contours", split or not), the times by bicycle and on foot take the
slopes into account:

```sh
cargo build --offline --release --manifest-path dem-rs/Cargo.toml   # dem-rs/target/release/dem
$OSMQ routing-pack DB --map NAME.map --out NAME.routing --cells --dem NAME.dempack
```

`osmq routing-graph` has the same option. The tiles are decoded by `dem --decode-stream`
(option `--dem-tool BINARY`, default `$OSM_NG_DEM`, else `dem-rs/target/release/dem`, else
`dem` from the `PATH`). Without `--dem`, or where the packs have no tile, the ground is
flat. Give it to each build: the packs with and without slopes have little in common.

**Travel times.** The weight of an edge, in tenths of a second, is its length at the speed
driven there plus the delays of the nodes passed. The speed (`osm/routing/profile.mli`,
whole km/h by car and by bicycle, 4.5 on foot) comes from the class of the road, a part of
its speed limit for cars, its surface, smoothness and track type, and the difficulty of the
path on foot. The delays (`osm/routing/delay.mli`): 12 s at traffic lights, less by bicycle
where `red_turn:*:bicycle` allows some turns, 5 s at stop signs and level crossings, 2 s at
give-way signs; and up to 25 s, on foot and by bicycle, to cross or join a busier road (56 s
if it is also wide and fast) which passes through the junction (not one which ends there),
less with a marked crossing, an island or lights. The arc arriving at the crossing bears it.

With `--dem`, each edge is followed in steps of 20 m and each part takes the time of its
slope, in each direction (`osm/routing/slope.mli`). On foot, the curve of the signposts of
the Swiss hiking network, for 4.5 km/h on the flat: 1.4 times as long at 10% up, 2.3 at 20%,
7% less at 5% down. By bicycle, the speed that an ordinary rider keeps up (85 kg with the
bicycle, 75 W at the wheel on the flat, 160 from 4% up): on a good road 11.2 km/h at 5%
up, 6.3 at 10%, never less than pushing it, and at most 27 down, less on poor ground and beyond 10%.
The heights are those of zoom 12 (`osm/routing/dem.mli`), averaged over some 50 m
around, then along each edge between its ends: the noise of the terrain would add climbs
everywhere, and a road is smoother than the hillside that it follows. Bridges and tunnels go
straight from one end to the other, ferries are flat.

**Three profiles by bicycle.** `bicycle_fast` takes the shortest time; `bicycle` (balanced,
the default) and `bicycle_safe` also avoid the traffic. For these two the weight of an edge
is not a time but a cost (`Profile.cost_ds`):

    cost = time + aversion × (stress × (time without the delays) + 2 × delay of the crossings)

with an aversion of 0 (fast), 25% (balanced) and 100% (safe). The stress is that of the
traffic along the way, in percent, for each direction: 300 on a trunk road, 200 on a primary
one, 140, 70 and 40 on secondary, tertiary and unclassified ones, 20 on residential streets,
10 or less away from cars; more from 70 km/h or with several lanes each way, less up to
30 km/h; 15% of that on a cycle track of its own, 40% on a lane, 50% on a bus lane, 90% where
the lane is only painted for show (`shared_lane`), each on the side of its direction (traffic on the
right); two thirds along a signed cycle route (`route=bicycle`). A bad surface adds 20. A
road costs at most some four times its time, and never less than it: the best cycle path
is only what it is, and a detour has to be paid for in minutes. The three profiles are open
to the same roads, and share a topology.

**Turn restrictions.** The car obeys the relations `type=restriction`
(`osm/routing/restriction.mli`): `no_*` and `only_*`, via a node or via ways, from the tags
`restriction:motorcar`, `restriction:motor_vehicle`, `restriction:vehicle` or
`restriction`, but not those with `except=motorcar` (or `motor_vehicle`, `vehicle`). Several
`only_*` from the same road at the same junction leave the choice between their exits. Those
with hours or conditions (`restriction:conditional`) are ignored, as are the relations that
lack a member. Bicycles and pedestrians obey none: many signs do not concern them, and the
data seldom says which.

Forbidding the turn alone would send the car past the junction, to turn round in the road and come
back. So the U-turns by which a car could evade a restriction in less than 5 minutes are
forbidden too (`EVASION_LIMIT`, `routing-rs/cch-build/src/turns.rs`), except at dead ends,
where a car has no other way. Elsewhere a route may still make a U-turn at a junction, where it
gains nothing by it but near the ends of the route.

The road graph does not change: a vertex where what is allowed depends on the road taken to it
gets copies in the topology of the car (`routing-rs/cch/src/copies.rs`), each with the arcs
that may follow. A copy has the place of its vertex in the order, which is that of the graph
without restrictions: a relation added or removed changes the cells around it only. The
restrictions are in the table `routing/restrictions` and in the section `restrictions` of the
pack. Roads that they close off entirely, almost always by a mistake in the data, are left
out of snapping; `cch build` prints how many (`closed off`): a jump of that number between two
builds is to be looked into. They apply only if the car is alone in its group (the default). Sizes,
times and the routes that change: `bench/m10-france.md`, "Turn restrictions".

The pack says which metric gives the time of each profile (section `time_metric`): that of
`bicycle_fast` for all three. The runtime adds its weights along the route found, so that the page
shows a real travel time and not the cost. A pack without this section (made before it) has
the time equal to the cost.

`python3 bench/routes.py luxembourg PACK.routing` prints the distances and times of some
real routes; with `--roads`, also their share on busy roads.

URL parameters: `routing=` (the routing pack; by default the file next to the map pack
with the extension `.routing`, when it exists; `routing=0` gives the plain viewer),
`wasm=` (default `data/routing.wasm`, or its published name),
`profile=car|foot|bicycle|bicycle_fast|bicycle_safe`,
`route=lon,lat;lon,lat` (the points at load, the stops between the first and the last).

**Names.** The chunks and the index of `NAME.rcells` are `NAME.rchunks` and `NAME.rcellsidx`,
unless the manifest names them: with `cch cell-split PACK DIR --name france-20261222` (even if
there is only one part), it has a section `data_file`, `france-20261222.rchunks`, and its version
is 8 instead of 7 (with turn restrictions, 9 in both cases); the chunks and the index are the
same. So the manifest can be published under another name, as a map's. A viewer from before that
refuses it, and shows the map without routing: it never looks for the chunks in the wrong files.

**Stops.** A route can have up to 8 stops between its ends: "Add stop" in the panel (then a
tap on the map) or in a place's card puts one where it costs the shortest detour, and
dragging the route with the mouse adds one there. The panel's rows move a stop earlier or
remove it; markers can be dragged. The route is computed leg by leg with the runtime's two
points, and the legs between stops that did not change are kept (`route_ui.ml`).

**Alternative routes.** For a route without intermediate stop, at most two other ones
are in grey under it; a tap on one makes it the route, for the panel, the climbs and the GPX file
too, and the former one becomes grey. Any change of the stops or of the profile starts again with
the best route; but while the origin follows the user, one that they chose stays within 50 m of
it or of its start (its time is then still that from the start), and the search waits until they
have been in place for 10 s. They are looked for once the route is shown and has not changed for 300 ms
(`route_ui.ml`, `search`), so never while a marker moves; if the cells they need cannot be
fetched, there are none and nothing is said. The search is on the main thread, and held it for
at most 50 ms by car, whatever the length (France, a laptop, December 26, 2026), but 70 ms at
50 km by bicycle or on foot around Paris and 200 ms at 130 km: for these, it is not done beyond
50 km. It can fetch as many bytes as the route did: 9.6 MB after 7.9 from Paris to Lyon by car.

In the runtime (`routing-rs/cch/src/alt.rs`), each costs at most
25% more than it, shares at most 70% of its cost with it and with the other one, and makes no
detour: every stretch of a quarter of the cost of the route is itself a shortest path. They
obey all that a route does. `rt_alternatives` looks for them, after the route and
apart from it, and `rt_alternative` puts one in the record and the polyline; on cells, the
first may ask for more chunks. `cch route` and `cch cell-route` print them with
`--alternatives 2`. How often there are some, and the bytes they take: `bench/m10-france.md`,
"Alternative routes".

**Cell packs** (`routing=data/NAME.rcells`; M8, format 9, or 7 and 8 without turn restrictions; `cch
cells PACK.routing NAME`, documented in `routing-rs/cch/src/cells.rs` and
`osm/render/format/route_pack.mli`). The topology of each profile group is cut into
cells, with the skeleton T above them. The page fetches by range what a route needs:

- the group's T (with its geometry chunks) at the first point placed; with
  `routeprefetch=1` at load instead, which is what the tests use to measure the start
  apart;
- the cells around the snapped points (strict mode), or the hybrid defaults of the
  metric (`routemode=hybrid`);
- the cells that unpacking reaches.

What a route needs is only known step by step: each part expanded names the next ones.
So the page does not wait for a whole round of answers: it loads each answer as it comes
and tries again at once (`Routing.fetch_some`, `Route_ui.drive`), asking for the next
parts while the others are on their way. Both ends of a leg are snapped at the same time,
and a snap asks together for every index page, cell and piece whose boxes contain the
point (it needs them all). No byte more is fetched. Paris–Nantes by bicycle on the site
(377.6 km, 16 MB, December 22, 2026; four runs of each, alternating, no offline store):
9.9 to 16.6 s before, 6.0 to 8.1 s after; by car (6.6 MB, one run) 4.9 s and 3.1 s. The
line's speed is then the limit, about 2.6 MB/s in this test. For the bicycle route, 9.1 MB
are the pieces' metrics (`OSMRSEPM`), about half of it weights and half unpacking data.

A geometry chunk shared by two groups is stored once, next to the first part that needs
it. A later group reads it from there, but gets its own copy of the chunks of its T (so
that T stays one range) and of chunks under 32 kB (16 kB before the retuning that followed format 6's phase 1: the
copies cost file size, not route bytes, and save requests). The cut aims at cells of
at most 128 KiB with their geometry (or a hundredth of the group, when larger), counted
at the sizes of format 6's chunks since its phase 2 (`cch_build::cells::Estimate`;
format 5's 512 KiB counted the geometry and the routing data at about 4 to 5 times
these sizes, which gave about the same cells).
France at 1 MB cells (format 5):
`.rchunks` 3.52 GB, `.rcells` 3.17 MB. A short car route fetches about 20 MB,
Lille–Marseille 63 MB (`bench/m10-france.md`, "Country-scale web loading"). The same cells
in format 6 since its phase 2: `.rchunks` 0.92 GB; car start 4.7 MB, then a short
route +2.9 MB, Lille–Marseille +14.7 MB (`cch cells --cells 0 --max-bytes 1048576
--estimate format5 --share-min 16384`; "Routing format 6, phase 2").

Format 6 (`bench/m10-france.md`, "Routing format 6, phase 1") stores a geometry chunk's
shapes as BP32 deltas on a 0.1 grid (the map chunks' codec, `tricodec-rs/src/bp32.rs`,
compiled into the routing module), its edges in Hilbert order, and no segment index:
the runtime builds a chunk's snapping tree (a leaf per 16 edges) when a snap first
reaches it, never for the chunks loaded only to unpack a route, and decodes an edge's
points when a snap or a polyline needs them. The monolithic pack's coordinates are on the
same grid (`osmq routing-pack` rounds them), so the cell pack gives back its float32
values bit for bit and its routes equal `cch route`'s. A format 5 cell pack is refused
(rebuild it with `cch cells`, from a monolithic pack written by `osmq routing-pack`
since).

Since phase 2 of format 6 (`bench/m10-france.md`, "Routing format 6, phase 2"), the
skeletons, cells and defaults (chunk version 6, the manifest's `sizes` 11) are compact:
upward heads as 0-1-2-4 StreamVByte deltas (`cch::svb`), degrees, ranks, boundaries,
arcs and flags in BP32, no edge ends (an edge's ends are its arc's), the edge weights
and the defaults' weights in BP32 (the edge weights read one value at a time for a
route's end edges), the
defaults' middle vertices as BP32 of their rank below the arc's tail. The runtime
decodes a part at load into the arrays it used before and drops the chunk, keeping only
the weights compressed. The units are unchanged (0.1 s, 0.1 m), so routes still equal
`cch route`'s on the same monolithic pack. A cell pack cut before phase 2 is refused
with a message saying to cut it again (`cch cells`); the monolithic pack is unchanged.

Format 9 adds the turn restrictions: a cell or a separator piece lists the arcs of its edges
that go to or from copies of vertices (`cch::cells::Moved`). Only the manifest and the chunks
with such a list have the new version number: pages, geometry, and the chunks without
one are written as in format 7. The page still reads formats 7 and 8, for the regions already
downloaded, whose cars turn as before until their update. A page from before format 9 refuses the new
manifest and has no routing until it is reloaded.

Controls: a click sets the origin, the next the destination, later ones move the
destination; drag a marker to move it, the route follows at every pointer move; the
selector (top right) changes the profile (the points are snapped again for it), `clear`
removes the route. Drag elsewhere pans, as before; double-click still zooms (its first
click also places a point). The HUD shows the distance and the travel time, and the
times of the last snap, the last route (CCH queries, unpacking, polyline) and of each
customisation (each profile is customised when first selected). In the panel, a row under the
buttons chooses between Fast, Balanced and Safe by bicycle, when the pack has them; the choice
is kept (`localStorage`, `osm-ng:bicycle`).

The routing pack (`osm/render/format/route_pack.mli`, one file): the routing graph
(`OSMGRAPH`, with `edge:length_dm` and one metric per profile) and one CCH
topology (`OSMCCH`; that of the car with copies of vertices, sections `copy_of:0` and
`copy_arcs:0`) per profile group (`osmq routing-pack --groups`, default
`car;bicycle,foot,bicycle_fast,bicycle_safe`: the car network alone, the bicycle and foot
networks together; with `length` in a group, also the metric of the shortest routes, which the
page does not use) as nested files, the arc -> edge map, the edge shapes in the map's
frame (`float32`, as `line_xy`, rounded to 0.1), and the snappable segments in Hilbert
order. The runtime
(`routing-rs/cch/src/ffi.rs`, which documents the export table and the memory protocol)
loads it in place, builds a packed R-tree over the segments (fanout 16, a profile mask per
node), customises on demand, snaps to the nearest segment of a road open to the profile
and in the largest strongly connected component of its open arcs (so any two snapped
points have a route), and routes between mid-edge positions: up to four CCH queries
(two exits of the origin's edge, two entries of the destination's; more next to a turn
restriction, where an end of an edge has copies) plus the direct route
along a shared edge, then unpacks the best one and writes the polyline.

Memory: only `rt_alloc`, `rt_open` and `rt_alternatives` (its buffers, when they are too
small) allocate in the Rust module for a monolithic pack, so only they can grow its
memory (which detaches typed-array views); everything later
calls need (metrics, query and unpacking stacks, snapping stack, path and polyline
buffers) is allocated by `rt_open`, sized from the pack. On a cell pack (ABI 3) loads and
customisations allocate, a snap allocates the snapping tree of a geometry chunk it
reaches first, and a route grows its unpacking buffers and the polyline arena when it
needs more (doubling, from 16,384 points): the arena then moves, and its capacity in the
result record changes. `routing.ml` makes its views (the result record as a
`Float64Array`, the polyline as a `Float32Array`, both wrapped as Bigarrays) right after
`rt_open`, and after each call compares `memory.buffer` with the views' buffer (rebuilding
them if it changed, or on a cell pack if the polyline arena's capacity changed:
`routeState().viewsMade` stays 1 on a monolithic pack). The route overlay is uploaded
to its texture straight from the view of the wasm memory.

Main thread: routing runs synchronously in the event handlers. Measured in headless
Chrome on Liechtenstein (`web/test/route.sh`, means over 4,000 queries, minimum of 5
blocks, machine lightly loaded): a snap 3 to 4 µs, the CCH queries of a route about
20 µs, unpacking and polyline about 17 µs; so a drag reroutes far within a frame. Not
within a frame: the customisation of a profile (3 to 4 ms here, up to 20 ms measured
under heavy load; once per profile, at the first use) and `rt_open` (26 ms, 85 to 290
ms under load), which both grow with the graph. They are what will move routing to a
worker for larger regions. `Routing` is the only module touching the wasm module,
through a synchronous request (snap, route) / result (record, polyline) interface:
moving it to a worker changes `routing.ml` and its callers in `route_ui.ml`, nothing
else.

Snapping keeps to the largest strongly connected component of the arcs open to the
profile (computed by `rt_open`), so that any two snapped points are joined by a route:
on Monaco this sets aside 145 of 2136 car edges, 524 of 5625 bicycle edges and 89 of
5968 foot edges; on Liechtenstein 196 of 12647, 515 of 26029 and 207 of 26588
(`cch bench-pack` prints these counts): roads cut by the extract's boundary, and roads
usable in one direction only from the rest (such a road is never snapped to, even as
an origin).

Known limits: turn restrictions with conditions (hours, vehicles) are ignored; the slopes are those of the terrain around, not of the
road: too steep or too flat where it is cut into the hillside or stands on an embankment,
some 3 to 5 m too low at the ends of a bridge over a deep valley (up to 15), and the top of
a short steep bump is cut (a tenth of the height of a hill 800 m long, a quarter if it is a
sharp edge between slopes of 20%); steps and paths with a `sac_scale` take the slower of
their speed and of that of the slope; the lights of a junction delay all turns alike;
barriers are folded onto edges at graph extraction,
so a barrier at a junction closes all its edges for the profile; a route may make a
U-turn at a vertex next to an endpoint (unless it evades a turn restriction), never in the
middle of an edge; the travel time
of a partial edge is proportional to its length, the delays at its end and its slopes
included; a click anywhere snaps (no distance
limit: a click in the sea snaps to the nearest open road or pier); the first click of a
double-click places a point; a route runs up to five CCH queries (two exits by two
entries, then the best one again to unpack it); no guidance.

## Offline (M8)

The page keeps what it loads (map and label chunks, routing chunks, the two manifests)
in an offline store, so that a second visit reads it locally and a visit with the server
down still works; a service worker keeps the app shell; a region can be downloaded
ahead. Modules: `store.mli` (the page's client), `store_worker.js` (the worker owning the
store: layout on disk, crash safety, eviction; SHA-256 through `crypto.subtle`),
`store_hash.js` (BLAKE2b-128, for maps older than manifest version 8, and the routing
runtime's hash64 in JavaScript), `offline.mli` (URL parameters, manifests,
service worker registration, region panel, hooks), `sw.js` (the service worker).

URL parameters: `store=0` (no store: everything from the network, as before),
`storecap=MB` (a byte cap, least recently used files evicted beyond it; downloaded
regions excepted), `storeclear=1` (empty it at start), `storeverify=1` (hash every file
read too, not only its length), `sw=0` (no service worker), `manifestwait=MS` (the
manifests asked to the network first, which has that long to answer before the stored ones
are used; default: the stored ones first), `autoupdate=MB`
(the largest update of downloaded regions installed by itself, default 50, and 10 over
mobile data; `MB,MB` for both; 0: none).

**Keys: content, not byte ranges.** A map or label chunk is stored under `s` + the
SHA-256/128 of its bytes (a map of manifest version 8) or `m` + their BLAKE2b-128 (older
maps), which the map manifest already carries (`chunk_hash`; for a
chunk of format 3, of its geometry prefix: the store holds prefixes only, the bytes
drawing needs, and downloaded regions too; a label chunk of version 2 is stored deflated,
as served, and inflated each time it is read); a
routing chunk under `r` + its hash64, which the `.rcells` manifest carries (and which
`rt_cells_load` checks). The key's first letter names the hash the worker checks the
bytes with. A key names exactly one content: a chunk unchanged by a
regeneration is still valid, a changed one has another key, so a regenerated map can
never be drawn with old chunks; a map rebuilt from BLAKE2b-128 to SHA-256/128 names only
`s` keys, so its old `m` files are never reused, only evicted (as those of any changed
map). Every byte fetched is hashed by the worker against the
key its manifest gives before it reaches the page or the disk (the chunks of one request
hashed concurrently, `Promise.all`, for SHA-256): if the server regenerated
its files after the page read the manifest, the chunk is refused (state `Stale`, a
message asks to reload), never drawn, routed on or stored. `crypto.subtle`, like OPFS,
exists only in a secure context (https, or http on localhost): elsewhere the store does
not start and the page runs from the network only.

**Manifests and identities.** The page starts at once from the stored copy of `NAME.map`,
whose files are known to be there, and only goes to a newer version once the server has
answered in this visit. It is asked each time (`cache: no-cache`: a few bytes when
unchanged), and its answer is looked at 1.5 s after the start. When it is another version,
it is kept aside (`d/ID.next`), and:

- if the page was not touched yet (pointer, wheel, key), it is opened again by itself, at
  the same view, on that version, without waiting for the network again. Once for each
  version, remembered over visits (`localStorage`, `osm-ng:switched`);
- else, or if that was already done, a message offers to reload.

What is kept aside is not used by a later visit before the server has answered to it. With
`manifestwait`, or after the button of the message (10 s), the network is asked first; the
stored copy is used if it fails or is late. The page never changes version while open.

The routing is always of the version of the map: `NAME.rcells` is loaded once the map is
shown, from the network if the map of the server is the one shown (3 s; 250 ms when the
address has a route), and the store records the identity of the map it goes with. Else the
one stored with this map is used, and if there is none there is no routing, rather than that
of another version. A manifest stored before this was recorded is not used without the
network, until a visit with it.

The directory of the relief, which changes very rarely, is also taken from the store, and
checked after; a new one is for the next visit with a network, and only the console says so.
Meanwhile the tiles still to fetch are checked against the directory of the page: those that
changed are refused, and a coarser relief, or none, is shown there. With the next directory,
the tiles that it does not name at once are removed from the store, but for those of the
downloaded regions, and fetched again when needed.

The identity of a manifest is the hash of its bytes
(SHA-256/128 for a map manifest of version 8 and a `.rcells` of version 7 or later, read from their
headers; BLAKE2b-128 for older ones, so that a file unchanged since an older store keeps
its identity). A new
identity replaces the stored copy (one atomic write) and the previous version's files
no longer named by any manifest or region are removed. With the network down (or an HTTP
error) the stored copy is used. A manifest and its chunks always come from the same
version: the page uses the manifest it holds for the whole session. A map manifest with
pages (format 5) names its pages at once and its chunks as its pages load: the keys
are added to its dataset as they become known, over visits (same identity); when the
identity changes they are replaced, so the unchanged chunks of the new map that sit on
pages not loaded yet are removed too and fetched again when needed. A page read once
per visit can be older in the least-recently-used order than the chunks it names, so
under a cap it may be evicted first (it is then fetched again; within a downloaded
region it is pinned).

**Downloaded regions and map updates.** With a downloaded region, the store keeps up to
two versions of a map: the newest seen, and the one *held*, which the regions are of
(all the regions of a map are of one version). The held manifests, of the map and of its
routing, are files of their own (`d/ID.HASH`, named in `index.json` under `held`), that
only a download replaces; the regions' keys (index pages, map and label chunks, routing,
elevation) are pinned. The version is chosen once per page, for the map and its routing
together:

- at first the held version, whose files are all there. If the network has a newer one, now
  or once the connection is back, the page is opened again on it, or a message offers to, as
  without a region: by itself once for each version, so a page whose regions stay old
  starts on them at each visit, with the message;
- on the newest version, what is browsed goes to the store as usual, which leaves less for
  the update to fetch;
- the connection lost while on the newest version: when a request has failed for lack of
  network (not one aborted, nor an HTTP error), the view still for a second or two is not
  complete (or the route lacks data) within a downloaded region, and one more request
  fails too, the page is opened again on the held version, at the same view. By itself
  only if nothing else would be lost: with a route, a panel open, the location followed or
  the full screen, or if that already happened within five minutes, a message offers it
  instead. Nothing is done without the service worker in control of the page. The view,
  the points of the route and its profile, and whether the location is followed, are kept
  over these reloads (`sessionStorage`, `osm-ng:resume`).

The drawer of the offline maps shows "Update available" with the bytes to fetch (for which
it reads the new version's index pages) and an "Update" button; a small update does not wait
for it (below). The update fetches the missing keys only, so an interrupted one goes on from
there. Once all the regions are there, the manifests are written, then the regions' keys
and the version held change in one atomic write of `index.json`: a crash leaves the old
version or the new one, whole. The files only the old version named are removed when no
page can be using it (each store worker holds a shared Web Lock; until then they are
`retired`: still pinned). Downloading a new
region when the server has another version updates the others with it. A third version
replaces the newest, never the held one.

**Updates without asking.** An update of at most 50 MB, or 10 MB over mobile data
(`navigator.connection.type` is `cellular`; Safari, Firefox and computers do not tell, and
have the general limit), as the drawer would announce it (patches included), is installed
by itself, by the same path as the button's. The page looks for one after its start, when the network is back, and every hour if it stays open;
each time once it is visible and has been idle for three seconds (nothing loading, no
route being computed, the view still). This costs the two manifests, a few bytes when
unchanged, and for a new version its index pages and the indexes of the patches. Nothing is asked nor announced: the page
stays on its version, the next one has the new one. The drawer, if open, shows the
progress and "Cancel" as for the button.

- Two settings in the drawer, under the downloaded regions: "Update automatically" (on by
  default; off, nothing is looked for unless the drawer is open, and an update in progress
  stops) and, where the browser tells the type of the connection, "Large updates over
  mobile data" (off by default: the general limit there too). They are in `localStorage`
  (`osm-ng:auto-update`, `osm-ng:auto-update-mobile`: `1` or `0`), and the other tabs
  follow.
- The limit is read when an update is found, and again when it starts. When the connection
  or a setting changes, an update in progress stops if what is left is above the new
  limit, and one refused under a lower limit is made. What was fetched is kept.
- Larger updates, and all of them when the browser saves data
  (`navigator.connection.saveData`), are only offered. So is one whose patches turn out to
  be unusable, if the whole chunks would exceed the limit: it stops there.
- A hidden page does not start one, but finishes it. Nor does one start beside a download.
  A region downloaded meanwhile, in any tab, takes the place of the automatic update, and
  brings the other regions to its version if it is another one. The "Update" asked for
  during it is the same one, shown.
- One tab at a time does it (the Web Lock `osm-ng-auto-update`); the others look again
  after a minute. Without Web Locks there is no automatic update.
- Nor is there one while the files of the version before are kept for an open page: a page
  open for weeks does not add those of every version, and the following updates are only
  offered until it is closed or reloaded.
- After a failure (reported in the console only), it goes on from what is stored at the
  next check, or when the network is back, at the soonest 10 s later, a delay that doubles
  each time. Once cancelled, it does not start again by itself in this page, unless
  the setting is turned off and on.

A tab opened before an update has an index of its own in memory, and would write back the
old version: new visits would then fetch the update again and again. So `index.json`
starts with a `revision`, which changes with the regions; before it writes the index, a
store worker compares it with its own and, if another tab changed the regions, takes them
over, with the files they name (under the Web Lock `osm-ng-store-index`). The page itself
goes on with the version it started on, whose files stay until no tab is open. A region
removed during its update does not come back.

A store from before (regions without a version): the manifests stored are taken to be the
regions', set apart at the first start, before the network's can replace them. If they
were newer already, the region stays incomplete offline, as it was, until it is updated;
without a network, a region whose files are all there is marked complete.

**Patches.** Most chunks change from a build to the next, but little in each.
`osmq map-patch OLD.map NEW.map` writes beside the new map, published as its data files are
(`map_format/patch_set.mli`): `NAME.OLD.patches`, the patches one after the other, and
`NAME.OLD.patchidx`, their index (NAME: of the new map's data; OLD: the identity of the old
manifest). Patches of more than 480 MB are in several files, `NAME.OLD.patches`,
`NAME.OLD.001.patches`, ..., as the data of a map (`map_format/parts.mli`), each patch whole
in one of them; the index says where they are cut. A patch makes a chunk, or an index page,
from one or two of the old map (`chunk_patch.mli`: copies and literals, deflated). Both sides
are taken unpacked (`chunk_unpack.mli`): the bit-packed columns as bytes, the labels inflated.
There is no patch when it would take more than three quarters of the chunk, nor for tails,
which regions do not hold.

At the edge of a region, one of the two old chunks may not have been downloaded: the new one
is then fetched whole. So a patch is made from one alone when that costs at most 5% more.

The routing cell pack has its own files, made by the same command from the two `.rcells`. As
its files may keep their names from a build to the next, the patches have both identities in
theirs: `NAME.NEW.OLD.patches` and `NAME.NEW.OLD.patchidx`. A chunk is made from a single old
one: a geometry chunk or a cell from the one with the most of its edges; a separator piece,
its metrics and an index page from the one at the same place. The old chunks to compare are
those whose boxes are the nearest, found in a k-d tree (`box_index.mli`). A chunk shared by
two groups of profiles has one patch, and the index says so for its copies. Unpacked
(`route_unpack.mli`), a cell or a piece gives only the arcs that the hierarchy does not
imply, and ranks as differences: a vertex added shifts all those after it, and would
otherwise change every value.

**Several versions behind.** A release makes patches from the version before it only (a
*step*); a client behind by several versions goes through them all. For that:

- the index of a step also says which items are unchanged, and from which old one: a client
  goes through a version whose manifest it never had. For Luxembourg, some 5 kB a step for the
  map, 2.4 for its routing.
- `NAME.NEW.patchchain` (`patch_chain.mli`), NEW being the identity of the new manifest,
  lists the steps that lead to it, some 60 to 80 bytes each: made from that of the version
  before, with one more step. The path is found by identities, so a version published again
  after another one is no trouble: the client takes the fewest steps. The map and the routing
  have a chain each.
- A chunk of a version between is made from its patches but has no known hash, and is not
  stored. That of the final chunk proves it all.

What the page does (`patches.ml`, `patch_plan.mli`):

- When the regions are of another version than the server's, of the map or of its routing,
  the page asks for the chain of what changed, once: a 404, or no path from the version held,
  means no patches, and everything is as before. Then for the index of each step, together:
  whole if it is small (32 kB), else its head (2 kB for the planet). If one is missing, no
  patches either. More than 100 steps are not followed: each one asks for a request or two
  after those of the next one, and its patches take time to apply.
- For the chunks it lacks, it reads the last index, then the one before for what that one
  names, and so on back to the version held: of a large index, only the pages of its
  directory (2.5 kB for 65,536 chunks) and the blocks (256 chunks, 1 to 2 kB) concerned.
- Knowing which old chunks are in the store, it takes for each chunk the patches that lead to
  it. A patch that several chunks need, whatever the step, is fetched once. A chunk is
  fetched whole when it cannot be made, or when the patches that it alone needs are not
  smaller than itself. The bytes shown are those of the requests it will make, none of
  which spans two files.
- A worker (`patch_worker.ml`), started for the update, fetches the patches by ranges of at
  most 512 kB, three at a time, reads the references from the store and puts the chunks
  there, one after the other. Its memory is bounded, whatever the size of the regions and the
  number of steps: patches are fetched by windows of 2 MB; what later windows need is kept,
  up to 4 MB (beyond, it is fetched again, as announced); of the chunks unpacked, the last 6
  MB, and one that is needed again after that is made again from its patches.
- What could not be made, for whatever reason, is then fetched whole: when a file is missing
  or damaged, the chunks whose patches are in it, or that are made from one of those, no
  others. If the network is lost the update stops, to go on later from what is stored.
- A chunk made is the published one to the byte, and the store checks its hash as for any
  other: a patch is not trusted. For the labels, which are stored deflated, this asks for
  zlib's very bytes: `zlib_deflate.ml` is its compressor (level 6) in OCaml. Were a map
  written with a zlib that compresses otherwise, `map-patch`, which makes every chunk from
  its patch before writing it, would leave its labels without patches, and say so.
- The kind of each chunk is in the index; a page leaves alone those of a kind it does not
  know.
- The patches of the map and those of the routing do not depend on each other: without the
  ones, or if their file cannot be fetched, the others are used all the same.

The routing's files have names of their own too, when its manifest names them (`cch cell-split
--name`). For a pack without, when `NAME.rchunks` is replaced, a page still open on the version
before has its new range requests refused (state `Stale`), and the held version routes from the
store only.

**Architecture: a dedicated worker, one OPFS file per chunk.** Measured in headless
Chrome (200 files of 128 KiB, main-thread time from CDP `Performance.getMetrics`):

| Read path | wall per chunk | main thread per chunk |
| :-- | :-- | :-- |
| OPFS async API on the main thread | 0.65–0.7 ms (0.33 ms at 6 in parallel) | 0.18–0.26 ms |
| worker, `getFile().arrayBuffer()`, buffer transferred | 0.32–0.48 ms | 0.03–0.13 ms |
| worker, a sync access handle per file | 0.39–0.44 ms | 0.016–0.02 ms |
| worker, one pack file kept open (sync handle) | 0.05–0.07 ms | 0.01 ms |

Writes: 1.4 ms wall and 0.22 ms of main thread per file with `createWritable` on the
main thread; 2.5 ms wall and 0.015 ms of main thread from the worker (sync handle). The
main thread's share is what competes with frames: the worker removes nearly all of it
(and hashing runs there too: BLAKE2b-128 in JavaScript 85 MB/s alone, 1.5 ms per 128 KiB, 35 to 40 MB/s measured in the app under load; since manifest version 8, SHA-256 by `crypto.subtle`, 1.0 to 1.4 GB/s in a worker on the laptop, about 0.03 ms per 32 kB chunk async hop included: `bench/m10-france.md`, "Map hashes in SHA-256/128"). One file per chunk rather than one
pack file: the pack is faster per read but needs its own allocation, journal and
compaction for crash safety and eviction, and its sync handle is an exclusive lock (a
second tab could not read); per-file reads use `getFile` (no lock), writes go to a temp
file then `move` (atomic), so a file is either absent or complete, whatever crashes.
In the app (`web/test/offline.sh`, Luxembourg and Paris, 24 to 26 kB files): a read
costs 0.6 to 0.9 ms as the page sees it in three GPU runs (message, read, transfer back;
200 sequential reads, p90 0.7 to 1.2 ms), 0.8 to 1.1 ms under swiftshader (p90 1.0 to
1.4).
Frame time while panning from the store: the `lux-pan` and `paris-pan` benchmark paths
in cold mode (GPU cache emptied, their 56 and 94 chunks, 2.4 and 3.7 MB, loaded during
the run), on the GPU (Iris Xe), three rounds each, alternating chunks from the network
(`store=0`, local server, 23 and 33 range requests) and from the store (0 range
requests, checked); two such runs. Frame p50 16.7 ms and p95 16.7 to 16.8 ms in every
round of both, no frame dropped, except one store round of Paris in the first run (max
33.4 ms, 13 dropped, CPU p95 13 ms; not reproduced in the second); CPU per frame p95 4.8
to 5.2 ms both ways. The main thread's work per chunk received (read and upload) is 0.1
to 0.4 ms higher from the store (lux-pan 0.84 to 1.13 ms against 0.69 to 1.02; paris-pan
0.90 to 1.67 against 0.64 to 0.82; not investigated, probably the per-message overhead:
each stored chunk comes alone, a network range brings several). Small next to a frame.

**Eviction.** `storecap=MB` caps the bytes of the files no downloaded region holds;
beyond it the least recently used files go (reads and writes update the use time). A
routing chunk loaded in the routing runtime may be evicted without `rt_cells_unload`:
the runtime copies each chunk into its own memory at load (`copy_in`), so the store's
copy only serves later loads; evicting it changes nothing for the running page, and a
later page refetches it. Calling `rt_cells_unload` would instead make routing depend
on the store's cap (a route near the loaded cells would refetch them).

**Service worker** (`sw.js`): registered at start; the page then sends it the URLs it
loaded (page, wasm or js build and its modules, decoders, store worker), which it
caches. On a deployed site, which has a `build.json` (`web/deploy.py`), it caches the files
listed there, each checked against its SHA-256, in a cache for that build. A page then
gets all its files from one build without asking the network. Once the map is shown, a
newer build is fetched (only the files that changed), and the next page opened uses it.
Nothing is announced: the menu has "Reload to update" meanwhile, and only a page that stays
open for three days after that shows a notice. An installed app also looks for a newer build
while closed, where the browser has Periodic Background Sync (Chromium): asked once a day,
the browser decides when; not when it saves data. The maps are not updated this way. A build is used only when complete, so a page never mixes two; other open
tabs keep theirs. The worker also looks for a new build 20 s after a page is opened, in
case the build is broken and the page never asks. Files not listed, and every file of a
site without `build.json` (dune's): network first for same-origin GETs, cache when the
network fails (a navigation matches the cached page whatever its query). Never the data
files, range requests, nor a page opened with `sw=0`.

**Region download** (panel bottom left): `offline: this view…` shows what a download
of the view would fetch and how much is not stored yet; `download` fetches every
tier's index pages (format 5: loaded first, they name the chunks), geometry and label
chunks meeting the view and, per profile group, the skeleton
T, the cells meeting the view grown by 500 m plus a quarter of its diagonal (what strict
mode fetches around endpoints in it) with their geometry, and the hybrid defaults of
every metric, with progress; then records the region in one atomic write of the index
(its files are then never evicted). A crash before leaves no region, the files as
ordinary cache entries.

Numbers (`web/test/offline.sh`, GPU, local server: the network costs almost nothing
here, so cold and warm differ little; time to the settled map and route from navigation;
one run shown, the three GPU runs spread by about 0.3 s):

| | cold | warm (store) | offline (server killed) reload / browser restart |
| :-- | :-- | :-- | :-- |
| Luxembourg, view z15 + a 2 km car route | 0.78 s; 10 map + 5 routing range requests (2.7 + 1.25 MB), 89 requests in all | 0.77 s; 0 range requests (37 requests, all app shell) | 0.56 s / 0.61 s; same pixels, same route |
| Paris, view z15 + a 2 km car route | 1.06 s; 17 + 7 range requests (5.9 + 4.9 MB), 98 requests | 0.81 s; 0 range requests (37) | 0.70 s / 0.91 s; same pixels, same route |

Under swiftshader (CPU rendering dominates): Luxembourg 3.3 s cold, 2.2 s warm; Paris
6.9 s cold, 8.3 s warm (one run each; not investigated: CPU rendering, uploads and
label placement dominate there, and on the GPU warm is faster). Writes cost 2.6
to 5 ms per file in the worker (7.7 ms under swiftshader's load), hashing 33 to 66
MB/s.

Storage: 164 files, 3.96 MB after the Luxembourg visit; 406 files, 10.8 MB after Paris
(`navigator.storage.estimate()` usage a few hundred kB above, the index and manifests).
A Luxembourg region at z14 around the centre: 55 map and 324 routing chunks, 15.5 MB,
downloaded in 1.6 s locally. `navigator.storage.persist()` is asked; headless Chrome
answers false (no site engagement), so the store is "best effort" there.

Tests: `web/test/offline.sh` (driver `offline.mjs`) runs up to six checks at a time
(`JOBS=N`; three quarters of the cores at most, four when the machine is busy, fewer when
memory is short),
each in a process with a server, a site and browser profiles of its own under
`_build-offline/run` (OPFS lives in the profile; never `/tmp`); (h) and (i) are cut in four
parts, which repeat the cases that they compare with. `JOBS=1` runs all in turn, which the
load times that (a) reports need; what is measured (bench, `OFFLINE_PAIR`) always runs alone.
It checks: (a) a second load of a view and a route makes no range request (server
log); (b) server killed: reload and browser restart give the same pixels and route;
(c) a map and a cell pack regenerated under the same name: the new identities, old
files removed, the drawing and route equal the new version without the store, and a page
holding the old manifest when the server switches refuses the new bytes; (d) a 2 MB
cap (the path of views and routes stores 3.5 MB): evictions, the store under the cap, the first view and route unchanged after;
(e) a map updated with a region downloaded, its data files under new names or replaced in
place: the newest version online, the region's whole offline, a slow network, the
connection lost while on the newest, the update killed on the way then resumed, a second
tab, a third version, stores without a version recorded; its cell pack replaced by one that
names its data, then by another: a page open on each goes on routing, the region is updated;
(f) region download, then offline: views and pans inside the region complete, random
routes equal the native full-graph routes (hybrid) and the online strict routes
(strict); (g) several regions updated at once, then with a new one downloaded; (h) an
update through patches: as many bytes as announced, the same pixels and routes offline as
the new version, the server lost and the browser killed on the way, patches or their index
missing or damaged, of the map, of the routing or of both (whole chunks instead), patches
in parts, whole then with one missing, cut short or damaged, the same from two versions
behind (the patches or the index of the first step missing, no chain for the map or for the
routing), then (g) with patches, the chunks at the edges of the regions whose patch needs one
that is not there fetched whole, and with
`OFFLINE_PAIR="OLD.map ... NEW.map LON,LAT,ZOOM"`
(`OFFLINE_PAIR_ROUTING="OLD.rcells ... NEW.rcells"` for its routing too) the update of a whole
map from the first version to the last, measured; (i) a small update installed by itself: the
page open meanwhile, two versions behind, two tabs, the limits, mobile data, the settings, a
browser that saves data, the server lost or the browser killed on the way, "Cancel", a
download or a removal during it (e, g and h have `autoupdate=0`); (j) the start without
`manifestwait`, as a user's: on the stored version, then on the newest by itself once, or
with the message when the page was touched; the server unreachable before or after; with a
region; the routing of the version of the map, or none; (bench) a cold benchmark path with chunks from the network and from the
store. Every wait is bounded: a page that fails or is not ready fails its check with the
page's errors, a DevTools call without an answer fails after 300 s, and the run stops
after `OFFLINE_TIMEOUT` seconds (5400) with the report so far; `OFFLINE_QUERY` adds URL
parameters to every page (e.g. `chunkbudget=0`). `OSM_NG_STORE=0` makes the other suites (`smoke.sh`, `chunks.sh`, `route.sh`) run
without the store (they run with it by default, on a fresh profile). Their browser
profiles (which now hold the store and the service worker's cache) go to
`OSM_NG_CHROME_DIR`, by default `_build-chrome/` at the root (ignored by git), never
`/tmp` (`web/test/cdp.mjs`); `offline.sh` keeps its own under its `WORK`.

The data of `offline.sh` (not in `web/data`) is under `OFFLINE_DATA`, by default
`_build-offline/data` (ignored by git), and `web/test/offline_data.sh` builds it with
this tree's `osmq` and `cch` from the databases of `OFFLINE_DBS` (a directory of
`NAME.db`: `monaco`, `luxembourg`, `idf`); `OFFLINE_DBS=DIR web/test/offline.sh` first
builds what is missing or not of the current formats (`offline_data.sh --check` lists
it). Île-de-France needs about 6 GB: build it beforehand, under that cap, with
`OFFLINE_DBS=DIR web/test/offline_data.sh paris`. The files:
- `maps/{luxembourg,idf/paris}.{map,mapidx,chunks}` (`osmq render-chunks DB
  --format-v3`: manifest version 11);
- `regen/v{1,2,4}/regen.*`: Monaco rendered three times, `--chunk-kb 16`, `8` and `9`, each manifest
  cut into pages of 16 chunks (`osmq map-index --page-chunks 16`) so that the store's
  handling of pages is exercised, and `cch cells monaco.routing OUT --max-bytes 65536
  --cells 0`, `32768` and `40960` (the three must differ: `offline_data.sh` checks it);
- `PACKS/NAME.{rcells,rchunks,routing}` (`PACKS` by default `OFFLINE_DATA/packs`; NAME
  `luxembourg`, `idf`, `monaco`): `osmq routing-pack` framed as the map (`--map`; on a
  copy of the database, into which it writes the routing graph, and which needs its
  base tables: a database trimmed to its render tables has none), then `cch cells`
  (format 6).

Data missing or of older versions (map manifests, routing packs, cell pack manifests:
the versions written by the sources) is never used: the checks that need it are
skipped, the last line names them and the data sets, and the exit code is 3 (1 when a
check that ran failed).

`route.sh` and `offline.sh` compare the browser's routes with `cch route` through
`web/test/native_relay.sh`, a small shell loop that the script starts next to the
browser. It answers the requests that `web/test/native.mjs` (`cchRoute`) writes as
files, so the node driver never starts the native router itself: the browser stays
node's only heavy child, and `cch` runs under the shell's limits. Both honour
`CARGO_TARGET_DIR` to find `cch`.

## Tests

```sh
dune test --build-dir _build-web ./test/render   # pack format, style table, areas; chunked maps
web/test/smoke.sh                                # headless browser: both builds, packs and maps, labels
web/test/chunks.sh                               # chunked maps: equivalence, paths, measurements
web/test/reference.sh /tmp/monaco.db             # screenshots against the tables (pack and map)
web/test/screenshots.sh                          # regenerates web/screenshots/
web/test/route.sh                                # routing in both builds against native
SHOTS=1 web/test/route.sh                        # also writes web/screenshots/*-route*.png
MAP=pack web/test/route.sh                       # the same on the M6a packs
(cd routing-rs && cargo test --offline)          # runtime against Dijkstra, brute force
python3 web/test/deploy_map_test.py              # publishing and cleanup, on a bucket in memory
node routing-rs/cch/wasm-smoke.mjs web/data/routing.wasm web/data/monaco.routing \
  routing-rs/target/release/cch                  # the wasm module = native, under Node
                                                 # (2000 queries per metric by default)
node routing-rs/cch/wasm-cells.mjs web/data/routing.wasm PREFIX   # cell pack: T customisation in wasm,
                                                 # full against incremental
routing-rs/target/release/cch bench-pack web/data/liechtenstein.routing   # native timings
```

M6c additions:

```sh
dune test --build-dir _build-web ./test/render   # also test_codec: the triangle codec
web/test/phone.sh                                # the benchmark matrix on a phone (SKIP without one)
DESKTOP=1 web/test/phone.sh --emulate 412x915x2.625   # the same on this machine's Chrome
python3 web/test/sizes.py web/data/*.map         # bytes per tier, raw and gzipped; lines
(cd tricodec-rs && cargo test --offline)         # Rust decoder: synthetic streams, fuzz, against OCaml dumps
tricodec-rs/build-wasm.sh                        # web/data/tricodec.wasm
dune exec --build-dir _build-web ./test/render/shared_edges.exe -- DB [WORK_DB]
                                                 # boundaries shared between area features, per tier
```

`test/inertia/test_inertia` (native, `dune test ./test/inertia`): flings travel the same
distance and stop at the same time at 120 Hz, 60 Hz, 30 fps and irregular frames; the
distances and times of the closed form; the speed cap; no fling under the thresholds,
after a still pointer or when disabled; velocity from irregular, dense and noisy
samples, the window, a sample out of order; wheel easing monotonic and exact, notches
adding to the target, and the notch and trackpad rule.

`test/render/test_codec` (native): fixed cases (holes, pinches, apart components, rings
stored backwards, skipped points; refusals: a vertex inside, overlapping or repeated
vertices), QCheck polygons triangulated by `Spatial_geom.Triangulate` (stars with holes,
collinear inserts, holes touching each other and the outer ring, walks over 256 points,
garbage): coded features decode to the same triangles, same winding, same area, and
refused ones come back from their explicit indices; 3,000 mutated or truncated streams
give `Format_error` or indices within the points, never another exception.
`test_chunks` builds the maps of Monaco and Liechtenstein and checks, per draw group,
that the decoded triangles equal a triangulation computed again from the tier table's
rows (`Build.triangles`, independently of the chunk builder, mapped to the chunk's
points), that the triangles' area equals the rings' in the last tier, and that no
feature needed the round-trip fallback (`OSM_NG_TEST_DB` adds an assembled database,
e.g. Luxembourg). It also checks the lines joined end to end against the lines they
come from: every way in exactly one line, segments unchanged, every junction at an end
of exactly the two ways joined there (same class, bucket, layer, bridge, tunnel), as
many junctions as possible at each node; the runs of the full tier: the same segments
as the full tier built without joining, every way in exactly one run, each run in the
tier under its smallest way and, when of several ways, within the bound; and the joined
lines and the files identical on two domains under a 16 MB budget. `test_line_merge`:
the pairing and chaining on synthetic junctions (T, X, symmetric Y, loops, layer,
bridge, tunnel and class changes, duplicate, self-touching, closed and incomplete
ways), and the cutting into runs.
`web/test/chunks.sh` compares the Rust and OCaml decoders on Monaco and Liechtenstein
pixel for pixel (identical), and measures Luxembourg's views. `web/test/smoke.sh` loads
the maps in both builds, with both decoders, and runs the benchmark mode (warm and cold)
on Monaco.

To run several suites at once, build first, as dune refuses to run twice in a directory:
`web/test/build.sh`, then each with `NO_BUILD=1`. Software GL takes several cores per browser,
so at most a quarter as many such browsers as cores run at once, in all the worktrees of a
user; the others wait (`OSM_NG_SOFTWARE_BROWSERS=N` for another limit, 0 for none).
Each suite takes a free port for its server (`PORT` to choose it).

The scripts build into `_build-web` (set `OSM_NG_BUILD_DIR` to use another dune build
directory).

`web/test/route.sh` (driver `route.mjs`): on the chunked maps (`MAP=pack`: the M6a
packs), for both builds, Monaco and Liechtenstein, in
headless Chrome on the GPU when it starts with it (else SwiftShader; `OSM_NG_GL` forces
one). For each case: selects the profile through the page's `<select>`, clicks the
origin then the destination (mouse events at the pixels of given lon/lat), and compares
the route the page logged with `cch route` (the same Rust code, native) on the exact
query points the page used: snapped edges and points, cost, length, polyline size,
statuses, all equal; then the route's colour must be under at least 90% of points
sampled along the native polyline; then drags a marker (the destination, or the
origin) through N positions (mouse events) and checks that each move rerouted, that the
map did not move, and that every route equals the native one. Changing the profile
reroutes the previous case's route, which must equal the native one too. Then 10,000 random queries (all profiles) through `__map.routeMany` (OCaml
-> wasm, with the views): every result field and the checksums (count, sum of costs, sum
of lengths) equal the native run, the views were made once and the wasm memory did not
grow. Fails on any console or WebGL error. Also prints timings measured in the page.

`cargo test` (routing-rs, `cch-build/tests/route.rs`): through the export table, on 24
random synthetic packs (oneway and closed directions per profile, parallel edges, loops,
zero-length segments, segments in random order) and on `web/data/{monaco,liechtenstein}.routing`
(skipped with a message when absent; `OSM_NG_ROUTE_QUERIES=10000` for more queries):
snapping equals the exhaustive nearest segment (same edge, segment, point, fraction;
the exhaustive search uses the runtime's per-profile edge masks, whose component filter
is checked on its own against reachability by search on random graphs);
routes equal Dijkstra on the graph with two virtual vertices joined to the ends of the
snapped edges, for every metric; the polyline starts and ends at the snapped points,
passes through shape points only, and its length (on the ground, for Mercator) equals
the route's length within rounding; no call after `rt_open` allocates (a counting
allocator); every section of the pack is used in place (`OUT_ZERO_COPY`); malformed
packs and bad arguments give error codes.

`test/render` (native): pack round trip and corrupted files, Mercator, and on the
Monaco and Liechtenstein extracts: index bounds, batches equal to the style table, line
ranges, and area conservation: per style class, the signed and the absolute areas of the
triangles stored in the pack equal the shoelace area of the polygons' rings (absolute:
no flipped or overlapping triangle), on the same float32 coordinates. Polygons that
differ are listed; those without assembly diagnostics must have no clockwise triangle
on their integer coordinates (a few slivers flip in Liechtenstein once projected and
rounded to float32: 15 triangles, 1.5 m2 in all).

`test/render/test_chunks` (native): chunk and manifest round trips and corruption, the
client's policies (tree search against brute force, tier hysteresis, range
coalescing, LRU), and on Monaco and Liechtenstein (`OSM_NG_TEST_DB=DIR` adds an
assembled database, e.g. Luxembourg): simplified rings of at least 3 vertices, areas
changed by at most perimeter times tolerance, shattering conserving area and length up
to the cut-point rounding (outlines cut as lines), every row of every tier table in
exactly one chunk, chunk boxes containing their points, manifest hashes equal to the
chunks' BLAKE2b-128 (format 2) or SHA-256/128 (format 3, also against `sha256sum` on a
few chunks; the Rust SHA-256 on FIPS 180-4's examples), triangle area equal to ring area, tree search equal to brute force,
and a rebuild with 2 domains and a 16 MB budget byte-identical. The checks of a database
run in phases (format 3, format 2, points of interest, shared points, joined lines,
runs, rebuilds), each reading what the ones before wrote to the work directory; with
`OSM_NG_TEST_DB`, each in a process of its own (the executable again, with
`OSM_NG_TEST_PHASE` and `OSM_NG_TEST_WORK`), so that the run's peak is its largest
phase's, not the sum (Luxembourg: 2.6 GB for the format 3 and format 2 builds, at most
2.1 GB for the others, 22 minutes in all; in one process it went beyond 3 GB):
`OSM_NG_TEST_DB=DB capped 3G _build-web/default/test/render/test_chunks.exe` on a copy
of the Luxembourg database (the test writes its tier tables there).

`test/render/test_topology` (native, QCheck): merging of holes that share edges (fixed
cases, and random unions of grid cells: area exact, the outer ring counter-clockwise and
the holes clockwise, no edge left shared, rings meeting only at common vertices without
crossing) and the repair of simplified polygons (noisy, nearly touching, spiral, comb
and ring-of-holes polygons, and through `Tiers.transform` at tiers 1 and 2): valid
(checked by brute force) whenever the source is, a subsequence of the source's vertices
that keeps those Douglas–Peucker kept and each ring's first vertex, every dropped vertex
within the tolerance of its segment; and the validity test itself against brute force
(the same polygons, and 100 holes of which one is moved into, across or out of place).

`web/test/chunks.sh` (driver `chunks.mjs`, GPU when available): Monaco, the chunked
renderer (tier 3, `layering=0`) against M6a at the three reference views, whole
canvases (differences allowed on antialiased edges only), with sea and land checked at
known places; Luxembourg on a server with 40 ms of latency: a 57-step path from the
country to the street and back with a 16 MB cache (no blank frame, cache under its
limit, no error) and a fast pan that must abort requests (on a page of its own with
`store=0`: with the offline store the chunks the path loaded are read from it, and on the
December 10 data the pan needed a single request); four views on fresh pages
(bytes, requests, time to the settled frame, GPU time by timer queries, CPU time) for
each fill path and at two canvas sizes; the two fill paths compared pixel by pixel;
the four views with `chunkbudget=1` (chunks spread over frames) against `chunkbudget=0`, pixel
for pixel once settled; tiers 1 and 2 against the full data (measured only); the map of
the view before its labels: the city at zoom 14 reloaded from the offline store (the
benchmark's cold mode, with the default budget and with 1 ms), at most 2 of its 14 label
chunks read before its geometry is loaded (`earlyLabels` in `__map.stats()`; 14 with the
order of before), and labels shown (`ONLY=order` runs this suite alone); a dashed
track crossing a shattering cell border, sampled along its path at zooms 17, 18 and
17.55 (just past a half level: the pattern at 0.73 times its size) and at dpr 1 and
2.625: found solid with `dash=0` at 90% of the samples, then dashes and gaps
alternating with the pattern's share and period (within 0.15 and 25%), none twice its
length, and every dash at least 2.25 times the track's width long (its pattern has
dashes of at least 3.5 widths, 2.47 just past a half level, a little less once fitted); a
hatched military area (`ONLY=patterns`; of eleven points in three areas, the one whose
100 × 100 window is the most plain with `pattern=0`, its most common colour the fill under
the hatch, at least 50% of its pixels, measured on those pixels only: the tracks across
the forest left out), at zooms 16 and 17.4 and dpr 1 and 2.625: the hatch's share
(within 30%) and period along its normal (within 10% of dpr × 8 × 2^(zoom − step)), and a
page panned 40 px east showing the same marks 40 px further west on the screen (mean
coverage difference under 0.04: anchored on the ground); cycle lanes (`ONLY=offsets`;
Route de Luxembourg, lanes on both sides, and Rue Antoine Meyer, a lane on its right
only), at zooms 16.5 and 18 and dpr 1 and 2.625: across the road through a point of its
way, the lane's colour on each side within 0.5 device pixels of dpr × (w / 2 − 0.75)
from the centre (w the road's width at the zoom), and none on the left of Rue Antoine
Meyer (a lane on the wrong side fails; the map needs the section `offsets`, else the
suite is skipped, exit code 3). The equivalence with M6a runs with `dash=0`,
`pattern=0` and `offset=0`.

Labels (M9): `test/render/test_labels.ml` (placement independent of the order of the
candidates, no overlap, priorities, upright and repeated line labels, bent and short
paths skipped; the label chunk format round trip, rejected chunks, every truncation and
2,000 corrupted chunks failing cleanly; texts and classes; the same for version 2, bodies
and stored chunks, with extreme coordinates and ids, and a reader of 31-bit ints) and, in
`test_chunks`, the label chunks of Monaco and Liechtenstein (read and checked, in their
tier and box, ids unique per tier, no road segment twice for a name, expected places and
roads in the expected tiers, placement of real labels independent of order, byte-identical
rebuild; every row of the label tables in exactly one chunk, fields and texts exact, in
format 3 points on the grid within half a quantum, no jump inside a chunk, and the largest
chunk's truncations and corruptions failing cleanly).
`test/render/test_label_order.ml`: the order of the candidates kept from one set of label
chunks to the next (`Label_place.rank`) equal to a full sort, on random chunks with
many equal keys and lists growing, shrinking and reordered, and on the label chunks of
`web/data/luxembourg.map` (or the maps given) in the sets the loader would pass along a
zoom and two pans, where a chain given the merged order places as one that sorts.
`web/test/smoke.sh` checks expected texts drawn (`__map.labels()`) in both builds:
Luxembourg's capital at country zoom and a street at street zoom, Monaco, and the
synthetic map of many scripts built from `web/test/scripts_map.py` (its docstring gives
the commands; `web/data/scripts.map`). It also pans Luxembourg at zoom 19 (laptop and
phone viewports; five pans of 0.3 of the view's shorter side, each leaving the box of
the label items), requires at least one pan without a new set of label chunks (since
the house numbers moved to the label set of the points of interest, its small chunks
change at most pans), then zooms, and checks the labels in and around the view at the
last pan stop against a page opened there; with `LABELS_REF=DIR` (a site directory of
another build, with the same maps) it requires the same labels, text, class and
position, at every stop.

`web/test/smoke.sh` loads each pack and chunked map of `web/data/` in headless Chrome (SwiftShader
software GL), and fails on a console or WebGL error, a blank canvas, copied sections
(but for a format 3 map decoded by the OCaml decoder, which converts it to format 2),
fewer than 30 one-way arrows in a street view of Luxembourg at zoom 17.3 (counted as
shapes of their colour: their size follows the road's width), any at 15.5, a drag or wheel zoom (real input events) that does not keep the point under the cursor
in place, or, at device pixel ratio 2, a drawing buffer that does not double or does not
follow a window resize. It also loads the js_of_ocaml build. It prints `SKIP` when no
headless browser starts. It then runs `web/test/inertia.mjs` on Monaco's chunked map
(with routing when `monaco.routing` is there): flings through real mouse and touch events
(exact event times; distances against the closed form; at rest in time), no fling after
a pause, a press stopping a fling, clicks and taps placing points without moving the
map, wheel notches eased to exactly the zoom and view of `inertia=0`, trackpad deltas
and ctrl+wheel applied at once, scripted moves stopping a fling, pinch flings anchored at
their centre, two fingers then one without a jump or a fling, `inertia=0` as before,
and no frame drawn for a second once everything is still. Then `web/test/context.mjs`
(see "A lost WebGL context"), and `web/test/clock.mjs` (see "120 frames per second").

`web/test/reference.sh DB` (DB: the Monaco database the pack was built from) takes
three `hud=0` screenshots of Monaco (whole, harbour, street level) and runs
`web/test/reference.py` on each: the geometry tables are read with `osmq show` (not the
pack) and projected by its own Web Mercator code; the buildings are rasterised (scanline)
and compared with the building-coloured pixels of the screenshot (precision, which roads
drawn over buildings cannot bias; it must peak with no shift among whole-pixel and
half-pixel moves, and be low against the mirrored reference); coastline pixels must lie
within 2 px of the reference polylines; `project()` must agree with the reference
projection.

`web/test/shoot.mjs PLAN.json` is the driver of both: Chrome DevTools protocol over
Node's built-in WebSocket, no dependency.

## A lost WebGL context

The browser takes the context back when the GPU's driver restarts or a phone runs short of
memory. Nothing is drawn from then on, and once the context is given back the page is
opened again rather than each GPU object made again, with the view, the route and its
profile, and the following of the location kept as for the reloads above. By itself at
most once a minute (the view itself may be too much for the GPU); else, or without the
context after 3 s, a notice offers to reload. `web/test/context.mjs` checks these cases on
Monaco with `WEBGL_lose_context`; it is run by `web/test/smoke.sh`.

The shader programs are compiled when something first needs them. One that the driver refuses
then stops the map: the error is shown on the page, with a notice that offers to reload, and
nothing is drawn any more (`web/test/fallbacks.mjs`).

## 120 frames per second

Chrome on Android holds the animation frames of a page to 60 a second on a screen of 120 Hz
(since version 145), but for those of a touch: a fling, or a zoom that eases, would be at 60.
The animation frames of a worker are not held back, nor is what is shown of a canvas handed
over with `transferControlToOffscreen`; both are needed (on a Pixel 8a, 125 frames a second
reached the screen with both, 63 with either). So there a small worker keeps the time, and the
page draws, as elsewhere, at its ticks (`Frame_clock`). The worker stops a few ticks after the
last frame. The other browsers use the animation frames of the page; `frameclock=worker` and
`frameclock=page` in the address choose.

Without the worker, Chrome would draw at 120 while a finger moves on the screen (each touch
event frees the next frame) or once the page has asked for the full screen with a canvas in it,
not in an app installed with `"display": "fullscreen"`. Since version 158 it can hold back the
workers and the canvases handed over as well (`ThrottleOffscreenCanvasTo60Hz`, off by default),
even during a touch. So when the ticks of the worker come at 60 for 4 s of movement, the next
visits use the frames of the page, for a week or until another version of the browser.

All that moves with the map is drawn in the canvas: elements of the page would still be shown 60
times a second, up to two refreshes of the screen away from the map. What is at a point (the
pin, the location, the favourites, the numbers of the metro, the dot of the profile) is a
picture that the 2D canvas draws once, put above the labels (`Marks`); the downloaded regions
have a coverage of their own (`Region_overlay`). The page keeps the panels and the buttons.

`web/test/clock.mjs` checks the pixels of a canvas handed over, and, with a worker that plays a
screen of 120 Hz, a frame at each tick, with a pin in view too, that the pin is drawn, the
ticks that stop when nothing moves, and the frames of the page when there is no worker.

For a frame to take less than 8.3 ms on the GPU of a phone:

- What is drawn apart comes first, before anything on the screen (the shade of the shores and
  of the buildings): a phone draws by tiles, and to leave the screen for another target it
  saves it, to read it again after. 11.0 ms of GPU became 9.9 in the centre of Paris.
- The quads of the lines and of the walls have indices (`Quads`): four vertices for a segment
  rather than six. The GPU takes as long, the CPU less (its 95th percentile from 9.7 ms to 5.0
  at 120 frames per second, both changes together).
- The ambient occlusion of the buildings is their fills blurred, not a band around each
  segment of their outlines, whose overlaps cost most: 8.7 ms became 7.1.

A minute of panning without a pause in the centre of Paris, on a Pixel 8a, is then at 117
frames per second, with 7.1 ms of GPU a frame on average (95th percentile 8.5). With the
bands it was at 110: over 8.3 ms, frames wait for each other until the page has to stop.

## The debug hook `window.__map`

Set once the first frame is drawn (`__map.ready === true`; `__map.failed` holds the
error otherwise):

| Member | |
| :-- | :-- |
| `project(lon, lat)` | CSS pixel `[x, y]` (from the top left) of a point, with the camera used by the shaders |
| `unproject(x, y)` | `[lon, lat]` |
| `setView(lon, lat, zoom)` | moves and draws now |
| `stats()` | zoom, draw calls, triangles, segments, mean frame time, frames drawn, buffer sizes, device pixel ratio, drawing buffer size; chunked maps: tier, chunks visible, loaded, in flight and drawn, cache and fetched bytes, requests, aborted, uploads and their time (and decoding), complete, fallback tier, label chunks of the view (`labelChunks`, `labelsComplete`), label chunks read (`labelReads`) and of them before the view's geometry was loaded (`earlyLabels`) |
| `gl` | the WebGL context |
| `pixelStats()` | draws, reads the canvas back in the same task, returns the share of non-background pixels and the number of distinct colours |
| `bench(n)` | draws `n` frames, each forced to completion by reading a pixel back; mean milliseconds |
| `bench(name \| { name, path, frames, mode })` | the benchmark mode (above): a promise of the result, also left in `benchResult` |
| `dashStats()` | chunked map: `{ ms, points, bytes }`: the time computing distances along dashed lines at upload, their points and the bytes of their textures, since the page opened |
| `chunkTimings()` | chunked map: per chunk received, `[index, bytes, triangles, read ms, decode ms, upload ms]` |
| `only("fill" \| "line" \| "none" \| "all")` | draws only some batches (profiling) |
| `errors()` | WebGL errors and failures recorded |
| `zeroCopy` | the vertex Bigarray is a view of the fetched `ArrayBuffer` (chunked map: a function, for the last chunk read) |
| `renderer` | the GPU (`WEBGL_debug_renderer_info`) |
| `moving()` | a fling or a wheel ease is in progress |
| `readCanvas()` | draws, returns `{ width, height, rgba }` (base64, bottom row first) |
| `gpuBench(n)` | a promise of `{ ms: [...] }`: GPU time of `n` frames (`EXT_disjoint_timer_query_webgl2`), or `null` |
| `settled(timeout)` | chunked map: a promise, true once the view's chunks (label chunks included) are loaded, nothing is in flight, the labels of the current zoom's step are shown (laid out by a drawn frame: the hook advances the placement itself, and asks for a frame) and no label is fading |
| `labels()` | chunked map: the labels drawn (those near the view), `[text, class, x, y, line]` (CSS pixel of the text's centre, possibly outside the view) |
| `labelStats()` | chunked map: `complete` (1: the view's labels all placed and their images uploaded, fades apart; with `labelsComplete` of `stats()`, the complete set drawn), `predrawn` (images the label worker drew unasked and the page used), candidates, placed (in the set), near (placed near the view: with an item), drawn (near the view), dropped (atlas full), placements (slices of placement work) and their time, layouts, atlas entries, bytes, use, resets and shelves evicted, texts rasterised and measured, and their time; sets of label chunks placed (`jobs`) and, for the last, the time from loaded to shown, its frames and work |
| `setLabels(b)` | chunked map: labels on or off |
| `setTier(k)`, `setCacheLimit(mb)`, `setLayering(b)`, `requestLog()`, `decoder` | chunked map: force a tier (-1: by zoom), the cache limit, layering on or off, the requests made (`[first, last, chunks, status, started]`, started in ms of `performance.now()`), the triangle decoder (`wasm`, `ocaml`, `bytes`) |
| `classes` | style class names |
| `frameToScreen(x, y)`, `screenToFrame(x, y)` | between frame coordinates (Mercator metres from the pack's origin) and CSS pixels |
| `pixels([[x, y], ...])` | draws, returns the `[r, g, b]` under each CSS position |
| `routing`, `routingInfo` | whether routing is on (without `routing=` or `route=` in the URL, it is loaded once the map is shown: false at first); sizes and load times of the routing pack |
| `routeState()` | profile, the two points (query and snapped), the last route, timings, `viewsMade`, wasm memory size |
| `routeLog()`, `clearRouteLog()` | every route computed (21 values each: metric, query points, then the fields of a `cch route` line) |
| `setProfile(name)`, `setRoute(x0, y0, x1, y1)`, `clearRoute()` | as the controls (frame coordinates) |
| `routeMany(queries)` | runs `[[metric, x0, y0, x1, y1, max_dist], ...]` through the routing module, returns results and checksums |
| `routeTimings(queries, runs)` | mean snap, query and unpack times over the queries (each step timed as one block), customisation times (min of `runs`) |
| `store(keys)`, `storeIdle()`, `storeClear()`, `storeCap(mb)`, `storeReadBench(n)`, `manifests`, `shellCached`, `regionPlan()`, `downloadRegion(name)`, `regions()` | the offline store (M8, see `offline.mli`): statistics (every key with `keys`), wait for its writes, empty it, cap it, its read latency; the manifests' identities and origins; whether the service worker has the shell; region download |

## How it is put together

- `osm/render/format/` (`map_format`, standard library only, shared with the build
  side): the section container (`container.mli`), Web Mercator (`mercator.mli`) and the
  pack schema (`map_pack.mli`, which documents the format).
- `osm/render/` (`osm_render`, native): the style table (`style.mli`), the queries
  that build a pack (`build.mli`), the zoom tiers (`tiers.mli`), layering
  (`layering.mli`) and the chunked map (`chunk_build.mli`). The format side
  (`map_format`) also holds the chunk (`map_chunk.mli`), the manifest
  (`map_manifest.mli`) and the client's policies (`chunk_policy.mli`).
- `web/`: `gl` (WebGL2 helpers), `pack_source` (typed-array views of the fetched
  file), `camera` (view and projection), `inertia/` and `motion` (flings and wheel
  easing: the physics, a library tested natively, and its application to the camera),
  `line_program` (the stroke program),
  `overlay` (route and markers), `renderer` (M6a: programs, buffers, draw calls),
  `chunk_renderer` and `chunk_loader` (M6b), `tri_wasm` (the Rust triangle decoder) and
  `bench` (the benchmark mode, M6c), `serve.py` (static server with ranges), `hud`, `routing` (the wasm routing runtime: instantiation, export calls,
  views on its memory), `route_ui` (markers, profile, route overlay, log), `main`
  (fetch, input, animation frames only when something changed, the hook).
- `routing-rs/cch` (Rust, `no_std` + `alloc`): the routing runtime (pack reader,
  snapping, CCH customisation and queries, routes between mid-edge positions, export
  table); `routing-rs/cch-build`: the CCH build, the oracles and the `cch` tool.

Zero copy: `pack_source` gives each section as `new Float32Array(buffer, offset,
count)` (sections are 64-byte aligned), wrapped by `Typed_array.to_genarray`; under
both `wasm_of_ocaml` and `js_of_ocaml`, a Bigarray is a header around that typed array,
and `Typed_array.from_genarray` gives the same typed array back for `bufferData`.
`__map.zeroCopy` checks that the vertex section's typed array still has the fetched
buffer as its `buffer`.

Lines: `line_xy` is uploaded as an `RG32F` texture and each batch is drawn by vertex
pulling (6 vertices per segment, endpoints fetched with `texelFetch`), expanded to a
quad in device pixels and cut to a capsule in the fragment shader, so widths follow the
zoom. A first version drew one instance per segment: in headless Chrome (SwiftShader),
Monaco's lines took 9.9 s per frame that way, 0.28 s with vertex pulling.

Overlays (the route, the markers): drawn after the map's batches with the same line
program, each from its own `RG32F` points texture allocated once (the route's at the
runtime's polyline capacity) and updated with `texSubImage2D` of the rows used, from the
typed array itself. A marker is a zero-length segment (a disc). The static path is
unchanged.
