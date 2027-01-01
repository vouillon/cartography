open Js_of_ocaml
open Map_format

type files = {
  data : string;
  assets : string;
  manifest : Typed_array.arrayBuffer Js.t;
  pages : Map_pages.t;
  icons : Map_icons.t option Promise.t;
  font : Map_font.t option;
  icon_scale : float;
  decoder : Tri_wasm.t * Tri_wasm.module_;
}

(* Another file of the map. *)
let sibling data file = Filename.concat (Filename.dirname data) file

let fetch ~data ~assets ~font ~icon_scale =
  let decoder =
    Fetching.buffer (Filename.concat assets "tricodec.wasm")
    |> Promise.then_ Tri_wasm.load
  in
  Fetching.both (Fetching.both (Fetching.buffer data) decoder) font
  |> Promise.then_ (fun ((manifest, decoder), font) ->
      Fetching.reading (fun () ->
          let m =
            Map_manifest.read (Pack_source.of_array_buffer manifest)
            |> Map_manifest.scale_icons icon_scale
          in
          let pages = Map_pages.create m ~url:(sibling data m.paging.index) in
          let icons = Map_icons.load m ~url:data in
          Promise.resolve
            { data; assets; manifest; pages; icons; font; icon_scale; decoder }))

type t = {
  gl : Gl.ctx;
  renderer : Chunk_renderer.t;
  loader : Chunk_loader.t;
  labels : Label_layer.t;
  route_layer : Overlay.layer;
  alternative_layers : Overlay.layer list;
  decode_worker : Decode_worker.t option;
  label_worker : Label_remote.t;
}

let create_decode_worker renderer { assets; pages; decoder = _, wasm_module; _ }
    =
  if (Map_pages.manifest pages).chunk_format <> 3 then None
  else
    let buckets, dashed, has_offset, smoothing =
      Chunk_renderer.masks renderer
    in
    Decode_worker.create
      ~script:(Filename.concat assets "decode_worker.js")
      ~count:(Decode_worker.default_count ())
      ?tall_config:(Chunk_renderer.tall_config renderer)
      ~wasm_module ~buckets ~dashed ~has_offset ~smoothing ()

let create files canvas ~on_change =
  let {
    data;
    assets;
    manifest;
    pages;
    icons;
    font;
    icon_scale;
    decoder = decoder, _;
  } =
    files
  in
  let m = Map_pages.manifest pages in
  let gl = Gl.create ~depth:true canvas in
  let renderer =
    Chunk_renderer.create ~decoder:(Wasm decoder) ~smooth:true gl m
  in
  let smooth_tier = Chunk_renderer.smooth_tier renderer in
  let labels = Label_layer.create ?smooth_tier gl m in
  (* No failure from here, that would leave a worker behind. *)
  let data_url = sibling data m.data in
  let decode_worker = create_decode_worker renderer files in
  let loader =
    Chunk_loader.create ?decode_worker ~pages renderer m ~data_url ~on_change
  in
  let label_worker =
    Label_remote.create ~dir:assets ?font ~icon_scale ?smooth_tier ~manifest m
      ~data_url ~js:Label_remote.js_build ~fail:None ~on_change
      ~on_width:(Label_layer.seed_width labels)
      ~on_urls:ignore ()
  in
  Label_layer.set_remote labels label_worker loader ~on_change;
  icons
  |> Promise.map
       (Option.iter (fun icons ->
            if Map_icons.fill icons labels then on_change ()))
  |> ignore;
  let layer _ =
    Overlay.layer (Chunk_renderer.overlays renderer) ~capacity:1024
  in
  (* Drawn in the order of their creation. *)
  let alternative_layers = List.init Route_query.max_alternatives layer in
  let route_layer = layer () in
  {
    gl;
    renderer;
    loader;
    labels;
    route_layer;
    alternative_layers;
    decode_worker;
    label_worker;
  }

let stop { loader; decode_worker; label_worker; _ } =
  Chunk_loader.reset loader;
  Option.iter Decode_worker.stop decode_worker;
  Label_remote.stop label_worker
