open Js_of_ocaml

type place = {
  name : string;
  kind : string;
  lon : float;
  lat : float;
  zoom : float;
}

let document = Dom_html.document

(* By the rank in the file. *)
let kinds =
  [|
    ("City", 12.);
    ("Town", 13.);
    ("Village", 14.);
    ("District", 14.);
    ("Station", 16.);
    ("Hamlet", 15.);
    ("Neighbourhood", 15.);
  |]

(* index(data): the names folded (no accents, case or punctuation; st = saint).
   find(index, text): up to 8 [name, lon, lat, kind, area], best first. A name equal to
   the text comes before one it starts, before one with a word it starts, before one
   with all its words (the area counts); a more important place gains up to two steps
   and a half. Kind -1: coordinates. *)
let engine =
  Js.Unsafe.pure_js_expr
    {|(function () {
        function fold(s) {
          return s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase()
            .replace(/œ/g, 'oe').replace(/æ/g, 'ae').replace(/ß/g, 'ss')
            .replace(/[^\p{L}\p{N}]+/gu, ' ').trim()
            .replace(/(^| )st(?= |$)/g, '$1saint').replace(/(^| )ste(?= |$)/g, '$1sainte');
        }
        var weight = [0, 0.5, 1, 1.5, 1.5, 2.5, 2.5];
        return {
          index: function (d) {
            var areas = d && Array.isArray(d.areas) ? d.areas.map(String) : [];
            var places = d && Array.isArray(d.places) ? d.places.filter(function (p) {
              return Array.isArray(p) && typeof p[0] === 'string' && Number.isFinite(p[1]) &&
                Number.isFinite(p[2]) && p[3] in weight;
            }) : [];
            return { areas: areas, folded: areas.map(function (a) { return ' ' + fold(a); }),
                     places: places, names: places.map(function (p) { return ' ' + fold(p[0]); }) };
          },
          find: function (ix, text) {
            var m = /^\s*(-?\d{1,2}(?:\.\d+)?)\s*°?\s*[,; ]\s*(-?\d{1,3}(?:\.\d+)?)\s*°?\s*$/.exec(text);
            if (m && Math.abs(m[1]) <= 85 && Math.abs(m[2]) <= 180)
              return [[m[1] + ', ' + m[2], Number(m[2]), Number(m[1]), -1, '']];
            var q = fold(text);
            if (!q || !ix) return [];
            var words = q.split(' ').map(function (w) { return ' ' + w; });
            var best = [];
            q = ' ' + q;
            for (var i = 0; i < ix.names.length; i++) {
              var n = ix.names[i], at = n.indexOf(q), s;
              if (at === 0) s = n.length === q.length ? 0 : 1;
              else if (at > 0) s = 2;
              else if (words.length < 2) continue;
              else {
                if (n.indexOf(words[0]) < 0 && n.indexOf(words[words.length - 1]) < 0) continue;
                var all = n + (ix.folded[ix.places[i][4]] || '');
                if (!words.every(function (w) { return all.indexOf(w) >= 0; })) continue;
                s = n.indexOf(words[0]) === 0 ? 2.5 : 3;
              }
              s += weight[ix.places[i][3]];
              if (best.length === 8 && s >= best[7][0]) continue;
              var k = best.length;
              while (k > 0 && best[k - 1][0] > s) k--;
              best.splice(k, 0, [s, i]);
              if (best.length > 8) best.pop();
            }
            return best.map(function (b) {
              var p = ix.places[b[1]];
              return [p[0], p[1], p[2], p[3], ix.areas[p[4]] || ''];
            });
          }
        };
      })()|}

type state = Idle | Loading | Ready of Js.Unsafe.any | Failed

type t = {
  url : string;
  on_open : place -> unit;
  root : Dom_html.divElement Js.t;
  input : Dom_html.inputElement Js.t;
  list : Dom_html.divElement Js.t;
  mutable state : state;
  mutable is_open : bool;
  mutable results : (place * Dom_html.divElement Js.t) array;
  mutable selected : int;
}

let find t text =
  let index =
    match t.state with Ready i -> i | _ -> Js.Unsafe.inject Js.null
  in
  let found : Js.Unsafe.any Js.js_array Js.t =
    Js.Unsafe.meth_call engine "find"
      [| index; Js.Unsafe.inject (Js.string text) |]
  in
  Js.to_array found
  |> Array.map (fun r ->
      let num i = Js.float_of_number (Js.Unsafe.get r i) in
      let str i = Js.to_string (Js.Unsafe.get r i) in
      let k = int_of_float (num 3) in
      let kind, zoom = if k < 0 then ("Coordinates", 16.) else kinds.(k) in
      ({ name = str 0; lon = num 1; lat = num 2; kind = Tr.s kind; zoom }, str 4))

let select t i =
  t.selected <- i;
  Array.iteri
    (fun k (_, (el : Dom_html.divElement Js.t)) ->
      let on = k = i in
      el##.className :=
        Js.string (if on then "search-row selected" else "search-row");
      el##setAttribute
        (Js.string "aria-selected")
        (Js.string (if on then "true" else "false")))
    t.results;
  if i >= 0 && i < Array.length t.results then
    t.input##setAttribute
      (Js.string "aria-activedescendant")
      (Js.string (Printf.sprintf "search-row-%d" i))
  else t.input##removeAttribute (Js.string "aria-activedescendant")

let rec set_open t v =
  t.is_open <- v;
  Back.set "search" v (fun () -> set_open t false);
  t.root##.className := Js.string (if v then "open" else "");
  t.input##setAttribute
    (Js.string "aria-expanded")
    (Js.string (if v then "true" else "false"));
  if not v then t.input##blur

let choose t i =
  if i >= 0 && i < Array.length t.results then begin
    let p, _ = t.results.(i) in
    set_open t false;
    t.on_open p
  end

let refresh t =
  t.list##.innerHTML := Js.string "";
  let text = String.trim (Js.to_string t.input##.value) in
  let found = if String.equal text "" then [||] else find t text in
  let div cls s =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d##.textContent := Js.some (Js.string s);
    d
  in
  t.results <-
    Array.mapi
      (fun i (p, area) ->
        let row = div "search-row" "" in
        row##.id := Js.string (Printf.sprintf "search-row-%d" i);
        row##setAttribute (Js.string "role") (Js.string "option");
        Dom.appendChild row (div "search-name" p.name);
        Dom.appendChild row
          (div "search-where"
             (if String.equal area "" then p.kind else p.kind ^ " · " ^ area));
        (* Before the input loses the focus. *)
        row##.onmousedown := Dom_html.handler (fun _ -> Js._false);
        row##.onclick :=
          Dom_html.handler (fun _ ->
              choose t i;
              Js._false);
        Dom.appendChild t.list row;
        (p, row))
      found;
  select t (if Array.length found > 0 then 0 else -1);
  let note s = Dom.appendChild t.list (div "search-note" s) in
  if Array.length found = 0 && not (String.equal text "") then
    match t.state with
    | Ready _ -> note (Tr.s "No place found")
    | Failed -> note (Tr.s "The list of places could not be loaded")
    | Idle | Loading -> note (Tr.s "Loading…")

let load t =
  t.state <- Loading;
  let finish s =
    t.state <- s;
    refresh t;
    Promise.resolve ()
  in
  ignore
    (Fetch.fetch (Js.string t.url)
     |> Promise.then_ (fun (r : Fetch.response Js.t) ->
         if Js.to_bool r##.ok then begin
           (* For the next visit without a network. *)
           Offline.add_shell_urls
             (Js.Unsafe.inject
                (Js.array [| Js.Unsafe.get r (Js.string "url") |]));
           (Js.Unsafe.meth_call r "json" [||] : Js.Unsafe.any Promise.t)
           |> Promise.then_ (fun d ->
               finish (Ready (Js.Unsafe.meth_call engine "index" [| d |])))
         end
         else finish Failed)
     |> Promise.catch (fun _ -> finish Failed)
      : unit Promise.t)

let show t =
  (match t.state with Idle | Failed -> load t | Loading | Ready _ -> ());
  set_open t true;
  t.input##focus;
  t.input##select

let icon =
  {|<svg viewBox="0 0 24 24" width="21" height="21" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="10.5" cy="10.5" r="6.5"/><path d="M15.5 15.5L21 21"/></svg>|}

let build ~url ~on_open =
  let root = Dom_html.createDiv document in
  root##.id := Js.string "place-search";
  let btn = Dom_html.createButton document in
  btn##.id := Js.string "btn-search";
  btn##.className := Js.string "map-btn";
  btn##.innerHTML := Js.string icon;
  btn##.title := Js.string (Tr.s "Search a place");
  btn##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Search a place"));
  let box = Dom_html.createDiv document in
  box##.id := Js.string "search-box";
  let input = Dom_html.createInput ~_type:(Js.string "search") document in
  input##.id := Js.string "search-input";
  let attr (e : Dom_html.element Js.t) k v =
    e##setAttribute (Js.string k) (Js.string v)
  in
  let i = (input :> Dom_html.element Js.t) in
  attr i "placeholder" (Tr.s "Search a town, a station…");
  attr i "aria-label" (Tr.s "Search a place");
  attr i "autocomplete" "off";
  attr i "autocorrect" "off";
  attr i "spellcheck" "false";
  attr i "enterkeyhint" "go";
  attr i "role" "combobox";
  attr i "aria-expanded" "false";
  attr i "aria-controls" "search-results";
  let list = Dom_html.createDiv document in
  list##.id := Js.string "search-results";
  attr (list :> Dom_html.element Js.t) "role" "listbox";
  let close = Dom_html.createButton document in
  close##.className := Js.string "drawer-close";
  close##.textContent := Js.some (Js.string "×");
  attr (close :> Dom_html.element Js.t) "aria-label" (Tr.s "Close");
  let t =
    {
      url;
      on_open;
      root;
      input;
      list;
      state = Idle;
      is_open = false;
      results = [||];
      selected = -1;
    }
  in
  let head = Dom_html.createDiv document in
  head##.id := Js.string "search-head";
  Dom.appendChild head input;
  Dom.appendChild head close;
  Dom.appendChild box head;
  Dom.appendChild box list;
  Dom.appendChild root btn;
  Dom.appendChild root box;
  Dom.appendChild document##.body root;
  btn##.onclick :=
    Dom_html.handler (fun _ ->
        show t;
        Js._false);
  close##.onclick :=
    Dom_html.handler (fun _ ->
        set_open t false;
        Js._false);
  let on (target : #Dom_html.eventTarget Js.t) typ f =
    ignore
      (Dom_html.addEventListener target (Dom_html.Event.make typ)
         (Dom_html.handler f) Js._false)
  in
  on input "input" (fun _ ->
      refresh t;
      Js._true);
  let key e =
    Js.to_string (Js.Unsafe.get e (Js.string "key") : Js.js_string Js.t)
  in
  on input "keydown" (fun e ->
      let n = Array.length t.results in
      let step d =
        if n > 0 then select t ((t.selected + d + n) mod n);
        Js._false
      in
      if Js.to_bool (Js.Unsafe.get e (Js.string "isComposing")) then Js._true
      else
        match key e with
        | "ArrowDown" -> step 1
        | "ArrowUp" -> step (-1)
        | "Enter" ->
            choose t t.selected;
            Js._false
        | "Escape" ->
            set_open t false;
            Js._false
        | _ -> Js._true);
  on document "keydown" (fun e ->
      let typing =
        Js.to_bool
          (Js.Unsafe.fun_call
             (Js.Unsafe.js_expr
                "(function(e){ return Boolean(e.ctrlKey || e.metaKey || \
                 e.altKey || (e.target && e.target.closest && \
                 e.target.closest('input,select,textarea'))); })")
             [| Js.Unsafe.inject e |])
      in
      if (not typing) && String.equal (key e) "/" then begin
        show t;
        Js._false
      end
      else Js._true);
  (* A press on the map closes it. *)
  on document "pointerdown" (fun e ->
      if t.is_open then
        Js.Opt.iter e##.target (fun target ->
            if
              not
                (Js.to_bool
                   (Js.Unsafe.meth_call root "contains"
                      [| Js.Unsafe.inject target |]))
            then set_open t false);
      Js._true)

let install ~map_url ~on_open =
  let url = Sidecar.url ~map_url "places" in
  Sidecar.probe url (fun () -> build ~url ~on_open)
