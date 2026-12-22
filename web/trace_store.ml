open Js_of_ocaml

type record = Js.Unsafe.any
type file = { name : string; text : (Js.js_string Js.t, string) result }

(* Records are checked in full: a wrong type is a wasm trap, which would stop the whole
   page. A write counts once its transaction is complete (over the quota, it is the
   transaction that fails). *)
let js : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function () {
        var STORE = 'traces', OLD = 'osm-ng:track', num = Number.isFinite, db;
        function valid(d) {
          return d && typeof d.name === 'string' && num(d.seconds) &&
            Array.isArray(d.segs) && d.segs.every(function (s) {
              return Array.isArray(s) && s.length >= 6 && s.length % 3 === 0 &&
                s.every(function (v, i) { return num(v) || (i % 3 === 2 && v === null); });
            }) &&
            Array.isArray(d.wpts) && d.wpts.every(function (w) {
              return Array.isArray(w) && typeof w[0] === 'string' && num(w[1]) && num(w[2]);
            }) && d.segs.length + d.wpts.length > 0;
        }
        function kept(d) {
          return valid(d) && typeof d.id === 'string' && num(d.added) &&
            Number.isInteger(d.colour) && d.colour >= 0 && d.colour < 1000 &&
            typeof d.active === 'boolean';
        }
        function open() {
          return db = db || new Promise(function (ok, no) {
            var r = indexedDB.open('osm-ng', 1);
            r.onupgradeneeded = function () { r.result.createObjectStore(STORE, { keyPath: 'id' }); };
            r.onsuccess = function () {
              r.result.onversionchange = function () { r.result.close(); db = null; };
              ok(r.result);
            };
            r.onerror = function () { no(r.error); };
          });
        }
        function run(mode, f) {
          return open().then(function (d) {
            return new Promise(function (ok, no) {
              var tx = d.transaction(STORE, mode), r = f(tx.objectStore(STORE));
              tx.oncomplete = function () { ok(r.result); };
              tx.onabort = tx.onerror = function () { no(tx.error); };
            });
          });
        }
        function write(d) {
          return run('readwrite', function (s) { return s.put(d); })
            .then(function () { return true; }, function (e) {
              console.warn('trace not kept:', e); return false; });
        }
        function adopt() {
          var d;
          try { d = JSON.parse(localStorage.getItem(OLD)); } catch (e) {}
          if (!valid(d)) return Promise.resolve();
          d.id = 'first'; d.added = 0; d.colour = 0; d.active = true;
          return write(d).then(function (done) { if (done) localStorage.removeItem(OLD); });
        }
        function read(files) {
          return Promise.all(Array.from(files, function (f) {
            if (f.size > 5e7) return { name: f.name, error: 'File too large' };
            return f.text().then(function (t) { return { name: f.name, text: t }; },
              function () { return { name: f.name, error: 'Cannot read this file' }; });
          }));
        }
        return {
          write: write,
          load: function () {
            return adopt().catch(function () {})
              .then(function () { return run('readonly', function (s) { return s.getAll(); }); })
              .then(function (l) {
                return l.filter(kept).sort(function (a, b) { return a.added - b.added; });
              }, function (e) { console.warn('no traces kept:', e); return []; });
          },
          remove: function (id) {
            return run('readwrite', function (s) { return s.delete(id); })
              .catch(function (e) { console.warn('trace not removed:', e); });
          },
          read: read,
          shared: async function () {
            var out = [];
            try {
              if (!(await caches.has('osm-ng-shared'))) return out;
              var c = await caches.open('osm-ng-shared');
              for (var q of await c.keys()) {
                var r = await c.match(q);
                // Another tab may have taken it.
                if (r && await c.delete(q))
                  out.push({ name: new URL(q.url).searchParams.get('name') || 'shared.gpx',
                             text: await r.text() });
              }
            } catch (e) { console.warn('shared files:', e); }
            return out;
          },
          launch: function (cb) {
            if (!('launchQueue' in window)) return;
            launchQueue.setConsumer(async function (p) {
              var files = [];
              for (var h of p.files || [])
                try { files.push(await h.getFile()); } catch (e) { console.warn(e); }
              if (files.length) cb(await read(files));
            });
          },
        };
      })()|}

let call name args = Js.Unsafe.meth_call js name args
let inj = Js.Unsafe.inject

let load () =
  (call "load" [||] : record Js.js_array Js.t Promise.t)
  |> Promise.map (fun a -> Array.to_list (Js.to_array a))

let write d =
  (call "write" [| d |] : bool Js.t Promise.t) |> Promise.map Js.to_bool

let remove id : unit Promise.t =
  (call "remove" [| inj (Js.string id) |] : Js.Unsafe.any Promise.t)
  |> Promise.map ignore

let files (a : Js.Unsafe.any Js.js_array Js.t) =
  Array.to_list (Js.to_array a)
  |> List.map (fun f ->
      {
        name = Js.to_string (Js.Unsafe.get f "name");
        text =
          Js.Optdef.case
            (Js.Unsafe.get f "text" : Js.js_string Js.t Js.optdef)
            (fun () -> Error (Js.to_string (Js.Unsafe.get f "error")))
            (fun s -> Ok s);
      })

let read (l : File.fileList Js.t) = Promise.map files (call "read" [| inj l |])
let shared () = Promise.map files (call "shared" [||])

let on_launch f =
  ignore
    (call "launch" [| inj (Js.wrap_callback (fun a -> f (files a))) |]
      : Js.Unsafe.any)
