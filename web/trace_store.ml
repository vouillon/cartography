open Js_of_ocaml

type record = Js.Unsafe.any
type file = { name : string; trace : (record, string) result }

(* The text of a file as { name, seconds, segs, wpts }, or a string: what is wrong. Run
   in a worker, from its source: it can refer to nothing around it. DOMParser is not
   there, hence this reader of the XML that GPX files use: any prefix, attributes in any
   order, comments, CDATA, entities. The end tags must match, so that a file cut short
   is refused. Only the direct children of a point count (extensions have an ele too). *)
let parse : Js.Unsafe.any =
  Js.Unsafe.js_expr
    {|(function (text, fallback) {
        var NOT = 'This is not a GPX file';
        var NAMED = { amp: '&', lt: '<', gt: '>', quot: '"', apos: "'" };
        function plain(s) {
          return s.indexOf('&') < 0 ? s : s.replace(/&(#x[0-9a-f]+|#[0-9]+|[a-z]+);/gi, function (m, e) {
            if (e[0] !== '#') return NAMED[e] || m;
            var c = /^#x/i.test(e) ? parseInt(e.slice(2), 16) : parseInt(e.slice(1), 10);
            return c > 0 && c <= 0x10ffff ? String.fromCodePoint(c) : m;
          });
        }
        function round(x, k) { return Math.round(x * k) / k; }
        function local(s) { return s.slice(s.indexOf(':') + 1); }
        var LON = /\slon\s*=\s*(?:"([^"]*)"|'([^']*)')/, LAT = /\slat\s*=\s*(?:"([^"]*)"|'([^']*)')/;
        function degrees(tag, re, max) {
          var m = re.exec(tag), s = m && (m[1] === undefined ? m[2] : m[1]).trim();
          var v = s ? Number(s) : NaN;
          return Math.abs(v) <= max ? round(v, 1e6) : NaN;
        }
        var tracks = [], routes = [], wpts = [], line = null, point = null;
        var title = '', trk = null, rte = null, first = Infinity, last = -Infinity;
        var stack = [], names = [], n = text.length, i = 0, chars = '', root = false;
        function start(tag, name) {
          if (!stack.length) { if (root || name !== 'gpx') return false; root = true; }
          if (name === 'trkseg') tracks.push(line = []);
          else if (name === 'rte') routes.push(line = []);
          else if (name === 'trkpt' || name === 'rtept' || name === 'wpt')
            point = { lon: degrees(tag, LON, 180), lat: degrees(tag, LAT, 85),
                      ele: NaN, time: NaN, name: '', in: name };
          chars = '';
          return true;
        }
        function end(name) {
          var up = names.length ? names[names.length - 1] : '';
          if (point && up === point.in) {
            if (name === 'ele') { var h = chars.trim(); if (h && Number.isFinite(Number(h))) point.ele = round(Number(h), 10); }
            else if (name === 'time') point.time = Date.parse(chars.trim());
            else if (name === 'name') point.name = plain(chars).trim();
          } else if (name === 'name') {
            if (up === 'trk' && trk === null) trk = plain(chars).trim();
            else if (up === 'rte' && rte === null) rte = plain(chars).trim();
            else if (up === 'metadata' && !title) title = plain(chars).trim();
          }
          if (point && name === point.in) {
            var p = point;
            point = null;
            if (p.lon === p.lon && p.lat === p.lat) {
              if (name === 'wpt') { if (wpts.length < 300) wpts.push([(p.name || 'Waypoint').slice(0, 200), p.lon, p.lat]); }
              else if (line) {
                line.push(p.lon, p.lat, p.ele);
                if (p.time < first) first = p.time;
                if (p.time > last) last = p.time;
              }
            }
          } else if (name === 'trkseg' || name === 'rte') line = null;
          chars = '';
        }
        while (i < n) {
          var a = text.indexOf('<', i);
          if (a < 0) a = n;
          if (a > i) chars += text.slice(i, a);
          if (a === n) break;
          var b;
          if (text.startsWith('<!--', a)) { b = text.indexOf('-->', a + 4); if (b < 0) return NOT; i = b + 3; continue; }
          if (text.startsWith('<![CDATA[', a)) {
            b = text.indexOf(']]>', a); if (b < 0) return NOT;
            chars += text.slice(a + 9, b).replace(/&/g, '&amp;'); i = b + 3; continue;
          }
          if (text[a + 1] === '?') { b = text.indexOf('?>', a); if (b < 0) return NOT; i = b + 2; continue; }
          b = text.indexOf('>', a);
          if (b < 0) return NOT;
          if (text[a + 1] === '!') { i = b + 1; continue; }
          var tag = text.slice(a + 1, b);
          // A '>' inside a value.
          while (/=\s*("[^"]*|'[^']*)$/.test(tag.replace(/"[^"]*"|'[^']*'/g, ''))) {
            b = text.indexOf('>', b + 1);
            if (b < 0) return NOT;
            tag = text.slice(a + 1, b);
          }
          i = b + 1;
          if (tag[0] === '/') {
            var full = tag.slice(1).trim();
            if (stack.pop() !== full) return NOT;
            names.pop();
            end(local(full));
          } else {
            var empty = tag[tag.length - 1] === '/', m = /^[^\s\/]+/.exec(tag);
            if (!m) return NOT;
            if (!start(tag, local(m[0]))) return NOT;
            if (empty) end(local(m[0])); else { stack.push(m[0]); names.push(local(m[0])); }
          }
        }
        if (!root || stack.length) return NOT;
        function lines(l) {
          return l.filter(function (s) { return s.length > 3; })
            .map(function (s) { return Float64Array.from(s); });
        }
        // Routes only without tracks: a file with both has the same way twice.
        var segs = lines(tracks);
        if (!segs.length) segs = lines(routes);
        if (!segs.length && !wpts.length) return 'No track in this file';
        return { name: (trk || rte || title || fallback).slice(0, 200),
                 seconds: last > first ? (last - first) / 1000 : 0, segs: segs, wpts: wpts };
      })|}

(* Records are checked in full: a wrong type is a wasm trap, which would stop the whole
   page. A write counts once its transaction is complete (over the quota, it is the
   transaction that fails). *)
let js : Js.Unsafe.any =
  Js.Unsafe.fun_call
    (Js.Unsafe.js_expr
       {|(function (parse) {
        var STORE = 'traces', OLD = 'osm-ng:track', num = Number.isFinite, db;
        function valid(d) {
          return d && typeof d.name === 'string' && num(d.seconds) &&
            Array.isArray(d.segs) && d.segs.every(function (s) {
              return s instanceof Float64Array && s.length >= 6 && s.length % 3 === 0;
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
          if (d && Array.isArray(d.segs))
            d.segs = d.segs.map(function (s) {
              return Array.isArray(s) && s.every(function (v, i) {
                return num(v) || (i % 3 === 2 && v === null); }) &&
                Float64Array.from(s, function (v) { return v === null ? NaN : v; });
            });
          if (!valid(d)) return Promise.resolve();
          d.id = 'first'; d.added = 0; d.colour = 0; d.active = true;
          return write(d).then(function (done) { if (done) localStorage.removeItem(OLD); });
        }
        // [files]: { name, blob } each. One worker for all, or this thread without one.
        async function read(files) {
          var out = [], worker = null, url;
          for (var f of files) {
            if (f.blob.size > 5e7) { out.push({ name: f.name, trace: 'File too large' }); continue; }
            var base = f.name.replace(/^.*[\/]/, '').replace(/\.[^.]*$/, ''), d;
            try {
              if (!worker) {
                url = URL.createObjectURL(new Blob(['onmessage = async function (e) { try {' +
                  'var d = (' + parse + ')(await e.data[0].text(), e.data[1]);' +
                  'postMessage([d], d.segs ? d.segs.map(function (s) { return s.buffer; }) : []);' +
                  '} catch (_) { postMessage([]); } }'], { type: 'text/javascript' }));
                worker = new Worker(url);
              }
              d = await new Promise(function (ok, no) {
                worker.onmessage = function (e) { ok(e.data[0]); };
                worker.onerror = no;
                worker.postMessage([f.blob, base]);
              });
            } catch (e) {
              console.warn('no worker for traces:', e);
              d = await f.blob.text().then(function (t) { return parse(t, base); }, function () {});
            }
            out.push({ name: f.name, trace: d || 'Cannot read this file' });
          }
          if (worker) worker.terminate();
          if (url) URL.revokeObjectURL(url);
          return out;
        }
        function own(files) { return Array.from(files, function (f) { return { name: f.name, blob: f }; }); }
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
          read: function (l) { return read(own(l)); },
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
                             blob: await r.blob() });
              }
            } catch (e) { console.warn('shared files:', e); }
            return read(out);
          },
          launch: function (cb) {
            if (!('launchQueue' in window)) return;
            launchQueue.setConsumer(async function (p) {
              var files = [];
              for (var h of p.files || [])
                try { files.push(await h.getFile()); } catch (e) { console.warn(e); }
              if (files.length) cb(await read(own(files)));
            });
          },
        };
      })|})
    [| parse |]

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
        trace =
          (let d : Js.Unsafe.any = Js.Unsafe.get f "trace" in
           if String.equal (Js.to_string (Js.typeof d)) "string" then
             Error (Js.to_string (Js.Unsafe.coerce d))
           else Ok d);
      })

let read (l : File.fileList Js.t) = Promise.map files (call "read" [| inj l |])
let shared () = Promise.map files (call "shared" [||])

let on_launch f =
  ignore
    (call "launch" [| inj (Js.wrap_callback (fun a -> f (files a))) |]
      : Js.Unsafe.any)
