// The service worker of the app shell (M8): what a reload needs before any data, so
// that the page starts with the server down. The data (manifests, map and routing
// chunks) is the offline store's (web/store_worker.js), not this worker's.
//
// - The page (web/offline.ml) sends { op: 'cache', urls } once this worker is active:
//   what it loaded (the page, the wasm or js build and its modules, the decoders, the
//   store worker); they are fetched and cached. The first visit is not controlled by
//   this worker (it installs during it), hence this list rather than caching responses
//   as they pass.
// - Every same-origin GET but the data and range requests: the network first (and its
//   answer cached), the cache when the network fails. A navigation matches any cached
//   copy of the page whatever its query string (?map=..., ?view=...).
// - Never answered here: range requests, the data files (.map .mapidx .chunks .rcells .rchunks
//   .routing .pack .dempack), other origins. The browser then fetches them itself.
'use strict';
const CACHE = 'osm-ng-shell-v1';
const DATA = /\.(map|mapidx|chunks|rcells|rchunks|routing|pack|dempack)$/;

self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', (event) =>
  event.waitUntil(
    caches
      .keys()
      .then((names) =>
        Promise.all(
          names
            .filter((n) => n.startsWith('osm-ng-shell-') && n !== CACHE)
            .map((n) => caches.delete(n)),
        ),
      )
      .catch(() => {})
      .then(() => self.clients.claim()),
  ),
);

self.addEventListener('message', (event) => {
  const m = event.data;
  if (!m || m.op !== 'cache') return;
  const urls = Array.isArray(m.urls) ? m.urls : [];
  const reply = (r) => event.ports[0] && event.ports[0].postMessage(r);
  event.waitUntil(
    caches
      .open(CACHE)
      .then((cache) =>
        Promise.all(
          // Only what is not cached yet: the fetch handler keeps the rest up to date.
          urls.map((u) =>
            cache
              .match(u)
              .then((hit) =>
                hit
                  ? 1
                  : fetch(u, { cache: 'no-store' }).then(
                      (resp) =>
                        resp.status === 200
                          ? cache.put(u, resp).then(
                              () => 1,
                              () => 0,
                            )
                          : 0,
                      () => 0,
                    ),
              )
              .catch(() => 0),
          ),
        ).then((ok) => reply({ cached: ok.reduce((a, b) => a + b, 0), of: urls.length })),
      )
      .catch(() => reply({ cached: 0, of: urls.length })),
  );
});

self.addEventListener('fetch', (event) => {
  const req = event.request;
  if (req.method !== 'GET' || req.headers.has('range')) return;
  const url = new URL(req.url);
  if (url.origin !== self.location.origin || DATA.test(url.pathname)) return;
  const nav = req.mode === 'navigate';
  event.respondWith(
    fetch(req).then(
      (resp) => {
        if (resp.ok && resp.status === 200) {
          const copy = resp.clone();
          event.waitUntil(caches.open(CACHE).then((c) => c.put(req, copy)));
        }
        return resp;
      },
      async () => {
        const cache = await caches.open(CACHE);
        const hit = (await cache.match(req)) || (nav ? await cache.match(req, { ignoreSearch: true }) : undefined);
        return hit || Response.error();
      },
    ),
  );
});
