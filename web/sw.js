// The service worker of the app shell (M8): what a reload needs before any data, so
// that the page starts with the server down. The data (manifests, map and routing
// chunks) is the offline store's (web/store_worker.js), not this worker's.
//
// - The page (web/offline.ml) sends { op: 'cache', urls } once this worker is active:
//   what it loaded (the page, the wasm or js build and its modules, the decoders, the
//   store worker); they are fetched and cached. The first visit is not controlled by
//   this worker (it installs during it), hence this list rather than caching responses
//   as they pass.
// - A deployed site has build.json (web/deploy.py): the files of the build and their
//   SHA-256. Each build is kept whole in a cache of its own, and a page gets all its
//   files from the same build, without asking the network. A newer build is fetched
//   once the map is shown (the page sends { op: 'update' }) and used by the next page
//   opened; the pages open are told ({ op: 'updated' }). Also looked for about once a day
//   while the app is closed, where the browser can (periodicsync, for an installed app).
// - Every other same-origin GET but the data and range requests, and all of them on a site
//   without build.json (dune's): the network first (and its answer cached), the cache when
//   the network fails. A navigation matches any cached copy of the page whatever its query
//   string (?map=..., ?view=...).
// - Files shared by other apps (the manifest's share_target) come as a form posted here:
//   they are put in a cache, from which the page takes them (web/trace_store.ml).
// - Never answered here: range requests, the data files (.map .mapidx .chunks .rcells .rchunks
//   .routing .pack .dempack), other origins, pages opened with sw=0. The browser then
//   fetches them itself.
'use strict';
const CACHE = 'osm-ng-shell-v1';
const DATA = /\.(map|mapidx|chunks|rcells|rcellsidx|rchunks|routing|pack|dempack)$/;

// Files named after their contents (web/deploy.py for those of data/).
const NAMED = /\.wasm\.assets\/|\/data\/\w+-[0-9a-f]{16}\.wasm$/;

const STATE = 'osm-ng-shell-state';
const BUILD = 'osm-ng-shell-build-';
const scope = self.registration.scope;
const absolute = (path) => new URL(path, scope).href;

// ---- Builds ----

// { current, next, previous }: ids of builds wholly cached, or null. next: the one the
// next page opened starts.
const NONE = { current: null, next: null, previous: null };
let state = null;
async function getState() {
  if (state) return state;
  const read = await caches
    .open(STATE)
    .then((c) => c.match(absolute('state')))
    .then((r) => (r ? r.json() : NONE))
    .catch(() => NONE);
  // Read once: two requests may come here together.
  return (state = state || { ...NONE, ...read });
}
const setState = async (s) => {
  state = s;
  await (await caches.open(STATE)).put(absolute('state'), new Response(JSON.stringify(s)));
};

// The build each page (and worker) started from: null for the network. Forgotten when
// this worker is stopped: the current one then.
const clientBuild = new Map();
const buildOf = (s, id) => (clientBuild.has(id) ? clientBuild.get(id) : s.current);

const hex = (buf) => Array.from(new Uint8Array(buf), (b) => b.toString(16).padStart(2, '0')).join('');
const sha256 = async (buf) => hex(await crypto.subtle.digest('SHA-256', buf));

// A file of a build, checked, into its cache: from the builds kept, the browser's cache
// or the network. The name with the hash passes the caches on the way that still have
// another version.
async function fetchFile(cache, kept, path, hash) {
  const url = absolute(path);
  if (await cache.match(url)) return;
  const tries = [
    ...kept.map((c) => () => c.match(url)),
    () => fetch(url, { cache: 'force-cache' }),
    () => fetch(`${url}?h=${hash.slice(0, 16)}`, { cache: 'no-store' }),
  ];
  for (const get of tries) {
    const resp = await get();
    if (!resp || resp.status !== 200) continue;
    const named = NAMED.test(url) && resp.url === url;
    const whole = named ? resp.clone() : null;
    const body = await resp.arrayBuffer();
    if ((await sha256(body)) !== hash) {
      if (whole) whole.body?.cancel().catch(() => {});
      continue;
    }
    // As it came if named after its contents (the browser then keeps its compiled code).
    // Else under its own name, whatever was asked, and never reused without asking here:
    // a page reloaded with the next build would find this one's in the browser's memory.
    const type = resp.headers.get('Content-Type') || '';
    await cache.put(
      url,
      whole ||
        new Response(body, { headers: { 'Content-Type': type, 'Cache-Control': 'no-cache' } }),
    );
    return;
  }
  throw new Error(`${path}: not of build`);
}

// Gets the site's build if it is another: true when the site has builds and one is kept.
let updating = null;
function update() {
  return (updating = updating || doUpdate().finally(() => (updating = null)));
}
async function doUpdate() {
  let s = await getState();
  let build;
  try {
    const resp = await fetch(absolute('build.json'), { cache: 'no-store' });
    if (resp.status === 404) {
      if (s.current) await setState(NONE);
      return false;
    }
    if (!resp.ok) return s.current !== null;
    build = await resp.json();
  } catch {
    return s.current !== null;
  }
  const { id, files } = build;
  if (id === s.current) {
    // Taken back since.
    if (s.next) await setState({ ...s, next: null });
    return true;
  }
  if (id !== s.next) {
    try {
      const cache = await caches.open(BUILD + id);
      const kept = await Promise.all([s.next, s.current].filter(Boolean).map((b) => caches.open(BUILD + b)));
      await Promise.all(Object.entries(files).map(([path, hash]) => fetchFile(cache, kept, path, hash)));
    } catch (e) {
      // What was fetched is kept: the next visit goes on.
      console.warn(`build ${id}: ${e.message || e}`);
      return s.current !== null;
    }
    s = await getState();
    await setState(s.current ? { ...s, next: id } : { ...s, current: id });
    await clean();
  }
  if ((await getState()).next === id)
    for (const c of await self.clients.matchAll({ includeUncontrolled: true, type: 'window' }))
      if (clientBuild.get(c.id) !== id) c.postMessage({ op: 'updated' });
  return true;
}

// Removes the other builds, and what the network-first cache has of them.
async function clean() {
  const s = await getState();
  const keep = [s.current, s.next, s.previous].filter(Boolean).map((b) => BUILD + b);
  for (const n of await caches.keys()) if (n.startsWith(BUILD) && !keep.includes(n)) await caches.delete(n);
  const shell = await caches.open(CACHE);
  const own = new Set((await (await caches.open(BUILD + s.current)).keys()).map((r) => r.url));
  for (const r of await shell.keys())
    if (own.has(r.url) || NAMED.test(r.url)) await shell.delete(r);
}

const isPage = (url) => url.href.split(/[?#]/)[0] === scope || url.pathname === new URL(absolute('index.html')).pathname;

// A page opened: from the next build if there is one, which becomes the current one.
async function openPage(event) {
  let s = await getState();
  if (s.next) {
    s = { current: s.next, next: null, previous: s.current };
    state = s;
    event.waitUntil(setState(s).then(clean));
  }
  if (event.resultingClientId) clientBuild.set(event.resultingClientId, s.current);
  if (!s.current) return networkFirst(event);
  const hit = await (await caches.open(BUILD + s.current)).match(absolute('index.html'));
  if (hit) return hit;
  // Removed by the browser.
  await setState(NONE);
  if (event.resultingClientId) clientBuild.set(event.resultingClientId, null);
  return networkFirst(event);
}

async function fromBuild(event, url) {
  const s = await getState();
  const build = buildOf(s, event.clientId);
  // A worker's own requests: as the page that starts it.
  if (event.resultingClientId) clientBuild.set(event.resultingClientId, build);
  if (build) {
    const hit = await caches.open(BUILD + build).then((c) => c.match(url.href.split(/[?#]/)[0]));
    if (hit) return hit;
  }
  return networkFirst(event);
}

self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', (event) =>
  event.waitUntil(
    caches
      .keys()
      .then((names) =>
        Promise.all(
          names
            .filter((n) => n.startsWith('osm-ng-shell-') && n !== CACHE && n !== STATE && !n.startsWith(BUILD))
            .map((n) => caches.delete(n)),
        ),
      )
      .catch(() => {})
      .then(() => self.clients.claim()),
  ),
);

async function cacheAll(urls) {
  const whole = await update0();
  const s = await getState();
  const build = whole && s.current ? await caches.open(BUILD + s.current) : null;
  const cache = await caches.open(CACHE);
  const ok = await Promise.all(
    // Only what is not cached yet: the fetch handler keeps the rest up to date.
    urls.map(async (u) => {
      try {
        const url = new URL(u);
        if (build && (isPage(url) || (await build.match(u)))) return 1;
        if (await cache.match(u)) return 1;
        const resp = await fetch(u, { cache: 'no-store' });
        if (resp.status !== 200) return 0;
        await cache.put(u, resp);
        return 1;
      } catch {
        return 0;
      }
    }),
  );
  return ok.reduce((a, b) => a + b, 0);
}
// At the first visit, the build; later, nothing to wait for: it is updated once the map
// is shown.
const update0 = async () => ((await getState()).current ? true : update());

self.addEventListener('message', (event) => {
  const m = event.data;
  if (!m) return;
  if (m.op === 'update') event.waitUntil(update().catch(() => {}));
  if (m.op !== 'cache') return;
  const urls = Array.isArray(m.urls) ? m.urls : [];
  const reply = (r) => event.ports[0] && event.ports[0].postMessage(r);
  event.waitUntil(
    cacheAll(urls).then(
      (cached) => reply({ cached, of: urls.length }),
      () => reply({ cached: 0, of: urls.length }),
    ),
  );
});

// The browser wakes this worker, the app closed or not (web/offline.ml registers it).
self.addEventListener('periodicsync', (event) => {
  if (event.tag !== 'app-update' || self.navigator.connection?.saveData) return;
  event.waitUntil(update().catch(() => {}));
});

async function networkFirst(event) {
  const req = event.request;
  try {
    const resp = await fetch(req);
    if (resp.ok && resp.status === 200) {
      const copy = resp.clone();
      event.waitUntil(caches.open(CACHE).then((c) => c.put(req, copy)));
    }
    return resp;
  } catch {
    const cache = await caches.open(CACHE);
    const hit =
      (await cache.match(req)) ||
      (req.mode === 'navigate' ? await cache.match(req, { ignoreSearch: true }) : undefined);
    return hit || Response.error();
  }
}

// The form's files, then the app, whatever happens.
async function receive(req) {
  try {
    const cache = await caches.open('osm-ng-shared');
    let n = Date.now();
    for (const f of (await req.formData()).values())
      if (f instanceof File)
        await cache.put(absolute(`shared/${n++}?name=${encodeURIComponent(f.name)}`), new Response(f));
  } catch (e) {
    console.warn('shared files:', e);
  }
  return Response.redirect(scope, 303);
}

self.addEventListener('fetch', (event) => {
  const req = event.request;
  if (req.method === 'POST' && req.url === absolute('share-target')) {
    event.respondWith(receive(req));
    return;
  }
  if (req.method !== 'GET' || req.headers.has('range')) return;
  const url = new URL(req.url);
  if (url.origin !== self.location.origin || DATA.test(url.pathname)) return;
  if (req.mode === 'navigate' && isPage(url)) {
    if (url.searchParams.get('sw') === '0') {
      if (event.resultingClientId) clientBuild.set(event.resultingClientId, null);
      return;
    }
    // Should this build be broken and never ask for the next one.
    event.waitUntil(new Promise((r) => setTimeout(r, 20000)).then(() => getState()).then((s) => s.current && update()).catch(() => {}));
    event.respondWith(openPage(event));
  } else event.respondWith(fromBuild(event, url));
});
