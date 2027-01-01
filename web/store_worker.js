// The offline store (M8): a dedicated worker owning the app's data in the origin private
// file system (OPFS). The page talks to it through web/store.ml (which documents the
// protocol from the page's side); this file is the other side.
//
// Why a worker (measured in headless Chrome, 128 KiB chunks, see web/README.md
// "Offline"): reading a chunk with OPFS's asynchronous API on the main thread costs the
// main thread 0.18 to 0.26 ms per chunk (as much as uploading it); read here with
// getFile() it costs the main thread 0.03 to 0.13 ms (the message and the transferred
// buffer). The worker also hashes what it receives and writes with
// FileSystemSyncAccessHandle, both off the main thread. Hashing (web/README.md
// "Offline"): SHA-256 by the browser (crypto.subtle, native code, asynchronous: the
// chunks of a request hashed concurrently) for the maps of manifest version 8; the
// JavaScript BLAKE2b-128 of store_hash.js (85 MB/s alone, 35 to 40 MB/s in the app under
// load) for older maps, hash64 for routing chunks.
//
// crypto.subtle, like OPFS, exists only in a secure context (https, or http on
// localhost): without it the worker refuses to start (init answers an error) and the
// page runs from the network only, as without OPFS.
//
// Layout, under the OPFS directory "osm-ng-store":
//   s/SLAB       append-only binary slab files (up to 4 MiB each, kept open via
//                FileSystemSyncAccessHandle for ~15 us synchronous reads and batched
//                flushes before index.json writes; secondary tabs fall back to
//                getFile().slice().arrayBuffer() read-only).
//   c/KEY        legacy per-file entries (read transparently if upgrading from index v1).
//   d/ID         the last manifest seen for a URL (ID: BLAKE2b-128 of the URL).
//   d/ID.next    a newer one, received by a page already started on d/ID: takes its
//                place once a page knows that the server answers (the one opened again at
//                once for it), or at the next visit for the directory of the relief.
//   d/ID.HASH    a manifest of the version downloaded regions are of (HASH: its identity).
//   t/           files being written; emptied at start.
//   index.json   version 2: sizes, atimes, slab name & offset of every entry, the
//                datasets (URL -> manifest identity and keys; for a routing manifest, the
//                identity of the map it goes with), the downloaded regions, the
//                version they are of ("held") and the keys left by the one before
//                ("retired"). Its first bytes name the last change of these three
//                ("revision").
//
// Two versions of a map: d/ID, the newest seen, is what a page uses online, and what it
// browses goes to its dataset. The regions of a map are all of one version, held: the
// manifests of the map and of its routing, in files of their own (d/ID.HASH), which only
// a download replaces. A page without network starts from them, not from d/ID, whose
// chunks may not be there. A download commits (op "region") the manifests' files first,
// then the regions' keys and the version held in one write of index.json: before it, the
// version before is whole; after it, the new one. The keys that only the version before
// named are retired: still pinned, they go once no page that may run on it is open (see
// release).
//
// Crash safety: a file is written under t/, flushed, then moved into c/ or d/ (an
// atomic rename), so c/KEY is either absent or complete; index.json is written the same
// way. A file is only stored after its hash was checked against its key (bytes fetched
// from a server that regenerated its data since the manifest was read are refused, never
// stored). At start, c/ is listed and reconciled with the index (a file the index does
// not know is kept with its size; an index entry without its file is dropped).
//
// Eviction: least recently used first, among the files no downloaded region holds, when
// their bytes exceed the cap. A routing chunk loaded in the page's routing runtime may be
// evicted: the runtime holds its own copy (copied into its memory at load), so the store
// copy only serves later page loads.
//
// Several tabs: each has its own worker and index in memory; files are only ever added
// whole or removed, so a tab finding a file gone treats it as a miss (refetch), and the
// index written last wins (it is reconciled with c/ at the next start). But the regions
// may be updated in a tab by itself, while the others are open: a worker takes over the
// regions of the index on disk, and the files it names, before it writes it when they have
// changed since it read it (catchUp), under an exclusive Web Lock. What the version before
// needs, manifests included, is only removed when no other tab is open (each worker holds
// a shared Web Lock): a page goes on with the version it started on.
'use strict';
importScripts('store_hash.js');
const { blake2b128, hash64 } = self.StoreHash;

const HEX = Array.from({ length: 256 }, (_, i) => i.toString(16).padStart(2, '0'));
// SHA-256/128 of a Uint8Array (a promise of 32 hex digits): the first 16 bytes of its
// SHA-256, by the browser (the bytes are copied when called).
async function sha128(bytes) {
  const d = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes), 0, 16);
  let s = '';
  for (let i = 0; i < 16; i++) s += HEX[d[i]];
  return s;
}

const ROOT = 'osm-ng-store';
let root, cdir, ddir, sdir, tdir;
let cap = Infinity;
const entries = new Map(); // key -> { size, atime, slab, offset }
const slabs = new Map(); // slabName -> { name, fh, handle, size, liveBytes, dirty, closed }
let activeSlab = null;
let slabSeq = 0;
let compactScheduled = false;
let datasets = {}; // url -> { identity, keys: [key] }
// name -> { name, box, map, routing, keys, bytes, created, complete }: map and routing are
// URLs; complete is missing in the regions of older stores, whose version was not known.
let regions = {};
// map URL -> { map: { identity, file }, routing: { url, identity, file } or null, keys }:
// the version of the regions of the map; keys: what else pages running on it fetched.
let held = {};
let retired = []; // keys of versions no longer held, pinned until release()
// Names the last change, in any tab, that regions, held and retired come from ('': an index
// of an older build).
let revision = '';
const pins = new Map(); // key -> count (regions, downloads in progress)
const pending = new Map(); // download tag -> keys pinned
let totalBytes = 0;
let pinnedTotalBytes = 0;
const counters = {
  hits: 0, misses: 0, readBytes: 0, readMs: 0, puts: 0, putBytes: 0, writeMs: 0, evictions: 0,
  evictedBytes: 0, stale: 0, fetches: 0, fetchedBytes: 0, hashMs: 0, failedWrites: 0, corrupt: 0,
};
const aborts = new Map(); // "<portId>:<fetchId>" -> AbortController
let nextPortId = 1;
let queue = Promise.resolve(); // writes and removals, one at a time
let writesPending = 0;
let persistTimer = null;
let persistAt = Infinity;
let ready = null;
let initError = null;
let network = true; // whether the last request got an answer

const now = () => Date.now();
const post = (msg, transfer) => postMessage(msg, transfer || []);
// The answer to a request: on its port when it came from another worker (the label
// worker's, see store.mli "port"), else to the page.
const reply = (m, msg, transfer) => (m.port || self).postMessage(msg, transfer || []);

// Whether bytes hash to their key, by the function its first letter names: a boolean,
// or a promise of one for SHA-256/128.
function matches(key, bytes) {
  const h = key.slice(1);
  switch (key[0]) {
    case 's': return sha128(bytes).then((d) => d === h);
    case 'm': return blake2b128(bytes) === h;
    case 'r': return hash64(bytes) === h;
    default: return false;
  }
}

// Checks of a list of [key, bytes] (concurrent for SHA-256): a promise of booleans, in
// order; the wall time is counted in hashMs.
function verifyAll(items) {
  const t0 = performance.now();
  return Promise.all(items.map(([k, b]) => matches(k, b))).finally(() => {
    counters.hashMs += performance.now() - t0;
  });
}
const verify = (key, bytes) => verifyAll([[key, bytes]]).then((r) => r[0]);

// Checks still running, with the stores that follow them: idle and clear wait for them
// (a store is enqueued only once its bytes are checked).
const checking = new Set();
function tracked(p) {
  const t = p.catch(() => {});
  checking.add(t);
  t.finally(() => checking.delete(t));
  return p;
}
const checked = () => Promise.all([...checking]);

// The keys that a manifest or a region names.
function named() {
  const live = new Set();
  const add = (keys) => { for (const k of keys) live.add(k); };
  for (const d of Object.values(datasets)) add(d.keys);
  for (const h of Object.values(held)) add(h.keys);
  for (const r of Object.values(regions)) add(r.keys);
  return live;
}

const pinned = (key) => (pins.get(key) || 0) > 0;
const pinnedBytes = () => pinnedTotalBytes;
function pin(keys, d) {
  for (const k of keys) {
    const prev = pins.get(k) || 0;
    const n = prev + d;
    if (n > 0) pins.set(k, n);
    else pins.delete(k);
    const e = entries.get(k);
    if (e) {
      if (prev <= 0 && n > 0) pinnedTotalBytes += e.size;
      else if (prev > 0 && n <= 0) pinnedTotalBytes -= e.size;
    }
  }
}

function repin() {
  pins.clear();
  pinnedTotalBytes = 0;
  for (const r of Object.values(regions)) pin(r.keys, 1);
  for (const keys of pending.values()) pin(keys, 1);
  pin(retired, 1);
}

// ---- The serial queue of writes and removals ----

function enqueue(f) {
  writesPending++;
  const p = queue.then(f);
  queue = p.catch((e) => {
    counters.failedWrites++;
    console.warn('store: ' + e);
  }).finally(() => writesPending--);
  return p;
}

let tmpSeq = 0;
// Writes bytes to dir/name atomically: a temporary file, flushed, then moved.
async function writeAtomic(dir, name, bytes) {
  const tmp = `${name}.${now()}.${tmpSeq++}`;
  const fh = await tdir.getFileHandle(tmp, { create: true });
  try {
    const h = await fh.createSyncAccessHandle();
    try {
      h.truncate(0);
      let at = 0;
      while (at < bytes.length) {
        const n = h.write(bytes.subarray(at), { at });
        if (n <= 0) throw new Error('short write');
        at += n;
      }
      h.flush();
    } finally {
      h.close();
    }
    await fh.move(dir, name);
  } catch (e) {
    await tdir.removeEntry(tmp).catch(() => {});
    throw e;
  }
}

function slabMax() {
  return Number.isFinite(cap) && cap > 0
    ? Math.min(4 * 1024 * 1024, Math.max(256 * 1024, Math.floor(cap / 4)))
    : 4 * 1024 * 1024;
}

function closeAllSlabs() {
  for (const slab of slabs.values()) {
    slab.closed = true;
    if (slab.handle) {
      try { slab.handle.close(); } catch {}
      slab.handle = null;
    }
  }
  slabs.clear();
  activeSlab = null;
}

function flushDirtySlabs() {
  for (const slab of slabs.values()) {
    if (slab.dirty && slab.handle && !slab.closed) {
      slab.handle.flush();
      slab.dirty = false;
    }
  }
}

async function ensureActiveSlab(needBytes) {
  const limit = slabMax();
  if (
    activeSlab &&
    !activeSlab.closed &&
    activeSlab.handle &&
    (activeSlab.size === 0 || activeSlab.size + needBytes <= limit)
  ) {
    return activeSlab;
  }
  const name = `s_${now().toString(36)}_${slabSeq++}`;
  const fh = await sdir.getFileHandle(name, { create: true });
  const handle = await fh.createSyncAccessHandle();
  handle.truncate(0);
  const slab = { name, fh, handle, size: 0, liveBytes: 0, dirty: false, closed: false };
  slabs.set(name, slab);
  activeSlab = slab;
  return slab;
}

function writeToSlab(slab, bytes) {
  const offset = slab.size;
  try {
    let at = 0;
    while (at < bytes.length) {
      const n = slab.handle.write(bytes.subarray(at), { at: offset + at });
      if (n <= 0) throw new Error('short write');
      at += n;
    }
  } catch (e) {
    try { slab.handle.truncate(offset); } catch {}
    throw e;
  }
  slab.size = offset + bytes.length;
  slab.liveBytes += bytes.length;
  slab.dirty = true;
  return offset;
}

function readFromSlabSync(slab, offset, size) {
  const out = new Uint8Array(size);
  let at = 0;
  while (at < size) {
    const n = slab.handle.read(out.subarray(at), { at: offset + at });
    if (n <= 0) throw new Error('eof');
    at += n;
  }
  return out;
}

function scheduleCompact() {
  if (compactScheduled) return;
  compactScheduled = true;
  enqueue(async () => {
    compactScheduled = false;
    const toCompact = [];
    for (const slab of slabs.values()) {
      if (
        !slab.closed &&
        slab.handle &&
        slab !== activeSlab &&
        slab.size >= 512 * 1024 &&
        slab.liveBytes > 0 &&
        slab.liveBytes < slab.size * 0.4
      ) {
        toCompact.push(slab);
      }
    }
    if (!toCompact.length) return;
    const retired = [];
    for (const old of toCompact) {
      const moved = [];
      for (const [k, e] of entries) {
        if (e.slab === old.name) moved.push([k, e]);
      }
      if (!moved.length) {
        old.closed = true;
        slabs.delete(old.name);
        retired.push(old);
        continue;
      }
      for (const [, e] of moved) {
        const bytes = readFromSlabSync(old, e.offset, e.size);
        const dst = await ensureActiveSlab(bytes.length);
        const newOff = writeToSlab(dst, bytes);
        e.slab = dst.name;
        e.offset = newOff;
      }
      old.liveBytes = 0;
      old.closed = true;
      slabs.delete(old.name);
      retired.push(old);
    }
    if (retired.length) {
      // Flush new slabs and atomically persist index.json BEFORE deleting retired slabs. A
      // new revision: the other tabs know the files of the regions by their old places.
      await exclusively(async () => {
        await catchUp();
        revision = crypto.randomUUID();
        await writeIndex();
      });
      for (const old of retired) {
        if (old.handle) {
          try { old.handle.close(); } catch {}
          old.handle = null;
        }
        await sdir.removeEntry(old.name).catch(() => {});
      }
    }
  }).catch(() => {});
}

function storeMany(items) {
  const todo = [];
  const ok = new Array(items.length).fill(true);
  const tNow = now();
  let touched = false;
  for (let i = 0; i < items.length; i++) {
    const [key, bytes] = items[i];
    if (entries.has(key)) {
      entries.get(key).atime = tNow;
      touched = true;
    } else {
      todo.push([i, key, bytes]);
    }
  }
  if (!todo.length) {
    if (touched) schedulePersist(15000);
    return Promise.resolve(ok);
  }
  return enqueue(async () => {
    const added = [];
    const t0 = performance.now();
    for (const [i, key, bytes] of todo) {
      if (entries.has(key)) continue;
      try {
        const slab = await ensureActiveSlab(bytes.length);
        const offset = writeToSlab(slab, bytes);
        entries.set(key, { size: bytes.length, atime: now(), slab: slab.name, offset });
        totalBytes += bytes.length;
        if (pinned(key)) pinnedTotalBytes += bytes.length;
        counters.puts++;
        counters.putBytes += bytes.length;
        added.push(key);
      } catch {
        ok[i] = false;
      }
    }
    counters.writeMs += performance.now() - t0;
    if (added.length) {
      post({ ev: 'added', keys: added });
      evict();
      schedulePersist(1000);
    }
    return ok;
  }).catch(() => {
    for (const [i] of todo) ok[i] = false;
    return ok;
  });
}

function store(key, bytes) {
  if (entries.has(key)) {
    entries.get(key).atime = now();
    schedulePersist(15000);
    return Promise.resolve(true);
  }
  return enqueue(async () => {
    if (entries.has(key)) return true;
    const t0 = performance.now();
    const slab = await ensureActiveSlab(bytes.length);
    const offset = writeToSlab(slab, bytes);
    counters.writeMs += performance.now() - t0;
    entries.set(key, { size: bytes.length, atime: now(), slab: slab.name, offset });
    totalBytes += bytes.length;
    if (pinned(key)) pinnedTotalBytes += bytes.length;
    counters.puts++;
    counters.putBytes += bytes.length;
    post({ ev: 'stored', key });
    evict();
    schedulePersist(1000);
    return true;
  }).catch(() => false);
}

function remove(keys) {
  const gone = [];
  const legacyGone = [];
  const deadSlabs = [];
  let needCompact = false;
  for (const k of keys) {
    const e = entries.get(k);
    if (!e) continue;
    entries.delete(k);
    totalBytes -= e.size;
    if (pinned(k)) pinnedTotalBytes -= e.size;
    gone.push(k);
    if (e.slab) {
      const slab = slabs.get(e.slab);
      if (slab && !slab.closed) {
        slab.liveBytes = Math.max(0, slab.liveBytes - e.size);
        if (slab.liveBytes === 0) {
          slab.closed = true;
          slabs.delete(slab.name);
          if (activeSlab === slab) activeSlab = null;
          deadSlabs.push(slab);
        } else if (slab.handle && slab !== activeSlab && slab.size >= 512 * 1024 && slab.liveBytes < slab.size * 0.4) {
          needCompact = true;
        }
      }
    } else {
      legacyGone.push(k);
    }
  }
  if (gone.length) {
    post({ ev: 'removed', keys: gone });
    if (legacyGone.length || deadSlabs.length) {
      enqueue(async () => {
        for (const k of legacyGone) await cdir.removeEntry(k).catch(() => {});
        for (const slab of deadSlabs) {
          if (slab.handle) {
            try { slab.handle.close(); } catch {}
            slab.handle = null;
          }
          await sdir.removeEntry(slab.name).catch(() => {});
        }
      }).catch(() => {});
    }
    if (needCompact) scheduleCompact();
    schedulePersist(1000);
  }
  return gone;
}

// Least recently used first, among the files no region or download holds.
// Evicts with a small headroom (5%, up to 4 MiB) to amortize the sort over writes.
function evict() {
  if (totalBytes - pinnedTotalBytes <= cap) return;
  const target = Math.max(0, cap - Math.min(4 * 1024 * 1024, Math.floor(cap * 0.05)));
  let over = totalBytes - pinnedTotalBytes - target;
  if (over <= 0) return;
  const victims = [...entries].filter(([k]) => !pinned(k)).sort((a, b) => a[1].atime - b[1].atime);
  const keys = [];
  for (const [k, e] of victims) {
    if (over <= 0) break;
    keys.push(k);
    over -= e.size;
    counters.evictions++;
    counters.evictedBytes += e.size;
  }
  remove(keys);
}

// ---- The index ----

function schedulePersist(delay = 1000) {
  const deadline = now() + delay;
  if (persistTimer && persistAt <= deadline) return;
  if (persistTimer) clearTimeout(persistTimer);
  persistAt = deadline;
  persistTimer = setTimeout(() => {
    persistTimer = null;
    persistAt = Infinity;
    enqueue(persist).catch(() => {});
  }, delay);
}

// Runs f while no other tab reads the index to change it. Not nested. Called in the queue
// (or before it starts), never the other way: f must not wait for the queue. A tab that
// keeps the lock (suspended by the system) is not waited for.
async function exclusively(f) {
  if (!navigator.locks) return f();
  const patience = new AbortController();
  const timer = setTimeout(() => patience.abort(), 5000);
  let entered = false;
  try {
    return await navigator.locks.request(LOCK + '-index', { signal: patience.signal }, () => {
      entered = true;
      clearTimeout(timer);
      return f();
    });
  } catch (e) {
    if (entered) throw e;
    return f();
  } finally {
    clearTimeout(timer);
  }
}

const persist = () => exclusively(async () => {
  await catchUp();
  await writeIndex();
});

async function writeIndex() {
  flushDirtySlabs();
  const index = {
    version: 2,
    revision, // here: see revisionStored
    entries: [...entries].map(([k, e]) => [k, e.size, e.atime, e.slab, e.offset]),
    datasets,
    regions,
    held,
    retired,
  };
  await writeAtomic(root, 'index.json', new TextEncoder().encode(JSON.stringify(index)));
}

async function persistNow() {
  if (persistTimer) {
    clearTimeout(persistTimer);
    persistTimer = null;
    persistAt = Infinity;
  }
  await enqueue(persist);
}

async function readIndex() {
  try {
    const f = await (await root.getFileHandle('index.json')).getFile();
    const index = JSON.parse(await f.text());
    if (
      !index ||
      typeof index !== 'object' ||
      (index.version !== 1 && index.version !== 2) ||
      !Array.isArray(index.entries)
    ) {
      return null;
    }
    return index;
  } catch {
    return null;
  }
}

// The revision of the index on disk, without reading it all.
async function revisionStored() {
  try {
    const f = await (await root.getFileHandle('index.json')).getFile();
    const m = /^\{"version":2,"revision":"([^"]*)"/.exec(await f.slice(0, 100).text());
    return m ? m[1] : '';
  } catch {
    return '';
  }
}

// The regions of an index, and the versions held.
function regionsOf(index) {
  const regions = {};
  if (index && index.regions && typeof index.regions === 'object' && !Array.isArray(index.regions)) {
    for (const [n, r] of Object.entries(index.regions)) {
      if (r && typeof r === 'object' && Array.isArray(r.keys)) {
        // Older stores: as the page was given them.
        r.map = r.map ? new URL(r.map, self.location.href).href : '';
        r.routing = r.routing ? new URL(r.routing, self.location.href).href : '';
        regions[n] = r;
      }
    }
  }
  const held = {};
  const version = (v) => v && typeof v.identity === 'string' && typeof v.file === 'string';
  for (const [u, h] of Object.entries((index && index.held) || {}))
    if (h && version(h.map) && (h.routing === null || version(h.routing)) && Array.isArray(h.keys)) held[u] = h;
  return { regions, held, retired: index && Array.isArray(index.retired) ? index.retired : [] };
}

// Another tab changed the regions (an update, a download, a removal) since this one read or
// wrote the index: they are taken as they are there, with the files that this one does not
// know. The version that the regions were of here, which this page may run on, is kept.
async function catchUp() {
  const stored = await revisionStored();
  if (!stored || stored === revision) return;
  const index = await readIndex();
  if (!index || index.version !== 2) return;
  const rows = index.entries.filter((e) => Array.isArray(e) && typeof e[0] === 'string' && e[1] >= 0 && typeof e[3] === 'string' && e[3] && e[4] >= 0);
  // The files of the other tabs are only read.
  for (const name of new Set(rows.map((e) => e[3]))) {
    const slab = slabs.get(name);
    if (slab && slab.handle) continue;
    try {
      const fh = slab ? slab.fh : await sdir.getFileHandle(name);
      const { size } = await fh.getFile();
      if (slab) slab.size = size;
      else slabs.set(name, { name, fh, handle: null, size, liveBytes: 0, dirty: false, closed: false });
    } catch {}
  }
  // From here on, nothing else runs.
  const added = [];
  for (const [key, size, atime, name, offset] of rows) {
    const slab = slabs.get(name);
    if (!slab || slab.closed || offset + size > slab.size) continue;
    const e = entries.get(key);
    if (e) {
      const own = slabs.get(e.slab);
      if (!e.slab || e.size !== size || (own && own.handle) || (e.slab === name && e.offset === offset)) continue;
      if (own) own.liveBytes = Math.max(0, own.liveBytes - size);
      e.slab = name;
      e.offset = offset;
    } else {
      entries.set(key, { size, atime: atime || 0, slab: name, offset });
      totalBytes += size;
      added.push(key);
    }
    slab.liveBytes += size;
  }
  const now = regionsOf(index);
  const same = (a, b) => (a ? a.identity : '') === (b ? b.identity : '');
  const left = [];
  for (const [u, h] of Object.entries(held)) {
    const n = now.held[u];
    if (n && same(n.map, h.map) && same(n.routing, h.routing)) {
      n.keys = [...new Set(n.keys.concat(h.keys))];
      continue;
    }
    for (const v of [h.map, h.routing]) if (v) former.add(v.identity);
    left.push(...h.keys);
    for (const r of Object.values(regions)) if (r.map === u) left.push(...r.keys);
  }
  left.push(...retired);
  ({ regions, held, retired } = now);
  // A file that is not there after all: the update is offered again.
  for (const r of Object.values(regions)) if (r.complete && r.keys.some((k) => !entries.has(k))) r.complete = false;
  retire(left);
  revision = stored;
  repin();
  if (added.length) post({ ev: 'added', keys: added });
}

async function open(clear) {
  closeAllSlabs();
  compactScheduled = false;
  const opfs = await navigator.storage.getDirectory();
  if (clear) await opfs.removeEntry(ROOT, { recursive: true }).catch(() => {});
  root = await opfs.getDirectoryHandle(ROOT, { create: true });
  const [cd, dd, sd, td, index] = await Promise.all([
    root.getDirectoryHandle('c', { create: true }),
    root.getDirectoryHandle('d', { create: true }),
    root.getDirectoryHandle('s', { create: true }),
    root.getDirectoryHandle('t', { create: true }),
    readIndex(),
  ]);
  cdir = cd;
  ddir = dd;
  sdir = sd;
  tdir = td;
  entries.clear();
  totalBytes = 0;

  if (index && index.version === 2) {
    const bySlab = new Map();
    const legacyKnown = new Map();
    for (const row of index.entries) {
      if (
        !Array.isArray(row) ||
        typeof row[0] !== 'string' ||
        typeof row[1] !== 'number' ||
        !Number.isFinite(row[1]) ||
        row[1] < 0
      ) {
        continue;
      }
      const key = row[0];
      const size = row[1];
      const atime = typeof row[2] === 'number' && Number.isFinite(row[2]) ? row[2] : 0;
      const slabName = typeof row[3] === 'string' ? row[3] : '';
      const offset = typeof row[4] === 'number' && Number.isFinite(row[4]) && row[4] >= 0 ? row[4] : 0;
      if (slabName) {
        let list = bySlab.get(slabName);
        if (!list) {
          list = [];
          bySlab.set(slabName, list);
        }
        list.push({ key, size, atime, offset });
      } else {
        legacyKnown.set(key, { size, atime });
      }
    }
    // Open referenced slabs in parallel; orphan slab cleanup is deferred to release().
    await Promise.all(
      [...bySlab.entries()].map(async ([slabName, rows]) => {
        let fh;
        try {
          fh = await sdir.getFileHandle(slabName);
        } catch {
          return;
        }
        let handle = null;
        try {
          handle = await fh.createSyncAccessHandle();
        } catch {
          // Another tab holds the exclusive handle: fall back to read-only getFile().slice().
          handle = null;
        }
        let fileSize;
        try {
          fileSize = handle ? handle.getSize() : (await fh.getFile()).size;
        } catch {
          if (handle) { try { handle.close(); } catch {} }
          return;
        }
        let maxEnd = 0;
        let liveBytes = 0;
        const valid = [];
        for (const r of rows) {
          const end = r.offset + r.size;
          if (end <= fileSize) {
            valid.push(r);
            if (end > maxEnd) maxEnd = end;
            liveBytes += r.size;
          }
        }
        if (!valid.length) {
          if (handle) { try { handle.close(); } catch {} }
          await sdir.removeEntry(slabName).catch(() => {});
          return;
        }
        if (handle && maxEnd < fileSize) {
          try {
            handle.truncate(maxEnd);
            handle.flush();
          } catch {}
        }
        const slab = {
          name: slabName,
          fh,
          handle,
          size: handle ? maxEnd : fileSize,
          liveBytes,
          dirty: false,
          closed: false,
        };
        slabs.set(slabName, slab);
        for (const r of valid) {
          entries.set(r.key, { size: r.size, atime: r.atime, slab: slabName, offset: r.offset });
          totalBytes += r.size;
        }
      }),
    );
    // Pick a partially-filled owned slab as activeSlab to avoid slab proliferation across reloads.
    const limit = slabMax();
    for (const slab of slabs.values()) {
      if (slab.handle && slab.size < limit && (!activeSlab || slab.size < activeSlab.size)) {
        activeSlab = slab;
      }
    }
    // Only scan legacy c/ if index.json referenced legacy entries.
    if (legacyKnown.size > 0) {
      for await (const [name, handle] of cdir.entries()) {
        const e = legacyKnown.get(name);
        if (!e) continue;
        entries.set(name, { size: e.size, atime: e.atime, slab: '', offset: 0 });
        totalBytes += e.size;
      }
    }
  } else {
    // No index or legacy version 1: remove unreferenced slabs and reconcile c/.
    const orphans = [];
    for await (const [name] of sdir.entries()) orphans.push(name);
    for (const name of orphans) await sdir.removeEntry(name).catch(() => {});
    const known = new Map();
    if (index) {
      for (const row of index.entries) {
        if (
          Array.isArray(row) &&
          typeof row[0] === 'string' &&
          typeof row[1] === 'number' &&
          Number.isFinite(row[1]) &&
          row[1] >= 0
        ) {
          const atime = typeof row[2] === 'number' && Number.isFinite(row[2]) ? row[2] : 0;
          known.set(row[0], { size: row[1], atime });
        }
      }
    }
    for await (const [name, handle] of cdir.entries()) {
      let e = known.get(name);
      if (!e) {
        // Written after the last index: keep it (it is whole: see writeAtomic).
        try {
          e = { size: (await handle.getFile()).size, atime: 0 };
        } catch {
          continue;
        }
      }
      entries.set(name, { size: e.size, atime: e.atime, slab: '', offset: 0 });
      totalBytes += e.size;
    }
  }

  datasets = {};
  if (index && index.datasets && typeof index.datasets === 'object' && !Array.isArray(index.datasets)) {
    for (const [u, d] of Object.entries(index.datasets)) {
      if (d && typeof d === 'object' && typeof d.identity === 'string' && Array.isArray(d.keys)) {
        datasets[u] = d;
      }
    }
  }
  ({ regions, held, retired } = regionsOf(index));
  revision = index && typeof index.revision === 'string' ? index.revision : '';
  if (await adopt()) await writeIndex().catch(() => {});
  repin();
}

// Regions of an older store, without a version: they are taken to be of the manifests
// stored, the only ones there are, set apart before the network's replace them. They may
// be newer than the regions; the page checks (complete).
async function adopt() {
  let any = false;
  for (const url of new Set(Object.values(regions).map((r) => r.map))) {
    if (held[url]) continue;
    const keep = async (u) => {
      try {
        const bytes = new Uint8Array(await (await (await ddir.getFileHandle(datasetFile(u))).getFile()).arrayBuffer());
        const identity = await identityOf(bytes);
        await writeAtomic(ddir, heldFile(u, identity), bytes);
        return { identity, file: heldFile(u, identity) };
      } catch {
        return null;
      }
    };
    const map = await keep(url);
    if (!map) continue;
    const r = Object.values(regions).find((o) => o.map === url && o.routing);
    const routing = r ? await keep(r.routing) : null;
    held[url] = { map, routing: routing && { url: r.routing, ...routing }, keys: [] };
    any = true;
  }
  return any;
}

// ---- Other tabs, and the version before ----

const LOCK = 'osm-ng-store';
// Held as long as this worker lives; before it reads the index.
const lock = () =>
  navigator.locks
    ? new Promise((granted) => {
        navigator.locks
          .request(LOCK, { mode: 'shared' }, () => {
            granted();
            return new Promise(() => {});
          })
          .catch(granted);
      })
    : Promise.resolve();

// Whether no other tab has the store open (one of an older build has no lock, but the
// slabs it opened first).
async function alone() {
  if (!navigator.locks) return false;
  const { held: locks } = await navigator.locks.query();
  return locks.filter((l) => l.name === LOCK).length === 1 && [...slabs.values()].every((s) => s.handle);
}

const former = new Set(); // identities held when this page started, no longer
const writing = new Set(); // manifests written, not in the index yet
let releaseTimer = null;
// Removes the retired keys and the manifests no longer held, when no page may need them:
// neither this one (it runs on them if they changed under it) nor another tab.
async function release() {
  releaseTimer = null;
  if (former.size) return;
  if (!(await alone())) {
    releaseTimer = setTimeout(release, 30000);
    return;
  }
  // The index first: a crash must not leave it naming what is removed below.
  try {
    await persistNow();
  } catch {
    if (!releaseTimer) releaseTimer = setTimeout(release, 30000);
    return;
  }
  if (former.size) return; // changed by a tab closed since
  if (retired.length) {
    const live = named();
    const keys = retired;
    retired = [];
    pin(keys, -1);
    remove(keys.filter((k) => !live.has(k) && !pinned(k)));
    schedulePersist();
  }
  await enqueue(async () => {
    const files = new Set(writing);
    for (const h of Object.values(held)) for (const v of [h.map, h.routing]) if (v) files.add(v.file);
    const old = [];
    for await (const [name] of ddir.entries()) if (/^d[0-9a-f]+\.[0-9a-f]+$/.test(name) && !files.has(name)) old.push(name);
    for (const name of old) await ddir.removeEntry(name).catch(() => {});
    // Deferred crash-leftover cleanup (temp files in t/ and orphan slabs in s/).
    const staleTmp = [];
    for await (const [name] of tdir.entries()) staleTmp.push(name);
    for (const name of staleTmp) await tdir.removeEntry(name).catch(() => {});
    const orphanSlabs = [];
    for await (const [name] of sdir.entries()) if (!slabs.has(name)) orphanSlabs.push(name);
    for (const name of orphanSlabs) await sdir.removeEntry(name).catch(() => {});
  }).catch(() => {});
}
const releaseSoon = () => { if (!releaseTimer) releaseTimer = setTimeout(release, 0); };

// ---- Fetching through the worker: hashed before it reaches the page or the disk ----

const abortKey = (m, id) => `${m.portId || 0}:${id}`;

async function fetchRange(m) {
  const controller = new AbortController();
  const ak = abortKey(m, m.id);
  aborts.set(ak, controller);
  try {
    // Not through the browser's cache, as in range_request.ml: it would send the ranges of
    // a file one at a time.
    const resp = await fetch(m.url, { headers: { Range: `bytes=${m.first}-${m.last}` }, cache: 'no-store', signal: controller.signal });
    if (resp.status !== 206 && resp.status !== 200) throw new Error(`${m.url}: HTTP ${resp.status}`);
    const buf = await resp.arrayBuffer();
    if (controller.signal.aborted) throw new DOMException('Aborted', 'AbortError');
    if (!network) post({ ev: 'reachable' });
    network = true;
    counters.fetches++;
    counters.fetchedBytes += buf.byteLength;
    const base = resp.status === 200 ? 0 : m.first;
    const items = m.items.map(([key, offset, length]) => {
      const pos = offset - base;
      if (length < 0 || pos < 0 || pos + length > buf.byteLength) {
        throw new Error(`${m.url}: answer of ${buf.byteLength} bytes misses ${offset}+${length}`);
      }
      return [key, new Uint8Array(buf, pos, length)];
    });
    // Every item checked against its key before any reaches the page or the disk.
    const chunks = [];
    const transfer = [];
    await tracked(verifyAll(items).then((ok) => {
      if (controller.signal.aborted) throw new DOMException('Aborted', 'AbortError');
      let keptBytes = 0;
      if (m.store) {
        items.forEach(([, bytes], i) => { if (ok[i]) keptBytes += bytes.length; });
      }
      // Avoid pinning a large whole-file (200) or sparse buffer in the serial write queue.
      const detach = buf.byteLength > keptBytes * 2;
      items.forEach(([key, bytes], i) => {
        if (!ok[i]) {
          counters.stale++;
          chunks.push([key, null]);
          return;
        }
        const copy = bytes.slice();
        chunks.push([key, copy.buffer]);
        transfer.push(copy.buffer);
        if (m.store) store(key, detach ? bytes.slice() : bytes);
      });
    }));
    reply(m, { id: m.id, status: resp.status, bytes: buf.byteLength, chunks }, transfer);
  } catch (e) {
    // fetch, and the reading of the body, throw a TypeError for lack of network only.
    if (e instanceof TypeError) {
      network = false;
      post({ ev: 'unreachable', url: m.url });
    }
    reply(m, { id: m.id, error: String(e && e.message ? e.message : e), aborted: e && e.name === 'AbortError' });
  } finally {
    aborts.delete(ak);
  }
}

async function get(m) {
  const e = entries.get(m.key);
  if (!e || (m.length >= 0 && e.size !== m.length)) {
    counters.misses++;
    reply(m, { id: m.id, miss: true });
    return;
  }
  const t0 = performance.now();
  try {
    let buf;
    if (e.slab) {
      const slab = slabs.get(e.slab);
      if (!slab || slab.closed) throw new Error('missing');
      if (slab.handle) {
        buf = readFromSlabSync(slab, e.offset, e.size).buffer;
      } else {
        const f = await slab.fh.getFile();
        if (e.offset + e.size > f.size) throw new Error('size');
        buf = await f.slice(e.offset, e.offset + e.size).arrayBuffer();
      }
    } else {
      const f = await (await cdir.getFileHandle(m.key)).getFile();
      if (m.length >= 0 && f.size !== m.length) throw new Error('size');
      buf = await f.arrayBuffer();
    }
    if (m.verify && !(await verify(m.key, new Uint8Array(buf)))) throw new Error('hash');
    e.atime = now();
    counters.hits++;
    counters.readBytes += buf.byteLength;
    counters.readMs += performance.now() - t0;
    schedulePersist(15000);
    reply(m, { id: m.id, buf }, [buf]);
  } catch (err) {
    // Gone (another tab evicted it) or damaged: a miss; the page fetches it again.
    if (String(err && err.message) !== 'size' && String(err && err.message) !== 'hash') {
      if (entries.has(m.key)) {
        const lost = entries.get(m.key);
        totalBytes -= lost.size;
        if (pinned(m.key)) pinnedTotalBytes -= lost.size;
        if (lost.slab) {
          const slab = slabs.get(lost.slab);
          if (slab && !slab.closed) slab.liveBytes = Math.max(0, slab.liveBytes - lost.size);
        }
        entries.delete(m.key);
        post({ ev: 'removed', keys: [m.key] });
        schedulePersist(1000);
      }
    } else {
      counters.corrupt++;
      remove([m.key]);
    }
    counters.misses++;
    reply(m, { id: m.id, miss: true });
  }
}

// ---- Manifests ----

const datasetFile = (url) => 'd' + blake2b128(new TextEncoder().encode(url));
const nextFile = (url) => datasetFile(url) + '.next';
const heldFile = (url, identity) => `${datasetFile(url)}.${identity}`;
const dropNext = (url) => ddir.removeEntry(nextFile(url)).catch(() => {});

// The identity of a manifest: SHA-256/128 of its bytes for a map manifest of version 8
// or later (magic "OSMMAP\0\0", version at byte 8) and a routing cell manifest of version 7
// or later (magic "OSMRCMAN"), BLAKE2b-128 for older manifests.
const MAP_MAGIC = [79, 83, 77, 77, 65, 80, 0, 0];
const RCELLS_MAGIC = [79, 83, 77, 82, 67, 77, 65, 78];
function identityOf(bytes) {
  const v = bytes.length >= 12 ? new DataView(bytes.buffer, bytes.byteOffset, 12).getUint32(8, true) : 0;
  const sha =
    (bytes.length >= 12 && MAP_MAGIC.every((c, i) => bytes[i] === c) && v >= 8) ||
    (bytes.length >= 12 && RCELLS_MAGIC.every((c, i) => bytes[i] === c) && v >= 7);
  return sha ? sha128(bytes) : Promise.resolve(blake2b128(bytes));
}

async function readFileBuf(dir, name) {
  try {
    return await (await (await dir.getFileHandle(name)).getFile()).arrayBuffer();
  } catch {
    return null;
  }
}

// The manifest stored at a URL. With [next], the one kept aside takes its place first, if
// there is one: for who knows that the server answers, as its files may not be here.
async function readStoredManifest(url, next) {
  const old = datasets[url];
  // Probe nextFile and datasetFile in parallel so a missing .next never adds a
  // sequential OPFS round-trip before reading the current stored manifest.
  const [nextBuf, curBuf] = await Promise.all([
    next ? readFileBuf(ddir, nextFile(url)) : null,
    readFileBuf(ddir, datasetFile(url)),
  ]);
  if (nextBuf) {
    try {
      const bytes = new Uint8Array(nextBuf);
      const identity = await identityOf(bytes);
      await enqueue(() => writeAtomic(ddir, datasetFile(url), bytes));
      if (!old || old.identity !== identity)
        datasets[url] = { identity, keys: old ? old.keys : [], previous: old ? old.identity : null };
      await persistNow();
      await dropNext(url);
      return { buf: nextBuf, identity, previous: old ? old.identity : null };
    } catch {
      // Fall through to current stored copy.
    }
  }
  if (!curBuf) return null;
  // That of its bytes: another tab may have replaced the file, then this index.
  const identity = await identityOf(new Uint8Array(curBuf));
  if (old && old.identity !== identity) datasets[url] = { identity, keys: old.keys, previous: old.identity };
  return { buf: curBuf, identity, previous: old ? old.identity : null };
}

async function readHeldVersion(url) {
  const h = held[url];
  const read = async (v) => (await (await ddir.getFileHandle(v.file)).getFile()).arrayBuffer();
  try {
    if (!h) return null;
    const buf = await read(h.map);
    const bufs = [buf];
    let routing = null;
    try {
      if (h.routing) {
        const b = await read(h.routing);
        routing = { url: h.routing.url, identity: h.routing.identity, buf: b };
        bufs.push(b);
      }
    } catch {}
    return { msg: { identity: h.map.identity, buf, routing }, bufs };
  } catch {
    return null;
  }
}

async function manifest(m) {
  const old = datasets[m.url];
  if (m.later) {
    // The page runs on the stored copy, and the network's answer came after: kept
    // aside for the next visit, so that nothing changes under this page.
    const bytes = new Uint8Array(m.bytes);
    const identity = await identityOf(bytes);
    const changed = !old || old.identity !== identity;
    if (changed) await enqueue(() => writeAtomic(ddir, nextFile(m.url), bytes));
    else await dropNext(m.url);
    post({ id: m.id, identity, previous: old ? old.identity : null, changed });
    return;
  }
  if (m.bytes) {
    await dropNext(m.url);
    // Online: this is the current manifest. A new identity replaces the stored copy
    // (atomically), then the index.
    const bytes = new Uint8Array(m.bytes);
    const identity = await identityOf(bytes);
    const changed = !old || old.identity !== identity;
    if (changed) {
      try {
        await enqueue(() => writeAtomic(ddir, datasetFile(m.url), bytes));
        datasets[m.url] = { identity, keys: old ? old.keys : [], previous: old ? old.identity : null };
        if (m.map) datasets[m.url].map = m.map;
        await persistNow();
      } catch (e) {
        if (old) datasets[m.url] = old;
        else delete datasets[m.url];
        post({ id: m.id, error: String(e && e.message ? e.message : e) });
        return;
      }
    } else if (m.map && old.map !== m.map) {
      old.map = m.map;
      schedulePersist();
    }
    post({ id: m.id, identity, previous: old ? old.identity : null, changed });
    return;
  }
  // m.map: only the manifest known to go with this version of the map.
  const goes = (d) => !m.map || (!!d && d.map === m.map);
  const res = goes(old) ? await readStoredManifest(m.url, !!m.next) : null;
  // Once more: the bytes may have been another version's.
  if (res && goes(datasets[m.url])) post({ id: m.id, ...res }, [res.buf]);
  else post({ id: m.id, miss: true });
}

// The version of the regions of a map: its manifests.
async function heldVersion(m) {
  const res = await readHeldVersion(m.url);
  if (res) post({ id: m.id, ...res.msg }, res.bufs);
  else post({ id: m.id, miss: true });
}

// Keys fetched by a page for the version held, or for one no dataset is of yet.
function addHeld(url, keys) {
  const have = new Set(held[url].keys);
  held[url].keys = held[url].keys.concat(keys.filter((k) => !have.has(k) && (have.add(k), true)));
  schedulePersist();
}

// The keys of a dataset's current manifest. When its identity changed, the keys of the
// previous version that nothing else names (another dataset, a region) are removed:
// the old map is dropped once the new one is in use. With the same identity, the keys
// are added to those recorded: a map manifest with pages (format 5) names the keys of
// its chunks as its pages load, over several visits.
function dataset(m) {
  const existing = datasets[m.url];
  if (existing && existing.identity !== m.identity) {
    // A page running on the version held, or on the one it replaced.
    const is = (v) => v && v.identity === m.identity;
    const u = Object.keys(held).find((k) => (k === m.url && is(held[k].map)) || (held[k].routing && held[k].routing.url === m.url && is(held[k].routing)));
    if (u) addHeld(u, m.keys);
    else if (former.has(m.identity)) retire(m.keys);
    if (u || former.has(m.identity)) return post({ id: m.id, dropped: 0 });
  }
  const d = existing || (datasets[m.url] = { identity: m.identity, keys: [] });
  const before = d.keys;
  const replace = !existing || d.identity !== m.identity || (d.previous && d.previous !== m.identity);
  let changed = !existing || d.identity !== m.identity || !!d.previous;
  if (replace) {
    d.keys = m.keys;
    changed = true;
  } else {
    const have = new Set(before);
    const added = m.keys.filter((k) => !have.has(k) && (have.add(k), true));
    if (added.length) {
      d.keys = before.concat(added);
      changed = true;
    }
  }
  const prevId = d.previous || (existing ? existing.identity : null);
  if (d.identity !== m.identity) delete d.map;
  d.identity = m.identity;
  let dropped = 0;
  if (before.length && prevId && prevId !== m.identity) {
    const live = named();
    dropped = remove(before.filter((k) => !live.has(k) && !pinned(k))).length;
  }
  delete d.previous;
  if (changed) schedulePersist();
  post({ id: m.id, dropped });
}

// ---- Regions ----

// Keys that no manifest nor region names any more, but a page still open may use.
function retire(keys) {
  const live = named();
  for (const k of retired) live.add(k);
  const more = keys.filter((k) => !live.has(k) && live.add(k));
  retired = retired.concat(more);
  pin(more, 1);
}

// Records regions of a map with the version of the map and of its routing that they are
// of. All the regions of a map are of one version: to change it, all must be given.
async function regionCommit(m) {
  const version = async (v) => {
    const bytes = new Uint8Array(v.bytes);
    const identity = await identityOf(bytes);
    return { url: v.url, identity, file: heldFile(v.url, identity), bytes };
  };
  const map = await version(m.map);
  const routing = m.routing ? await version(m.routing) : null;
  const files = [map, routing].filter((v) => v).map((v) => v.file);
  for (const f of files) writing.add(f);
  // Its error, or { moved, h }: whether the version changed, from h.
  const change = async () => {
    await catchUp();
    // From here to the write of the index, nothing else runs.
    const before = { regions, held, retired, revision };
    const given = m.regions.filter((r) => !r.update || regions[r.name]);
    if (!given.length) return { error: 'the regions were removed' };
    const missing = given.flatMap((r) => r.keys).filter((k) => !entries.has(k));
    if (missing.length) return { error: `${missing.length} chunks missing`, missing: missing.slice(0, 20) };
    const h = held[map.url];
    const moved =
      !!h &&
      (h.map.identity !== map.identity ||
        (!!h.routing && !!routing && (h.routing.url !== routing.url || h.routing.identity !== routing.identity)));
    const names = new Set(given.map((r) => r.name));
    if (moved && Object.values(regions).some((r) => r.map === map.url && !names.has(r.name)))
      return { error: 'the other regions are of another version of the map' };
    const old = given.map((r) => regions[r.name]).filter((r) => r);
    regions = { ...regions };
    for (const r of given)
      regions[r.name] = { name: r.name, box: r.box, map: map.url, routing: routing ? routing.url : '', keys: r.keys, bytes: r.bytes, created: now(), complete: true };
    held = {
      ...held,
      [map.url]: {
        map: { identity: map.identity, file: map.file },
        routing: routing ? { url: routing.url, identity: routing.identity, file: routing.file } : h && !moved ? h.routing : null,
        keys: h && !moved ? h.keys : [],
      },
    };
    if (moved) retire(old.flatMap((r) => r.keys).concat(h.keys));
    dropHeld();
    const tagged = pending.get(m.tag);
    pending.delete(m.tag);
    repin();
    revision = crypto.randomUUID();
    try {
      await writeIndex(); // the commit: the regions are of this version once index.json says so
    } catch (e) {
      ({ regions, held, retired, revision } = before);
      if (tagged) pending.set(m.tag, tagged);
      repin();
      throw e;
    }
    return { moved, h };
  };
  try {
    for (const v of [map, routing]) if (v) await enqueue(() => writeAtomic(ddir, v.file, v.bytes));
    const { error, missing, moved, h } = await enqueue(() => exclusively(change));
    if (error) {
      post({ id: m.id, error, missing });
      return;
    }
    if (moved) {
      // m.current: the page that asks runs on the new version, not on the one before.
      if (!m.current) for (const v of [h.map, h.routing]) if (v) former.add(v.identity);
      releaseSoon();
    }
    post({ id: m.id, ok: true });
  } catch (e) {
    post({ id: m.id, error: String(e && e.message ? e.message : e) });
  } finally {
    for (const f of files) writing.delete(f);
  }
}

// The versions held for maps without a region left.
function dropHeld() {
  const maps = new Set(Object.values(regions).map((r) => r.map));
  for (const [u, h] of Object.entries(held)) {
    if (maps.has(u)) continue;
    held = Object.fromEntries(Object.entries(held).filter(([k]) => k !== u));
    retire(h.keys);
  }
}

async function regionDelete(m) {
  let found = false;
  const change = async () => {
    await catchUp();
    const r = regions[m.name];
    if (!r) return;
    found = true;
    const h = held[r.map];
    const is = (u, v) => !v || (!!datasets[u] && datasets[u].identity === v.identity);
    delete regions[m.name];
    // Of the newest version, its files are the cache's again; else nothing names them.
    if (h && !(is(r.map, h.map) && is(r.routing, h.routing))) retire(r.keys);
    dropHeld();
    repin();
    evict();
    const before = revision;
    revision = crypto.randomUUID();
    try {
      await writeIndex();
    } catch {
      revision = before;
      schedulePersist();
    }
  };
  await enqueue(() => exclusively(change));
  if (found && !m.running) releaseSoon();
  post({ id: m.id, ok: found });
}

async function stats(m) {
  let estimate = null;
  try {
    estimate = await navigator.storage.estimate();
  } catch {}
  post({
    id: m.id,
    entries: entries.size,
    bytes: totalBytes,
    pinnedBytes: pinnedBytes(),
    cap: cap === Infinity ? -1 : cap,
    writesPending,
    ...counters,
    usage: estimate ? estimate.usage : -1,
    quota: estimate ? estimate.quota : -1,
    regions: Object.values(regions).map((r) => ({ name: r.name, box: r.box, map: r.map, routing: r.routing, keys: r.keys.length, bytes: r.bytes, created: r.created,
      complete: !!r.complete, version: held[r.map] ? held[r.map].map.identity : '',
      routingVersion: held[r.map] && held[r.map].routing ? held[r.map].routing.identity : '' })),
    retired: retired.length,
    kept: retired.length > 0 || former.size > 0, // files of a version before, for an open page
    datasets: Object.entries(datasets).map(([url, d]) => ({ url, identity: d.identity, keys: d.keys.length })),
    // The keys themselves, when asked (tests).
    keys: m.keys ? [...entries.keys()] : undefined,
    sizes: m.keys ? [...entries.values()].map((e) => e.size) : undefined,
  });
}

// ---- Messages ----

onmessage = (ev) => {
  const m = ev.data;
  if (m.op === 'init') {
    cap = m.cap >= 0 ? m.cap : Infinity;
    initError = null;
    // Writes need sync access handles (workers only, hence tested here, not on the page).
    if (typeof FileSystemSyncAccessHandle === 'undefined' || !navigator.storage || !navigator.storage.getDirectory) {
      initError = 'no OPFS sync access handles in workers';
      ready = Promise.resolve();
      post({ id: m.id, error: initError });
      return;
    }
    // SHA-256 of the maps of manifest version 8 (secure contexts only, as OPFS).
    if (!self.crypto || !crypto.subtle || typeof crypto.subtle.digest !== 'function') {
      initError = 'no crypto.subtle in workers (not a secure context?)';
      ready = Promise.resolve();
      post({ id: m.id, error: initError });
      return;
    }
    // Exclusively: else another tab could commit files after the index was read here, and
    // close: they would be removed as nobody's.
    ready = lock().then(() => exclusively(() => open(!!m.clear))).then(
      async () => {
        evict();
        releaseSoon();
        const xfer = [];
        let preHeld = null;
        if (!m.clear && m.heldUrl) {
          const h = await readHeldVersion(m.heldUrl);
          if (h) {
            preHeld = { url: m.heldUrl, ...h.msg };
            xfer.push(...h.bufs);
          } else {
            preHeld = { url: m.heldUrl, miss: true };
          }
        }
        const preManifests = [];
        if (!m.clear && Array.isArray(m.manifests)) {
          const urls = m.manifests.filter((u) => !(preHeld && !preHeld.miss && u === m.heldUrl));
          const results = await Promise.all(
            urls.map((url) => readStoredManifest(url, !!m.next && m.next.includes(url)).then((res) => (res ? { url, ...res } : null))),
          );
          for (const item of results) {
            if (item) {
              preManifests.push(item);
              xfer.push(item.buf);
            }
          }
        }
        post({
          id: m.id,
          keys: [...entries.keys()],
          bytes: totalBytes,
          datasets: Object.fromEntries(Object.entries(datasets).map(([u, d]) => [u, d.identity])),
          preHeld,
          preManifests,
        }, xfer);
      },
      (e) => {
        initError = String(e && e.message ? e.message : e);
        post({ id: m.id, error: initError });
      },
    );
    return;
  }
  // A port of another worker (the label worker's, the patch worker's): its requests are
  // handled as the page's, answered on the port.
  if (m.op === 'port') {
    const port = m.port;
    const portId = nextPortId++;
    port.onmessage = (e) => {
      const r = e.data;
      if (r.op !== 'get' && r.op !== 'put' && r.op !== 'putMany' && r.op !== 'fetch' && r.op !== 'abort') return;
      r.port = port;
      r.portId = portId;
      onmessage({ data: r });
    };
    return;
  }
  if (!ready) {
    if (m.op !== 'abort') reply(m, { id: m.id, error: 'store not initialized' });
    return;
  }
  if (m.op === 'clear') {
    const prev = ready;
    ready = prev.then(async () => {
      if (initError) {
        post({ id: m.id, error: initError });
        return;
      }
      try {
        for (const c of aborts.values()) c.abort();
        await checked();
        await queue;
        const keys = [...entries.keys()];
        await exclusively(() => open(true));
        regions = {};
        datasets = {};
        held = {};
        retired = [];
        pending.clear();
        repin();
        post({ ev: 'removed', keys });
        await persistNow().catch(() => {});
        post({ id: m.id });
      } catch (e) {
        post({ id: m.id, error: String(e && e.message ? e.message : e) });
      }
    });
    return;
  }
  ready.then(() => {
    if (initError) {
      if (m.op !== 'abort') reply(m, { id: m.id, error: initError });
      return;
    }
    return Promise.resolve().then(() => {
      switch (m.op) {
        case 'get': return get(m);
        case 'fetch': return fetchRange(m);
        case 'abort': {
          const c = aborts.get(abortKey(m, m.fetch));
          if (c) c.abort();
          return;
        }
        case 'put': {
          const bytes = new Uint8Array(m.buf);
          return tracked(verify(m.key, bytes).then((ok) => {
            if (!ok) {
              counters.stale++;
              return reply(m, { id: m.id, ok: false });
            }
            return store(m.key, bytes).then((saved) => reply(m, { id: m.id, ok: saved }));
          }));
        }
        case 'putMany': {
          const items = m.items.map(([key, buf]) => [key, new Uint8Array(buf)]);
          return tracked(verifyAll(items).then((flags) => {
            const valid = [];
            const validIdx = [];
            const res = new Array(items.length).fill(false);
            for (let i = 0; i < items.length; i++) {
              if (flags[i]) {
                valid.push(items[i]);
                validIdx.push(i);
              } else {
                counters.stale++;
              }
            }
            if (!valid.length) return reply(m, { id: m.id, ok: res });
            return storeMany(valid).then((saved) => {
              for (let j = 0; j < validIdx.length; j++) res[validIdx[j]] = saved[j];
              return reply(m, { id: m.id, ok: res });
            });
          }));
        }
        case 'remove': remove(m.keys); return post({ id: m.id });
        case 'clearCache': {
          const unpinned = [];
          for (const k of entries.keys()) if (!pinned(k)) unpinned.push(k);
          if (unpinned.length) remove(unpinned);
          return post({ id: m.id, removed: unpinned.length });
        }
        case 'manifest': return manifest(m);
        case 'held': return heldVersion(m);
        case 'heldKeys': if (held[m.url]) addHeld(m.url, m.keys); return post({ id: m.id });
        case 'dataset': return dataset(m);
        case 'pin': {
          pending.set(m.tag, (pending.get(m.tag) || []).concat(m.keys));
          pin(m.keys, 1);
          return post({ id: m.id });
        }
        case 'unpin': {
          pin(pending.get(m.tag) || [], -1);
          pending.delete(m.tag);
          evict();
          return post({ id: m.id });
        }
        case 'region': return regionCommit(m);
        case 'regionDelete': return regionDelete(m);
        case 'cap': cap = m.cap >= 0 ? m.cap : Infinity; evict(); return post({ id: m.id });
        case 'sync': return enqueue(() => exclusively(catchUp)).then(() => post({ id: m.id }));
        case 'stats': return stats(m);
        case 'idle': return (async () => {
          await checked();
          await queue;
          await persistNow().catch(() => {});
          await queue;
          post({ id: m.id });
        })();
        default:
          reply(m, { id: m.id, error: 'unknown op ' + m.op });
      }
    }).catch((e) => {
      if (m.op !== 'abort') reply(m, { id: m.id, error: String(e && e.message ? e.message : e) });
    });
  });
};
