// Nothing drawn for ever without a network, and the labels after a quick change:
//
//   node web/test/idle.mjs BASE_URL        (run by web/test/smoke.sh)
//
// On Monaco's chunked map: the text size changed and changed back before a frame leaves the
// labels there; without a network and the store, a view with something missing asks for (almost)
// no frame, however long its labels are waited for. With DEM=URL (a paged pack, from the page),
// the same over its relief, from above then tilted: its directory is asked for again after
// longer and longer. Exit 1 on a failure, 2 when no browser starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
let failed = 0;
const check = (ok, what) => {
  if (!ok) failed++;
  console.log(`${ok ? '    ' : 'FAIL'} ${what}`);
};

async function open(cdp, query) {
  const p = await openPage(cdp, `${base}?routing=0&store=0&sw=0&${query}`, { width: 800, height: 600 });
  if (p.state !== 'ready') throw new Error(`page: ${p.state}`);
  p.ev = (e) => evaluate(cdp, p.sessionId, e);
  await p.ev('__map.settled(60000)');
  return p;
}

// Draw calls apart by more than 8 ms: about the frames drawn.
const COUNT = `(() => { window.__n = 0; let last = 0; const q = WebGL2RenderingContext.prototype;
  for (const k of ['drawArrays', 'drawElements', 'drawArraysInstanced', 'drawElementsInstanced']) { const o = q[k];
    q[k] = function (...a) { const t = performance.now(); if (t - last > 8) window.__n++; last = t; return o.apply(this, a); }; } })()`;
async function frames(p, ms) {
  await p.ev('window.__n = 0');
  await sleep(ms);
  return p.ev('__n');
}
const offline = async (cdp, p) => {
  await cdp.send('Network.enable', {}, p.sessionId);
  await cdp.send('Network.emulateNetworkConditions', { offline: true, latency: 0, downloadThroughput: -1, uploadThroughput: -1 }, p.sessionId);
};

async function tests(cdp) {
  const p = await open(cdp, 'map=data/monaco.map&dem=0&view=7.4200,43.7380,16');
  const labels = () => p.ev('__map.labels().length');
  const before = await labels();
  await p.ev(`(() => { const b = [...document.querySelectorAll('#text-sizes button')]; b[2].click(); b[1].click(); })()`);
  await p.ev('__map.settled(20000)').catch(() => {});
  await sleep(300);
  const after = await labels();
  check(before > 0 && after === before, `the text size changed and back: ${before} labels, then ${after}`);
  await p.ev(COUNT);
  await offline(cdp, p);
  await p.ev('__map.setView(7.4280, 43.7450, 12.2)');
  await sleep(3000);
  const missing = await p.ev('__map.labelStats().complete');
  const n = await frames(p, 4000);
  check(n <= 3, `offline, labels ${missing ? 'complete' : 'waited for'}: ${n} frames in 4 s`);

  if (process.env.DEM) {
    const d = await open(cdp, `${process.env.MAP || 'map=data/monaco.map'}&dem=${process.env.DEM}&view=${process.env.VIEW || '7.42,43.738,13'}`);
    await d.ev(COUNT);
    await offline(cdp, d);
    await d.ev(`__map.setView(${process.env.AWAY || '6.29,45.01,13'})`);
    await sleep(3000);
    const flat = await frames(d, 4000);
    check(flat <= 15, `offline, over a relief not there: ${flat} frames in 4 s`);
    await d.ev('__map.setPitch(50)');
    await sleep(3000);
    const tilted = await frames(d, 4000);
    check(tilted <= 60, `the same, tilted: ${tilted} frames in 4 s`);
  }
}

const browser = await startFast({}, []);
if (!browser) {
  console.log('SKIP idle: no headless browser');
  process.exit(2);
}
const cdp = new Cdp(browser.ws);
await cdp.open();
const watchdog = setTimeout(async () => {
  console.log('FAIL idle: no result after 3 minutes');
  await stop(browser);
  process.exit(1);
}, 180000);
try {
  await tests(cdp);
} catch (e) {
  failed++;
  console.log(`FAIL ${e.message}`);
}
console.log(`${failed ? 'FAIL' : 'ok  '} idle`);
clearTimeout(watchdog);
await stop(browser);
process.exit(failed ? 1 : 0);
