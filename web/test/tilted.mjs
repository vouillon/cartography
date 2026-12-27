// The tilted view, on Monaco's chunked map, with the heights of another country (so that all
// is at sea level):
//
//   node web/test/tilted.mjs BASE_URL        (run by web/test/smoke.sh)
//
// The tunnels are there though no height is known (they were neither on the ground nor
// under it); a new location, nothing else moving, does not draw the ground again; the
// tunnels are, once the view is still after quick moves, those of a page opened there, and
// nothing more is drawn. Exit 1 on a failure, 2 when no browser starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
let failed = 0;
const check = (ok, what) => {
  if (!ok) failed++;
  console.log(`${ok ? '    ' : 'FAIL'} ${what}`);
};

async function open(cdp, view) {
  const p = await openPage(cdp, `${base}?map=data/monaco.map&dem=data/liechtenstein.dempack&routing=0&store=0&sw=0&view=${view}`, { width: 800, height: 600 });
  if (p.state !== 'ready') throw new Error(`page: ${p.state}`);
  p.ev = (e) => evaluate(cdp, p.sessionId, e);
  await p.ev('__map.settled(60000)');
  await p.ev('__map.setPitch(50)');
  await sleep(600);
  await p.ev('__map.settled(60000)');
  await sleep(300);
  return p;
}

async function tests(cdp) {
  const origin = new URL(base).origin;
  await cdp.send('Browser.grantPermissions', { origin, permissions: ['geolocation'] });
  const at = (accuracy) => ({ latitude: 43.7365, longitude: 7.4245, accuracy });
  const p = await open(cdp, '7.4180,43.7345,15');
  const tunnels = await p.ev('__map.tunnels()');
  const depths = [...tunnels.matchAll(/z=(-?\d+)\.\./g)].map((m) => +m[1]);
  check(depths.length > 0 && depths.every((z) => z === -4), `long tunnels just below the sea level: ${depths.length} (${depths.slice(0, 4)})`);

  // A new location: what is drawn elsewhere than on the canvas.
  await cdp.send('Emulation.setGeolocationOverride', at(20), p.sessionId);
  await p.ev('__map.recenter()');
  await sleep(1500);
  await p.ev('__map.settled(60000)');
  await sleep(500);
  await p.ev(`(() => { window.__draws = 0; window.__off = 0; window.__fbo = null;
    const q = WebGL2RenderingContext.prototype, hook = (k, f) => { const o = q[k]; q[k] = function (...a) { f(...a); return o.apply(this, a); }; };
    hook('bindFramebuffer', (t, f) => { window.__fbo = f; });
    for (const k of ['drawArrays', 'drawElements', 'drawArraysInstanced', 'drawElementsInstanced']) hook(k, () => { window.__draws++; if (window.__fbo) window.__off++; }); })()`);
  await cdp.send('Emulation.setGeolocationOverride', at(35), p.sessionId);
  await sleep(1200);
  const [draws, off] = await p.ev('[__draws, __off]');
  check(draws > 0 && off === 0, `a new location: ${draws} draw calls, ${off} of them in the pictures of the ground`);

  // Quick moves that stop.
  const words = (s) => [...s.matchAll(/len=\S+/g)].map((m) => m[0]).sort().join(' ');
  await p.ev(`(async () => { const wait = (n) => new Promise((r) => setTimeout(r, n));
    __map.setView(7.4300, 43.7420, 16); await wait(400); __map.setView(7.4120, 43.7290, 16); await wait(30); __map.setView(7.4180, 43.7345, 15); })()`);
  await sleep(1200);
  const moved = words(await p.ev('__map.tunnels()'));
  check(moved === words(tunnels), 'the tunnels after quick moves are those of a page opened there');
  // Not those of a height pack that cannot be read: none is needed here.
  // The same, zooming out past the last tunnels: no frame is asked for any more.
  await p.ev(`(async () => { const wait = (n) => new Promise((r) => setTimeout(r, n));
    __map.setView(7.4300, 43.7420, 16); await wait(400); __map.setView(7.4120, 43.7290, 14); await wait(30); __map.setView(7.4180, 43.7345, 13); await wait(30);
    __map.setView(7.4180, 43.7345, 10); })()`);
  await sleep(1500);
  await p.ev('window.__draws = 0');
  await sleep(700);
  const idle = await p.ev('__draws');
  check(idle === 0, `nothing drawn once still, zoomed out: ${idle} draw calls`);

  const errors = (await p.ev('__map.errors()')).filter((e) => !e.startsWith('relief:'));
  check(errors.length === 0, `no WebGL error ${errors.length ? JSON.stringify(errors).slice(0, 300) : ''}`);
}

const browser = await startFast({}, []);
if (!browser) {
  console.log('SKIP tilted: no headless browser');
  process.exit(2);
}
const cdp = new Cdp(browser.ws);
await cdp.open();
const watchdog = setTimeout(async () => {
  console.log('FAIL tilted: no result after 3 minutes');
  await stop(browser);
  process.exit(1);
}, 180000);
try {
  await tests(cdp);
} catch (e) {
  failed++;
  console.log(`FAIL ${e.message}`);
}
console.log(`${failed ? 'FAIL' : 'ok  '} tilted`);
clearTimeout(watchdog);
await stop(browser);
process.exit(failed ? 1 : 0);
