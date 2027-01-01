// What the page does without something it counts on, on Monaco's chunked map:
//
//   node web/test/fallbacks.mjs BASE_URL        (run by web/test/smoke.sh)
//
// A shader program that the driver refuses once the map is shown: the error on the page and
// a notice, once, and nothing drawn any more; the same with the context lost: no error.
// The labels drawn by the page while the worker places them (labelworkerdraw=0), with the
// pixels of the worker's. pitch=50 without what the 3D view needs: the flat map, seen from
// above. Exit 1 on a failure, 2 when no browser starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
let failed = 0;
const check = (ok, what) => {
  if (!ok) failed++;
  console.log(`${ok ? '    ' : 'FAIL'} ${what}`);
};

async function open(cdp, query, prepare = null) {
  const p = await openPage(cdp, `${base}?map=data/monaco.map&routing=0&store=0&sw=0&view=7.4225,43.7342,15&${query}`, { width: 800, height: 600, prepare });
  if (p.state !== 'ready') throw new Error(`page ${query}: ${p.state}`);
  p.ev = (e) => evaluate(cdp, p.sessionId, e);
  await p.ev('__map.settled(60000)');
  await sleep(1000);
  return p;
}

// Programs not compiled yet are refused from now on: views then need some.
const REFUSE = `(() => { const q = WebGL2RenderingContext.prototype, get = q.getProgramParameter;
  q.getProgramParameter = function (p, k) { return k === this.LINK_STATUS ? false : get.call(this, p, k); };
  window.__draws = 0;
  for (const k of ['drawArrays', 'drawElements', 'drawArraysInstanced', 'drawElementsInstanced']) { const o = q[k]; q[k] = function (...a) { window.__draws++; return o.apply(this, a); }; } })()`;

async function tests(cdp) {
  let p = await open(cdp, '');
  await p.ev(REFUSE);
  for (const v of ['7.4225,43.7342,17.5', '7.4180,43.7345,12', '7.4250,43.7400,10', '7.4225,43.7342,19']) {
    await p.ev(`__map.setView(${v})`);
    await p.ev('__map.settled(3000)');
    await sleep(300);
    if (await p.ev('!!__map.failed')) break;
  }
  const failedWith = await p.ev('__map.failed || null');
  await p.ev('window.__draws = 0');
  const before = p.errors.length;
  await p.ev('__map.setView(7.4225, 43.7342, 16)');
  await sleep(1000);
  const s = await p.ev(`({ draws: __draws, hud: document.getElementById('hud').className, text: document.getElementById('hud').textContent, notice: document.querySelectorAll('#notice.alone .notice-reload').length, errors: __map.errors() })`);
  check(/^(program|shader) /.test(failedWith || ''), `a program refused: ${failedWith}`);
  check(s.hud === 'visible' && s.text.includes(failedWith) && s.notice === 1, `shown on the page, with a notice: ${JSON.stringify(s.text)}`);
  check(s.draws === 0 && p.errors.length === before && s.errors.length === 1, `then nothing drawn (${s.draws} draw calls) nor reported again (${s.errors.length} error, ${p.errors.length} in the console)`);
  await p.detach();

  p = await open(cdp, '');
  await p.ev(REFUSE);
  await p.ev("__map.gl.getExtension('WEBGL_lose_context').loseContext(); __map.setView(7.4225, 43.7342, 17.5); __map.setView(7.4250, 43.7400, 10)");
  await sleep(1000);
  const lost = await p.ev('({ failed: __map.failed || null, errors: __map.errors() })');
  check(lost.failed === null && lost.errors.every((e) => /context.lost/i.test(e)), `the context lost: no failure of a program (${lost.errors})`);
  await p.detach();

  const pixels = async (query) => {
    const q = await open(cdp, query);
    const c = await q.ev('__map.readCanvas()');
    const errors = await q.ev('__map.errors()');
    if (errors.length) check(false, `${query}: ${JSON.stringify(errors).slice(0, 300)}`);
    await q.detach();
    return Buffer.from(c.rgba, 'base64');
  };
  const differ = (a, b) => { let n = 0; for (let i = 0; i < a.length; i += 4) if (Math.abs(a[i] - b[i]) + Math.abs(a[i + 1] - b[i + 1]) + Math.abs(a[i + 2] - b[i + 2]) > 24) n++; return n; };
  const worker = await pixels(''), page = await pixels('labelworkerdraw=0'), none = await pixels('labels=0');
  const text = differ(worker, none), other = differ(worker, page);
  check(text > 1000 && other < text / 20, `labels drawn by the page: ${other} pixels differ from the worker's, ${text} without labels`);

  const dem = 'dem=data/liechtenstein.dempack';
  const no3d = `{ const q = WebGL2RenderingContext.prototype, get = q.getExtension; q.getExtension = function (n) { return n === 'EXT_color_buffer_float' ? null : get.call(this, n); }; }`;
  const at = async (query, prepare) => {
    const q = await open(cdp, query, prepare);
    const r = await q.ev('({ pitch: __map.pitch(), corners: [...__map.unproject(0, 0), ...__map.unproject(800, 600)] })');
    await q.detach();
    return r;
  };
  const flat = await at(''), tilted = await at(`${dem}&pitch=50`), without = await at(`${dem}&pitch=50`, no3d);
  const near = (a, b) => a.every((x, i) => Math.abs(x - b[i]) < 1e-9);
  check(tilted.pitch === 50, `pitch=50: ${tilted.pitch}`);
  check(without.pitch === 0 && near(without.corners, flat.corners), `pitch=50 without a 3D view: ${without.pitch}, ${near(without.corners, flat.corners) ? 'the view of the flat map' : 'another view than the flat map'}`);
}

const browser = await startFast({}, []);
if (!browser) {
  console.log('SKIP fallbacks: no headless browser');
  process.exit(2);
}
const cdp = new Cdp(browser.ws);
await cdp.open();
const watchdog = setTimeout(async () => {
  console.log('FAIL fallbacks: no result after 3 minutes');
  await stop(browser);
  process.exit(1);
}, 180000);
try {
  await tests(cdp);
} catch (e) {
  failed++;
  console.log(`FAIL ${e.message}`);
}
console.log(`${failed ? 'FAIL' : 'ok  '} fallbacks`);
clearTimeout(watchdog);
await stop(browser);
process.exit(failed ? 1 : 0);
