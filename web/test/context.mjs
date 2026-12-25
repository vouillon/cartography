// A WebGL context lost, on Monaco's chunked map (with a route when monaco.routing is there):
//
//   node web/test/context.mjs BASE_URL        (run by web/test/smoke.sh)
//   QUERY=frameclock=worker node ...          (the canvas handed over, as on a phone)
//
// With WEBGL_lose_context: a context lost then restored opens the page again by itself, at
// the exact view though the address has another (view=), with the route, its profile and
// the location followed, and draws; lost and restored again within a minute, it does not,
// but shows a notice, whose button does; a context never restored: the notice after 3 s,
// whose button works too. Exit 1 on a failure, 2 when no browser starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
const problems = [];
const fail = (m) => {
  problems.push(m);
  console.log(`FAIL ${m}`);
};
const note = (m) => console.log(`     ${m}`);

const LOSE = `(() => { const gl = __map.gl;
  window.__before = true; window.__lose = gl.getExtension('WEBGL_lose_context'); __lose.loseContext(); })()`;
const RESTORE = '__lose.restoreContext()';
const NOTICE = "document.querySelector('#notice.alone .notice-reload')";
const REOPENED = '!window.__before && !!window.__map?.ready';

async function becomes(ev, expression, timeout) {
  const t0 = Date.now();
  while (Date.now() - t0 < timeout) {
    // The page may be between two documents.
    if (await ev(expression).catch(() => false)) return true;
    await sleep(50);
  }
  return false;
}

async function tests(cdp) {
  const origin = new URL(base).origin;
  await cdp.send('Browser.grantPermissions', { origin, permissions: ['geolocation'] });
  const routed = (await fetch(`${base}data/monaco.routing`, { method: 'HEAD' })).ok;
  const query = 'map=data/monaco.map&view=7.4225,43.7342,15' + (routed ? '&routing=data/monaco.routing' : '&routing=0');
  const p = await openPage(cdp, `${base}?${query}${process.env.QUERY ? `&${process.env.QUERY}` : ''}`, { width: 800, height: 600 });
  if (p.state !== 'ready') throw new Error(`page: ${p.state}`);
  const ev = (e) => evaluate(cdp, p.sessionId, e);
  const here = { latitude: 43.7365, longitude: 7.4245, accuracy: 20 };
  await cdp.send('Emulation.setGeolocationOverride', here, p.sessionId);
  await ev('__map.settled(60000)');
  if (routed) {
    await ev(`(() => { const at = (lon, lat) => __map.screenToFrame(...__map.project(lon, lat));
      __map.setProfile('foot'); __map.setRoute(...at(7.4206, 43.7312), ...at(7.4235, 43.7355)); })()`);
  }
  await ev('__map.recenter()');
  const followed = "document.querySelector('.map-btn.active') !== null";
  if (!(await becomes(ev, followed, 10000))) fail('the location is not followed at first');
  await becomes(ev, '!__map.moving()', 5000);
  // Another zoom and bearing than the address's, still following.
  await ev(`__map.setView(${here.longitude}, ${here.latitude}, 16.37); __map.setBearing(30)`);
  const STATE = `(() => { const [lon, lat] = __map.unproject(400, 300), r = document.getElementById('profile');
    return { lon, lat, zoom: __map.stats().zoom, bearing: __map.bearing(),
      dm: ${routed} ? __map.routeLog().slice(-21)[9] : 0, profile: r ? r.selectedOptions[0]?.textContent : null }; })()`;
  const was = await ev(STATE);
  if (routed && !(was.dm > 0)) fail(`no route at first: ${JSON.stringify(was)}`);

  const same = async (what) => {
    await ev('__map.settled(60000)');
    if (routed) await becomes(ev, '__map.routeLog().length > 0', 10000);
    const is = await ev(STATE);
    const near = (a, b, e) => Math.abs(a - b) <= e;
    if (!near(is.lon, was.lon, 1e-5) || !near(is.lat, was.lat, 1e-5) || !near(is.zoom, was.zoom, 1e-3) || !near(is.bearing, was.bearing, 1e-2))
      fail(`${what}: another view: ${JSON.stringify(was)}, then ${JSON.stringify(is)}`);
    if (is.dm !== was.dm || is.profile !== was.profile) fail(`${what}: another route: ${JSON.stringify(was)}, then ${JSON.stringify(is)}`);
    if (!(await becomes(ev, followed, 10000))) fail(`${what}: the location is no longer followed`);
    if (await ev("!!document.querySelector('#notice')")) fail(`${what}: a notice remains`);
    if (!((await ev('__map.stats().drawCalls')) > 0)) fail(`${what}: nothing drawn`);
    const errors = await ev('__map.errors()');
    if (errors.length) fail(`${what}: errors ${JSON.stringify(errors)}`);
  };

  // Lost and restored.
  await ev(LOSE);
  await sleep(300);
  await ev(RESTORE);
  if (!(await becomes(ev, REOPENED, 30000))) throw new Error('restored: the page is not opened again');
  await same('restored');
  note(`restored: opened again, same view, ${routed ? 'route' : '(no routing pack)'} and location followed`);

  // Again at once: not by itself.
  await ev(LOSE);
  await sleep(300);
  await ev(RESTORE);
  if (!(await becomes(ev, `!!${NOTICE}`, 2000))) fail('restored twice: no notice at once');
  await sleep(1500);
  if (!(await ev('!!window.__before'))) fail('restored twice: opened again by itself');
  await ev(`${NOTICE}.click()`);
  if (!(await becomes(ev, REOPENED, 30000))) throw new Error('restored twice: the notice does not open the page again');
  await same('restored twice');
  note('restored twice within a minute: a notice, which opens it again');

  // Never restored.
  await ev(LOSE);
  await sleep(1500);
  if (await ev(`!!${NOTICE}`)) fail('never restored: a notice too early');
  if (!(await becomes(ev, `!!${NOTICE}`, 5000))) fail('never restored: no notice');
  if (await ev("document.getElementById('hud').className === 'visible'")) fail('never restored: the debug display is shown');
  await ev(`${NOTICE}.click()`);
  if (!(await becomes(ev, REOPENED, 30000))) throw new Error('never restored: the notice does not open the page again');
  await same('never restored');
  note('never restored: a notice, which opens it again');
  await p.detach();
}

const tried = [];
const browser = await startFast({}, tried);
if (!browser) {
  console.log(`SKIP: no headless browser (${tried.join('; ')})`);
  process.exit(2);
}
const watchdog = setTimeout(async () => {
  fail('timeout: no result after 5 minutes');
  await stop(browser);
  process.exit(1);
}, 300000);
try {
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  console.log(`GL: ${browser.gl}`);
  console.log('context lost:');
  await tests(cdp);
} catch (e) {
  fail(`exception: ${e.stack || e}`);
} finally {
  clearTimeout(watchdog);
  await stop(browser);
}
console.log(problems.length ? `${problems.length} context failures` : 'ok   context');
process.exit(problems.length ? 1 : 0);
