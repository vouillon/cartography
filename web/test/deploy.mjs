// The page of deploy_test.py, on a deployed site (its base URL the argument): opens it,
// prints the routing runtime it loaded, waits for a line on stdin (another build is
// published), then opens it until the service worker gives that build, and prints again;
// after another line (a third build), wakes the worker with the page closed: the next page
// has that build at once. Prints it.
import { createInterface } from 'node:readline';
import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const base = process.argv[2];
const browser = await startFast({}, []);
if (!browser) throw new Error('no headless browser');
const lines = createInterface({ input: process.stdin })[Symbol.asyncIterator]();
let code = 0;
try {
  const cdp = browser.cdp ?? new Cdp(browser.ws);
  if (!browser.cdp) await cdp.open();
  const visit = async () => {
    const page = await openPage(cdp, `${base}?map=data/monaco.map&view=7.4245,43.735,15`, { width: 600, height: 400, timeout_ms: 60000 });
    const ev = (e) => evaluate(cdp, page.sessionId, e);
    if (page.state !== 'ready') throw new Error(`page not ready: ${page.state}`);
    if (!(await ev('__map.settled(60000)'))) throw new Error('not settled');
    // The routing comes after the map.
    for (let i = 0; i < 600 && !(await ev('__map.routing')); i++) await sleep(100);
    if (!(await ev('__map.routing'))) throw new Error('no routing');
    const loaded = await ev(`[...new Set(performance.getEntriesByType('resource').map((e) => new URL(e.name).pathname.slice(1)).filter((p) => /routing.*\\.wasm$/.test(p)))].join()`);
    const errors = page.errors.concat(await ev('__map.errors ? __map.errors() : []'));
    if (errors.length) throw new Error(JSON.stringify(errors));
    // The build kept (sw.js).
    for (let i = 0; i < 300 && !(await ev('__map.shellCached')); i++) await sleep(100);
    return { page, ev, loaded };
  };
  const a = await visit();
  console.log(a.loaded);
  await lines.next();
  await a.page.detach();
  let b, silent = false;
  for (let i = 0; i < 10; i++) {
    b = await visit();
    if (b.loaded !== a.loaded) break;
    // This visit fetches the new build: until it is whole.
    for (let k = 0; k < 100 && !(await b.ev(`caches.open('osm-ng-shell-state').then((c) => c.match(new URL('state', location.href.split('?')[0]).href)).then((r) => r ? r.json() : {}).then((s) => !!s.next)`)); k++) await sleep(100);
    // Told by the menu alone.
    const offered = "document.getElementById('btn-update').style.display !== 'none'";
    for (let k = 0; k < 100 && !(await b.ev(offered)); k++) await sleep(100);
    if (!(await b.ev(offered))) throw new Error('the new build is not in the menu');
    if (await b.ev("!!document.querySelector('#notice')")) throw new Error('a notice for the new build');
    // A page open for three days: a notice, at the next check.
    const check = "navigator.serviceWorker.controller.postMessage({ op: 'update' })";
    await b.ev(`(() => { Date.prototype.getTime = function () { return this.valueOf() + 4 * 86400000; }; })(); ${check}`);
    for (let k = 0; k < 100 && !(await b.ev("!!document.querySelector('#notice')")); k++) await sleep(100);
    if (!(await b.ev("!!document.querySelector('#notice')"))) throw new Error('no notice after three days');
    silent = true;
    await b.page.detach();
  }
  if (!silent) throw new Error('the new build was never seen waiting');
  console.log(b.loaded);
  await lines.next();
  await b.page.detach();
  // The browser's daily check, the app closed: seen from a file of the site, not the app.
  const { targetId } = await cdp.send('Target.createTarget', { url: `${base}icon.svg` });
  const { sessionId } = await cdp.send('Target.attachToTarget', { targetId, flatten: true });
  let registrationId = null;
  cdp.listeners.push((m) => {
    if (m.method === 'ServiceWorker.workerRegistrationUpdated')
      for (const r of m.params.registrations) if (r.scopeURL === base && !r.isDeleted) registrationId = r.registrationId;
  });
  await cdp.send('ServiceWorker.enable', {}, sessionId);
  for (let k = 0; k < 100 && !registrationId; k++) await sleep(100);
  if (!registrationId) throw new Error('no service worker registered');
  const next = `caches.open('osm-ng-shell-state').then((c) => c.match('${base}state')).then((r) => r.json()).then((s) => s.next)`;
  if (await evaluate(cdp, sessionId, next)) throw new Error('a build waiting before the daily check');
  await cdp.send('ServiceWorker.dispatchPeriodicSyncEvent', { origin: new URL(base).origin, registrationId, tag: 'app-update' }, sessionId);
  for (let k = 0; k < 200 && !(await evaluate(cdp, sessionId, next)); k++) await sleep(100);
  if (!(await evaluate(cdp, sessionId, next))) throw new Error('the daily check did not get the new build');
  console.log((await visit()).loaded);
} catch (e) {
  console.error(`FAIL ${e.message}`);
  code = 1;
} finally {
  await stop(browser);
}
process.exit(code);
