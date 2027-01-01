// The map of an application (Map_view), on Monaco, with real events:
//
//   node web/test/map_view.mjs BASE_URL        (run by web/test/map_view.sh)
//
// The view told once the map rests, moves in the part that is not covered; a tap on a name, a
// double one that only zooms, a long press; the keyboard; a marker on its position, its click, a
// drag from it; a hidden name; the itineraries of every profile asked together, drawn, in the
// colours of the application, an alternative touched; the map in another element of the page; a
// WebGL context lost then restored, with the same picture. Exit 1 on a failure, 2 when no browser
// starts.

import { Cdp, evaluate, openPage, sleep, startFast, stop } from './cdp.mjs';

const [WIDTH, HEIGHT] = [900, 600];
const NAME = { text: 'Jardin Japonais', at: [7.431026, 43.742563] };
const [FROM, TO] = [[7.421, 43.734], [7.431, 43.744]];
let failed = 0;
const check = (ok, what, detail = '') => {
  if (!ok) failed++;
  console.log(`${ok ? '    ' : 'FAIL'} ${what}${ok ? '' : `: ${detail}`}`);
};

const screenshot = async (cdp, p) => (await cdp.send('Page.captureScreenshot', { format: 'png' }, p.sessionId)).data;

// Once nothing changes on the screen: the view, the chunks and the names.
async function still(cdp, p) {
  let last = null;
  for (let same = 0, t0 = Date.now(); same < 3 && Date.now() - t0 < 20000; ) {
    await sleep(200);
    const now = await screenshot(cdp, p);
    same = now === last ? same + 1 : 0;
    last = now;
  }
  return last;
}

// To a rounding of the colours: an image of a name may have another place in the texture.
const alike = (cdp, p, a, b) =>
  evaluate(cdp, p.sessionId, `(async () => {
    const read = async (data) => {
      const image = await createImageBitmap(await (await fetch("data:image/png;base64," + data)).blob());
      const c = new OffscreenCanvas(image.width, image.height).getContext("2d");
      c.drawImage(image, 0, 0);
      return c.getImageData(0, 0, image.width, image.height).data;
    };
    const [a, b] = [await read("${a}"), await read("${b}")];
    return a.every((v, i) => Math.abs(v - b[i]) <= 4);
  })()`);

// The number of pixels of this colour.
const painted = (cdp, p, data, colour) =>
  evaluate(cdp, p.sessionId, `(async () => {
    const image = await createImageBitmap(await (await fetch("data:image/png;base64,${data}")).blob());
    const c = new OffscreenCanvas(image.width, image.height).getContext("2d");
    c.drawImage(image, 0, 0);
    const d = c.getImageData(0, 0, image.width, image.height).data;
    const rgb = [${colour >> 16}, ${(colour >> 8) & 255}, ${colour & 255}];
    let n = 0;
    for (let i = 0; i < d.length; i += 4) if (rgb.every((v, k) => Math.abs(d[i + k] - v) <= 4)) n++;
    return n;
  })()`);

async function tests(cdp) {
  const p = await openPage(cdp, process.argv[2], { width: WIDTH, height: HEIGHT });
  if (p.state !== 'ready') throw new Error(`page: ${p.state} ${p.errors}`);
  const map = (call) => evaluate(cdp, p.sessionId, `__map.${call}`);
  const mouse = (type, [x, y], clickCount = 1, button = 'left') =>
    cdp.send('Input.dispatchMouseEvent', { type, x, y, button, clickCount, buttons: type === 'mouseReleased' ? 0 : 1 }, p.sessionId);
  const click = async (at, count = 1, button) => {
    for (let i = 1; i <= count; i++) {
      await mouse('mousePressed', at, i, button);
      await mouse('mouseReleased', at, i, button);
    }
  };
  const picture = () => screenshot(cdp, p);
  const same = (a, b) => alike(cdp, p, a, b);
  const rest = async () => {
    await still(cdp, p);
    return map('events()');
  };
  const mercator = (lat) => Math.log(Math.tan(Math.PI / 4 + (lat * Math.PI) / 360));
  // On the screen, the part covered being on the left.
  const project = ([, west, south, east, north], [lon, lat], left = 0) => [
    left + ((lon - west) / (east - west)) * (WIDTH - left),
    ((mercator(north) - mercator(lat)) / (mercator(north) - mercator(south))) * HEIGHT,
  ];
  const near = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1]) < 1;
  const told = (events, ...kinds) => events.length === kinds.length && kinds.every((k, i) => events[i].startsWith(k));

  check(told(await rest(), 'view'), 'the first view is told, once');
  await map('coverLeft(300)');
  check(told(await rest(), 'view'), 'the insets change the view');
  await map(`fly(${NAME.at}, 17)`);
  check(told(await rest(), 'view'), 'a move is told once');
  const centre = project(await map('view()'), NAME.at, 300);
  check(near(centre, [600, 300]), 'the middle of the part that is not covered', centre);
  await map('coverLeft(0)');
  await rest();

  const view = await map('view()');
  const at = project(view, NAME.at);
  await click(at);
  let events = await rest();
  check(events.length === 1 && /^place (way|relation) \d+ /.test(events[0]) && events[0].endsWith(NAME.text), 'a tap on a name', events);
  const written = await picture();
  await map('hide()');
  await rest();
  check(!(await same(await picture(), written)), 'a hidden name is not written');
  await click(at);
  events = await rest();
  check(told(events, 'ground'), 'nor touched', events);
  await map('unhide()');
  await rest();
  check(await same(await picture(), written), 'written again');
  await click(at, 1, 'right');
  events = await rest();
  check(told(events, 'long press'), 'the right button is a long press', events);
  await click(at, 2);
  events = await rest();
  check(told(events, 'view') && Math.abs((await map('view()'))[0] - view[0] - 1) < 0.01, 'a double click on a name only zooms', events);
  const tap = async ([x, y]) => {
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x, y }] }, p.sessionId);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }, p.sessionId);
  };
  await map('zoomBy(-1)');
  await rest();
  await tap(at);
  await tap(at);
  events = await rest();
  check(told(events, 'view') && Math.abs((await map('view()'))[0] - view[0] - 1) < 0.01, 'a double tap too, once', events);

  const key = async (key, modifiers = 0) => {
    for (const type of ['keyDown', 'keyUp']) await cdp.send('Input.dispatchKeyEvent', { type, key, modifiers }, p.sessionId);
    return rest();
  };
  const start = await map('view()');
  events = [await key('ArrowRight'), await key('ArrowUp')];
  const from = project(start, NAME.at), to = project(await map('view()'), NAME.at);
  check(events.every((e) => told(e, 'view')) && near(to, [from[0] - 120, from[1] + 120]), 'after a click, the arrow keys move the map', `${from} / ${to}`);
  await key('+');
  check(Math.abs((await map('view()'))[0] - start[0] - 1) < 0.01, '+ zooms');
  const ctrl = 2;
  check((await key('ArrowLeft', ctrl)).length === 0, 'not the shortcuts of the browser');

  await map(`mark(${NAME.at})`);
  const tip = () =>
    evaluate(cdp, p.sessionId, "(() => { const r = document.querySelector('.marker').getBoundingClientRect(); return [r.left + r.width / 2, r.bottom]; })()");
  await map(`fly(${NAME.at}, 16)`);
  await map('go(7.43, 43.74)');
  await rest();
  check(Math.abs((await map('view()'))[0] - 16) < 0.01, 'the zoom of a move is that of the next one');
  check(near(await tip(), project(await map('view()'), NAME.at)), 'a marker stays on its position', await tip());
  // On the marker, whose tip is at its bottom.
  const grasp = async () => { const [x, y] = await tip(); return [x, y - 20]; };
  await click(await grasp());
  events = await rest();
  check(told(events, 'marker'), 'its click is its own', events);
  const fingers = (type, ...points) =>
    cdp.send('Input.dispatchTouchEvent', { type: `touch${type}`, touchPoints: points.map(([x, y], id) => ({ x, y, id })) }, p.sessionId);
  const moves = {
    mouse: [(at) => mouse('mousePressed', at), (at) => mouse('mouseMoved', at), (at) => mouse('mouseReleased', at)],
    finger: [(at) => fingers('Start', at), (at) => fingers('Move', at), () => fingers('End')],
  };
  for (const [name, [press, move, release]] of Object.entries(moves)) {
    const [x, y] = await grasp();
    await press([x, y]);
    await move([x + 5, y]);
    await release([x + 5, y]);
    events = await rest();
    check(told(events, 'marker'), `a press that hardly moves is a click (${name})`, events);
    await press([x, y]);
    for (let i = 1; i <= 10; i++) await move([x - 9 * i, y + 5 * i]);
    await sleep(200); // no fling
    await release([x - 90, y + 50]);
    events = await rest();
    const [x1, y1] = await grasp();
    check(told(events, 'view') && near([x1, y1], [x - 90, y + 50]), `a drag from it moves the map (${name})`, `${events} ${x1 - x} ${y1 - y}`);
  }
  await evaluate(cdp, p.sessionId, "document.querySelector('.marker').focus()");
  for (const type of ['keyDown', 'keyUp'])
    await cdp.send('Input.dispatchKeyEvent', { type, key: 'Enter', code: 'Enter', windowsVirtualKeyCode: 13, text: type === 'keyDown' ? '\r' : undefined }, p.sessionId);
  events = await rest();
  check(told(events, 'marker'), 'then Enter is a click', events);
  let [zoom] = await map('view()');
  const resting = await grasp();
  await fingers('Start', resting, [resting[0] + 100, resting[1]]);
  for (let i = 1; i <= 10; i++) await fingers('Move', resting, [resting[0] + 100 + 5 * i, resting[1]]);
  await sleep(200);
  await fingers('End');
  events = await rest();
  const pinched = (await map('view()'))[0] - zoom;
  check(told(events, 'view') && Math.abs(pinched - Math.log2(1.5)) < 0.1, 'a pinch, a finger still on it', `${events} ${pinched}`);
  const [x, y] = await grasp();
  [zoom] = await map('view()');
  await cdp.send('Input.dispatchMouseEvent', { type: 'mouseWheel', x, y, deltaX: 0, deltaY: -120 }, p.sessionId);
  events = await rest();
  check(told(events, 'view') && (await map('view()'))[0] > zoom, 'the wheel on it zooms', events);
  await evaluate(cdp, p.sessionId, "document.querySelector('.marker').remove()");
  await map('unmark()');

  const profiles = ['walking', 'fast', 'balanced', 'quiet', 'driving'];
  const ask = (name) => map(`itinerary('${name}', ${FROM}, ${TO})`);
  const together = await Promise.all(profiles.map(ask));
  check(together.every((r) => /^\d+ s \d+ m, \d others$/.test(r)), 'every profile has an itinerary', together);
  const alone = [];
  for (const name of profiles) alone.push(await ask(name));
  check(`${alone}` === `${together}`, 'asked together or one by one', `${together} / ${alone}`);
  check((await map(`itinerary('walking', ${FROM}, 4.85, 45.75)`)) === 'unavailable', 'nothing outside the map');
  await map(`fit(${FROM}, ${TO})`);
  await rest();
  const bare = await picture();
  check(/ [12] others$/.test(await ask('walking')), 'on foot, there is an alternative');
  await map('show()');
  await rest();
  const routes = await map('paths()');
  const shown = await map('view()');
  const [VIOLET, GREEN] = [0x8a2be2, 0x00a050];
  const pixels = async (colour) => painted(cdp, p, await picture(), colour);
  check((await pixels(VIOLET)) > 500, 'the route is violet');
  await map(`colourRoutes(${GREEN})`);
  await rest();
  check((await pixels(GREEN)) > 500 && (await pixels(VIOLET)) === 0, 'then in the colour of the application');
  const [route, other] = routes.map((path) => path.map((q) => project(shown, q)));
  const far = (q) => Math.min(...route.map((r) => Math.hypot(r[0] - q[0], r[1] - q[1])));
  const aside = other.reduce((best, q) => (far(q) > far(best) ? q : best));
  await click(aside);
  events = await rest();
  check(told(events, 'alternative 0'), 'an alternative is touched', events);
  await click(route[route.length >> 1]);
  events = await rest();
  check(events.length === 1 && !told(events, 'alternative'), 'the route is over it', events);

  const general = await picture();
  await map("theme('calm')");
  await rest();
  check(!(await same(await picture(), general)), 'another theme');
  await map("theme('dark')");
  await rest();
  const before = await picture();
  await evaluate(cdp, p.sessionId, `(() => { const other = document.createElement('div'); other.append(document.getElementById('map')); document.body.append(other); })()`);
  await rest();
  check(await same(await picture(), before), 'the same picture in another element');
  await evaluate(cdp, p.sessionId, "(window.__lose = document.querySelector('#map canvas').getContext('webgl2').getExtension('WEBGL_lose_context')).loseContext()");
  await sleep(300);
  check(!(await same(await picture(), before)), 'the context is lost');
  await evaluate(cdp, p.sessionId, '__lose.restoreContext()');
  await rest();
  check(await same(await picture(), before), 'the same picture after a lost context');
  await map("theme('general'); __map.unshow()");
  await rest();
  check(await same(await picture(), bare), 'nothing stays of an itinerary');
  check(p.errors.every((e) => /context.lost/i.test(e)), 'no error', p.errors.join(' | '));
}

// The names in a font of the page, or in those of the system without its file.
async function fonts(cdp) {
  const names = async (query) => {
    const p = await openPage(cdp, process.argv[2] + query, { width: WIDTH, height: HEIGHT });
    return [await still(cdp, p), p];
  };
  const [system] = await names('');
  const [own, p] = await names('?font=serif.ttf');
  check(!(await alike(cdp, p, own, system)) && p.errors.length === 0, 'the names in a font of the page', p.errors);
  const [without, q] = await names('?font=missing.ttf');
  check((await alike(cdp, q, without, system)) && q.errors.length > 0, 'the map without it', q.errors);
}

const tried = [];
const browser = await startFast({}, tried);
if (!browser) {
  console.log(`SKIP no browser: ${tried.join('; ')}`);
  process.exit(2);
}
const cdp = new Cdp(browser.ws);
try {
  await cdp.open();
  await tests(cdp);
  await fonts(cdp);
} catch (e) {
  check(false, 'the test itself', e.stack);
}
await stop(browser);
console.log(failed ? `map_view: ${failed} problems` : 'map_view: ok');
process.exit(failed ? 1 : 0);
