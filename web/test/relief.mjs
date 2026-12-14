// With the Liechtenstein example in web/README.md, from the repository root:
// node web/test/relief.mjs _build-web/default/web
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {createHash} from 'node:crypto';
import {Cdp, evaluate, openPage, sleep, start, stop} from './cdp.mjs';

const port = process.env.PORT || '8953';
const server = spawn('python3', ['web/serve.py', process.argv[2], '--port', port], {stdio: 'inherit'});
const base = 'http://127.0.0.1:' + port + '/?map=data/liechtenstein.map&routing=0&view=9.568,47.119,14.4';
const tried = [];
let browser;
try {
  browser = await start({}, tried);
  assert(browser, tried.join(' '));
  assert.equal(server.exitCode, null);
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  async function frame(query, online) {
    const page = await openPage(cdp, base + query, {width: 800, height: 600, timeout_ms: 15000});
    const ev = expr => evaluate(cdp, page.sessionId, expr);
    assert.equal(page.state, 'ready', JSON.stringify(page.errors));
    assert(await ev('__map.settled(15000)'));
    if (online) {
      await ev('__map.storeIdle()');
      for (let i=0; i<100 && !await ev('__map.shellCached'); i++) await sleep(50);
      assert(await ev('__map.shellCached'));
      assert.deepEqual(page.errors, []);
    }
    const hash = createHash('sha256').update(await ev('__map.readCanvas().rgba')).digest('hex');
    assert.deepEqual(await ev('__map.errors()'), []);
    await page.detach();
    return hash;
  }
  const query = '&dem=data/liechtenstein.dempack';
  const terrain = await frame(query, true);
  assert.notEqual(terrain, await frame('', true));
  assert.notEqual(await frame(query + '&target=js', true), await frame('&target=js', true));
  const exited = once(server, 'exit');
  server.kill();
  await exited;
  assert.equal(await frame(query, false), terrain);
  console.log('Relief changes the view. Online and offline terrain pixels match.');
} finally {
  if (server.exitCode === null && !server.killed) server.kill();
  if (browser) await stop(browser);
}
