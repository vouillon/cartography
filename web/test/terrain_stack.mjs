// Swiss fixtures from web/README.md. Run with node web/test/terrain_stack.mjs _build-web/default/web
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {mkdtempSync, readFileSync, rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {Cdp, evaluate, openPage, sleep, start, stop} from './cdp.mjs';

const port = process.env.PORT || '8957';
const site = process.argv[2];
const work = mkdtempSync(join(tmpdir(), 'osm-ng-stack-'));
const log = join(work, 'http.log');
const server = spawn('python3', ['web/serve.py', site, '--port', port, '--log', log], {stdio:'inherit'});
const url = 'http://127.0.0.1:' + port + '/?map=data/liechtenstein.map&routing=0&demslots=';
const stack = ['west','east','base'];
const path = name => 'data/swiss-' + name + '.dempack';
const requests = () => readFileSync(log, 'utf8').trim().split('\n');
const payloads = (lines,name) => lines.filter(line =>
  line.startsWith('GET /' + path(name) + ' bytes=') && !line.includes('bytes=0-'));
const tried = [];
let browser;
try {
  browser = await start({},tried);
  assert(browser,tried.join(' '));
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  async function frame(names, {zoom = false, pin = false, offline = false, js = false, bare = false,
                               view = '9.568,47.119', slots = 4, blended = 0, pan = false} = {}) {
    const query = names.map(name => '&dem=' + path(name)).join('') +
      (pin || offline ? '' : '&store=0') + (js ? '&target=js' : '') + (bare ? '&labels=0' : '');
    const page = await openPage(cdp, url + slots + '&view=' + view + ',' + (zoom ? 11.5 : 14.4) + query,
                                {width:800,height:600,timeout_ms:20000});
    const ev = expr => evaluate(cdp,page.sessionId,expr);
    assert.equal(page.state,'ready',JSON.stringify(page.errors));
    assert(await ev('__map.settled(20000)'));
    if (zoom) {
      const first = await ev('(__map.setView(9.568,47.119,14.4),__map.demStats())');
      assert.equal(first.fallbacks, 2, 'expected resident base under both detail tiles');
      assert(await ev('__map.settled(20000)'));
    }
    const stats = await ev('__map.demStats()');
    assert.equal(stats.fallbacks,0);
    assert.equal(stats.blended,blended,JSON.stringify(stats));
    assert.equal(stats.blendJobs,bare ? 0 : blended,JSON.stringify(stats));
    if (bare || !blended) assert.equal(stats.blendedLabels,0);
    if (pin === 7 || (offline && blended)) assert(stats.blendedLabels>0,JSON.stringify(stats));
    assert(stats.visible && stats.resident <= slots && stats.gaps === stats.labels);
    if (names[0] === 'flat') assert.equal(stats.visible,1,'inline tile did not mask the base');
    if (pin) {
      await ev('__map.storeIdle()');
      for (let i=0; i<100 && !await ev('__map.shellCached'); i++) await sleep(50);
      assert(await ev('__map.shellCached'));
      const plan = await ev('__map.regionPlan()');
      assert.equal(plan.demChunks,pin,'count shared terrain payloads once');
      const result = await ev('__map.downloadRegion("Steg stack")');
      assert(result.ok,result.error);
      await ev('__map.storeCap(0); __map.storeIdle()');
      assert.equal((await ev('__map.regionPlan()')).missingBytes,0);
    }
    const rgba = Buffer.from(await ev('__map.readCanvas().rgba'),'base64');
    if (pan) {
      // Pan to the middle of the feathered strip at high zoom. Every
      // visible label now needs a corrected anchor. No new tiles are needed.
      await ev('__map.setView(9.57596,47.119,17.5)');
      assert(await ev('__map.settled(20000)'));
      const strip = await ev('__map.demStats()');
      assert.equal(strip.blendJobs,stats.blendJobs);
      assert(strip.labels>0 && strip.labels===strip.blendedLabels && strip.gaps===strip.labels,
             JSON.stringify(strip));
      console.log('Labels inside the transition after zooming:',strip.labels);
    }
    if (!offline) assert.deepEqual(page.errors,[]);
    assert.deepEqual(await ev('__map.errors()'),[]);
    await page.detach();
    return rgba;
  }
  const exact = (a,b) => assert(a.equals(b),'unexpected terrain pixel difference');
  const reference = await frame(['wide']);
  const before = requests().length;
  exact(await frame(stack),reference);
  const hits = requests().slice(before);
  assert.equal(payloads(hits,'west').length,1);
  assert.equal(payloads(hits,'east').length,1);
  assert.equal(payloads(hits,'base').length,0);
  const reverse = requests().length;
  exact(await frame(['east','west','base']),reference);
  assert.equal(payloads(requests().slice(reverse),'west').length,0);
  console.log('The first overlay wins the shared tile. Both orders match the original pack.');
  const fine = await frame(['wide'],{bare:true});
  const edge = await frame(['west','base'],{bare:true,blended:1});
  const masked = await frame(['flat','base'],{bare:true});
  const reversed = await frame(['wide','flat'],{bare:true});
  exact(reversed,fine);
  assert(!edge.equals(fine) && !edge.equals(masked));
  // Each strip is well inside one cell. Keep the same geometry in the
  // coarse comparison: a full quad and a clipped quadrant can differ
  // slightly in the GPU's interpolation of texture coordinates.
  for (let y=0;y<600;y++) {
    const row = y*800*4;
    exact(edge.subarray(row,row+400), fine.subarray(row,row+400));
    exact(edge.subarray(row+2800,row+3200), masked.subarray(row+2800,row+3200));
  }
  console.log('Mixed detail and base views agree on each side. Constant tiles mask the base.');
  // Centre the seam between columns 399 and 400. The final detail
  // column should converge to the independent z11 render. Allow small
  // rasterization differences between the clipped and unclipped quads.
  const centred = {bare:true,view:'9.580078125,47.119'};
  const coarse = await frame(['base'],centred);
  const detail = await frame(['wide'],centred);
  const mixed = await frame(['west','base'],{...centred,blended:1});
  function difference(a,b,x) {
    let sum = 0;
    for (let y=0;y<600;y++) for (let k=0;k<3;k++) {
      const i = (y*800+x)*4+k;
      sum += Math.abs(a[i]-b[i]);
    }
    return sum/(600*3);
  }
  const raw = difference(detail,coarse,399), seam = difference(mixed,coarse,399);
  console.log('Mean RGB difference from base at the last detail column:', {raw,seam});
  assert(raw > 1 && seam < 0.25);
  assert.equal(difference(mixed,detail,260),0,'changed pixels outside the 24-texel ramp');
  assert(difference(mixed,detail,340)>0.5 && difference(mixed,coarse,340)>0.5);
  // One missing diagonal at an inside corner requires three blend masks
  // and two distinct parent textures. The west tile alone must still
  // detect its off-screen neighbour when panning away from the seam.
  await frame(['west','north','base'],{view:'9.580078125,47.15984001304431',slots:5,blended:3});
  await frame(['west','base'],{view:'9.55,47.119',blended:1,slots:2});
  await frame(stack,{zoom:true});
  exact(await frame(['west','region','base']),reference);
  exact(await frame(['west','base'],{bare:true,blended:1,js:true}),edge);
  exact(await frame(stack,{js:true}), await frame(['wide'],{js:true}));
  const boundary = await frame(['west','base'],{pin:7,blended:1});
  exact(await frame(['west','base'],{js:true,blended:1,pan:true}),boundary);
  exact(await frame(stack,{pin:8}),reference);
  const exited = once(server,'exit');
  server.kill();
  await exited;
  exact(await frame(stack,{offline:true}),reference);
  exact(await frame(['west','base'],{offline:true,blended:1}),boundary);
  console.log('Ancestor fallback, paged base, JS and offline reload passed.');
} finally {
  if (server.exitCode === null && !server.killed) server.kill();
  if (browser) await stop(browser);
  rmSync(work,{recursive:true,force:true});
}
