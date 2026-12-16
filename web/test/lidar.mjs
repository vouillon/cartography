// Steg swissALTI3D fixture from web/README.md. Pass a second directory for PNGs.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {mkdirSync, writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {Cdp, evaluate, openPage, sleep, start, stop} from './cdp.mjs';

const [site, output, pack='steg-overlay'] = process.argv.slice(2);
const port = process.env.PORT || '8959';
const server = spawn('python3',['web/serve.py',site,'--port',port],{stdio:'inherit'});
const url = 'http://127.0.0.1:'+port+'/?map=data/liechtenstein.map&routing=0&hud=0&view=';
const detail = '&dem=data/'+encodeURIComponent(pack)+'.dempack';
const base = '&dem=data/swiss-wide.dempack';
const sparse = pack==='steg-sparse';
const inside = sparse ? '9.55810546875,47.111261437080344,17.3' : '9.55810546875,47.123,16.3';
const seam = '9.55810546875,47.137424646293844,16.3';
const edge = '9.580078125,47.119,16.3';
const notch = '9.548149108886719,47.143496408200456,15.4';
const hole = '9.55810546875,47.12995075666305,16.3';
const overview = '9.568,47.119,12.9';
const tried = [];
let browser;
try {
  if (output) mkdirSync(output,{recursive:true});
  browser = await start({},tried);
  assert(browser,tried.join(' '));
  assert.equal(server.exitCode,null);
  const cdp = new Cdp(browser.ws);
  await cdp.open();
  async function visit(packs, views, {pin=false, offline=false, bare=false}={}) {
    const page = await openPage(cdp,url+views[0][0]+packs+(pin || offline ? '' : '&store=0')+(bare ? '&labels=0' : ''),
                                {width:960,height:640,timeout_ms:20000});
    assert.equal(page.state,'ready',JSON.stringify(page.errors));
    const ev = expr => evaluate(cdp,page.sessionId,expr);
    const frames = [];
    for (const [view,name] of views) {
      if (frames.length) await ev('__map.setView('+view+')');
      assert(await ev('__map.settled(20000)'));
      const stats = await ev('__map.demStats()');
      assert(stats.visible && stats.fallbacks===0 && stats.labels===stats.gaps);
      console.log(name,{visible:stats.visible,blended:stats.blended,labels:stats.labels,
                        blendedLabels:stats.blendedLabels});
      if (packs.includes(detail) && packs.includes(base) && view===edge) {
        assert(stats.blended>0 && (bare || stats.blendedLabels>0));
      }
      if (!bare && (view===hole || view===notch || view===seam)) assert(stats.labels>0);
      if (sparse && view===hole) assert.equal(stats.blended,0);
      if (sparse && view===seam && packs.includes(detail)) assert.equal(stats.blended,2);
      if (view===overview || view===inside) assert.equal(stats.blended,0);
      frames.push(await ev('__map.readCanvas().rgba'));
      if (output && !offline && !bare) {
        await ev(`(() => {
          const note = document.querySelector('#credits') || document.createElement('div');
          note.id = 'credits';
          note.style.cssText = 'position:fixed;bottom:0;left:0;right:0;z-index:9999;background:#fff;color:#222;font:11px/14px sans-serif;padding:3px 6px';
          note.textContent = 'Map © OpenStreetMap contributors'
            + (${packs.includes(detail)} ? ' · swissALTI3D ©swisstopo' : '')
            + (${packs.includes(base)} ? ' · Elevation produced using Copernicus WorldDEM-30 © DLR e.V. 2010–2014 and © Airbus Defence and Space GmbH 2014–2018 provided under COPERNICUS by the European Union and ESA. All rights reserved.' : '');
          document.body.appendChild(note);
        })()`);
        const shot = await cdp.send('Page.captureScreenshot',{format:'png'},page.sessionId);
        writeFileSync(join(output,name+'.png'),Buffer.from(shot.data,'base64'));
      }
    }
    if (pin) {
      await ev('__map.storeIdle()');
      for (let i=0;i<100 && !await ev('__map.shellCached');i++) await sleep(50);
      assert(await ev('__map.shellCached'));
      const plan = await ev('__map.regionPlan()');
      console.log(pin,plan.demChunks,'DEM payloads');
      if (!sparse && views[0][0]===edge) assert.equal(plan.demChunks,15);
      else assert(plan.demChunks>0);
      const result = await ev('__map.downloadRegion('+JSON.stringify(pin)+')');
      assert(result.ok,result.error);
      await ev('__map.storeCap(0); __map.storeIdle()');
      assert.equal((await ev('__map.regionPlan()')).missingBytes,0);
    }
    if (!offline) assert.deepEqual(page.errors,[]);
    assert.deepEqual(await ev('__map.errors()'),[]);
    await page.detach();
    return frames;
  }
  if (sparse) {
    // At the north rim the upper half is retained LiDAR and the lower
    // half belongs to the omitted tiles. Check both against independent draws.
    const [frame] = await visit(detail+base,[[seam,'sparse rim']],{bare:true});
    const [dense] = await visit('&dem=data/steg-dense.dempack'+base,[[seam,'dense rim']],{bare:true});
    const [parent] = await visit(base,[[seam,'base rim']],{bare:true});
    const pixels = Buffer.from(frame,'base64');
    const half = pixels.length/2;
    // WebGL readPixels starts at the bottom of the viewport.
    for (const [data,offset] of [[dense,half],[parent,0]]) {
      const expected = Buffer.from(data,'base64');
      let diff = 0;
      // Two native texels cover fewer than six screen rows at zoom 16.3.
      const first = offset ? offset+6*960*4 : 0;
      for (let i=first;i<offset+half;i++) diff += Math.abs(expected[i]-pixels[i]);
      console.log(offset ? 'Detail half' : 'Base half','mean absolute RGBA delta',diff/(offset+half-first));
      assert(diff/(offset+half-first)<0.1);
    }
  }
  const [low,coarse] = await visit(base,[[overview,'base-z12'],[inside,'copernicus']]);
  const [fine] = await visit(detail,[[inside,'swissalti3d']]);
  assert(fine!==coarse);
  // Use identical starting cameras for exact image comparisons. Label
  // collision history and atlas packing can otherwise differ after panning.
  const [under] = await visit(detail+base,[
    [overview,'stack-z12'],['9.568,47.119,13.1','stack-z13'],
    ['9.568,47.119,14.4','stack-z14']
  ]);
  const [full] = await visit(detail+base,[[inside,'stack-z15']]);
  // The eastern boundary is exactly between columns 479 and 480. Compare
  // the last interior column with an independent, unclipped z12 draw.
  async function column(packs,name) {
    const [frame] = await visit(packs,[[edge,name]],{bare:true});
    const rgba = Buffer.from(frame,'base64');
    return rgba.filter((_,i) => Math.floor(i/4)%960===479 && i%4!==3);
  }
  const reference = await column(base,'base edge');
  function difference(rgb) {
    return rgb.reduce((sum,c,i) => sum+Math.abs(c-reference[i]),0)/rgb.length;
  }
  const raw = difference(await column(detail,'detail edge'));
  const blended = difference(await column(detail+base,'feathered edge'));
  console.log('Mean absolute RGB difference from the base on the last detail column',{raw,blended});
  assert(raw>1 && blended<raw/10);
  const [boundary] = await visit(detail+base,[[edge,'boundary']],{pin:'Steg boundary'});
  assert(under!==low,'missing z12 override');
  const [baseFirst] = await visit(base+detail,[[overview,'base-first-z12']]);
  assert(baseFirst===low,'first URL must win at matching zooms');
  assert(full===fine,'base changed the interior of the overlay');
  const [pinned] = await visit(detail+base,[[overview,'pinned-z12']],{pin:'Steg overview'});
  assert(pinned===under,'pinning changed the overview');
  if (pack==='steg-masked') await visit(detail+base,[[notch,'notch']]);
  const [rim] = sparse ? await visit(detail+base,[[seam,'rim']],{pin:'Steg rim'}) : [];
  const [gap] = sparse || pack==='steg-masked'
    ? await visit(detail+base,[[hole,'hole']],{pin:'Steg hole'}) : [];
  const exited = once(server,'exit');
  server.kill();
  await exited;
  const [reloaded] = await visit(detail+base,[[edge,'offline']],{offline:true});
  assert(boundary===reloaded,'pinned transition changed offline');
  const [offline] = await visit(detail+base,[[overview,'offline-z12']],{offline:true});
  assert(offline===under,'pinned z12 overrides changed offline');
  if (rim) {
    const [frame] = await visit(detail+base,[[seam,'offline-rim']],{offline:true});
    assert(frame===rim,'pinned sparse boundary changed offline');
  }
  if (gap) {
    const [frame] = await visit(detail+base,[[hole,'offline-hole']],{offline:true});
    assert(frame===gap,'pinned NoData gap changed offline');
  }
  console.log('Override priority, LiDAR interior, offline overview and boundary passed.');
} finally {
  if (server.exitCode===null && !server.killed) server.kill();
  if (browser) await stop(browser);
}
