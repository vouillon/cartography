// Measure changes at fixed ground positions when the Steg stack changes level.
// node dem-rs/tests/lidar.mjs web/data
import assert from 'node:assert/strict';
import {closeSync, openSync, readFileSync} from 'node:fs';
import {join} from 'node:path';
import {decode, directory} from '../../web/dem_worker.js';
import {inspect, range, spline} from './pack-file.mjs';

const dir = process.argv[2];
const {instance} = await WebAssembly.instantiate(readFileSync(join(dir,'dem.wasm')));
const grids = new Map();
for (const name of ['swiss-wide','steg-lidar']) {
  const path = join(dir,name+'.dempack');
  const {tiles,blobs} = directory(inspect(path).bytes.buffer);
  const fd = openSync(path,'r');
  const levels = {};
  try {
    for (const {z,x,y,index} of tiles) {
      if (z<12 || (z===12 && (x!==2156 || y!==1438))) continue;
      const {offset,len} = blobs[index];
      grids.set([z,x,y].join('/'),decode(range(fd,offset,len),instance.exports));
      levels[z] = (levels[z] || 0)+len;
    }
  } finally { closeSync(fd); }
  console.log(name,'payload bytes by zoom',levels);
}
assert.equal(grids.size,43);

// The z13 footprint spans exactly one column and two rows. All zooms
// share this footprint, so its rectangular mask matches the shader.
const changes = [[],[],[]];
const ramp = d => {
  const t = Math.min(1,d/24);
  return t*t*(3-2*t);
};
for (let j=0;j<512;j++) for (let i=0;i<256;i++) {
  const u = i+0.5, v = j+0.5;
  const base = spline(grids.get('12/2156/1438'),128+u/2,v/2);
  let previous = base;
  for (let z=13;z<=15;z++) {
    const n = 2**(z-13);
    const x = (4313*256+u)*n, y = (2876*256+v)*n;
    const tile = grids.get([z,Math.floor(x/256),Math.floor(y/256)].join('/'));
    const w = ramp(Math.min(u,256-u)*n)*ramp(Math.min(v,512-v)*n);
    const h = base+w*(spline(tile,x%256,y%256)-base);
    changes[z-13].push(h-previous);
    previous = h;
  }
}
for (const [k,deltas] of changes.entries()) {
  const mean = deltas.reduce((a,b) => a+b,0)/deltas.length;
  const abs = deltas.map(Math.abs).sort((a,b) => a-b);
  assert(abs.every(Number.isFinite));
  const q = p => abs[Math.floor(p*abs.length)].toFixed(2);
  console.log('z'+(12+k)+' to z'+(13+k),deltas.length,'samples, mean signed / median absolute / p95 absolute (m)',
              mean.toFixed(2),q(0.5),q(0.95));
}
