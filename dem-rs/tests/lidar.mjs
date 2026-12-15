// Measure changes at fixed ground positions when the Steg stack changes level.
// node dem-rs/tests/lidar.mjs web/data [candidate.dempack] [--gaps | --sparse]
import assert from 'node:assert/strict';
import {closeSync, openSync, readFileSync} from 'node:fs';
import {join} from 'node:path';
import {decode, directory} from '../../web/dem_worker.js';
import {inspect, range, spline} from './pack-file.mjs';

const dir = process.argv[2];
const {instance} = await WebAssembly.instantiate(readFileSync(join(dir,'dem.wasm')));
function load(name, expected) {
  const path = name.endsWith('.dempack') ? name : join(dir,name+'.dempack');
  const {tiles,blobs,footprint} = directory(inspect(path).bytes.buffer);
  if (expected) assert.deepEqual(footprint,expected);
  const fd = openSync(path,'r');
  const grids = new Map();
  try {
    for (const {z,x,y,index} of tiles) {
      if (z<9 || (z<=12 && (x!==(4313 >> (13-z)) || y!==(2876 >> (13-z))))) continue;
      const {offset,len} = blobs[index];
      const bytes = range(fd,offset,len);
      grids.set([z,x,y].join('/'),{...decode(bytes,instance.exports),bytes});
    }
  } finally { closeSync(fd); }
  return grids;
}
const coarse = load('swiss-wide'), detail = load('steg-lidar');
const sparse = process.argv.includes('--sparse');
const overlay = load(process.argv[3] || 'steg-overlay',sparse &&
                     {left:17252,top:11504,right:17256,bottom:11512});
const missing = new Set();
const masked = sparse || process.argv.includes('--gaps');
// Stay clear of rasterization uncertainty and the cubic's support.
const gap = (u,v) => Math.hypot(u-128,v-256)<32 || (u<48 && v>=106 && v<146);
const errors = [[],[],[]];
assert.equal(coarse.size,4);
assert.equal(detail.size,42);
if (sparse) {
  const dense = load('steg-dense');
  assert.equal(dense.size,45);
  missing.add('14/8626/5752');
  for (const [x,y] of [[17252,11504],[17253,11507]])
    for (let j=0;j<2;j++) for (let i=0;i<2;i++) missing.add([15,x+i,y+j].join('/'));
  assert.equal(overlay.size,dense.size-missing.size);
  for (const [key,tile] of dense) {
    if (missing.has(key)) assert(!overlay.has(key));
    else assert.deepEqual(overlay.get(key).bytes,tile.bytes);
  }
  // Sample both sides of each interior sparse boundary on the same
  // world line, including sub-texel positions and corner contacts.
  const parent = coarse.get('12/2156/1438');
  let sides = 0, worst = 0;
  for (const key of missing) {
    const [z,x,y] = key.split('/').map(Number);
    const n = 2**(z-12);
    for (const [dx,dy] of [[-1,0],[1,0],[0,-1],[0,1]]) {
      const tile = overlay.get([z,x+dx,y+dy].join('/'));
      if (!tile) continue;
      sides++;
      for (let i=0;i<512;i++) {
        const a = dx ? (dx<0 ? 256-1e-8 : 0) : (i+0.5)/2;
        const b = dy ? (dy<0 ? 256-1e-8 : 0) : (i+0.5)/2;
        const h = spline(parent, (256*((x+dx)%n)+a)/n, (256*((y+dy)%n)+b)/n);
        worst = Math.max(worst,Math.abs(spline(tile,a,b)-h));
      }
    }
  }
  console.log(sides,'sparse boundaries, maximum unblended height difference (m)',worst);
  assert(sides>0 && worst<=0.0625);
} else assert.equal(overlay.size,45);
let unchanged = 0;
for (const [key,tile] of detail) {
  if (overlay.has(key) && Buffer.from(overlay.get(key).bytes).equals(tile.bytes)) unchanged++;
}
if (masked) assert(unchanged>0 && unchanged<42);
else assert.equal(unchanged,42);
console.log(unchanged,'of 42 detail payloads unchanged');
for (const [key,original] of coarse) {
  const z = Number(key.split('/')[0]);
  if (z===9) continue;
  const tile = overlay.get(key);
  let changed = 0;
  for (let i=0;i<260*260;i++) {
    const x = i%260, y = Math.floor(i/260);
    if (original.base+original.step*original.samples[i]===tile.base+tile.step*tile.samples[i]) continue;
    assert(x>=4 && x<256 && y>=4 && y<256,'changed parent gutter');
    const n = 1<<(13-z);
    const u = (x-2)*n-256*(4313%n), v = (y-2)*n-256*(2876%n);
    assert(Math.min(u,256-u,v,512-v)>2*n,'changed outside the Steg interior');
    if (masked) assert(!gap(u,v),'parent changed in a gap');
    changed++;
  }
  assert(changed>0);
}

// The z13 footprint spans one column and two rows. All detail levels
// share this footprint, so its rectangular mask matches the shader.
const changes = () => Array.from({length:6},()=>[]);
const before = changes(), after = changes(), edge = changes(), interior = changes();
const ramp = (d,width=24) => {
  const t = Math.min(1,d/width);
  return t*t*(3-2*t);
};
function contact(z,x,y) {
  const u = x%256, v = y%256;
  const dx = Math.min(u,256-u), dy = Math.min(v,256-v);
  if (dx>=2 && dy>=2) return 1;
  const i = Math.floor(x/256), j = Math.floor(y/256);
  const a = i+(u<128 ? -1 : 1), b = j+(v<128 ? -1 : 1);
  const side = missing.has([z,a,j].join('/')), end = missing.has([z,i,b].join('/'));
  if (side || end) return (side ? ramp(dx,2) : 1)*(end ? ramp(dy,2) : 1);
  return missing.has([z,a,b].join('/')) ? 1-(1-ramp(dx,2))*(1-ramp(dy,2)) : 1;
}
for (let j=0;j<512;j++) for (let i=0;i<256;i++) {
  const u = i+0.5, v = j+0.5;
  const dx = Math.min(u,256-u), dy = Math.min(v,512-v);
  const zone = Math.min(dx,dy)<24 ? edge : interior;
  let previous, corrected, base;
  for (let z=9;z<=15;z++) {
    const n = 2**(z-13);
    const x = (4313*256+u)*n, y = (2876*256+v)*n;
    const key = [z,Math.floor(x/256),Math.floor(y/256)].join('/');
    const sample = tile => spline(tile,x%256,y%256);
    let old, current;
    if (z<=12) {
      old = sample(coarse.get(key));
      current = z===9 ? old : sample(overlay.get(key));
      if (z===12) base = old;
    } else {
      const delta = sample(detail.get(key))-base;
      old = base+ramp(dx*n)*ramp(dy*n)*delta;
      const fine = overlay.has(key) ? sample(overlay.get(key)) : base;
      current = base+ramp(dx)*ramp(dy)*(sparse ? contact(z,x,y) : 1)*(fine-base);
      if (masked && gap(u,v)) errors[z-13].push(fine-base);
    }
    if (z>9) {
      before[z-10].push(old-previous);
      after[z-10].push(current-corrected);
      zone[z-10].push(current-corrected);
    }
    previous = old;
    corrected = current;
  }
}
function summary(deltas) {
  const mean = deltas.reduce((a,b) => a+b,0)/deltas.length;
  const abs = deltas.map(Math.abs).sort((a,b) => a-b);
  assert(abs.every(Number.isFinite));
  const q = p => abs[Math.floor(p*abs.length)];
  return [mean,q(0.5),q(0.95)];
}
console.log('131072 samples, signed mean / median absolute / p95 absolute (m), original vs overrides');
console.log('Override subsets:',edge[0].length,'in edge ramp,',interior[0].length,'in interior');
for (const [k,deltas] of after.entries()) {
  const old = summary(before[k]), current = summary(deltas);
  const fmt = row => row.map(n=>n.toFixed(2)).join(' / ');
  console.log('z'+(9+k)+' to z'+(10+k),fmt(old),'->',fmt(current),
              'edge',fmt(summary(edge[k])),'interior',fmt(summary(interior[k])));
  if (k===3) assert(current[2]<old[2]/2);
}

if (masked) {
  for (const [k,deltas] of errors.entries()) {
    const max = Math.max(...deltas.map(Math.abs));
    const rms = Math.sqrt(deltas.reduce((a,d)=>a+d*d,0)/deltas.length);
    console.log('z'+(13+k),deltas.length,'gap samples, RMS / maximum (m)',rms,max);
    assert(max<=0.0625+1e-8,'excess error in base fallback');
  }
}
