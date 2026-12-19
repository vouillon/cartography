// Scan a rectangular DEMPACK2 without retaining its payloads or decoded grids.
// node dem-rs/tests/regional.mjs web/data/swiss-region.dempack
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {closeSync, fstatSync, openSync, readFileSync} from 'node:fs';
import {range} from './pack-file.mjs';
import {anchors, decode, pagedRoot, readLeaf, xyz} from '../../web/dem_worker.js';

const fd = openSync(process.argv[2], 'r');
function read(offset, len, key) {
  const b = range(fd, offset, len);
  if (key) assert.equal('s'+createHash('sha256').update(b).digest('hex').slice(0,32), key);
  return b;
}
const {instance} = await WebAssembly.instantiate(readFileSync(new URL('../../web/data/dem.wasm', import.meta.url)));
const root = pagedRoot(read(0, Number(new DataView(read(0,64).buffer).getBigUint64(24,true))).buffer);
assert.equal(root.size, fstatSync(fd).size);
const times = [], labelTimes = [], blobs = [], levels = new Map(), pending = new Map();
let next = root.data, z = root.min, total = 0, matched = 0;

// The two sides of a boundary can occur in either order, even in separate
// leaves. Keep only the four overlapping rows or columns until they meet.
function edge(key, grid, horizontal, last, page, stats) {
  const prior = pending.get(key);
  const values = prior ? prior.values : new Float64Array(4*260);
  const start = last ? 256 : 0;
  for (let i=0; i<260; i++) for (let j=0; j<4; j++) {
    const k = horizontal ? (start+j)*260+i : i*260+start+j;
    const value = grid.samples ? grid.base + grid.step*grid.samples[k] : grid.base;
    if (prior) {
      if (value !== values[i*4+j]) assert.fail('height mismatch at '+key+' sample '+i+','+j);
    } else values[i*4+j] = value;
  }
  if (prior) {
    pending.delete(key);
    stats.edges++;
    matched++;
    if (prior.page !== page) stats.crossPage++;
  } else pending.set(key, {values,page});
}

for (const page of root.pages) {
  const leaf = read(page.offset,page.len,page.key);
  for (const {first,end,blob,height} of readLeaf(root,page,leaf.buffer)) {
    let grid = {base:height}, split = false;
    if (blob) {
      if (blob.index === blobs.length) {
        assert.equal(blob.offset,next);
        next += blob.len;
        blobs.push(blob);
      } else assert.deepEqual(blob,blobs[blob.index]);
      const bytes = read(blob.offset,blob.len,blob.key);
      split = bytes[1] === 0x44;
      const start = performance.now();
      grid = decode(bytes,instance.exports);
      const decoded = performance.now();
      anchors(grid,instance.exports);
      times.push(decoded-start);
      labelTimes.push(performance.now()-decoded);
    }
    for (let id=first; id<end; id++) {
      assert(++total <= root.count);
      while (id >= (4**(z+1)-1)/3) z++;
      const {x,y} = xyz(id,z);
      if (!levels.has(z)) levels.set(z, {left:x,right:x,top:y,bottom:y,tiles:0,flat:0,split:0,edges:0,crossPage:0});
      const s = levels.get(z);
      s.left = Math.min(s.left,x);
      s.right = Math.max(s.right,x);
      s.top = Math.min(s.top,y);
      s.bottom = Math.max(s.bottom,y);
      s.tiles++;
      if (!blob) s.flat++;
      if (split) s.split++;
      edge('x/'+z+'/'+x+'/'+y,grid,false,false,page,s);
      edge('x/'+z+'/'+(x+1)+'/'+y,grid,false,true,page,s);
      edge('y/'+z+'/'+x+'/'+y,grid,true,false,page,s);
      edge('y/'+z+'/'+x+'/'+(y+1),grid,true,true,page,s);
    }
  }
}
closeSync(fd);
assert.equal(next,root.size);
assert.equal(blobs.length,root.unique);
assert.equal(total,root.count);
assert.equal(levels.size,root.max-root.min+1);
for (const s of levels.values()) {
  const w = s.right-s.left+1, h = s.bottom-s.top+1;
  assert.equal(s.tiles,w*h);
  assert.equal(s.edges,2*w*h-w-h);
}
function summary(ms) {
  ms.sort((a,b) => a-b);
  return {median:ms[Math.floor(ms.length/2)],p95:ms[Math.ceil(ms.length*.95)-1]};
}
console.log(JSON.stringify({total,matched,levels:Object.fromEntries(levels),pages:root.pages.length,
  unique:root.unique,bytes:root.size,directory:root.data,decodeMs:summary(times),anchorsMs:summary(labelTimes)},null,2));
