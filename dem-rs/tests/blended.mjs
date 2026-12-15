// Verify the worker against a double-precision spline and numerical derivatives.
// node dem-rs/tests/blended.mjs web/data [scalar.wasm]
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {spline} from './pack-file.mjs';
import {blendedAnchors, decode, directory} from '../../web/dem_worker.js';

const dir = process.argv[2];
const load = async path => (await WebAssembly.instantiate(readFileSync(path))).instance.exports;
const wasm = await load(join(dir,'dem.wasm'));
const scalar = process.argv[3] && await load(process.argv[3]);
function open(name) {
  const bytes = readFileSync(join(dir,'swiss-'+name+'.dempack'));
  const {tiles,blobs} = directory(bytes.buffer);
  return (z,x,y) => {
    const {index} = tiles.find(t => t.z === z && t.x === x && t.y === y);
    const {offset,len} = blobs[index];
    return bytes.buffer.slice(offset,offset+len);
  };
}
const west = open('west'), base = open('base');

const width = 24;
function ramp(d) {
  const t = Math.min(d/width,1);
  return (3-2*t)*t*t;
}
const tests = [
  [1, (x,y) => ramp(x)],
  [2, (x,y) => ramp(256-x)],
  [4, (x,y) => ramp(y)],
  [8, (x,y) => ramp(256-y)],
  [10, (x,y) => ramp(256-x)*ramp(256-y)],
  [16, (x,y) => 1-(1-ramp(x))*(1-ramp(y))],
  [32, (x,y) => 1-(1-ramp(256-x))*(1-ramp(y))],
  [64, (x,y) => 1-(1-ramp(x))*(1-ramp(256-y))],
  [128, (x,y) => 1-(1-ramp(256-x))*(1-ramp(256-y))],
];
let checked=0, moved=0, worst=0;
for (const [mask,weight] of tests) {
  let count=0;
  for (const [i,j,n] of [[2156,1438,2],[2155,1437,2],[2155,1438,4]]) {
    const detail = west(12,i,j);
    const parent = base(12-Math.log2(n),Math.floor(i/n),Math.floor(j/n));
    const args = {detail,parent,x:i%n/n,y:j%n/n,scale:1/n,mask,width};
    const fine = decode(new Uint8Array(detail),wasm);
    const coarse = decode(new Uint8Array(parent),wasm);
    function height(x,y) {
      const w = weight(x,y);
      return w*spline(fine,x,y) + (1-w)*spline(coarse,(256*(i%n)+x)/n,(256*(j%n)+y)/n);
    }
    const a = blendedAnchors(args,wasm);
    if (scalar) assert.deepEqual(blendedAnchors(args,scalar),a);
    for (let k=0;k<a.length;k+=7) {
      const [x,y,tx,ty,z,g,span] = a.subarray(k,k+7);
      if (weight(x,y) === 1) continue;
      const d = 0.001;
      const gx = (height(x+d,y)-height(x-d,y))/(2*d);
      const gy = (height(x,y+d)-height(x,y-d))/(2*d);
      const error = Math.abs(height(x,y)-z)/g;
      assert(error < 0.011, 'off contour by '+error+' texels');
      assert(Math.abs(Math.hypot(gx,gy)-g) < 0.003);
      assert(Math.abs(gx*tx+gy*ty)<0.003 && tx>=0 && span>0 && span<=20);
      if (Math.abs(spline(fine,x,y)-z)/g>0.1) moved++;
      worst = Math.max(worst,error);
      count++;
    }
  }
  assert(count>0,'no anchors for mask '+mask);
  checked += count;
}
assert(moved>0);
console.log({checked,moved,maxErrorTexels:worst});
