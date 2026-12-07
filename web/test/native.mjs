// The native router (`cch route`) for the test drivers, through the relay their shell
// script started (web/test/native_relay.sh): node never starts it itself (the memory
// rules of the project: only Chrome is node's child). Synchronous: the request is a
// file, the answer is polled for with Atomics.wait as the sleep.
import { writeFileSync, renameSync, existsSync, readFileSync, unlinkSync } from 'node:fs';
import { join } from 'node:path';

let next = 0;
const pause = new Int32Array(new SharedArrayBuffer(4));

export function cchRoute(dir, args, timeoutMs = 600000) {
  const n = join(dir, `q${process.pid}-${next++}`);
  writeFileSync(`${n}.part`, args.join('\n') + '\n');
  renameSync(`${n}.part`, `${n}.args`);
  const t0 = Date.now();
  while (!existsSync(`${n}.out`)) {
    if (Date.now() - t0 > timeoutMs) throw new Error(`native relay: no answer for ${args.join(' ')} (is native_relay.sh running on ${dir}?)`);
    Atomics.wait(pause, 0, 0, 20);
  }
  const out = readFileSync(`${n}.out`, 'utf8');
  const err = existsSync(`${n}.err`) ? readFileSync(`${n}.err`, 'utf8') : '';
  for (const f of [`${n}.out`, `${n}.err`]) if (existsSync(f)) unlinkSync(f);
  if (out === '' && err) throw new Error(`cch route ${args.join(' ')}: ${err.trim()}`);
  return out;
}
