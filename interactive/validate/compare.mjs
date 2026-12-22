// The JavaScript port against the Haskell package, run for run.
//
//   node validate/compare.mjs            (from interactive/)
//
// expected.json holds, for every scenario of presets.js, what the Haskell
// package computes (validate/hs/Dump.hs): the 16 counts of the table of
// one run, its CHSH value, the conditions it violates and the frequencies
// of the separate check. The port must give the same, exactly.

import { createRequire } from 'node:module';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { dirname, join } from 'node:path';

const here = dirname(fileURLToPath(import.meta.url));
const require = createRequire(import.meta.url);
const Bell = require(join(here, '..', 'engine.js'));
const { PAPER_RUNS, EXTRA_RUNS } = require(join(here, '..', 'presets.js'));
const expected = JSON.parse(readFileSync(join(here, 'expected.json'), 'utf8'));

const byKey = new Map([...PAPER_RUNS, ...EXTRA_RUNS].map((r) => [r.key, r]));
let failures = 0;
const fail = (key, what) => { console.log(`FAIL ${key}: ${what}`); failures++; };

for (const e of expected) {
  const preset = byKey.get(e.key);
  if (!preset) { fail(e.key, 'no scenario in presets.js'); continue; }
  const run = new Bell.Run({ ...preset.sc, n: 80000 });
  run.stepMany(80000);
  const st = run.stats();
  if (!run.counts.every((k, i) => k === e.counts[i])) {
    fail(e.key, `counts differ\n     expected ${e.counts.join(' ')}\n     got      ${run.counts.join(' ')}`);
  }
  if (st.chsh !== e.chsh) fail(e.key, `CHSH ${st.chsh} is not ${e.chsh}`);
  if (st.signaling.join() !== e.signaling.join()) fail(e.key, `signals at [${st.signaling}], not [${e.signaling}]`);
  let sepNote = '';
  if (e.sep) {
    const s = Bell.separateCheck(preset.sc, preset.sepSeed ?? 0);
    const got = s.rows.flatMap((r) => [r.p1, r.p2]);
    if (!got.every((p, i) => p === e.sep[i])) fail(e.key, `separate check ${got} is not ${e.sep}`);
    sepNote = s.ok ? ' | separate: passes' : ' | separate: fails';
  }
  console.log(`ok   ${e.key.padEnd(26)} CHSH ${st.chsh.toFixed(3).padStart(6)}  `
    + `${st.signaling.length ? 'signals: ' + st.signaling.join(', ') : 'no signaling'}${sepNote}`);
}

const missing = [...byKey.keys()].filter((k) => !expected.some((e) => e.key === k));
if (missing.length) fail('presets.js', 'not in expected.json: ' + missing.join(', '));
console.log(failures ? `${failures} difference(s)` : `all ${expected.length} scenarios equal: counts, CHSH values, verdicts and separate checks`);
process.exit(failures ? 1 : 0);
