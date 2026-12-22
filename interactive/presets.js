// The runs of the paper (its Figure 14; paper/general/gen/PaperData.hs),
// with their seeds, as scenarios of the engine, and more scenarios that the
// page allows. validate/compare.mjs checks every one against the Haskell
// package. sepSeed is the seed of the separate check where the paper has
// one in IO; a check in Identity needs none.

(function (root) {
  'use strict';

  const PAPER_RUNS = [
    // boxes and schedulers (Sections 2 and 3)
    { key: 'pure-fixed', group: 'Boxes and schedulers', name: 'Pure boxes',
      sc: { model: 'pure', schedule: 'fixed' } },
    { key: 'pure-random', group: 'Boxes and schedulers', name: 'Pure boxes',
      sc: { model: 'pure', schedule: 'random', seed: 0 } },
    { key: 'shared', group: 'Boxes and schedulers', name: 'Shared location',
      sc: { model: 'shared', schedule: 'fixed' } },
    { key: 'clock-visible-fixed', group: 'Boxes and schedulers', name: 'Clocked, clock visible',
      sc: { model: 'clocked', clock: 'visible', schedule: 'fixed' } },
    { key: 'clock-visible-random', group: 'Boxes and schedulers', name: 'Clocked, clock visible',
      sc: { model: 'clocked', clock: 'visible', schedule: 'random', seed: 2 } },
    { key: 'clock-hidden-fixed', group: 'Boxes and schedulers', name: 'Clocked, clock hidden',
      sc: { model: 'clocked', clock: 'hidden', schedule: 'fixed' } },
    { key: 'clock-hidden-random', group: 'Boxes and schedulers', name: 'Clocked, clock hidden',
      sc: { model: 'clocked', clock: 'hidden', schedule: 'random', seed: 3 } },

    // the lambda-model (Section 4)
    { key: 'lhv-plus2', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'plus2', schedule: 'fixed' } },
    { key: 'lhv-minus2', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'minus2', schedule: 'fixed' } },
    { key: 'lhv-uniform-fixed', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'uniformAll', schedule: 'fixed' } },
    { key: 'lhv-uniform-random', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'uniformAll', schedule: 'random', seed: 1 } },
    { key: 'lhv-loophole', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'loophole', schedule: 'fixed' } },
    { key: 'lhv-blocks', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'blocks', schedule: 'fixed' } },
    { key: 'lhv-fresh', group: 'The \u03bb-model', name: 'Local hidden variables',
      sc: { model: 'lhv', sampler: 'fresh', schedule: 'fixed', seed: 13 }, sepSeed: 113 },
    { key: 'superdet-cheat-fixed', group: 'The \u03bb-model', name: 'Superdeterminism',
      sc: { model: 'superdet', bad: 'cheatLam', schedule: 'fixed' } },
    { key: 'superdet-cheat-random', group: 'The \u03bb-model', name: 'Superdeterminism',
      sc: { model: 'superdet', bad: 'cheatLam', schedule: 'random', seed: 4 } },
    { key: 'superdet-legal', group: 'The \u03bb-model', name: 'Superdeterminism',
      sc: { model: 'superdet', bad: 'legalAllPlus', schedule: 'fixed' } },
    { key: 'superdet-cheatns', group: 'The \u03bb-model', name: 'Superdeterminism',
      sc: { model: 'superdet', bad: 'cheatNS', schedule: 'random', seed: 10 } },
    { key: 'peek-fixed', group: 'The \u03bb-model', name: 'LHV, sampler peeks',
      sc: { model: 'lhv', sampler: 'peekFixed', schedule: 'fixed' } },
    { key: 'peek-random', group: 'The \u03bb-model', name: 'LHV, sampler peeks',
      sc: { model: 'lhv', sampler: 'peekRandom', schedule: 'random', seed: 4 }, sepSeed: 120 },

    // not factored (Sections 5 and 6)
    { key: 'quantum-fixed', group: 'Not factored', name: 'Quantum',
      sc: { model: 'quantum', source: 'max', schedule: 'fixed', seed: 5 }, sepSeed: 105 },
    { key: 'quantum-random', group: 'Not factored', name: 'Quantum',
      sc: { model: 'quantum', source: 'max', schedule: 'random', seed: 6 }, sepSeed: 105 },
    { key: 'quantum-partial', group: 'Not factored', name: 'Quantum, \u03b8 = \u03c0/8',
      sc: { model: 'quantum', source: 'pi/8', schedule: 'fixed', seed: 14 }, sepSeed: 114 },
    { key: 'pr-fixed', group: 'Not factored', name: 'PR box',
      sc: { model: 'pr', schedule: 'fixed', seed: 7 }, sepSeed: 107 },
    { key: 'pr-random', group: 'Not factored', name: 'PR box',
      sc: { model: 'pr', schedule: 'random', seed: 8 }, sepSeed: 107 },

    // not local (Section 7)
    { key: 'prstate-uniform-fixed', group: 'Not local', name: 'PR hidden state',
      sc: { model: 'prstate', sampler: 'uniformAll', schedule: 'fixed' } },
    { key: 'prstate-uniform-random', group: 'Not local', name: 'PR hidden state',
      sc: { model: 'prstate', sampler: 'uniformAll', schedule: 'random', seed: 11 } },
    { key: 'prstate-plus2', group: 'Not local', name: 'PR hidden state',
      sc: { model: 'prstate', sampler: 'plus2', schedule: 'fixed' } },
    { key: 'bell-blocks-fixed', group: 'Not local', name: 'Bell table, hidden state',
      sc: { model: 'bellstate', sampler: 'uniformBlocks', schedule: 'fixed' } },
    { key: 'bell-uniform-random', group: 'Not local', name: 'Bell table, hidden state',
      sc: { model: 'bellstate', sampler: 'uniformAll', schedule: 'random', seed: 15 } },
    { key: 'bell-uniform-fixed', group: 'Not local', name: 'Bell table, hidden state',
      sc: { model: 'bellstate', sampler: 'uniformAll', schedule: 'fixed' } },
  ];

  // Other scenarios the page allows: the remaining samplers and sources,
  // and the trials with Bob's box first. Only the validation runs them.
  const EXTRA_RUNS = [
    { key: 'x-lhv-alt-fixed', sc: { model: 'lhv', sampler: 'altExtrema', schedule: 'fixed' } },
    { key: 'x-lhv-blocks16-random', sc: { model: 'lhv', sampler: 'uniformBlocks', schedule: 'random', seed: 21 } },
    { key: 'x-lhv-biased-fixed', sc: { model: 'lhv', sampler: 'biasedIO', schedule: 'fixed', seed: 22 }, sepSeed: 122 },
    { key: 'x-lhv-loophole-random', sc: { model: 'lhv', sampler: 'loophole', schedule: 'random', seed: 23 } },
    { key: 'x-prstate-fresh-random', sc: { model: 'prstate', sampler: 'fresh', schedule: 'random', seed: 24 }, sepSeed: 124 },
    { key: 'x-prstate-peek-fixed', sc: { model: 'prstate', sampler: 'peekFixed', schedule: 'fixed' } },
    { key: 'x-bell-fresh-fixed', sc: { model: 'bellstate', sampler: 'fresh', schedule: 'fixed', seed: 25 }, sepSeed: 125 },
    { key: 'x-bell-minus2-fixed', sc: { model: 'bellstate', sampler: 'minus2', schedule: 'fixed' } },
    { key: 'x-superdet-cheatns-fixed', sc: { model: 'superdet', bad: 'cheatNS', schedule: 'fixed', seed: 26 } },
    { key: 'x-quantum-0-fixed', sc: { model: 'quantum', source: '0', schedule: 'fixed', seed: 27 }, sepSeed: 127 },
    { key: 'x-quantum-pi16-random', sc: { model: 'quantum', source: 'pi/16', schedule: 'random', seed: 28 }, sepSeed: 128 },
    { key: 'x-quantum-3pi16-fixed', sc: { model: 'quantum', source: '3pi/16', schedule: 'fixed', seed: 29 }, sepSeed: 129 },
    // Bob's box first
    { key: 'x-shared-bob', sc: { model: 'shared', schedule: 'fixed', order: 'ba' } },
    { key: 'x-quantum-bob-fixed', sc: { model: 'quantum', source: 'max', schedule: 'fixed', seed: 5, order: 'ba' } },
    { key: 'x-quantum-pi8-bob-random', sc: { model: 'quantum', source: 'pi/8', schedule: 'random', seed: 30, order: 'ba' } },
    { key: 'x-pr-bob-fixed', sc: { model: 'pr', schedule: 'fixed', seed: 7, order: 'ba' } },
    { key: 'x-pr-bob-random', sc: { model: 'pr', schedule: 'random', seed: 8, order: 'ba' } },
    { key: 'x-prstate-bob-fixed', sc: { model: 'prstate', sampler: 'uniformAll', schedule: 'fixed', order: 'ba' } },
    { key: 'x-prstate-bob-random', sc: { model: 'prstate', sampler: 'uniformAll', schedule: 'random', seed: 11, order: 'ba' } },
    { key: 'x-bell-bob-fixed', sc: { model: 'bellstate', sampler: 'uniformAll', schedule: 'fixed', order: 'ba' } },
    { key: 'x-bell-bob-blocks', sc: { model: 'bellstate', sampler: 'uniformBlocks', schedule: 'fixed', order: 'ba' } },
    { key: 'x-bell-bob-random', sc: { model: 'bellstate', sampler: 'uniformAll', schedule: 'random', seed: 15, order: 'ba' } },
  ];

  const Presets = { PAPER_RUNS, EXTRA_RUNS };
  if (typeof module !== 'undefined' && module.exports) module.exports = Presets;
  else root.Presets = Presets;
})(typeof window !== 'undefined' ? window : globalThis);
