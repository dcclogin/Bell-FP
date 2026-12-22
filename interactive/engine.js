// The Bell experiment of src/CHSH/*.hs, ported to JavaScript.
//
// Every model, sampler, scheduler and membrane of the package, and the
// pipeline that runs them (trial, experiment, empirical, correlator,
// chshOf, comparisons, violated), with Haskell's random numbers:
// SplitMix64 (splitmix-0.1.2) behind the global StdGen of random-1.3.1,
// read through randomRIO as the Haskell code reads it. A run from a seed
// draws the same numbers in the same order as the Haskell run, and gives
// the same table: validate/compare.mjs checks every scenario of
// presets.js against the package, count for count.
//
// No DOM here: the page (app.js) and the validation script both load it.

(function (root) {
  'use strict';

  // ------------------------------------------------------------------
  // SplitMix64, as in System.Random.SplitMix

  const MASK64 = (1n << 64n) - 1n;
  const GOLDEN_GAMMA = 0x9e3779b97f4a7c15n;

  const shiftXor = (n, w) => w ^ (w >> n);
  const shiftXorMultiply = (n, k, w) => (shiftXor(n, w) * k) & MASK64;

  function mix64(z0) {
    const z1 = shiftXorMultiply(33n, 0xff51afd7ed558ccdn, z0);
    const z2 = shiftXorMultiply(33n, 0xc4ceb9fe1a85ec53n, z1);
    return shiftXor(33n, z2);
  }

  function mix64variant13(z0) {
    const z1 = shiftXorMultiply(30n, 0xbf58476d1ce4e5b9n, z0);
    const z2 = shiftXorMultiply(27n, 0x94d049bb133111ebn, z1);
    return shiftXor(31n, z2);
  }

  function popCount(w) {
    let c = 0;
    while (w) { w &= w - 1n; c++; }
    return c;
  }

  function mixGamma(z0) {
    const z1 = mix64variant13(z0) | 1n;
    const n = popCount(z1 ^ (z1 >> 1n));
    return n >= 24 ? z1 : z1 ^ 0xaaaaaaaaaaaaaaaan;
  }

  class SMGen {
    constructor(seed, gamma) { this.seed = seed; this.gamma = gamma; }
    // mkSMGen s = SMGen (mix64 s) (mixGamma (s + goldenGamma))
    static mk(s) {
      const w = BigInt.asUintN(64, BigInt(s));
      return new SMGen(mix64(w), mixGamma((w + GOLDEN_GAMMA) & MASK64));
    }
    nextWord64() {
      this.seed = (this.seed + this.gamma) & MASK64;
      return mix64(this.seed);
    }
  }

  // ------------------------------------------------------------------
  // The global generator of System.Random, and randomRIO

  let theStdGen = SMGen.mk(0);

  // seeded s act = setStdGen (mkStdGen s) >> act
  function setSeed(s) { theStdGen = SMGen.mk(s); }

  const word64 = () => theStdGen.nextWord64();

  // randomRIO (lo, hi) :: IO Int, for 0 <= lo <= hi: random-1.3.1 masks a
  // word to the bit length of the range and rejects what lies above it
  function randomInt(lo, hi) {
    if (lo === hi) return hi;
    const r = BigInt(hi - lo);
    const mask = (1n << BigInt(r.toString(2).length)) - 1n;
    for (;;) {
      const x = word64() & mask;
      if (x <= r) return lo + Number(x);
    }
  }

  // randomRIO (0, 1) :: IO Double: random-1.3.1's scaleFloating on one word
  const TWO64 = 18446744073709551616;
  const LOW63 = (1n << 63n) - 1n;
  function randomDouble01() {
    const w = word64();
    const x = Number(w & LOW63) / TWO64;
    return (w >> 63n) ? 0 + 1 * x : 1 + (-1) * x;
  }

  // ------------------------------------------------------------------
  // Settings and outcomes (CHSH.Util). Plus = 0 and Minus = 1, so that
  // pairs of outcomes come in the order of outcomePairs: ++ +- -+ --.

  const A0 = 0, A1 = 1, B0 = 0, B1 = 1;
  const PLUS = 0, MINUS = 1;
  const flip = (o) => 1 - o;
  const showA = (a) => (a ? 'A1' : 'A0');
  const showB = (b) => (b ? 'B1' : 'B0');
  const sign = (o) => (o === PLUS ? '+' : '\u2212');

  // randomOutcome = do r <- randomRIO (0 :: Int, 1)
  //                    pure $ if r == 0 then Minus else Plus
  const randomOutcome = () => (randomInt(0, 1) === 0 ? MINUS : PLUS);

  // ------------------------------------------------------------------
  // Schedulers (CHSH.Experiment)

  // fixedSchedule: (A0,B0), (A0,B1), (A1,B0), (A1,B1) by i `mod` 4
  function fixedSchedule(i) {
    const k = i % 4;
    return { a: k >> 1, b: k & 1, how: { kind: 'fixed', k } };
  }

  // randomScheduleIO: two coins, ra and then rb
  function randomScheduleIO() {
    const ra = randomInt(0, 1);
    const rb = randomInt(0, 1);
    return { a: ra === 0 ? A0 : A1, b: rb === 0 ? B0 : B1, how: { kind: 'random', ra, rb } };
  }

  const SCHEDULERS = { fixed: fixedSchedule, random: randomScheduleIO };

  // ------------------------------------------------------------------
  // Strategies (CHSH.LHV): Lambda { a0, a1, b0, b1 } as [a0, a1, b0, b1]

  const lambdaAllPlus = [PLUS, PLUS, PLUS, PLUS];
  const lambdaAntiAll = [PLUS, PLUS, MINUS, MINUS];
  // allLambdas = [Lambda x0 x1 y0 y1 | x0 <- [Minus, Plus], x1 <- ..., ...]
  const allLambdas = [];
  for (const x0 of [MINUS, PLUS])
    for (const x1 of [MINUS, PLUS])
      for (const y0 of [MINUS, PLUS])
        for (const y1 of [MINUS, PLUS]) allLambdas.push([x0, x1, y0, y1]);

  // cheatLam (A1,B1) = Lambda Plus Plus Plus Minus; otherwise all Plus
  const cheatLam = (a, b) => ((a === A1 && b === B1) ? [PLUS, PLUS, PLUS, MINUS] : lambdaAllPlus.slice());

  // Samplers: Sampler e = Exp e Lambda, read at step i. Each returns
  // { lam, how } and draws what the Haskell sampler draws.
  function sampler(sc) {
    switch (sc.sampler) {
      case 'plus2': return () => ({ lam: lambdaAllPlus.slice(), how: { kind: 'const' } });
      case 'minus2': return () => ({ lam: lambdaAntiAll.slice(), how: { kind: 'const' } });
      // uniformAll = ReaderT (uniformCycle allLambdas)
      case 'uniformAll': return (i) => {
        const idx = i % 16;
        return { lam: allLambdas[idx].slice(), how: { kind: 'cycle', idx } };
      };
      // uniformBlocks = ReaderT (\i -> uniformCycle allLambdas (i `div` 4))
      case 'uniformBlocks': return (i) => {
        const idx = Math.floor(i / 4) % 16;
        return { lam: allLambdas[idx].slice(), how: { kind: 'cycle', idx, blocks: true } };
      };
      case 'altExtrema': return (i) => (
        { lam: (i % 2 === 0 ? lambdaAllPlus : lambdaAntiAll).slice(), how: { kind: 'step' } });
      // biasPlus2Loophole k m: (i `mod` m) < k
      case 'loophole': return (i) => (
        { lam: (i % sc.m < sc.k ? lambdaAllPlus : lambdaAntiAll).slice(), how: { kind: 'step' } });
      // biasPlus2Blocks k m: ((i `div` 4) `mod` m) < k
      case 'blocks': return (i) => (
        { lam: (Math.floor(i / 4) % sc.m < sc.k ? lambdaAllPlus : lambdaAntiAll).slice(), how: { kind: 'step', blocks: true } });
      // biasedPlus2IO p: u <- randomRIO (0.0, 1.0); u < p
      case 'biasedIO': return () => {
        const u = randomDouble01();
        return { lam: (u < sc.p ? lambdaAllPlus : lambdaAntiAll).slice(), how: { kind: 'coin', u } };
      };
      // fresh uniformIO: (allLambdas !!) <$> randomRIO (0, 15)
      case 'fresh': return () => {
        const idx = randomInt(0, 15);
        return { lam: allLambdas[idx].slice(), how: { kind: 'fresh', idx } };
      };
      // peek sched bad = sched >>= bad
      case 'peekFixed': return (i) => {
        const s = fixedSchedule(i);
        return { lam: cheatLam(s.a, s.b), how: { kind: 'peek', a: s.a, b: s.b } };
      };
      case 'peekRandom': return () => {
        const s = randomScheduleIO();
        return { lam: cheatLam(s.a, s.b), how: { kind: 'peek', a: s.a, b: s.b } };
      };
      default: throw new Error('unknown sampler ' + sc.sampler);
    }
  }

  // Bad samplers: BadSampler e = Context -> Exp e Lambda (CHSH.Superdet)
  function badSampler(sc) {
    switch (sc.bad) {
      case 'cheatLam': return (a, b) => ({ lam: cheatLam(a, b), how: { kind: 'bad' } });
      case 'legalAllPlus': return () => ({ lam: lambdaAllPlus.slice(), how: { kind: 'const' } });
      // cheatNS: one coin, handed to Bob flipped in context (A1,B1)
      case 'cheatNS': return (a, b) => {
        const r = randomOutcome();
        const y = (a === A1 && b === B1) ? flip(r) : r;
        return { lam: [r, r, y, y], how: { kind: 'bad', r } };
      };
      default: throw new Error('unknown bad sampler ' + sc.bad);
    }
  }

  // ------------------------------------------------------------------
  // The quantum boxes (CHSH.Quantum): vectors of four real amplitudes and
  // 4x4 matrices as lists, with the operations in the order Haskell's
  // lists compute them, so that the probabilities are the same doubles.

  // u <| v = sum (zipWith (*) u v); sum folds from the left, from 0
  function inner(u, v) {
    let s = 0;
    for (let k = 0; k < u.length; k++) s = s + u[k] * v[k];
    return s;
  }
  // m |> v = map (<| v) m
  const apply = (m, v) => m.map((row) => inner(row, v));
  // m >< n = [ concat [ map (a *) row | a <- mrow ] | mrow <- m, row <- n ]
  function tensor(m, n) {
    const out = [];
    for (const mrow of m) for (const row of n) {
      const r = [];
      for (const a of mrow) for (const x of row) r.push(a * x);
      out.push(r);
    }
    return out;
  }
  const add = (m, n) => m.map((row, i) => row.map((x, j) => x + n[i][j]));
  const sub = (m, n) => m.map((row, i) => row.map((x, j) => x - n[i][j]));
  const scale = (c, m) => m.map((row) => row.map((x) => c * x));
  // normalize v = map (/ sqrt (v <| v)) v
  function normalize(v) {
    const d = Math.sqrt(inner(v, v));
    return v.map((x) => x / d);
  }

  const identity = [[1, 0], [0, 1]];
  const pauliZ = [[1, 0], [0, -1]];
  const pauliX = [[0, 1], [1, 0]];

  // observableA A0 = pauliZ; A1 = pauliX
  const observableA = (a) => (a === A0 ? pauliZ : pauliX);
  // observableB B0 = (Z + X)/sqrt 2; B1 = (Z - X)/sqrt 2
  const observableB = (b) => (b === B0
    ? scale(1 / Math.sqrt(2), add(pauliZ, pauliX))
    : scale(1 / Math.sqrt(2), sub(pauliZ, pauliX)));

  // projector o Plus = (I + o)/2; projector o Minus = (I - o)/2
  const projector = (o, x) => (x === PLUS ? scale(1 / 2, add(identity, o)) : scale(1 / 2, sub(identity, o)));

  const MEAS_A = [A0, A1].map((a) => [PLUS, MINUS].map((x) => tensor(projector(observableA(a), x), identity)));
  const MEAS_B = [B0, B1].map((b) => [PLUS, MINUS].map((y) => tensor(identity, projector(observableB(b), y))));
  const measA = (a, x) => MEAS_A[a][x];
  const measB = (b, y) => MEAS_B[b][y];

  // probability p psi = psi <| p |> psi; collapse p psi = normalize (p |> psi)
  const probability = (p, psi) => inner(psi, apply(p, psi));
  const collapse = (p, psi) => normalize(apply(p, psi));

  const maximallyEntangled = normalize([1, 0, 0, 1]);
  const entangled = (theta) => [Math.cos(theta), 0, 0, Math.sin(theta)];

  // The sources the page offers: theta in cos theta |00> + sin theta |11>.
  // The last is maximallyEntangled, which the package normalizes from
  // [1, 0, 0, 1] and does not compute from pi / 4.
  const SOURCES = [
    { key: '0', label: '0', expr: 'entangled 0', theta: 0 },
    { key: 'pi/16', label: '\u03c0/16', expr: 'entangled (pi / 16)', theta: Math.PI / 16 },
    { key: 'pi/8', label: '\u03c0/8', expr: 'entangled (pi / 8)', theta: Math.PI / 8 },
    { key: '3pi/16', label: '3\u03c0/16', expr: 'entangled (3 * pi / 16)', theta: 3 * Math.PI / 16 },
    { key: 'max', label: '\u03c0/4', expr: 'maximallyEntangled', theta: Math.PI / 4 },
  ];
  const sourceOf = (key) => SOURCES.find((s) => s.key === key) || SOURCES[SOURCES.length - 1];
  const stateOf = (key) => (key === 'max' ? maximallyEntangled : entangled(sourceOf(key).theta));
  // sqrt 2 (1 + sin 2 theta): the CHSH value the Born rule predicts
  const quantumCHSH = (key) => Math.SQRT2 * (1 + Math.sin(2 * sourceOf(key).theta));

  // coin p = do u <- randomRIO (0, 1); pure (if u < p then Plus else Minus)
  function coin(p) {
    const u = randomDouble01();
    return { u, o: u < p ? PLUS : MINUS };
  }

  // ------------------------------------------------------------------
  // Membranes. Each takes a scenario and returns the function that runs
  // one trial, (a, b, i) -> { x, y, how }: the membrane applied to
  // jointAB a b at step i. how.steps lists what each box did, in the order
  // the boxes ran; how.lam is the strategy the trial started from.
  //
  // sc.order is 'ab' (the package: Alice's box, then Bob's) or 'ba', the
  // trial with Bob's box first of Section 7.2 of the paper.

  function membrane(sc) {
    const bobFirst = sc.order === 'ba';
    // run the two boxes in the order of the scenario
    const inOrder = (boxA, boxB) => {
      const steps = [];
      if (bobFirst) { steps.push(boxB()); steps.push(boxA()); } else { steps.push(boxA()); steps.push(boxB()); }
      return steps;
    };
    const answers = (steps) => ({
      x: steps.find((s) => s.who === 'A').o,
      y: steps.find((s) => s.who === 'B').o,
    });

    switch (sc.model) {
      // CHSH.Identity: localA a = if a == A0 then Plus else Minus
      //                localB b = if b == B0 then Minus else Plus
      case 'pure': return (a, b) => {
        const steps = [{ who: 'A', o: a === A0 ? PLUS : MINUS }, { who: 'B', o: b === B0 ? MINUS : PLUS }];
        return { ...answers(steps), how: { steps } };
      };

      // CHSH.Shared, from Shared Nothing: Alice's box writes her setting
      // and answers Minus; Bob's reads it and answers Plus on (Just A1, B1)
      case 'shared': return (a, b) => {
        let cell = null;
        const steps = inOrder(
          () => { cell = a; return { who: 'A', o: MINUS, wrote: a }; },
          () => ({ who: 'B', o: (cell === A1 && b === B1) ? PLUS : MINUS, read: cell }));
        return { ...answers(steps), how: { steps } };
      };

      // CHSH.Clocked: Bob's box answers Minus when the clock is 3 mod 4.
      // runTrialClockLoose passes the step on; runTrialClockTight passes 0.
      case 'clocked': return (a, b, i) => {
        const clock = sc.clock === 'visible' ? i : 0;
        const steps = [{ who: 'A', o: PLUS }, { who: 'B', o: clock % 4 === 3 ? MINUS : PLUS, read: clock }];
        return { ...answers(steps), how: { steps, clock } };
      };

      // CHSH.LHV: runTrialLHV samp; the boxes read their entry of lambda
      case 'lhv': {
        const samp = sampler(sc);
        return (a, b, i) => {
          const s = samp(i);
          const steps = [{ who: 'A', o: s.lam[a], read: a }, { who: 'B', o: s.lam[2 + b], read: 2 + b }];
          return { ...answers(steps), how: { steps, lam: s.lam, samp: s.how } };
        };
      }

      // CHSH.Superdet: runTrialSuperdet bad s = runTrialLHV (bad s)
      case 'superdet': {
        const bad = badSampler(sc);
        return (a, b) => {
          const s = bad(a, b);
          const steps = [{ who: 'A', o: s.lam[a], read: a }, { who: 'B', o: s.lam[2 + b], read: 2 + b }];
          return { ...answers(steps), how: { steps, lam: s.lam, samp: s.how } };
        };
      }

      // CHSH.Quantum: runTrialSource psi; jointAB a b =
      //   liftA2 (,) (nonlocalA a) (nonlocalB b). A box flips a coin by the
      // Born rule and collapses the state to what its outcome leaves.
      case 'quantum': {
        const psi0 = stateOf(sc.source);
        return (a, b) => {
          let psi = psi0;
          const box = (who, meas, s) => () => {
            const p = probability(meas(s, PLUS), psi);
            const c = coin(p);
            const before = psi;
            psi = collapse(meas(s, c.o), psi);
            return { who, o: c.o, p, u: c.u, before, after: psi };
          };
          const steps = inOrder(box('A', measA, a), box('B', measB, b));
          return { ...answers(steps), how: { steps, psi: psi0 } };
        };
      }

      // CHSH.PR: two fair coins, drawn again until they meet the
      // constraint: jointAB a b =
      //   liftA2 (,) (localA a) (localB b) `suchThat` prConstraint a b
      case 'pr': return (a, b) => {
        const tries = [];
        for (;;) {
          let x, y;
          if (bobFirst) { y = randomOutcome(); x = randomOutcome(); } else { x = randomOutcome(); y = randomOutcome(); }
          const ok = (x !== y) === (a === A1 && b === B1);
          tries.push({ x, y, ok });
          if (ok) {
            const steps = bobFirst ? [{ who: 'B', o: y }, { who: 'A', o: x }] : [{ who: 'A', o: x }, { who: 'B', o: y }];
            return { x, y, how: { steps, tries } };
          }
        }
      };

      // CHSH.PRState: each box reads its entry of lambda and overwrites
      // both of the other party's entries with its outcome, flipped in the
      // second one when it measured its second setting
      case 'prstate': {
        const samp = sampler(sc);
        return (a, b, i) => {
          const s = samp(i);
          const lam = s.lam.slice();
          const steps = inOrder(
            () => {
              const x = lam[a];
              lam[2] = x; lam[3] = a === A0 ? x : flip(x);
              return { who: 'A', o: x, read: a, wrote: [2, 3], after: lam.slice() };
            },
            () => {
              const y = lam[2 + b];
              lam[0] = y; lam[1] = b === B0 ? y : flip(y);
              return { who: 'B', o: y, read: 2 + b, wrote: [0, 1], after: lam.slice() };
            });
          return { ...answers(steps), how: { steps, lam: s.lam, samp: s.how } };
        };
      }

      // CHSH.BellTable: as CHSH.PRState, with the copies flipped by coins
      // that the box finds in lambda itself: rare u v = both Minus. The
      // coins are read from the state before the write.
      case 'bellstate': {
        const samp = sampler(sc);
        const rare = (u, v) => u === MINUS && v === MINUS;
        const flipWhen = (c, o) => (c ? flip(o) : o);
        return (a, b, i) => {
          const s = samp(i);
          const lam = s.lam.slice();
          const steps = inOrder(
            () => {
              const l = lam.slice();
              const x = l[a];
              let coins;
              if (a === A0) {
                const c = rare(l[1], l[3]);
                lam[2] = x; lam[3] = flipWhen(c, x);
                coins = [{ from: [1, 3], up: c, to: 3 }];
              } else {
                const c0 = rare(l[0], l[2]), c1 = rare(l[0], l[3]);
                lam[2] = flipWhen(c0, x); lam[3] = flipWhen(!c1, x);
                coins = [{ from: [0, 2], up: c0, to: 2 }, { from: [0, 3], up: c1, to: 3 }];
              }
              return { who: 'A', o: x, read: a, wrote: [2, 3], coins, after: lam.slice() };
            },
            () => {
              const l = lam.slice();
              const y = l[2 + b];
              let coins;
              if (b === B0) {
                const c = rare(l[3], l[1]);
                lam[0] = y; lam[1] = flipWhen(c, y);
                coins = [{ from: [3, 1], up: c, to: 1 }];
              } else {
                const c0 = rare(l[2], l[0]), c1 = rare(l[2], l[1]);
                lam[0] = flipWhen(c0, y); lam[1] = flipWhen(!c1, y);
                coins = [{ from: [2, 0], up: c0, to: 0 }, { from: [2, 1], up: c1, to: 1 }];
              }
              return { who: 'B', o: y, read: 2 + b, wrote: [0, 1], coins, after: lam.slice() };
            });
          return { ...answers(steps), how: { steps, lam: s.lam, samp: s.how } };
        };
      }

      default: throw new Error('unknown model ' + sc.model);
    }
  }

  // ------------------------------------------------------------------
  // What the types of a scenario's parts say

  const usesSampler = (model) => model === 'lhv' || model === 'prstate' || model === 'bellstate';
  const hasLambda = (model) => usesSampler(model) || model === 'superdet';
  // the models whose boxes share a state, so that their order can show
  const ordered = (model) => ['shared', 'quantum', 'pr', 'prstate', 'bellstate'].includes(model);

  const IO_SAMPLERS = new Set(['biasedIO', 'fresh', 'peekRandom']);
  const IO_MODELS = new Set(['quantum', 'pr']);

  // The lab effect e: IO as soon as one part needs it, Identity otherwise.
  // runTrialState :: RunTrial Identity (State Shared) fits no IO lab.
  function lab(sc) {
    const io = sc.schedule === 'random'
      || (usesSampler(sc.model) && IO_SAMPLERS.has(sc.sampler))
      || (sc.model === 'superdet' && sc.bad === 'cheatNS')
      || IO_MODELS.has(sc.model);
    return io ? 'IO' : 'Identity';
  }

  const paren = (s) => (/\s/.test(s) ? '(' + s + ')' : s);

  function samplerExpr(sc) {
    if (sc.model === 'superdet') return sc.bad;
    switch (sc.sampler) {
      case 'loophole': return 'biasPlus2Loophole ' + sc.k + ' ' + sc.m;
      case 'blocks': return 'biasPlus2Blocks ' + sc.k + ' ' + sc.m;
      case 'biasedIO': return 'biasedPlus2IO ' + sc.p;
      case 'fresh': return 'fresh uniformIO';
      case 'peekFixed': return 'peek fixedSchedule cheatLam';
      case 'peekRandom': return 'peek randomScheduleIO cheatLam';
      default: return sc.sampler;
    }
  }

  const schedulerExpr = (sc) => (sc.schedule === 'fixed' ? 'fixedSchedule' : 'randomScheduleIO');

  const TRIAL_MONAD = { pure: 'Identity', shared: 'State Shared', clocked: 'Clocked', lhv: 'LHV',
    superdet: 'LHV', quantum: 'Quantum', pr: 'PR', prstate: 'PRHiddenState', bellstate: 'BellHiddenState' };
  const trialMonad = (sc) => TRIAL_MONAD[sc.model];

  function membraneExpr(sc) {
    switch (sc.model) {
      case 'pure': return 'liftIdentity';
      case 'shared': return 'runTrialState';
      case 'clocked': return sc.clock === 'visible' ? 'runTrialClockLoose' : 'runTrialClockTight';
      case 'lhv': return 'runTrialLHV ' + paren(samplerExpr(sc));
      case 'superdet': return 'runTrialSuperdet ' + sc.bad;
      case 'quantum': return sc.source === 'max' ? 'runTrialQuantum' : 'runTrialSource ' + paren(sourceOf(sc.source).expr);
      case 'pr': return 'runTrialPR';
      case 'prstate': return 'runTrialPRHiddenState ' + paren(samplerExpr(sc));
      case 'bellstate': return 'runTrialBellHiddenState ' + paren(samplerExpr(sc));
      default: return '?';
    }
  }

  // ------------------------------------------------------------------
  // The three properties of Section 4, for a scenario.
  //
  // Local and factored belong to the boxes. Blind is decided here for the
  // run: the strategy must be independent of the settings. For a sampler
  // and a scheduler that are both functions of the step, that is checked
  // over one common period; a part that flips coins of its own is
  // independent of everything else.

  function isBlind(sc) {
    if (sc.model === 'superdet') return sc.bad === 'legalAllPlus';
    if (sc.model === 'clocked') return !(sc.clock === 'visible' && sc.schedule === 'fixed');
    if (!usesSampler(sc.model)) return true;
    if (sc.schedule === 'random' || IO_SAMPLERS.has(sc.sampler)) return true;
    const samp = sampler(sc);
    const period = 16 * 4 * Math.max(1, sc.m) * 2;
    const joint = new Map(), byCtx = [0, 0, 0, 0], byLam = new Map();
    for (let i = 0; i < period; i++) {
      const c = i % 4, l = samp(i).lam.join('');
      joint.set(c + l, (joint.get(c + l) || 0) + 1);
      byCtx[c]++; byLam.set(l, (byLam.get(l) || 0) + 1);
    }
    for (const [l, nl] of byLam) for (let c = 0; c < 4; c++) {
      if ((joint.get(c + l) || 0) * period !== nl * byCtx[c]) return false;
    }
    return true;
  }

  function properties(sc) {
    return {
      blind: isBlind(sc),
      local: !['shared', 'prstate', 'bellstate'].includes(sc.model),
      factored: !(sc.model === 'pr' || (sc.model === 'quantum' && sc.source !== '0')),
    };
  }

  // ------------------------------------------------------------------
  // A run: trial at the steps 0 .. n-1, one page each, tallied as it goes
  //
  //   trial sched membrane = do s@(a, b) <- sched
  //                             (x, y)   <- membrane s (jointAB a b)
  //                             pure (Record a b x y)

  class Run {
    constructor(scenario) {
      this.sc = scenarioOf(scenario);
      this.lab = lab(this.sc);
      this.reset();
    }

    // seeded s: the run's own generator, from mkStdGen s
    reset() {
      this.gen = SMGen.mk(this.sc.seed);
      this.scheduler = SCHEDULERS[this.sc.schedule];
      this.membrane = membrane(this.sc);
      this.i = 0;
      this.counts = new Array(16).fill(0);
    }

    get done() { return this.i >= this.sc.n; }

    // one step, with its trace. The generator is this run's, swapped in
    // around the step, so that two runs can interleave.
    step() {
      if (this.done) return null;
      const saved = theStdGen;
      theStdGen = this.gen;
      const i = this.i;
      const s = this.scheduler(i);
      const r = this.membrane(s.a, s.b, i);
      theStdGen = saved;
      this.counts[((s.a << 1) | s.b) * 4 + ((r.x << 1) | r.y)]++;
      this.i++;
      return { i, a: s.a, b: s.b, x: r.x, y: r.y, sched: s.how, how: r.how };
    }

    // many steps at once; returns the last trace
    stepMany(k) {
      const saved = theStdGen;
      theStdGen = this.gen;
      let last = null;
      for (let done = 0; done < k && this.i < this.sc.n; done++) {
        const i = this.i;
        const s = this.scheduler(i);
        const r = this.membrane(s.a, s.b, i);
        this.counts[((s.a << 1) | s.b) * 4 + ((r.x << 1) | r.y)]++;
        this.i++;
        last = { i, a: s.a, b: s.b, x: r.x, y: r.y, sched: s.how, how: r.how };
      }
      theStdGen = saved;
      return last;
    }

    stats() { return stats(this.counts); }
  }

  // ------------------------------------------------------------------
  // The table and both verdicts (CHSH.Experiment, CHSH.NoSignaling)

  const PAIRS = [[PLUS, PLUS], [PLUS, MINUS], [MINUS, PLUS], [MINUS, MINUS]];
  const CONTEXTS = [[A0, B0], [A0, B1], [A1, B0], [A1, B1]];

  // numTrials m a b p: the trials of context (a, b) whose outcomes satisfy p
  function numTrials(counts, a, b, p) {
    let n = 0;
    for (let k = 0; k < 4; k++) if (p(PAIRS[k][0], PAIRS[k][1])) n += counts[((a << 1) | b) * 4 + k];
    return n;
  }
  const anything = () => true;
  const freq = (counts, a, b, p) => numTrials(counts, a, b, p) / numTrials(counts, a, b, anything);

  // correlator m a b = sum [ trialValue xy * freq m a b (== xy) | xy <- outcomePairs ]
  function correlator(counts, a, b) {
    let s = 0;
    for (let k = 0; k < 4; k++) {
      const [x, y] = PAIRS[k];
      s = s + (x === y ? 1 : -1) * freq(counts, a, b, (u, v) => u === x && v === y);
    }
    return s;
  }

  // comparisons: Alice at a, then Bob at b, each as (plus, trials) twice
  function comparisons(counts) {
    const plusA = (a, b) => [numTrials(counts, a, b, (x) => x === PLUS), numTrials(counts, a, b, anything)];
    const plusB = (a, b) => [numTrials(counts, a, b, (x, y) => y === PLUS), numTrials(counts, a, b, anything)];
    return [
      { condition: 'Alice at A0', party: 'A', setting: 0, first: plusA(A0, B0), second: plusA(A0, B1) },
      { condition: 'Alice at A1', party: 'A', setting: 1, first: plusA(A1, B0), second: plusA(A1, B1) },
      { condition: 'Bob at B0', party: 'B', setting: 0, first: plusB(A0, B0), second: plusB(A1, B0) },
      { condition: 'Bob at B1', party: 'B', setting: 1, first: plusB(A0, B1), second: plusB(A1, B1) },
    ];
  }

  // violated: a context never occurred, or the two frequencies are more
  // than four standard errors apart
  function test(c) {
    const [k1, n1] = c.first, [k2, n2] = c.second;
    if (n1 === 0 || n2 === 0) return { violated: true, p1: NaN, p2: NaN, bound: NaN };
    const p1 = k1 / n1, p2 = k2 / n2;
    const p = (k1 + k2) / (n1 + n2);
    const se = Math.sqrt(p * (1 - p) * (1 / n1 + 1 / n2));
    return { violated: Math.abs(p1 - p2) > 4 * se, p1, p2, bound: 4 * se };
  }

  function stats(counts) {
    const corr = CONTEXTS.map(([a, b]) => correlator(counts, a, b));
    // chshOf v = v A0 B0 + v A0 B1 + v A1 B0 - v A1 B1
    const chsh = corr[0] + corr[1] + corr[2] - corr[3];
    const comps = comparisons(counts).map((c) => Object.assign(c, test(c)));
    const total = counts.reduce((s, k) => s + k, 0);
    return { counts: counts.slice(), total, corr, chsh, comparisons: comps,
      signaling: comps.filter((c) => c.violated).map((c) => c.condition) };
  }

  // ------------------------------------------------------------------
  // The separate check of the first version of the code (Separate.hs in
  // paper/general/gen): for each party and each context, an experiment of
  // its own at fixed settings, at the steps 0 .. n-1, with no scheduler.
  // It takes a membrane that ignores the settings.

  function separateCheck(scenario, seed, nSep = 20000, eps = 0.02) {
    const sc = scenarioOf(scenario);
    if (sc.model === 'superdet') return null;
    const saved = theStdGen;
    setSeed(seed);
    const mem = membrane(sc);
    const plus = (party, a, b) => {
      let k = 0;
      for (let i = 0; i < nSep; i++) {
        const r = mem(a, b, i);
        if ((party === 'A' ? r.x : r.y) === PLUS) k++;
      }
      return k / nSep;
    };
    const rows = [];
    for (const a of [A0, A1]) {
      const p1 = plus('A', a, B0), p2 = plus('A', a, B1);
      rows.push({ condition: 'Alice at ' + showA(a), p1, p2, ok: Math.abs(p1 - p2) <= eps });
    }
    for (const b of [B0, B1]) {
      const p1 = plus('B', A0, b), p2 = plus('B', A1, b);
      rows.push({ condition: 'Bob at ' + showB(b), p1, p2, ok: Math.abs(p1 - p2) <= eps });
    }
    theStdGen = saved;
    return { rows, ok: rows.every((r) => r.ok), nSep, eps };
  }

  // ------------------------------------------------------------------

  const DEFAULTS = { model: 'quantum', clock: 'visible', sampler: 'uniformAll', bad: 'cheatLam',
    k: 7, m: 8, p: 0.75, source: 'max', order: 'ab', schedule: 'fixed', seed: 0, n: 80000 };

  function scenarioOf(s) {
    const sc = Object.assign({}, DEFAULTS, s);
    sc.n = Math.max(1, Math.floor(sc.n));
    if (!ordered(sc.model)) sc.order = 'ab';
    // the shared location's membrane is in Identity: no random schedule
    if (sc.model === 'shared') sc.schedule = 'fixed';
    return sc;
  }

  const Bell = {
    SMGen, setSeed, randomInt, randomDouble01,
    A0, A1, B0, B1, PLUS, MINUS, PAIRS, CONTEXTS, showA, showB, sign, flip,
    allLambdas, lambdaAllPlus, lambdaAntiAll, cheatLam,
    SOURCES, sourceOf, stateOf, quantumCHSH, probability, measA, measB,
    Run, stats, separateCheck, scenarioOf, DEFAULTS,
    lab, usesSampler, hasLambda, ordered, properties,
    samplerExpr, schedulerExpr, membraneExpr, trialMonad,
  };

  if (typeof module !== 'undefined' && module.exports) module.exports = Bell;
  else root.Bell = Bell;
})(typeof window !== 'undefined' ? window : globalThis);
