// The Bell Test Bench: the page around engine.js.
//
// The stage is drawn in fixed design coordinates (920 x 476) and scaled to
// its column. A trial is played as a sequence of beats; each beat changes
// what the stage shows, moves tokens, lights the code that runs, and says
// one line. The same view functions draw a finished trial at once, for the
// fast speeds.

(function () {
  'use strict';

  const B = window.Bell;
  const { PAPER_RUNS } = window.Presets;
  const CODE = window.CODE;
  const PAPER = window.PAPER;
  const BV = window.Bundle;

  const $ = (id) => document.getElementById(id);
  const h = (tag, cls, html) => {
    const e = document.createElement(tag);
    if (cls) e.className = cls;
    if (html != null) e.innerHTML = html;
    return e;
  };
  const reduced = matchMedia('(prefers-reduced-motion: reduce)').matches;
  const EASE = 'cubic-bezier(.19, 1, .22, 1)';
  const MINUS = '\u2212';
  const fmtInt = (n) => n.toLocaleString('en-US');
  const fmt3 = (v) => (Number.isFinite(v) ? v.toFixed(3).replace('-', MINUS) : '\u2014');

  // ------------------------------------------------------------------
  // What the page offers

  const MODELS = [
    { id: 'pure', name: 'Pure boxes', group: 'classical',
      sc: { schedule: 'fixed' } },
    { id: 'lhv', name: 'Local hidden variables', group: 'classical',
      sc: { sampler: 'uniformAll', schedule: 'random' } },
    { id: 'clocked', name: 'Clocked boxes', group: 'blind',
      sc: { clock: 'visible', schedule: 'fixed' } },
    { id: 'superdet', name: 'Superdeterminism', group: 'blind',
      sc: { bad: 'cheatLam', schedule: 'random' } },
    { id: 'quantum', name: 'Quantum boxes', group: 'factored',
      sc: { source: 'max', schedule: 'fixed' } },
    { id: 'pr', name: 'PR boxes', group: 'factored',
      sc: { schedule: 'fixed' } },
    { id: 'shared', name: 'Shared location', group: 'local',
      sc: { schedule: 'fixed' } },
    { id: 'prstate', name: 'PR box from a hidden state', short: 'PR box, hidden state', group: 'local',
      sc: { sampler: 'uniformAll', schedule: 'fixed' } },
    { id: 'bellstate', name: 'Bell table from a hidden state', short: 'Bell table, hidden state', group: 'local',
      sc: { sampler: 'uniformBlocks', schedule: 'fixed' } },
  ];
  const GROUPS = [
    ['classical', 'blind \u00b7 local \u00b7 factored'],
    ['blind', 'not blind'],
    ['factored', 'not factored'],
    ['local', 'not local'],
  ];
  const SAMPLERS = ['plus2', 'minus2', 'altExtrema', 'uniformAll', 'uniformBlocks', 'loophole', 'blocks',
    'biasedIO', 'fresh', 'peekFixed', 'peekRandom'];
  const BAD_SAMPLERS = ['cheatLam', 'legalAllPlus', 'cheatNS'];

  // The speed slider runs from 0 to 100, in three zones. Up to 50 a trial is
  // played beat by beat, from an eighth of the normal pace to four times it
  // (the normal pace is at 30, where the page opens);
  // then whole trials are shown one after the other; then the table grows
  // by batches of trials, up to all at once.
  const SPEED_DETAIL = 50, SPEED_FLASH = 64, SPEED_DEFAULT = 30;
  function speedOf(v) {
    if (v <= SPEED_DETAIL) {
      const k = 0.125 * Math.pow(2, v / 10);
      return { mode: 'detail', zone: 0, k, label: `${k < 1 ? k.toFixed(2) : k.toFixed(1)}\u00d7 pace` };
    }
    if (v <= SPEED_FLASH) {
      const rate = 3 * Math.pow(40 / 3, (v - SPEED_DETAIL - 1) / (SPEED_FLASH - SPEED_DETAIL - 1));
      return { mode: 'flash', zone: 1, gap: 1000 / rate, label: `${Math.round(rate)} trials / s` };
    }
    if (v < 100) {
      const per = Math.max(1, Math.round(Math.pow(2000, (v - SPEED_FLASH - 1) / (99 - SPEED_FLASH - 1))));
      return { mode: 'batch', zone: 2, per, label: `${fmtInt(per * 60)} trials / s` };
    }
    return { mode: 'batch', zone: 2, per: 8000, label: 'all at once' };
  }

  const PROPS = [
    { id: 'blind', what: 'The strategy of the boxes is drawn without seeing the settings.',
      code: 'liftA2 (,) sched samp', zone: ['n-sched', 'n-samp'] },
    { id: 'local', what: 'Given the strategy, neither box\u2019s outcome depends on the other party\u2019s setting.',
      code: 'localA :: ASetting -> t Outcome', zone: ['box-a', 'box-b'] },
    { id: 'factored', what: 'Given the strategy and the settings, the two outcomes are independent.',
      code: 'liftA2 (,) (localA a) (localB b)', zone: ['box-a', 'medium', 'box-b'] },
  ];

  // why a property fails in the scenario at hand
  function whyNot(prop, sc) {
    if (prop === 'blind') {
      if (sc.model === 'superdet') return 'Here the sampler is handed the settings.';
      if (sc.model === 'clocked') return 'Here the boxes read the step, which also picks the context.';
      if (sc.sampler === 'peekFixed') return 'Here the sampler runs the scheduler again at the same step.';
      return 'Here one step picks both the context and the strategy.';
    }
    if (prop === 'local') {
      return sc.model === 'shared' ? 'Here Alice\u2019s box writes her setting where Bob\u2019s box reads it.'
        : 'Here each box rewrites the entries of \u03bb that the other box reads.';
    }
    return sc.model === 'pr' ? 'Here only the pairs of outcomes that meet the constraint are kept.'
      : 'Here the first measurement collapses the state that the second one measures.';
  }

  // ------------------------------------------------------------------
  // State

  const S = {
    sc: null, run: null, last: null, sep: null, preset: null,
    playing: false, speed: SPEED_DEFAULT, loopId: 0, seq: null, scale: 1, frame: 0, sepTimer: 0,
    sx: 460,          // where the scheduler stands: in the middle, or left of a sampler
  };

  const errors = [];
  window.addEventListener('error', (e) => errors.push(String(e.message)));
  window.addEventListener('unhandledrejection', (e) => errors.push(String(e.reason && e.reason.stack || e.reason)));

  // the paper's run with these parts, if there is one
  function presetOf(sc) {
    const same = (p) => {
      const q = B.scenarioOf(p.sc);
      if (q.model !== sc.model || q.schedule !== sc.schedule) return false;
      if (sc.model === 'clocked' && q.clock !== sc.clock) return false;
      if (B.usesSampler(sc.model) && q.sampler !== sc.sampler) return false;
      if (sc.model === 'superdet' && q.bad !== sc.bad) return false;
      if (sc.model === 'quantum' && q.source !== sc.source) return false;
      return true;
    };
    return PAPER_RUNS.find(same) || null;
  }

  // ------------------------------------------------------------------
  // Small pieces of the stage

  const setChip = (party, s, sm) => h('span', `set ${party}${sm ? ' sm' : ''}`, party === 'a' ? B.showA(s) : B.showB(s));
  const oc = (party, o, size) => h('span', `oc ${party} ${o === B.PLUS ? 'plus' : 'minus'}${size ? ' ' + size : ''}`, B.sign(o));
  const lamTok = (lam) => {
    const t = h('span', 'lamtok');
    lam.forEach((o, k) => { if (k === 2) t.append(h('span', 'sep')); t.append(oc(k < 2 ? 'a' : 'b', o, 'xs')); });
    return t;
  };

  const stage = $('stage'), over = $('over'), under = $('under');

  // the centre of an element, in the stage's coordinates
  function at(el, fx = 0.5, fy = 0.5) {
    const r = el.getBoundingClientRect(), s = stage.getBoundingClientRect();
    return [(r.left - s.left + r.width * fx) / S.scale, (r.top - s.top + r.height * fy) / S.scale];
  }

  const tf = (x, y, s = 1) => `translate(${x}px, ${y}px) translate(-50%, -50%) scale(${s})`;
  function tok(layer, node, p) {
    const t = h('div', 'tok');
    t.append(node);
    layer.append(t);
    t.style.transform = tf(p[0], p[1]);
    return t;
  }

  // ------------------------------------------------------------------
  // A sequence of animations that can be cancelled as one

  const CANCEL = { cancelled: true };

  // Every wait is an animation too, so that the whole sequence has one
  // clock: its rate can change while it runs, and it can be paused. A beat
  // is where a new step of the trial begins; with holdNext set, the
  // sequence pauses there.
  class Seq {
    constructor(rate) {
      this.rate = rate; this.dead = false; this.paused = false; this.holdNext = false;
      this.anims = new Set(); this.gate = null; this.open = null;
    }
    check() { if (this.dead) throw CANCEL; }
    setRate(rate) { this.rate = rate; for (const a of this.anims) a.updatePlaybackRate(rate); }
    pause() {
      if (this.paused || this.dead) return;
      this.paused = true;
      this.gate = new Promise((r) => { this.open = r; });
      for (const a of this.anims) a.pause();
      held(true);
    }
    resume() {
      if (!this.paused) return;
      this.paused = false;
      const open = this.open;
      this.gate = null; this.open = null;
      for (const a of this.anims) a.play();
      held(false);
      open();
    }
    async beat() {
      this.check();
      if (this.holdNext) { this.holdNext = false; this.pause(); }
      while (this.gate) await this.gate;
      this.check();
    }
    wait(ms) { return this.anim($('fx'), null, ms, 'linear'); }
    async anim(el, frames, ms, easing = EASE) {
      this.check();
      while (this.gate) { await this.gate; this.check(); }
      const a = el.animate(frames, { duration: Math.max(1, ms), easing, fill: 'backwards' });
      a.playbackRate = this.rate;
      this.anims.add(a);
      try { await a.finished; } catch (e) { throw CANCEL; } finally { this.anims.delete(a); }
      this.check();
    }
    // move a token along points; its scale and opacity go from (s0, o0) to (s1, o1)
    fly(t, pts, ms, o = {}) {
      const { s0 = 1, s1 = 1, o0 = 1, o1 = 1 } = o;
      const n = pts.length - 1;
      const frames = pts.map((p, i) => ({
        transform: tf(p[0], p[1], s0 + (s1 - s0) * (i / n)), opacity: o0 + (o1 - o0) * (i / n) }));
      t.style.transform = frames[n].transform;
      t.style.opacity = frames[n].opacity;
      return this.anim(t, frames, ms, o.easing);
    }
    // a token sinks into the pane at inX, travels behind the glass as a
    // glow, and comes out at outX, on the side of the point `to`
    async through(t, from, inX, outX, to, ms, hue) {
      const edge = (p) => (p[1] < PANE.mid ? PANE.top + 10 : PANE.bot - 10);
      await this.fly(t, [from, [inX, edge(from)]], ms * 0.3, { s1: 0.5, o1: 0, easing: 'ease-in' });
      const g = h('div', 'glow');
      g.style.setProperty('--hue', hue);
      under.append(g);
      const span = Math.abs(outX - inX);
      await this.anim(g, [
        { transform: tf(inX, PANE.mid, 0.6), opacity: 0 },
        { transform: tf(inX + (outX - inX) * 0.15, PANE.mid), opacity: 0.95, offset: 0.2 },
        { transform: tf(inX + (outX - inX) * 0.85, PANE.mid), opacity: 0.95, offset: 0.8 },
        { transform: tf(outX, PANE.mid, 0.6), opacity: 0 },
      ], ms * (span > 40 ? 0.4 : 0.18), 'ease-in-out');
      g.remove();
      await this.fly(t, [[outX, edge(to)], to], ms * 0.3, { s0: 0.5, o0: 0 });
    }
    cancel() {
      this.dead = true;
      for (const a of this.anims) a.cancel();
      const open = this.open;
      this.gate = null; this.open = null;
      if (open) open();
      held(false);
    }
  }

  // a trial stands still between two beats
  function held(on) { $('transport').classList.toggle('held', on); document.body.classList.toggle('held', on); }

  const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
  const nextFrame = () => new Promise((r) => requestAnimationFrame(r));

  // ------------------------------------------------------------------
  // Wires

  const PANE = { top: 190, mid: 217, bot: 244 };
  const STAGE_H = 476, BOX_TOP = 280, GATE_X = 620;
  const PT = {};          // named points of the stage, filled in by layout()
  const WIRE = {};
  const NS = 'http://www.w3.org/2000/svg';

  function drawWires() {
    const svg = $('wires');
    svg.replaceChildren();
    const add = (id, d, cls) => {
      const p = document.createElementNS(NS, 'path');
      p.setAttribute('d', d);
      p.setAttribute('class', 'wire ' + (cls || ''));
      svg.append(p);
      WIRE[id] = p;
    };
    const v = (x, y0, y1) => `M${x} ${y0}L${x} ${y1}`;
    const sx = S.sx;
    add('step-sched', sx === 460 ? v(460, 46, 70) : `M428 44C428 62 ${sx} 50 ${sx} 70`);
    add('step-samp', 'M492 44C492 62 620 50 620 70');
    add('step-pane', `M526 30C${GATE_X - 30} 30 ${GATE_X} 44 ${GATE_X} 80L${GATE_X} ${PANE.top}`);
    add('sched', v(sx, 162, PANE.top));
    add('samp', v(620, 162, PANE.top), 'w-lam');
    add('bad', v(572, PANE.top, 162), 'w-bad');
    add('a', v(PT.aIn[0], PANE.bot, BOX_TOP), 'w-a');
    add('b', v(PT.bIn[0], PANE.bot, BOX_TOP), 'w-b');
    add('med', v(460, PANE.bot, BOX_TOP), 'w-lam');
    add('x', v(PT.aOut[0], BOX_TOP, PANE.bot), 'w-a');
    add('y', v(PT.bOut[0], BOX_TOP, PANE.bot), 'w-b');
    add('page', v(PT.page[0], PANE.top, 146));
  }

  const SAMPLER_READS_STEP = new Set(['altExtrema', 'uniformAll', 'uniformBlocks', 'loophole', 'blocks', 'peekFixed']);

  // which wires the scenario has, and which only stand for a part that
  // could read the step and does not
  function wireStates() {
    const sc = S.sc, m = sc.model, lam = B.hasLambda(m);
    const state = (id, on, off) => {
      WIRE[id].classList.toggle('gone', !on);
      WIRE[id].classList.toggle('off', !!off);
      WIRE[id].classList.remove('live');
    };
    state('step-sched', true, sc.schedule !== 'fixed');
    state('step-samp', lam, !(B.usesSampler(m) && SAMPLER_READS_STEP.has(sc.sampler)));
    state('step-pane', m === 'clocked', sc.clock !== 'visible');
    state('sched', true);
    state('samp', lam);
    state('bad', m === 'superdet' && sc.bad !== 'legalAllPlus');
    state('a', true); state('b', true); state('x', true); state('y', true); state('page', true);
    state('med', lam || m === 'quantum' || m === 'shared' || m === 'clocked', m === 'clocked' && sc.clock !== 'visible');
    WIRE.med.classList.toggle('w-lam', lam);
  }

  function live(ids, on = true) {
    for (const id of ids) WIRE[id].classList.toggle('live', on && !WIRE[id].classList.contains('gone'));
  }
  const quiet = () => { for (const id in WIRE) WIRE[id].classList.remove('live'); };

  // ------------------------------------------------------------------
  // The medium between the boxes: what the trial monad lets them share

  const M = {};   // the medium's own view functions, set by buildMedium

  const LCELL_X = [46, 104, 216, 274];
  const LAM_NAMES = ['a0', 'a1', 'b0', 'b1'];

  function buildMedium() {
    const sc = S.sc, m = sc.model, med = $('medium');
    med.replaceChildren();
    for (const k of Object.keys(M)) delete M[k];
    const card = (title, type) => {
      const c = h('div', 'med');
      c.append(h('div', 'med-head', `<span class="med-title"><b>${title}</b><code>${type}</code></span>`));
      med.append(c);
      return c;
    };

    if (B.hasLambda(m)) {
      const c = card('\u03bb', B.usesSampler(m) && m !== 'lhv' ? 'State Lambda' : 'Reader Lambda');
      const cells = h('div', 'lam-cells');
      cells.append(h('i', 'lam-mid'));
      const cell = LAM_NAMES.map((name, k) => {
        const e = h('div', `lcell ${k < 2 ? 'a' : 'b'}`, `<span class="oslot"></span><code>${name}</code>`);
        e.style.left = LCELL_X[k] + 'px';
        e.firstChild.style.cssText = 'width:28px;height:28px;margin:0;background:rgba(52,73,86,.06)';
        cells.append(e);
        return e;
      });
      const note = h('div', 'lam-note');
      c.append(cells, note);
      let shown = null;
      M.cell = (k) => cell[k];
      // show a strategy; marks: { read, wrote: [..], coin: [..] }
      M.lam = (lam, marks = {}) => {
        cell.forEach((e, k) => {
          const slot = e.firstChild;
          const changed = shown && lam && shown[k] !== lam[k];
          slot.replaceChildren();
          if (lam) slot.append(oc(k < 2 ? 'a' : 'b', lam[k], 'sm'));
          e.classList.toggle('read', marks.read === k);
          e.classList.toggle('wrote', !!(marks.wrote && marks.wrote.includes(k)));
          e.classList.toggle('coin', !!(marks.coin && marks.coin.includes(k)));
          e.classList.remove('turn');
          if (changed && marks.turn) { void e.offsetWidth; e.classList.add('turn'); }
        });
        shown = lam ? lam.slice() : null;
      };
      M.note = (text) => { note.textContent = text || ''; note.classList.toggle('on', !!text); };
      M.idle = () => { M.lam(null); M.note(''); };
      M.final = (tr) => {
        const steps = tr.how.steps, last = steps[steps.length - 1];
        M.lam(last.after || tr.how.lam, last.after ? { wrote: last.wrote } : {});
        M.note('');
      };
    } else if (m === 'quantum') {
      const c = card('\u03c8', 'StateT Vector IO');
      const idx = B.SOURCES.findIndex((s) => s.key === sc.source);
      const theta = h('label', 'theta', `<code>\u03b8 = ${B.SOURCES[idx].label}</code><input type="range" id="theta" min="0" max="${B.SOURCES.length - 1}" step="1" value="${idx}" aria-label="Source angle theta">`);
      c.firstChild.append(theta);
      theta.lastChild.addEventListener('change', (e) => apply({ source: B.SOURCES[+e.target.value].key }));
      theta.lastChild.addEventListener('input', (e) => { theta.firstChild.textContent = '\u03b8 = ' + B.SOURCES[+e.target.value].label; });
      const psi = h('div', 'psi');
      psi.append(h('i', 'psi-axis'));
      const bars = ['00', '01', '10', '11'].map((name, k) => {
        const col = h('div', 'psi-col', `<i class="psi-bar"></i><code>|${name}\u27e9</code>`);
        col.style.left = (k + 0.5) * 25 + '%';
        psi.append(col);
        return col.firstChild;
      });
      c.append(psi);
      M.psi = (vec, flash) => {
        vec.forEach((a, k) => {
          const px = Math.abs(a) * 42;
          bars[k].style.height = px + 'px';
          bars[k].style.top = (a < 0 ? 44 : 44 - px) + 'px';
          bars[k].classList.toggle('neg', a < 0);
        });
        if (flash) { psi.classList.add('flash'); setTimeout(() => psi.classList.remove('flash'), 220); }
      };
      M.idle = () => M.psi(B.stateOf(sc.source));
      M.final = (tr) => M.psi(tr.how.steps[1].after);
    } else if (m === 'shared') {
      const c = card('s', 'State Shared');
      const box = h('div', 'cellbox');
      c.append(box);
      M.el = box;
      M.cellv = (v, mark) => {
        box.innerHTML = v == null ? '<span class="nothing">Nothing</span>' : `Just ${B.showA(v)}`;
        box.classList.toggle('wrote', mark === 'wrote');
        box.classList.toggle('read', mark === 'read');
      };
      M.idle = () => M.cellv(null);
      M.final = (tr) => { const w = tr.how.steps.find((s) => s.who === 'A'); M.cellv(w.wrote); };
    } else if (m === 'clocked') {
      const c = card('i', 'Reader Int');
      const dial = h('div', 'dial', '<i></i><i></i><i></i><i></i><span class="hand"></span><span class="hub"></span>');
      const num = h('div', 'dial-num');
      c.append(dial, num);
      M.el = dial;
      let turns = 0;
      M.dial = (i, mark) => {
        if (i == null) { num.textContent = ''; dial.classList.remove('read'); return; }
        // the hand only moves forward
        const want = i % 4;
        turns += ((want - (turns % 4)) + 4) % 4;
        dial.querySelector('.hand').style.transform = `rotate(${turns * 90}deg)`;
        num.textContent = `${fmtInt(i)} mod 4 = ${want}`;
        dial.classList.toggle('read', mark === 'read');
        dial.classList.toggle('stuck', sc.clock !== 'visible');
      };
      M.idle = () => M.dial(null);
      M.final = (tr) => M.dial(tr.how.clock);
    } else if (m === 'pr') {
      const c = card('x \u2260 y', 'IO, suchThat');
      const gate = h('div', 'gatebox', 'x \u2260 y &nbsp;\u21d4&nbsp; (A1, B1)');
      const tries = h('div', 'tries');
      c.append(gate, tries);
      M.gate = (state) => { gate.classList.remove('ok', 'no'); if (state) { void gate.offsetWidth; gate.classList.add(state); } };
      M.tries = (list) => {
        tries.replaceChildren();
        for (const t of list.slice(-6)) {
          const e = h('span', 'try ' + (t.ok ? 'ok' : 'no'));
          e.append(oc('a', t.x, 'xs'), oc('b', t.y, 'xs'));
          tries.append(e);
        }
      };
      M.idle = () => { M.gate(null); M.tries([]); };
      M.final = (tr) => { M.gate('ok'); M.tries(tr.how.tries); };
    } else {
      med.append(h('div', 'med none'));
      M.idle = () => {};
      M.final = () => {};
    }
    M.idle();
  }

  // ------------------------------------------------------------------
  // The view of one trial

  const V = {
    clear() {
      over.replaceChildren();
      under.replaceChildren();
      quiet();
      for (const p of ['a', 'b']) {
        $('slot-' + p).replaceChildren();
        $('out-' + p).replaceChildren();
        $('op-' + p).textContent = '';
        $('pbar-' + p).className = 'pbar';
        $('box-' + p).classList.remove('act');
      }
      $('ctx-grid').querySelectorAll('i').forEach((e) => e.classList.remove('on'));
      $('lam-grid').classList.add('idle');
      $('page-slots').querySelectorAll('i').forEach((e) => e.replaceChildren());
      for (const id of ['n-sched', 'n-samp', 'pane']) $(id).classList.remove('lit');
      M.idle();
      BV.set(null);
      bsay('');
      Now.set(null);
    },
    step(i) { $('step-num').textContent = fmtInt(i); },
    ctx(a, b) {
      $('ctx-grid').querySelectorAll('i').forEach((e, k) => e.classList.toggle('on', k === ((a << 1) | b)));
    },
    sampler(lam) {
      const idx = B.allLambdas.findIndex((l) => l.join() === lam.join());
      const g = $('lam-grid');
      g.classList.remove('idle');
      g.querySelectorAll('i').forEach((e, k) => e.classList.toggle('on', k === idx));
    },
    setting(P, s, pop) {
      const p = P.toLowerCase(), c = setChip(p, s);
      if (pop) c.classList.add('pop');
      $('slot-' + p).replaceChildren(c);
    },
    outcome(P, o, pop) {
      const p = P.toLowerCase();
      if (o == null) { $('out-' + p).replaceChildren(); return; }
      const c = oc(p, o);
      if (pop) c.classList.add('pop');
      $('out-' + p).replaceChildren(c);
    },
    op(P, text) { $('op-' + P.toLowerCase()).textContent = text; },
    pbar(P, p, u) {
      const e = $('pbar-' + P.toLowerCase());
      e.classList.add('on');
      e.firstChild.style.width = p * 100 + '%';
      if (u != null) { e.lastChild.style.left = u * 100 + '%'; e.classList.add('drawn'); }
    },
    page(tr, upTo = 4) {
      const slots = $('page-slots').children;
      const parts = [setChip('a', tr.a, true), setChip('b', tr.b, true), oc('a', tr.x, 'sm'), oc('b', tr.y, 'sm')];
      parts.forEach((e, k) => { if (k < upTo) slots[k].replaceChildren(e); });
    },
  };

  // what a box computes, in a few characters of code
  function opText(st, tr) {
    const m = S.sc.model, A = st.who === 'A';
    const setting = A ? B.showA(tr.a) : B.showB(tr.b);
    switch (m) {
      case 'pure': return `${setting} \u21a6 ${B.sign(st.o)}`;
      case 'shared': return A ? `write ${setting}` : `read ${st.read == null ? 'Nothing' : B.showA(st.read)}`;
      case 'clocked': return A ? 'pure Plus' : `i mod 4 = ${st.read % 4}`;
      case 'lhv': case 'superdet': return `asks ${LAM_NAMES[st.read]}`;
      case 'prstate': case 'bellstate': return `gets ${LAM_NAMES[st.read]}`;
      case 'quantum': return `p(+) = ${st.p.toFixed(3)}`;
      case 'pr': return 'fair coin';
      default: return '';
    }
  }

  // a finished trial, at once
  function showTrial(tr) {
    const sc = S.sc;
    over.replaceChildren();
    under.replaceChildren();
    V.step(tr.i);
    V.ctx(tr.a, tr.b);
    if (B.hasLambda(sc.model)) V.sampler(tr.how.lam);
    V.setting('A', tr.a); V.setting('B', tr.b);
    for (const st of tr.how.steps) {
      V.op(st.who, opText(st, tr));
      V.outcome(st.who, st.o);
      if (sc.model === 'quantum') V.pbar(st.who, st.p, st.u);
    }
    M.final(tr);
    V.page(tr);
    BV.set(null);
    BV.set(bundleOf(tr), true);
    bsay('');
    Now.set(tr, tr.x, tr.y);
  }

  // what the bundle shows of a finished trial
  function bundleOf(tr) {
    const m = S.sc.model, steps = tr.how.steps, last = steps[steps.length - 1];
    const v = { ctx: [tr.a, tr.b] };
    if (B.hasLambda(m)) {
      v.lam = last.after || tr.how.lam;
      if (last.after) v.ghost = tr.how.lam;
    }
    v.x = tr.x; v.y = tr.y;
    v.first = steps[0].who;
    if (m === 'shared') v.signal = true;
    return v;
  }

  // ------------------------------------------------------------------
  // The caption and the code

  const cap = $('caption');
  const say = (html) => { cap.innerHTML = html || '&nbsp;'; };
  // the line under the bundle
  const bcap = $('bn-cap');
  let bcapNow = '';
  const bsay = (html) => { if ((html || '') !== bcapNow) { bcapNow = html || ''; bcap.innerHTML = html || '&nbsp;'; } };
  const bname = (k) => (k < 2 ? ca(k) : cb(k - 2));
  // the trial at hand, over the bundle: the settings, then the outcomes as they come
  const Now = {
    key: '',
    set(tr, x = null, y = null) {
      const key = tr ? [tr.a, tr.b, x, y].join() : '';
      if (key === Now.key) return;
      const host = $('bn-now'), pop = !!tr && Now.key !== '';
      const was = Now.key.split(',');
      Now.key = key;
      host.replaceChildren();
      if (!tr) return;
      const out = (p, o, k) => {
        if (o == null) return h('span', 'wait');
        const e = oc(p, o);
        if (pop && was[k] !== String(o)) e.classList.add('pop');
        return e;
      };
      host.append(setChip('a', tr.a), setChip('b', tr.b), h('span', 'to', '\u2192'), out('a', x, 2), out('b', y, 3));
    },
  };
  const ca = (a) => `<span class="ca">${B.showA(a)}</span>`;
  const cb = (b) => `<span class="cb">${B.showB(b)}</span>`;
  const ctxText = (a, b) => `(${ca(a)}, ${cb(b)})`;
  const sg = (P, o) => `<span class="c${P.toLowerCase()}">${B.sign(o)}</span>`;

  function samplerCaption(tr) {
    const sc = S.sc, how = tr.how.samp, expr = B.samplerExpr(sc), lam = '<span class="cl">\u03bb</span>';
    switch (how.kind) {
      case 'cycle': return `${expr} \u00b7 ${how.blocks ? `(${fmtInt(tr.i)} div 4)` : fmtInt(tr.i)} mod 16 = ${how.idx} \u2192 ${lam}`;
      case 'step': return `${expr} reads the step \u2192 ${lam}`;
      case 'coin': case 'fresh': return `${expr} \u00b7 one draw \u2192 ${lam}`;
      case 'peek': return `${expr} runs the scheduler itself: ${ctxText(how.a, how.b)} \u2192 ${lam}`;
      case 'bad': return `${expr} is handed ${ctxText(tr.a, tr.b)} \u2192 ${lam}`;
      default: return `${expr} \u2192 ${lam}`;
    }
  }

  function boxCaption(st, tr) {
    const m = S.sc.model, A = st.who === 'A', who = A ? 'Alice' : 'Bob';
    const out = sg(st.who, st.o);
    switch (m) {
      case 'pure': return `${who} \u00b7 a function of ${A ? ca(tr.a) : cb(tr.b)} \u2192 ${out}`;
      case 'shared': return A ? `Alice \u00b7 writes ${ca(tr.a)} to the location \u2192 ${out}`
        : `Bob \u00b7 reads ${st.read == null ? 'Nothing' : 'Just ' + ca(st.read)} \u2192 ${out}`;
      case 'clocked': return A ? `Alice \u00b7 always ${out}`
        : `Bob \u00b7 reads the clock, ${fmtInt(st.read)} mod 4 = ${st.read % 4} \u2192 ${out}`;
      case 'lhv': case 'superdet': return `${who} \u00b7 reads ${LAM_NAMES[st.read]} \u2192 ${out}`;
      case 'prstate': return `${who} \u00b7 reads ${LAM_NAMES[st.read]} \u2192 ${out}, then writes ${st.wrote.map((k) => LAM_NAMES[k]).join(' ')}`;
      case 'bellstate': return `${who} \u00b7 reads ${LAM_NAMES[st.read]} \u2192 ${out}, then writes ${st.wrote.map((k) => LAM_NAMES[k]).join(' ')}`
        + (st.coins.some((c) => c.up) ? ', a coin came up' : '');
      case 'quantum': return `${who} \u00b7 p(+) = ${st.p.toFixed(3)}, draws ${st.u.toFixed(3)} \u2192 ${out}, \u03c8 collapses`;
      default: return '';
    }
  }

  // Haskell, lightly coloured
  const KEYWORDS = new Set(['instance', 'where', 'do', 'if', 'then', 'else', 'case', 'of', 'let', 'in',
    'newtype', 'data', 'type', 'deriving', 'class', 'forall']);
  function paint(line) {
    const esc = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
    const head = /^([a-z][\w']*)(?=(, [a-z][\w']*)* (::|[^=]*=))/.exec(line);
    const re = /("(?:[^"\\]|\\.)*")|([A-Za-z_][\w']*)|(\d+(?:\.\d+)?)|([-+*/<>=|&$.:\\!@^~]+|`\w+`)|([\s\S])/g;
    let out = '', m, first = true;
    while ((m = re.exec(line))) {
      const [all, str, word, num, opr] = m;
      if (str) out += `<span class="hn">${esc(all)}</span>`;
      else if (word) {
        if (KEYWORDS.has(word)) out += `<span class="hk">${word}</span>`;
        else if (/^[A-Z]/.test(word)) out += `<span class="ht">${word}</span>`;
        else if (first && head && word === head[1]) out += `<span class="hd">${word}</span>`;
        else out += word;
        first = false;
      } else if (num) out += `<span class="hn">${num}</span>`;
      else if (opr) out += `<span class="ho">${esc(all)}</span>`;
      else out += esc(all);
    }
    return out || ' ';
  }

  const Code = {
    lines: {},       // snippet id -> its line elements
    blocks: {},      // snippet id -> its highlight blocks
    snips: {},       // snippet id -> its element
    build() {
      const sc = S.sc, m = sc.model;
      const samplerSnips = {
        plus2: ['lhv.plus2'], uniformAll: ['lhv.plus2'], minus2: ['lhv.minus2'], altExtrema: ['lhv.minus2'],
        loophole: ['lhv.bias'], blocks: ['lhv.bias'], uniformBlocks: ['lhv.uniformBlocks'],
        biasedIO: ['lhv.biased'], fresh: ['lhv.fresh'], peekFixed: ['sd.peek', 'sd.cheatLam'], peekRandom: ['sd.peek', 'sd.cheatLam'],
      };
      const badSnips = { cheatLam: ['sd.cheatLam'], legalAllPlus: ['sd.legal'], cheatNS: ['sd.cheatNS'] };
      const exp = ['exp.trial', sc.schedule === 'fixed' ? 'exp.fixed' : 'exp.random',
        ...(B.usesSampler(m) ? samplerSnips[sc.sampler] : m === 'superdet' ? badSnips[sc.bad] : [])];
      const mem = { pure: ['id.run'], shared: ['shared.run'],
        clocked: [sc.clock === 'visible' ? 'clocked.loose' : 'clocked.tight'], lhv: ['lhv.run'],
        superdet: ['sd.run', 'lhv.run'], quantum: ['q.run'], pr: ['pr.run'], prstate: ['prs.run'], bellstate: ['bell.run'] }[m];
      const boxes = { pure: ['id.instance'], shared: ['shared.instance'], clocked: ['clocked.instance'],
        lhv: ['lhv.instance'], superdet: ['lhv.instance'], quantum: ['q.instance', 'q.nonlocal'],
        pr: ['pr.instance', 'pr.constraint'], prstate: ['prs.instance'], bellstate: ['bell.instance', 'bell.coins'] }[m];
      const cards = [
        ['experiment', `Exp ${B.lab(sc)}`, exp],
        ['membrane', `RunTrial ${B.lab(sc)} ${B.trialMonad(sc).includes(' ') ? '(' + B.trialMonad(sc) + ')' : B.trialMonad(sc)}`, mem],
        ['trial', `TrialModel ${B.trialMonad(sc).includes(' ') ? '(' + B.trialMonad(sc) + ')' : B.trialMonad(sc)}`, boxes],
      ];
      const host = $('code');
      host.replaceChildren();
      Code.lines = {}; Code.blocks = {}; Code.snips = {};
      for (const [name, type, ids] of cards) {
        const card = h('article', 'codecard glass');
        card.append(h('header', '', `<span class="eyebrow">${name}</span><code>${type}</code>`));
        for (const id of ids) {
          const snip = h('div', 'snip');
          snip.title = CODE[id].file;
          const pre = h('pre');
          Code.blocks[id] = [];
          Code.snips[id] = snip;
          Code.lines[id] = CODE[id].lines.map((text) => {
            const ln = h('span', 'ln', paint(text));
            ln.dataset.text = text;
            pre.append(ln);
            return ln;
          });
          snip.append(pre);
          card.append(snip);
        }
        host.append(card);
      }
    },
    // light the clause that starts at the first line matching each
    // [snippet, regex]: that line and the more indented lines under it
    // 'who' tints the highlight: 'a', 'b', 'lam', or nothing for the experiment
    light(specs, who) {
      const lit = {};
      for (const [id, re] of specs || []) {
        const lines = Code.lines[id];
        if (!lines) continue;
        const k = lines.findIndex((ln) => re.test(ln.dataset.text));
        if (k < 0) continue;
        const indent = (ln) => (ln.dataset.text.trim() ? /^\s*/.exec(ln.dataset.text)[0].length : 99);
        const set = lit[id] || (lit[id] = new Set());
        set.add(k);
        for (let j = k + 1; j < lines.length && indent(lines[j]) > indent(lines[k]); j++) {
          if (lines[j].dataset.text.trim()) set.add(j);
        }
      }
      const cards = new Set();
      for (const id in Code.lines) {
        const lines = Code.lines[id], set = lit[id], snip = Code.snips[id], pool = Code.blocks[id];
        lines.forEach((ln, k) => ln.classList.toggle('on', !!set && set.has(k)));
        snip.classList.toggle('live', !!set);
        if (set) cards.add(snip.parentNode);
        // one block of glass behind each run of lit lines; it slides to
        // where the next clause is
        const runs = [];
        if (set) {
          for (const k of [...set].sort((x, y) => x - y)) {
            const r = runs[runs.length - 1];
            // a blank line between two lit lines does not split a run
            if (r && lines.slice(r[1] + 1, k).every((ln) => !ln.dataset.text.trim())) r[1] = k; else runs.push([k, k]);
          }
        }
        runs.forEach(([k0, k1], n) => {
          let blk = pool[n];
          if (!blk) {
            blk = pool[n] = h('i', 'hl');
            lines[0].parentNode.prepend(blk);
            // a new block starts where the last one was, or at its own place
            blk.style.transform = `translateY(${lines[k0].offsetTop}px)`;
            void blk.offsetWidth;
          }
          const top = lines[k0].offsetTop, height = lines[k1].offsetTop + lines[k1].offsetHeight - top;
          const moved = blk.dataset.at !== `${top}:${height}` || !blk.classList.contains('on');
          blk.dataset.at = `${top}:${height}`;
          blk.style.transform = `translateY(${top}px)`;
          blk.style.height = height + 'px';
          blk.classList.add('on');
          if (moved) { blk.classList.remove('sweep'); void blk.offsetWidth; blk.classList.add('sweep'); }
        });
        for (let n = runs.length; n < pool.length; n++) pool[n].classList.remove('on', 'sweep');
      }
      for (const card of $('code').children) {
        const on = cards.has(card);
        card.classList.toggle('live', on);
        if (on) card.dataset.who = who || '';
      }
    },
  };

  const schedSpec = (tr) => (S.sc.schedule === 'fixed'
    ? ['exp.fixed', new RegExp('^\\s+' + (tr.sched.k === 3 ? '_' : tr.sched.k) + ' ->')]
    : ['exp.random', /^randomScheduleIO = do/]);

  function samplerSpecs() {
    const sc = S.sc;
    if (sc.model === 'superdet') {
      return [{ cheatLam: ['sd.cheatLam', /^cheatLam \(a,b\)/], legalAllPlus: ['sd.legal', /^legalAllPlus _/],
        cheatNS: ['sd.cheatNS', /^cheatNS \(a, b\)/] }[sc.bad]];
    }
    return { plus2: [['lhv.plus2', /^plus2\s+=/]], uniformAll: [['lhv.plus2', /^uniformAll =/]],
      minus2: [['lhv.minus2', /^minus2\s+=/]], altExtrema: [['lhv.minus2', /^altExtrema =/]],
      loophole: [['lhv.bias', /^biasPlus2Loophole =/]], blocks: [['lhv.bias', /^biasPlus2Blocks =/]],
      uniformBlocks: [['lhv.uniformBlocks', /^uniformBlocks =/]], biasedIO: [['lhv.biased', /^biasedPlus2IO p/]],
      fresh: [['lhv.fresh', /^fresh draw/], ['lhv.fresh', /^uniformIO =/]],
      peekFixed: [['sd.peek', /^peek sched bad/], ['sd.cheatLam', /^cheatLam \(a,b\)/]],
      peekRandom: [['sd.peek', /^peek sched bad/], ['sd.cheatLam', /^cheatLam \(a,b\)/]] }[sc.sampler];
  }

  function membraneSpecs() {
    const sc = S.sc;
    const own = { pure: [['id.run', /^liftIdentity ta/]], shared: [['shared.run', /^runTrialState t/]],
      clocked: [sc.clock === 'visible' ? ['clocked.loose', /^runTrialClockLoose \(/] : ['clocked.tight', /^runTrialClockTight \(/]],
      lhv: [['lhv.run', /^runTrialLHV samp/]], superdet: [['sd.run', /^runTrialSuperdet bad/], ['lhv.run', /^runTrialLHV samp/]],
      quantum: [['q.run', /^runTrialSource psi/]], pr: [['pr.run', /^runTrialPR \(/]],
      prstate: [['prs.run', /^runTrialPRHiddenState samp/]], bellstate: [['bell.run', /^runTrialBellHiddenState samp/]] }[sc.model];
    return [['exp.trial', /<- membrane/], ...own];
  }

  function boxSpecs(st, tr) {
    const A = st.who === 'A', s = A ? B.showA(tr.a) : B.showB(tr.b), f = A ? 'localA' : 'localB';
    const clause = new RegExp(`^\\s+${f} ${s}\\b`), any = new RegExp(`^\\s+${f} [a-z_]`);
    switch (S.sc.model) {
      case 'pure': return [['id.instance', any]];
      case 'shared': return [['shared.instance', any]];
      case 'clocked': return [['clocked.instance', any]];
      case 'lhv': case 'superdet': return [['lhv.instance', clause]];
      case 'prstate': return [['prs.instance', clause]];
      case 'bellstate': return [['bell.instance', clause]];
      case 'quantum': return [['q.instance', any], ['q.nonlocal', new RegExp(`^nonlocal${st.who} [a-z]`)]];
      default: return [];
    }
  }

  // ------------------------------------------------------------------
  // One trial, played

  const HUE = { a: 'var(--alice)', b: 'var(--bob)', lam: 'var(--lam)', ink: 'var(--ink)' };

  async function playTrial(tr, q) {
    const sc = S.sc, m = sc.model;
    V.clear();

    // the step
    V.step(tr.i);
    $('n-step').classList.remove('tick'); void $('n-step').offsetWidth; $('n-step').classList.add('tick');
    live(['step-sched', 'step-samp', 'step-pane']);
    for (const id of ['step-sched', 'step-samp', 'step-pane']) if (WIRE[id].classList.contains('off')) WIRE[id].classList.remove('live');
    say(`step <b>${fmtInt(tr.i)}</b>`);
    Code.light([]);
    await q.wait(380);
    quiet();

    // the scheduler chooses the settings
    await q.beat();
    $('n-sched').classList.add('lit');
    V.ctx(tr.a, tr.b);
    BV.set({ ctx: [tr.a, tr.b] });
    Now.set(tr);
    bsay(`the context ${ctxText(tr.a, tr.b)}: two fibers, and the sections between them`);
    say(sc.schedule === 'fixed'
      ? `fixedSchedule \u00b7 ${fmtInt(tr.i)} mod 4 = ${tr.sched.k} \u2192 ${ctxText(tr.a, tr.b)}`
      : `randomScheduleIO \u00b7 two coins \u2192 ${ctxText(tr.a, tr.b)}`);
    Code.light([['exp.trial', /<- sched/], schedSpec(tr)]);
    const sx = S.sx, pa = [sx - 22, 177], pb = [sx + 22, 177];
    const cA = tok(over, setChip('a', tr.a), pa), cB = tok(over, setChip('b', tr.b), pb);
    cA.firstChild.classList.add('pop'); cB.firstChild.classList.add('pop');
    await q.wait(620);
    $('n-sched').classList.remove('lit');

    // the sampler draws the strategy
    let cL = null;
    if (B.hasLambda(m)) {
      const how = tr.how.samp;
      await q.beat();
      $('n-samp').classList.add('lit');
      say(samplerCaption(tr));
      Code.light([...(m === 'superdet' ? [['sd.run', /^runTrialSuperdet bad/]] : []), ...samplerSpecs()], 'lam');
      if (how.kind === 'bad') {
        // the membrane passes the settings on to the sampler
        live(['sched', 'bad']);
        const dA = tok(over, setChip('a', tr.a), pa), dB = tok(over, setChip('b', tr.b), pb);
        await Promise.all([
          q.through(dA, pa, sx, 572, [566, 172], 900, 'var(--bad)'),
          q.through(dB, pb, sx, 572, [580, 172], 900, 'var(--bad)'),
        ]);
        await Promise.all([q.fly(dA, [[566, 172], [566, 150]], 220, { o1: 0, s1: 0.6 }), q.fly(dB, [[580, 172], [580, 150]], 220, { o1: 0, s1: 0.6 })]);
        dA.remove(); dB.remove();
        quiet();
      } else if (how.kind === 'peek') {
        const peek = h('span', 'lamtok');
        peek.style.boxShadow = '0 0 0 1.5px var(--bad), 0 3px 10px rgba(166,61,61,.2)';
        peek.append(setChip('a', how.a, true), setChip('b', how.b, true));
        const t = tok(over, peek, [690, 62]);
        peek.classList.add('pop');
        q.wait(1500).then(() => t.remove(), () => {});
      }
      V.sampler(tr.how.lam);
      BV.set({ lam: tr.how.lam });
      bsay(how.kind === 'bad' || how.kind === 'peek'
        ? `<span class="cl">\u03bb</span> is a loop once round, but drawn for the context ${ctxText(how.kind === 'peek' ? how.a : tr.a, how.kind === 'peek' ? how.b : tr.b)}`
        : '<span class="cl">\u03bb</span> gives every setting an outcome at once: a loop once round');
      cL = tok(over, lamTok(tr.how.lam), [620, 177]);
      cL.firstChild.classList.add('pop');
      await q.wait(620);
      $('n-samp').classList.remove('lit');
    }

    // through the membrane, to the boxes
    await q.beat();
    $('pane').classList.add('lit');
    say(`${B.membraneExpr(sc)} runs jointAB ${ca(tr.a)} ${cb(tr.b)}`);
    Code.light(membraneSpecs());
    live(['sched', 'samp', 'a', 'b', 'med']);
    const jobs = [
      q.through(cA, pa, sx, PT.aIn[0], PT.aIn, 1000, HUE.a).then(() => { cA.remove(); V.setting('A', tr.a); }),
      q.through(cB, pb, sx, PT.bIn[0], PT.bIn, 1000, HUE.b).then(() => { cB.remove(); V.setting('B', tr.b); }),
    ];
    if (cL) {
      jobs.push(q.through(cL, [620, 177], 620, 460, [460, BOX_TOP + 22], 1000, HUE.lam)
        .then(() => q.fly(cL, [[460, BOX_TOP + 22], [460, BOX_TOP + 76]], 260, { o1: 0, s1: 1.6 }))
        .then(() => { cL.remove(); M.lam(tr.how.lam); }));
    }
    if (m === 'clocked') {
      live(['step-pane']);
      const st = h('span', 'steptok', fmtInt(tr.i));
      const t = tok(over, st, [GATE_X, 80]);
      if (sc.clock === 'visible') {
        jobs.push(q.fly(t, [[GATE_X, 84], [GATE_X, 176]], 420, { o0: 0 })
          .then(() => q.through(t, [GATE_X, 176], GATE_X, 460, [460, BOX_TOP + 22], 700, HUE.ink))
          .then(() => q.fly(t, [[460, BOX_TOP + 22], [460, BOX_TOP + 64]], 200, { o1: 0 }))
          .then(() => { t.remove(); M.dial(tr.how.clock); }));
      } else {
        const rp = h('div', 'ripple');
        over.append(rp);
        jobs.push(q.fly(t, [[GATE_X, 84], [GATE_X, 178]], 520, { o0: 0 })
          .then(() => Promise.all([
            q.fly(t, [[GATE_X, 178], [GATE_X, 164]], 380, { o1: 0 }),
            q.anim(rp, [{ transform: `translate(${GATE_X}px, 190px) scale(.4)`, opacity: 0.9 }, { transform: `translate(${GATE_X}px, 190px) scale(1.5)`, opacity: 0 }], 520),
          ]))
          .then(() => { t.remove(); rp.remove(); M.dial(0); }));
      }
    }
    if (m === 'quantum') jobs.push(q.wait(700).then(() => M.psi(tr.how.psi, true)));
    if (m === 'shared') jobs.push(q.wait(700).then(() => M.cellv(null)));
    await Promise.all(jobs);
    quiet();
    $('pane').classList.remove('lit');
    await q.wait(160);

    // the boxes
    if (m === 'pr') await playPR(tr, q);
    else for (const st of tr.how.steps) await playBox(st, tr, q);

    // the outcomes go back up, and make a page
    await q.beat();
    bsay(`the trial\u2019s section over ${ctxText(tr.a, tr.b)}`);
    say(`page ${fmtInt(tr.i)} \u00b7 ${ca(tr.a)} ${cb(tr.b)} ${sg('A', tr.x)} ${sg('B', tr.y)}`);
    Code.light([['exp.trial', /pure \(Record/]]);
    live(['x', 'y', 'page']);
    V.page(tr, 2);
    const slots = $('page-slots').children;
    const xo = tok(over, oc('a', tr.x), PT.aOut), yo = tok(over, oc('b', tr.y), PT.bOut);
    const px = at(slots[2]), py = at(slots[3]);
    await Promise.all([
      q.through(xo, PT.aOut, PT.aOut[0], PT.page[0], [px[0], px[1]], 950, HUE.a),
      q.through(yo, PT.bOut, PT.bOut[0], PT.page[0], [py[0], py[1]], 950, HUE.b),
    ]);
    xo.remove(); yo.remove();
    V.page(tr);
    quiet();
    await q.wait(140);

    // the page is written into the table
    await q.beat();
    await flyPage(tr, q);
    renderRecord(tr);
    await q.wait(260);
  }

  async function playBox(st, tr, q) {
    const m = S.sc.model, P = st.who, p = P.toLowerCase(), A = P === 'A';
    const box = $('box-' + p), outPt = A ? PT.aOut : PT.bOut;
    const answer = () => {
      BV.set(A ? { x: st.o } : { y: st.o });
      const k = tr.how.steps.indexOf(st), other = k === 1 ? tr.how.steps[0].o : null;
      Now.set(tr, A ? st.o : other, A ? other : st.o);
    };
    const mine = A ? ca(tr.a) : cb(tr.b), who = A ? 'Alice' : 'Bob', second = tr.how.steps.indexOf(st) === 1;
    await q.beat();
    box.classList.add('act');
    say(boxCaption(st, tr));
    Code.light(boxSpecs(st, tr), p);
    V.op(P, opText(st, tr));

    if (m === 'lhv' || m === 'superdet' || m === 'prstate' || m === 'bellstate') {
      // read the entry
      const lamNow = () => (st.after ? prevLam(st, tr) : tr.how.lam);
      M.lam(lamNow(), { read: st.read });
      bsay(`${who} reads the loop over ${mine}` + (second && st.after ? ', where it is now' : ''));
      const from = at(M.cell(st.read).firstChild);
      const t = tok(over, oc(st.read < 2 ? 'a' : 'b', st.o, 'sm'), from);
      await q.fly(t, [from, outPt], 520, { s1: 1.4 });
      t.remove();
      V.outcome(P, st.o, true);
      answer();
      await q.wait(st.after ? 300 : 420);
      if (st.after) {
        // the coins the box finds in lambda (the Bell table)
        if (st.coins) {
          await q.beat();
          const cells = [...new Set(st.coins.flatMap((c) => c.from))];
          M.lam(lamNow(), { read: st.read, coin: cells });
          M.note('coin ' + st.coins.map((c) => `${LAM_NAMES[c.from[0]]} ${LAM_NAMES[c.from[1]]}: ${c.up ? 'both \u2212' : 'not both \u2212'}`).join(', '));
          await q.wait(700);
        }
        // write the other party's entries
        await q.beat();
        V.op(P, `modify ${st.wrote.map((k) => LAM_NAMES[k]).join(' ')}`);
        BV.set({ rays: { who: P, to: st.wrote, after: st.after } });
        bsay(`${who}\u2019s box moves the loop over ${st.wrote.map(bname).join(' and ')}`
          + (second ? '' : `: ${A ? 'Bob' : 'Alice'}\u2019s outcome will depend on ${mine}`));
        const flights = st.wrote.map((k) => {
          const to = at(M.cell(k).firstChild);
          const w = tok(over, oc(p, st.after[k], 'sm'), outPt);
          return q.fly(w, [outPt, to], 520, { s0: 1.3 }).then(() => w.remove());
        });
        await Promise.all(flights);
        BV.set({ ghost: lamNow(), lam: st.after, rays: null });
        M.lam(st.after, { wrote: st.wrote, turn: true });
        await q.wait(520);
        M.note('');
      }
    } else if (m === 'quantum') {
      V.pbar(P, st.p);
      // the first measurement has left these shares for the second
      if (second) BV.set({ fan: { who: P, p: st.p } });
      bsay(second ? `the first outcome has left ${who}\u2019s box these shares over ${mine}` : `${who}\u2019s outcome over ${mine}: either, with these shares`);
      await q.wait(420);
      V.pbar(P, st.p, st.u);
      await q.wait(300);
      V.outcome(P, st.o, true);
      answer();
      BV.set({ fan: null });
      await q.wait(300);
      M.psi(st.after, true);
      await q.wait(560);
    } else if (m === 'shared') {
      if (A) {
        const from = at($('slot-a')), to = at(M.el);
        const t = tok(over, setChip('a', tr.a), from);
        await q.fly(t, [from, to], 560);
        t.remove();
        M.cellv(st.wrote, 'wrote');
        V.outcome(P, st.o, true);
        answer();
        bsay(`Alice\u2019s outcome over ${mine}; her setting stays in the location`);
      } else {
        M.cellv(st.read, 'read');
        if (st.read != null) BV.set({ signal: true });
        bsay(st.read != null ? `Bob\u2019s outcome over ${mine} follows Alice\u2019s setting ${ca(st.read)}` : `Bob\u2019s outcome over ${mine}`);
        const from = at(M.el);
        const t = tok(over, h('span', 'steptok', st.read == null ? '\u2205' : B.showA(st.read)), from);
        await q.fly(t, [from, outPt], 560, { o1: 0.2 });
        t.remove();
        V.outcome(P, st.o, true);
        answer();
      }
      await q.wait(520);
    } else if (m === 'clocked' && !A) {
      M.dial(tr.how.clock, 'read');
      const from = at(M.el);
      const t = tok(over, h('span', 'steptok', String(st.read % 4)), from);
      await q.fly(t, [from, outPt], 560, { o1: 0.2 });
      t.remove();
      V.outcome(P, st.o, true);
      answer();
      bsay(`Bob\u2019s outcome over ${mine}, read off the step`);
      await q.wait(520);
      M.dial(tr.how.clock);
    } else {
      await q.wait(260);
      V.outcome(P, st.o, true);
      answer();
      bsay(`${who}\u2019s outcome over ${mine}`);
      await q.wait(460);
    }
    box.classList.remove('act');
  }

  // the strategy as it was before a writing box ran
  function prevLam(st, tr) {
    const k = tr.how.steps.indexOf(st);
    return k === 0 ? tr.how.lam : tr.how.steps[k - 1].after;
  }

  // the PR box: two coins, again until they meet the constraint
  async function playPR(tr, q) {
    const shown = [];
    for (const t of tr.how.tries) {
      await q.beat();
      $('box-a').classList.add('act'); $('box-b').classList.add('act');
      V.op('A', 'fair coin'); V.op('B', 'fair coin');
      Code.light([['pr.instance', /^\s+localA _/], ['pr.instance', /^\s+localB _/]]);
      say(`two fair coins \u2192 (${sg('A', t.x)}, ${sg('B', t.y)})`);
      M.gate(null);
      V.outcome('A', t.x, true); V.outcome('B', t.y, true);
      BV.set({ reject: false, x: t.x, y: t.y });
      Now.set(tr, t.x, t.y);
      bsay(`two coins propose a section over ${ctxText(tr.a, tr.b)}`);
      await q.wait(520);
      await q.beat();
      BV.set({ reject: !t.ok });
      bsay(t.ok ? `a section the constraint allows over ${ctxText(tr.a, tr.b)}` : `not a section the constraint allows over ${ctxText(tr.a, tr.b)}: thrown away`);
      shown.push(t);
      M.gate(t.ok ? 'ok' : 'no');
      M.tries(shown);
      Code.light([['pr.instance', /^\s+jointAB a b/], ['pr.constraint', t.ok ? /^prConstraint a b/ : /^suchThat m p/]]);
      say(t.ok ? `(${sg('A', t.x)}, ${sg('B', t.y)}) meets the constraint in ${ctxText(tr.a, tr.b)}`
        : `(${sg('A', t.x)}, ${sg('B', t.y)}) fails the constraint in ${ctxText(tr.a, tr.b)}: again`);
      await q.wait(t.ok ? 520 : 620);
      if (!t.ok) { V.outcome('A', null); V.outcome('B', null); BV.set({ x: null, y: null, reject: false }); Now.set(tr); }
    }
    $('box-a').classList.remove('act'); $('box-b').classList.remove('act');
  }

  // the page leaves the stage for its cell of the table
  async function flyPage(tr, q) {
    const cell = cellEl(tr);
    const from = $('page-slots').getBoundingClientRect(), to = cell.getBoundingClientRect();
    const t = h('div', 'pagetok');
    t.append(setChip('a', tr.a, true), setChip('b', tr.b, true), oc('a', tr.x, 'sm'), oc('b', tr.y, 'sm'));
    $('fx').append(t);
    const f = [from.left + from.width / 2, from.top + from.height / 2];
    const g = [to.left + to.width / 2, to.top + to.height / 2];
    const mid = [(f[0] + g[0]) / 2 + 30, Math.min(f[1], g[1]) - 26];
    try {
      await q.anim(t, [
        { transform: tf(f[0], f[1]), opacity: 1 },
        { transform: tf(mid[0], mid[1], 1.08), opacity: 1 },
        { transform: tf(g[0], g[1], 0.5), opacity: 0.2 },
      ], 620, 'cubic-bezier(.5, 0, .3, 1)');
    } finally { t.remove(); }
  }

  // ------------------------------------------------------------------
  // The record: the table, the CHSH value, the no-signaling comparisons

  const T = { cells: [], rows: [], ev: [], ns: [] };
  const GX = (v) => 14 + ((v + 4) / 8) * 312;

  function buildRecord() {
    // the gauge: classical within 2, quantum within 2 sqrt 2, anything within 4
    const g = $('gauge'), r2 = 2 * Math.SQRT2;
    const band = (lo, hi, o) => `<rect x="${GX(lo)}" y="15" width="${GX(hi) - GX(lo)}" height="9" rx="4.5" fill="#354d5d" opacity="${o}"/>`;
    const tick = (v, label) => `<line x1="${GX(v)}" x2="${GX(v)}" y1="12" y2="27" stroke="#48535c" stroke-width="1" opacity=".45"/>`
      + `<text x="${GX(v)}" y="40">${label}</text>`;
    g.innerHTML = band(-4, 4, 0.09) + band(-r2, r2, 0.13) + band(-2, 2, 0.2)
      + tick(-4, MINUS + '4') + tick(-2, MINUS + '2') + tick(0, '0') + tick(2, '2') + tick(r2, '2\u221a2') + tick(4, '4')
      + '<g class="needle" id="needle"><line x1="0" x2="0" y1="7" y2="32" stroke="#20272c" stroke-width="2" stroke-linecap="round"/>'
      + '<circle cx="0" cy="5" r="4" fill="#20272c"/></g>';

    // the table
    const tbl = $('tbl');
    tbl.replaceChildren();
    tbl.append(h('span'));
    for (const [x, y] of B.PAIRS) {
      const th = h('span', 'th');
      th.append(oc('a', x, 'sm'), oc('b', y, 'sm'));
      tbl.append(th);
    }
    tbl.append(h('span', 'th e', 'E'));
    T.cells = []; T.rows = []; T.ev = [];
    B.CONTEXTS.forEach(([a, b], c) => {
      const row = h('span', 'ctx');
      row.append(setChip('a', a, true), setChip('b', b, true));
      tbl.append(row);
      T.rows.push(row);
      for (let k = 0; k < 4; k++) {
        const cell = h('span', 'cell', '<i></i><span></span>');
        tbl.append(cell);
        T.cells.push(cell);
      }
      const ev = h('span', 'ev');
      tbl.append(ev);
      T.ev.push(ev);
    });

    // the four comparisons
    const ns = $('ns');
    ns.replaceChildren();
    T.ns = [['a', 0], ['a', 1], ['b', 0], ['b', 1]].map(([p, s]) => {
      const row = h('div', 'nsrow');
      row.style.setProperty('--hue', `var(--${p === 'a' ? 'alice' : 'bob'})`);
      const who = h('span', 'who2');
      who.append(setChip(p, s, true));
      const track = h('span', 'track', '<i class="span"></i><i class="m m1"></i><i class="m m2"></i><i class="d d1"></i><i class="d d2"></i>');
      const nums = h('span', 'nums');
      row.append(who, track, nums);
      ns.append(row);
      return { row, track, nums, span: track.children[0], m1: track.children[1], m2: track.children[2], d1: track.children[3], d2: track.children[4] };
    });
  }

  const cellEl = (tr) => T.cells[((tr.a << 1) | tr.b) * 4 + ((tr.x << 1) | tr.y)];

  function renderRecord(hit) {
    const run = S.run, st = run.stats(), n = S.sc.n;
    $('prog-text').textContent = `${fmtInt(run.i)} / ${fmtInt(n)}`;
    $('prog-bar').style.width = (run.i / n) * 100 + '%';
    $('chsh-num').textContent = fmt3(st.chsh);
    $('needle').style.transform = `translateX(${GX(Number.isFinite(st.chsh) ? st.chsh : 0)}px)`;
    $('needle').style.opacity = Number.isFinite(st.chsh) ? 1 : 0.25;

    for (let c = 0; c < 4; c++) {
      let N = 0;
      for (let k = 0; k < 4; k++) N += st.counts[c * 4 + k];
      for (let k = 0; k < 4; k++) {
        const cell = T.cells[c * 4 + k], count = st.counts[c * 4 + k], f = N ? count / N : 0;
        cell.firstChild.style.opacity = f * 0.78;
        cell.lastChild.textContent = N ? f.toFixed(3) : '';
        cell.classList.toggle('zero', count === 0);
        cell.classList.toggle('strong', f > 0.62);
        cell.title = `${fmtInt(count)} of ${fmtInt(N)} trials`;
      }
      T.ev[c].textContent = fmt3(st.corr[c]);
      T.rows[c].parentNode && T.rows[c].classList.toggle('row-on', !!hit && ((hit.a << 1) | hit.b) === c);
    }
    if (hit) {
      const cell = cellEl(hit);
      cell.classList.remove('hit'); void cell.offsetWidth; cell.classList.add('hit');
    }

    st.comparisons.forEach((c, k) => {
      const r = T.ns[k], ok = Number.isFinite(c.p1) && Number.isFinite(c.p2);
      r.m1.style.left = (ok ? c.p1 : 0.5) * 100 + '%';
      r.m2.style.left = (ok ? c.p2 : 0.5) * 100 + '%';
      r.m1.style.opacity = r.m2.style.opacity = ok ? 1 : 0;
      r.span.style.left = (ok ? Math.min(c.p1, c.p2) : 0.5) * 100 + '%';
      r.span.style.width = (ok ? Math.abs(c.p1 - c.p2) : 0) * 100 + '%';
      r.nums.textContent = ok ? `${c.p1.toFixed(3)}  ${c.p2.toFixed(3)}` : '';
      r.row.classList.toggle('bad', st.total >= 64 && c.violated);
      r.row.title = c.condition;
    });
    const v = $('v-run');
    v.className = 'verdict' + (st.total < 64 ? '' : st.signaling.length ? ' bad' : ' ok');
    v.title = st.total < 64 ? '' : st.signaling.length ? 'Signals: ' + st.signaling.join(', ') : 'No signaling in this run';
    BV.table(st);
    return st;
  }

  function renderSeparate() {
    const sep = S.sep, v = $('v-sep');
    T.ns.forEach((r, k) => {
      r.track.classList.toggle('sep', !!sep);
      if (sep) { r.d1.style.left = sep.rows[k].p1 * 100 + '%'; r.d2.style.left = sep.rows[k].p2 * 100 + '%'; }
    });
    if (S.sc.model === 'superdet') {
      v.className = 'verdict na';
      v.title = 'The membrane depends on the settings: a separate check would have to choose them.';
    } else {
      v.className = 'verdict' + (sep ? (sep.ok ? ' ok' : ' bad') : '');
      v.title = sep ? `Separate experiments at fixed settings, ${fmtInt(sep.nSep)} trials each: ${sep.ok ? 'passes' : 'fails'}` : '';
    }
    renderNotes();
  }

  const CHECK = '<svg viewBox="0 0 16 16"><path d="M3.5 8.5l3 3 6-7"/></svg>';
  const ALERT = '<svg viewBox="0 0 16 16"><path d="M8 3v6M8 12v.5"/></svg>';

  // what a finished run adds: whether it is the paper's table, and whether
  // the separate check missed what the run shows
  function renderNotes() {
    const note = $('paper-note');
    if (!S.run.done) { note.hidden = true; return; }
    const st = S.run.stats();
    const lines = [];
    let missed = false;
    if (S.sep && S.sep.ok && st.signaling.length) {
      missed = true;
      lines.push(`${ALERT}<span>The run signals (${st.signaling.join(', ')}); the separate check passes.</span>`);
    } else if (S.preset && S.sc.n === 80000 && S.sc.order === 'ab'
      && (B.lab(S.sc) !== 'IO' || S.sc.seed === B.scenarioOf(S.preset.sc).seed)
      && PAPER[S.preset.key].counts.every((k, i) => k === st.counts[i])) {
      lines.push(`${CHECK}<span>The table of the paper\u2019s run, count for count.</span>`);
    }
    note.hidden = !lines.length;
    note.className = 'paper-note' + (missed ? ' missed' : '');
    note.innerHTML = lines.join('');
  }

  // ------------------------------------------------------------------
  // The scenario, and everything that follows from it

  function renderScenario() {
    const sc = S.sc, m = sc.model, model = MODELS.find((x) => x.id === m), lab = B.lab(sc);
    $('model-name').textContent = model.name;
    $('rail').querySelectorAll('.chip').forEach((c) => c.setAttribute('aria-pressed', String(c.dataset.id === m)));
    $('tag-exp').textContent = 'Exp ' + lab;
    $('tag-mem').textContent = B.membraneExpr(sc);
    $('tag-trial').textContent = B.trialMonad(sc);

    // the scheduler
    $('sched-seg').querySelectorAll('button').forEach((b) => {
      b.setAttribute('aria-pressed', String(b.dataset.v === sc.schedule));
      b.disabled = m === 'shared' && b.dataset.v === 'random';
      b.title = b.disabled ? 'runTrialState :: RunTrial Identity (State Shared) does not run in an IO lab' : '';
    });

    // the sampler
    const lam = B.hasLambda(m);
    $('n-samp').classList.toggle('gone', !lam);
    $('samp-label').textContent = m === 'superdet' ? 'sampler, sees the settings' : 'sampler';
    $('samp-name').textContent = B.samplerExpr(sc);

    // the membrane's gate for the step, and the order of the boxes
    $('gate').hidden = m !== 'clocked';
    $('gate').setAttribute('aria-checked', String(sc.clock === 'visible'));
    $('gate').title = sc.clock === 'visible' ? 'runTrialClockLoose: the membrane passes the step on' : 'runTrialClockTight: the membrane hides the step';
    $('order').hidden = !B.ordered(m);
    $('order-text').textContent = sc.order === 'ab' ? 'Alice first' : 'Bob first';
    $('ord-a').textContent = sc.order === 'ab' ? '1' : '2';
    $('ord-b').textContent = sc.order === 'ab' ? '2' : '1';
    $('ord-a').classList.toggle('gone', !B.ordered(m));
    $('ord-b').classList.toggle('gone', !B.ordered(m));

    // the three properties
    const props = B.properties(sc);
    $('props').querySelectorAll('.prop').forEach((e) => e.classList.toggle('off', !props[e.dataset.id]));

    // the transport
    $('n-seg').querySelectorAll('button').forEach((b) => b.setAttribute('aria-pressed', String(+b.dataset.v === sc.n)));
    $('seed-group').hidden = lab !== 'IO';
    $('exact-note').hidden = lab === 'IO';
    $('seed').value = sc.seed;

    // the scheduler stands in the middle unless a sampler stands beside it
    S.sx = lam ? 300 : 460;
    $('n-sched').style.left = S.sx - 104 + 'px';
    $('gate').style.left = GATE_X - 20 - 42 + 'px';

    buildMedium();
    if (PT.aIn) { drawWires(); wireStates(); }
    Code.build();
    BV.scenario(sc);
  }

  // change the scenario and start its run
  function apply(patch, opts = {}) {
    stop();
    const next = B.scenarioOf({ ...S.sc, ...patch });
    S.preset = presetOf(next);
    // a paper's run comes with the paper's seed, until the seed is edited
    if (!('seed' in patch) && S.preset && B.lab(next) === 'IO') next.seed = B.scenarioOf(S.preset.sc).seed;
    S.sc = next;
    S.run = new B.Run(next);
    S.last = null;
    S.sep = null;
    renderScenario();
    V.clear();
    V.step(0);
    say('');
    renderRecord();
    renderSeparate();
    clearTimeout(S.sepTimer);
    if (next.model !== 'superdet') {
      S.sepTimer = setTimeout(() => {
        const seed = S.preset && S.preset.sepSeed != null ? S.preset.sepSeed : next.seed + 100;
        S.sep = B.separateCheck(next, seed);
        renderSeparate();
      }, opts.now ? 0 : 500);
    }
    if (window.claude && window.claude.hot && window.claude.hot.snapshot) {
      window.claude.hot.snapshot(() => ({ sc: S.sc, tempo: S.speed }));
    }
    if (opts.play !== false) play();
  }

  // ------------------------------------------------------------------
  // Running

  function setPlaying(on) {
    S.playing = on;
    $('play').classList.toggle('playing', on);
    $('play').setAttribute('aria-label', on ? 'Pause' : 'Play');
  }

  function stop() {
    S.loopId++;
    if (S.seq) S.seq.cancel();
    S.seq = null;
    $('fx').replaceChildren();
    setPlaying(false);
  }

  function finish() {
    if (S.last) showTrial(S.last);
    quiet();
    Code.light([]);
    renderRecord();
    renderNotes();
    say(`${fmtInt(S.run.i)} trials \u00b7 ${B.lab(S.sc) === 'IO' ? 'seeded ' + S.sc.seed : 'runIdentity'}`);
  }

  // Play runs trials until the run is done or S.playing goes off. With
  // 'once' it plays one trial; with 'beat' it plays one trial and stops at
  // its next beat. A trial on the stage (S.seq) can be paused and taken up
  // again; the loop that started it goes on when it is done, if S.playing
  // is on by then.
  async function play(opts = {}) {
    const single = !!(opts.once || opts.beat);
    if (S.run.done) { apply({}, { play: false }); }
    // one trial at a time: a trial still on the stage gives way
    if (S.seq) { S.seq.cancel(); S.seq = null; $('fx').replaceChildren(); }
    const id = ++S.loopId;
    setPlaying(!single);
    try {
      do {
        const sp = speedOf(reduced ? Math.max(S.speed, 80) : S.speed);
        if (sp.mode === 'detail' || !S.playing) {
          const tr = S.run.step();
          S.last = tr;
          const q = S.seq = new Seq(sp.mode === 'detail' ? sp.k : 1.6);
          q.holdNext = !!opts.beat && !S.playing;
          if (reduced) { showTrial(tr); renderRecord(tr); } else await playTrial(tr, q);
          if (S.seq === q) S.seq = null;
        } else if (sp.mode === 'flash') {
          const tr = S.run.step();
          S.last = tr;
          showTrial(tr);
          Code.light([]);
          say(`page ${fmtInt(tr.i)} \u00b7 ${ca(tr.a)} ${cb(tr.b)} ${sg('A', tr.x)} ${sg('B', tr.y)}`);
          renderRecord(tr);
          await sleep(sp.gap);
        } else {
          const tr = S.run.stepMany(sp.per);
          S.last = tr;
          if (S.frame++ % 3 === 0) { showTrial(tr); say(''); Code.light([]); }
          renderRecord();
          await nextFrame();
        }
      } while (S.playing && id === S.loopId && !S.run.done);
    } catch (e) {
      if (e !== CANCEL) throw e;
      return;
    }
    if (id !== S.loopId) return;
    setPlaying(false);
    if (S.run.done) finish();
  }

  // ------------------------------------------------------------------
  // Menus and tips

  const menu = $('menu');
  let menuAnchor = null;

  function closeMenu() {
    menu.hidden = true;
    if (menuAnchor) menuAnchor.setAttribute('aria-expanded', 'false');
    menuAnchor = null;
  }

  function openMenu(anchor, fill, alignRight) {
    if (menuAnchor === anchor) { closeMenu(); return; }
    closeMenu();
    menu.className = 'menu glass-float';
    menu.replaceChildren();
    fill(menu);
    menu.hidden = false;
    menuAnchor = anchor;
    anchor.setAttribute('aria-expanded', 'true');
    const r = anchor.getBoundingClientRect(), w = menu.offsetWidth;
    let left = alignRight ? r.right - w : r.left;
    left = Math.max(8, Math.min(left, document.documentElement.clientWidth - w - 8));
    menu.style.left = left + window.scrollX + 'px';
    menu.style.top = r.bottom + 8 + window.scrollY + 'px';
    const first = menu.querySelector('button');
    if (first) first.focus({ preventScroll: true });
  }

  document.addEventListener('pointerdown', (e) => {
    if (!menu.hidden && !menu.contains(e.target) && !(menuAnchor && menuAnchor.contains(e.target))) closeMenu();
  });
  document.addEventListener('keydown', (e) => { if (e.key === 'Escape') closeMenu(); });
  window.addEventListener('resize', closeMenu);

  function samplerMenu(host) {
    const sc = S.sc, bad = sc.model === 'superdet';
    for (const id of bad ? BAD_SAMPLERS : SAMPLERS) {
      const expr = B.samplerExpr(bad ? { ...sc, bad: id } : { ...sc, sampler: id });
      const b = h('button', 'item', `<code>${expr}</code>`);
      b.type = 'button';
      b.setAttribute('aria-current', String((bad ? sc.bad : sc.sampler) === id));
      b.addEventListener('click', () => { closeMenu(); apply(bad ? { bad: id } : { sampler: id }); });
      host.append(b);
    }
  }

  function runsMenu(host) {
    host.classList.add('runs');
    host.append(h('div', 'rhead', '<span class="eyebrow">model</span><span class="eyebrow">sampler</span><span class="eyebrow">schedule</span>'
      + '<span class="eyebrow" style="text-align:right">CHSH</span><span class="eyebrow">in the run</span><span class="eyebrow" title="Separate check">sep.</span>'));
    let group = null;
    for (const p of PAPER_RUNS) {
      if (p.group !== group) { group = p.group; host.append(h('div', 'grp', `<span class="eyebrow" style="grid-column:1/-1">${group}</span>`)); }
      const sc = B.scenarioOf(p.sc), data = PAPER[p.key];
      const sig = data.signaling.length > 0;
      const sepOk = data.sep ? [0, 2, 4, 6].every((k) => Math.abs(data.sep[k] - data.sep[k + 1]) <= 0.02) : null;
      const sampler = B.hasLambda(sc.model) ? B.samplerExpr(sc) : '';
      const b = h('button', 'item' + (sig && sepOk ? ' missed' : ''),
        `<span>${p.name}</span><code>${sampler}</code><span class="sch">${sc.schedule}</span>`
        + `<span class="num">${fmt3(data.chsh)}</span>`
        + `<span class="vmark${sig ? ' bad' : ''}"><i></i><span class="vtext">${sig ? data.signaling.join(', ') : 'no signaling'}</span></span>`
        + `<span class="vmark${sepOk == null ? ' na' : sepOk ? '' : ' bad'}" title="${sepOk == null ? 'No separate check' : sepOk ? 'The separate check passes' : 'The separate check fails'}"><i></i></span>`);
      b.type = 'button';
      b.setAttribute('aria-current', String(S.preset === p && S.sc.seed === sc.seed));
      b.addEventListener('click', () => {
        closeMenu();
        apply({ ...B.DEFAULTS, ...p.sc, n: 80000 });
      });
      host.append(b);
    }
  }

  const tip = $('tip');
  function showTip(anchor, html) {
    tip.innerHTML = html;
    tip.hidden = false;
    const r = anchor.getBoundingClientRect(), w = tip.offsetWidth;
    const left = Math.max(8, Math.min(r.left + r.width / 2 - w / 2, document.documentElement.clientWidth - w - 8));
    tip.style.left = left + window.scrollX + 'px';
    tip.style.top = r.bottom + 8 + window.scrollY + 'px';
  }
  const hideTip = () => { tip.hidden = true; };

  // ------------------------------------------------------------------
  // The fixed parts of the page

  function buildStatic() {
    // the rail: the models, by the property that each gives up
    const rail = $('rail');
    for (const [g, label] of GROUPS) {
      const grp = h('div', 'rail-group');
      grp.dataset.g = g;
      grp.append(h('span', 'eyebrow', `<i></i>${label}`));
      const chips = h('div', 'rail-chips');
      for (const m of MODELS.filter((x) => x.group === g)) {
        const b = h('button', 'chip', m.short || m.name);
        b.type = 'button';
        b.dataset.id = m.id;
        b.addEventListener('click', () => apply({ model: m.id, order: 'ab', ...m.sc }));
        chips.append(b);
      }
      grp.append(chips);
      rail.append(grp);
    }

    // the three properties
    const props = $('props');
    for (const p of PROPS) {
      const b = h('button', 'prop', `<i></i><span>${p.id}</span>`);
      b.type = 'button';
      b.dataset.id = p.id;
      const on = () => {
        const holds = B.properties(S.sc)[p.id];
        showTip(b, `${p.what}${holds ? '' : ' <b>' + whyNot(p.id, S.sc) + '</b>'}<code>${p.code.replace(/</g, '&lt;').replace(/>/g, '&gt;')}</code>`);
        for (const id of p.zone) $(id).classList.add('lit');
      };
      const off = () => { hideTip(); for (const id of p.zone) $(id).classList.remove('lit'); };
      b.addEventListener('pointerenter', on); b.addEventListener('pointerleave', off);
      b.addEventListener('focus', on); b.addEventListener('blur', off);
      props.append(b);
    }

    // the sixteen strategies of the sampler
    const lg = $('lam-grid');
    for (let k = 0; k < 16; k++) lg.append(h('i'));
    lg.classList.add('idle');

    buildRecord();

    // controls
    $('sched-seg').addEventListener('click', (e) => { const b = e.target.closest('button'); if (b && !b.disabled) apply({ schedule: b.dataset.v }); });
    $('n-seg').addEventListener('click', (e) => { const b = e.target.closest('button'); if (b) apply({ n: +b.dataset.v }); });
    $('samp-btn').addEventListener('click', () => openMenu($('samp-btn'), samplerMenu));
    $('runs-btn').addEventListener('click', () => openMenu($('runs-btn'), runsMenu, true));
    $('gate').addEventListener('click', () => apply({ clock: S.sc.clock === 'visible' ? 'hidden' : 'visible' }));
    $('order').addEventListener('click', () => apply({ order: S.sc.order === 'ab' ? 'ba' : 'ab' }));
    $('seed').addEventListener('change', (e) => {
      const v = Math.max(0, Math.min(999999, Math.floor(+e.target.value || 0)));
      apply({ seed: v });
    });
    // play or pause: a trial on the stage stops where it is, and goes on from there
    const togglePlay = () => {
      if (S.playing) { setPlaying(false); if (S.seq) S.seq.pause(); }
      else if (S.seq) { setPlaying(true); S.seq.holdNext = false; S.seq.resume(); }
      else play();
    };
    // to the next beat of the trial, or the first beat of a new one
    const nextBeat = () => {
      if (reduced) { nextTrial(); return; }
      if (S.seq) { setPlaying(false); S.seq.holdNext = true; S.seq.resume(); return; }
      play({ beat: true });
    };
    // to the end of the trial on the stage, or through a new one
    const nextTrial = () => {
      if (S.seq) { setPlaying(false); S.seq.holdNext = false; S.seq.resume(); return; }
      play({ once: true });
    };
    $('play').addEventListener('click', togglePlay);
    $('beat').addEventListener('click', nextBeat);
    $('step').addEventListener('click', nextTrial);
    $('reset').addEventListener('click', () => apply({}, { play: false }));
    document.addEventListener('keydown', (e) => {
      if (e.metaKey || e.ctrlKey || e.altKey || /^(INPUT|TEXTAREA|SELECT|BUTTON|A)$/.test(e.target.tagName)) return;
      if (e.key === ' ') { e.preventDefault(); togglePlay(); }
      else if (e.key === 'ArrowRight') { e.preventDefault(); if (e.shiftKey) nextTrial(); else nextBeat(); }
    });

    const speed = $('speed');
    speed.addEventListener('input', () => {
      S.speed = +speed.value;
      showSpeed();
      const sp = speedOf(S.speed);
      if (!S.seq) return;
      if (sp.mode === 'detail') { S.seq.setRate(sp.k); return; }
      // leave a slow trial for the new speed at once
      S.seq.cancel(); S.seq = null; $('fx').replaceChildren();
      if (S.playing) play(); else { showTrial(S.last); Code.light([]); renderRecord(S.last); }
    });
    speed.value = S.speed;
    showSpeed();
  }

  function showSpeed() {
    const sp = speedOf(S.speed);
    $('speed-out').textContent = sp.label;
    document.querySelectorAll('.speed-zones i').forEach((e, k) => e.classList.toggle('on', k === sp.zone));
  }

  // the stage, scaled to its column
  function fit() {
    const wrap = $('stage-wrap');
    const s = Math.max(0.62, Math.min(1.3, wrap.clientWidth / 920));
    if (!wrap.clientWidth) return;
    S.scale = s;
    stage.style.transform = `scale(${s})`;
    wrap.style.height = Math.ceil(STAGE_H * s) + 'px';
    wrap.style.minWidth = '0';
  }

  function layout() {
    fit();
    PT.aIn = at($('slot-a')); PT.bIn = at($('slot-b'));
    PT.aOut = at($('out-a')); PT.bOut = at($('out-b'));
    PT.page = at($('n-page'), 0.5, 1);
    drawWires();
  }

  // ------------------------------------------------------------------

  function start(saved) {
    BV.rate = () => (S.seq ? S.seq.rate : 1);
    BV.init();
    buildStatic();
    S.sc = B.scenarioOf({});
    S.run = new B.Run(S.sc);
    buildMedium();
    layout();
    new ResizeObserver(fit).observe($('stage-wrap'));
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(() => { layout(); wireStates(); });

    const first = PAPER_RUNS.find((p) => p.key === 'quantum-fixed');
    if (saved && typeof saved.tempo === 'number') { S.speed = Math.max(0, Math.min(100, saved.tempo | 0)); $('speed').value = S.speed; showSpeed(); }
    apply(saved && saved.sc && saved.sc.model ? saved.sc : { ...first.sc, n: 80000 }, { play: false });

    if (/[?&]selftest/.test(location.search)) { selftest(); return; }

    // open on a run already under way
    const tr = S.run.stepMany(reduced ? S.sc.n : 2400);
    S.last = tr;
    showTrial(tr);
    renderRecord();
    if (reduced) finish(); else play();
  }

  // every scenario of presets.js through the page: a few trials played,
  // the rest at once; the page's own errors end up in the document
  async function selftest() {
    const out = h('pre');
    out.id = 'selftest';
    document.body.append(out);
    const all = [...PAPER_RUNS, ...window.Presets.EXTRA_RUNS];
    let bad = 0;
    for (const p of all) {
      try {
        apply({ ...B.DEFAULTS, ...p.sc, n: 400 }, { play: false, now: true });
        for (let k = 0; k < 3; k++) {
          const tr = S.run.step();
          S.last = tr;
          await playTrial(tr, S.seq = new Seq(80));
          S.seq = null;
        }
        S.last = S.run.stepMany(400);
        finish();
      } catch (e) {
        bad++;
        errors.push(p.key + ': ' + (e && e.stack || e));
      }
    }
    await sleep(700);
    out.textContent = `selftest: ${all.length} scenarios, ${bad} failed, ${errors.length} errors\n` + errors.join('\n');
    document.title = errors.length ? 'SELFTEST FAILED' : 'SELFTEST OK';
  }

  const hot = window.claude && window.claude.hot;
  if (hot && hot.ready) hot.ready(start); else start((hot && hot.data) || {});
})();
