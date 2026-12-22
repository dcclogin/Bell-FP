// The table of the run, drawn as a bundle.
//
// Abramsky and Brandenburger (2011) read a table like this one as an
// empirical model: the settings are the measurements, the contexts are the
// pairs that a trial measures together, and each context has a distribution
// on its sections, the joint outcomes. The drawing follows the bundle
// diagrams of Abramsky, Barbosa, Kishida, Lal and Mansfield (2015): the
// four settings stand in a ring, a fiber with the two outcomes stands over
// each, and a section over a context is a line between two fibers.
//
//   - The sections glue when the two contexts of a setting give it the same
//     shares of + and -. In a Bell scenario that is no-signaling. Each point
//     of a fiber has two half discs, one for each context; they make a disc
//     when the shares agree.
//   - A global section gives every setting an outcome at once, as a Lambda
//     does: a loop once round the ring. A box that rewrites lambda moves the
//     loop while the trial runs.
//
// While a trial is played, the ring turns its context to the front; the two
// fibers of the context take the colours of Alice and Bob, and the rest of
// the drawing steps back. Nothing is drawn while nothing moves: a frame is
// asked for only when a tween runs, the table changes, or the ring is dragged.
//
// The settings are numbered as the entries of a Lambda, a0 a1 b0 b1, so the
// context (a, b) joins 'a' and '2 + b'. Outcomes are 0 for Plus and 1 for
// Minus, as in engine.js.

(function () {
  'use strict';

  const B = window.Bell;
  const NS = 'http://www.w3.org/2000/svg';
  const reduced = matchMedia('(prefers-reduced-motion: reduce)').matches;

  const mk = (tag, attrs, parent) => {
    const e = document.createElementNS(NS, tag);
    for (const k in attrs) e.setAttribute(k, attrs[k]);
    if (parent) parent.append(e);
    return e;
  };

  // the drawing, in its own coordinates
  const W = 760, H = 372, CX = 380, CY = 272, RX = 250, RY = 58;
  const ANG = [200, 20, 290, 110];              // where A0 A1 B0 B1 stand on the ring, in degrees
  const CYCLE = [0, 2, 1, 3];                   // once round: A0 B0 A1 B1
  const OTHER = [[2, 3], [2, 3], [0, 1], [0, 1]];   // the other end of a setting's two contexts
  const H_PLUS = 176, H_MINUS = 86, H_TOP = 208;
  const R0 = 8.5;                               // a point of a fiber
  const NAME = ['A0', 'A1', 'B0', 'B1'];
  const party = (v) => (v < 2 ? 'a' : 'b');

  const E = {};                                 // the elements
  const T = {                                   // the table, as the drawing needs it
    f: new Array(16).fill(0), shown: new Array(16).fill(0),
    share: [0, 1, 2, 3].map(() => [[0, 0], [0, 0]]),       // [setting][outcome][context]
    r: [0, 1, 2, 3].map(() => [[R0, R0], [R0, R0]]),
    bad: [false, false, false, false],
  };
  let view = {};                                // what the trial at hand shows
  const TW = {};                                // tweens by name
  let now = 0, raf = 0, visible = true, drag = 0, built = false, live = false;
  let texts = {};

  const api = { rate: () => 1 };

  // ------------------------------------------------------------------
  // Tweens

  const ease = (p) => 1 - Math.pow(1 - p, 3);
  function val(key, dflt = 0) {
    const t = TW[key];
    if (!t) return dflt;
    const p = t.dur <= 0 ? 1 : Math.min(1, (now - t.t0) / t.dur);
    return t.from + (t.to - t.from) * ease(p);
  }
  function tween(key, to, ms, from, instant) {
    now = performance.now();
    const cur = from != null ? from : val(key, to);
    TW[key] = { from: cur, to, t0: now, dur: instant || reduced ? 0 : ms / Math.max(0.05, api.rate()) };
  }
  const moving = () => { for (const k in TW) { const t = TW[k]; if (now - t.t0 < t.dur) return true; } return false; };

  // ------------------------------------------------------------------
  // Building

  function build(svg) {
    svg.setAttribute('viewBox', `0 0 ${W} ${H}`);
    const defs = mk('defs', {}, svg);
    // from Alice's colour to Bob's: along the trial's section, and across its context
    const grad = (id) => {
      const g = mk('linearGradient', { id, gradientUnits: 'userSpaceOnUse' }, defs);
      mk('stop', { offset: '0', class: 'bn-ga' }, g);
      mk('stop', { offset: '1', class: 'bn-gb' }, g);
      return g;
    };
    E.grad = grad('bn-grad');
    E.cgrad = grad('bn-cgrad');

    mk('ellipse', { cx: CX, cy: CY, rx: RX + 54, ry: RY + 26, class: 'bn-ground' }, svg);
    E.base = mk('path', { class: 'bn-base' }, svg);
    E.patch = mk('path', { class: 'bn-patch', fill: 'url(#bn-cgrad)', stroke: 'url(#bn-cgrad)' }, svg);
    E.edgeglow = mk('line', { class: 'bn-edgeglow', stroke: 'url(#bn-cgrad)' }, svg);
    E.edge = mk('line', { class: 'bn-edge', stroke: 'url(#bn-cgrad)' }, svg);
    E.signal = mk('path', { class: 'bn-signal' }, svg);
    E.fibers = [0, 1, 2, 3].map((v) => mk('line', { class: 'bn-fiber ' + party(v) }, svg));
    E.halves = [0, 1, 2, 3].map((v) => [0, 1].map(() => [0, 1].map(() => mk('path', { class: 'bn-half ' + party(v) }, svg))));
    E.secs = [];
    for (let c = 0; c < 4; c++) for (let k = 0; k < 4; k++) E.secs.push(mk('line', { class: 'bn-sec' }, svg));
    E.ghost = mk('path', { class: 'bn-ghost' }, svg);
    E.glow = mk('path', { class: 'bn-lamglow' }, svg);
    E.lam = mk('path', { class: 'bn-lam', pathLength: 1 }, svg);
    E.fan = [0, 1].map(() => mk('line', { class: 'bn-fan' }, svg));
    E.rays = [0, 1].map(() => mk('line', { class: 'bn-ray' }, svg));
    E.nowglow = mk('line', { class: 'bn-nowglow', stroke: 'url(#bn-grad)' }, svg);
    E.now = mk('line', { class: 'bn-now', stroke: 'url(#bn-grad)' }, svg);
    E.pts = [0, 1, 2, 3].map((v) => [0, 1].map((o) => {
      const g = mk('g', { class: `bn-pt ${party(v)} ${o === B.PLUS ? 'plus' : 'minus'}` }, svg);
      mk('circle', { r: R0 }, g);
      mk('text', { y: 0.5 }, g).textContent = B.sign(o);
      return g;
    }));
    E.lamdots = [0, 1, 2, 3].map(() => mk('circle', { class: 'bn-lamdot', r: 12.5 }, svg));
    E.raydots = [0, 1].map(() => mk('circle', { class: 'bn-raydot', r: 4.5 }, svg));
    E.halo = ['a', 'b'].map((p) => mk('circle', { class: 'bn-halo ' + p }, svg));
    E.labels = [0, 1, 2, 3].map((v) => {
      const g = mk('g', { class: 'bn-label ' + party(v) }, svg);
      mk('rect', { class: 'ring', x: -21, y: -14.5, width: 42, height: 29, rx: 10.5 }, g);
      mk('rect', { x: -17, y: -10.5, width: 34, height: 21, rx: 7 }, g);
      mk('text', { y: 0.5 }, g).textContent = NAME[v];
      return g;
    });

    // turn the ring by dragging
    let from = null;
    svg.addEventListener('pointerdown', (e) => { from = [e.clientX, drag]; dragging = true; svg.setPointerCapture(e.pointerId); svg.classList.add('drag'); kick(); });
    svg.addEventListener('pointermove', (e) => { if (from) { drag = from[1] - (e.clientX - from[0]) * 0.35; kick(); } });
    const end = () => { from = null; dragging = false; svg.classList.remove('drag'); };
    svg.addEventListener('pointerup', end);
    svg.addEventListener('pointercancel', end);
  }

  // the sixteen global sections, each as a small loop
  function buildGrid(host) {
    host.replaceChildren();
    E.cells = B.allLambdas.map((lam) => {
      const cell = document.createElement('i');
      const svg = mk('svg', { viewBox: '0 0 30 18' }, cell);
      const pts = CYCLE.map((v, k) => [4.5 + k * 7, lam[v] === B.PLUS ? 5 : 13]);
      mk('polyline', { points: pts.map((p) => p.join(',')).join(' ') }, svg);
      for (const p of pts) mk('circle', { cx: p[0], cy: p[1], r: 1.7 }, svg);
      cell.title = 'a0 a1 b0 b1 = ' + lam.map((o) => B.sign(o)).join(' ');
      host.append(cell);
      return cell;
    });
  }

  // ------------------------------------------------------------------
  // Drawing a frame

  const line = (e, p, q) => { e.setAttribute('x1', p[0].toFixed(1)); e.setAttribute('y1', p[1].toFixed(1)); e.setAttribute('x2', q[0].toFixed(1)); e.setAttribute('y2', q[1].toFixed(1)); };
  const path = (pts, close) => 'M' + pts.map((p) => p[0].toFixed(1) + ' ' + p[1].toFixed(1)).join('L') + (close ? 'Z' : '');
  const mix = (p, q, t) => [p[0] + (q[0] - p[0]) * t, p[1] + (q[1] - p[1]) * t];
  const show = (e, o) => { e.style.opacity = o <= 0.004 ? 0 : o.toFixed(3); };

  function render() {
    const yaw = drag + val('yaw', YAW0);
    const ang = ANG.map((d) => (d + yaw) * Math.PI / 180);
    const ctx = view.ctx, patch = val('patch'), focus = ctx ? val('focus') : 0;
    const va = ctx ? ctx[0] : -1, vb = ctx ? 2 + ctx[1] : -1;
    const inCtx = (v) => v === va || v === vb;
    const back = (v) => (inCtx(v) ? 1 : 1 - 0.66 * focus);        // how far a part outside the context steps back
    const hx = val('hx'), hy = val('hy');
    const picked = (v, o) => (v === va && view.x === o ? hx : v === vb && view.y === o ? hy : 0);
    const passed = (v, o) => (v === va && view.x != null && view.x !== o ? hx : v === vb && view.y != null && view.y !== o ? hy : 0);
    const bp = ang.map((a) => [CX + RX * Math.cos(a), CY + RY * Math.sin(a)]);
    const near = ang.map((a) => 0.5 + 0.5 * (Math.sin(a) + 1) / 2);        // 1 in front, .5 at the back
    const P = (v, hgt) => [bp[v][0], bp[v][1] - (H_PLUS + (H_MINUS - H_PLUS) * hgt)];

    // the base, the fibers, the names
    E.base.setAttribute('d', path(CYCLE.map((v) => bp[v]), true));
    for (let v = 0; v < 4; v++) {
      const on = inCtx(v) && patch > 0.25;
      line(E.fibers[v], bp[v], [bp[v][0], bp[v][1] - H_TOP]);
      E.fibers[v].style.opacity = ((on ? 1 : 0.45 + 0.55 * near[v]) * back(v)).toFixed(3);
      E.fibers[v].classList.toggle('on', on);
      E.labels[v].setAttribute('transform', `translate(${bp[v][0].toFixed(1)},${(bp[v][1] + 20 + (on ? 4 * patch : 0)).toFixed(1)}) scale(${(on ? 1 + 0.3 * patch : 1).toFixed(3)})`);
      E.labels[v].classList.toggle('on', on);
      E.labels[v].style.opacity = back(v).toFixed(3);
    }

    // the points of the fibers, each with the shares its two contexts give it
    for (let v = 0; v < 4; v++) {
      const dir = (u) => { const d = [bp[u][0] - bp[v][0], bp[u][1] - bp[v][1]], n = Math.hypot(d[0], d[1]) || 1; return [d[0] / n, d[1] / n]; };
      const u1 = dir(OTHER[v][0]), u2 = dir(OTHER[v][1]);
      let b = [u1[0] + u2[0], u1[1] + u2[1]];
      if (Math.hypot(b[0], b[1]) < 1e-3) b = [-u1[1], u1[0]];
      let n = [-b[1], b[0]];
      if (n[0] * u1[0] + n[1] * u1[1] < 0) n = [-n[0], -n[1]];
      const deg = Math.atan2(n[1], n[0]) * 180 / Math.PI;
      for (let o = 0; o < 2; o++) {
        const p = P(v, o);
        const seen = back(v) * (1 - 0.55 * passed(v, o));
        E.pts[v][o].setAttribute('transform', `translate(${p[0].toFixed(1)},${p[1].toFixed(1)}) scale(${(1 + 0.5 * picked(v, o)).toFixed(3)})`);
        E.pts[v][o].style.opacity = seen.toFixed(3);
        for (let j = 0; j < 2; j++) {
          const want = R0 + 11 * Math.sqrt(T.share[v][o][j]);
          const r = T.r[v][o][j] += (want - T.r[v][o][j]) * 0.18;
          const e = E.halves[v][o][j];
          e.setAttribute('d', `M0 ${(-r).toFixed(2)}A${r.toFixed(2)} ${r.toFixed(2)} 0 0 1 0 ${r.toFixed(2)}Z`);
          e.setAttribute('transform', `translate(${p[0].toFixed(1)},${p[1].toFixed(1)}) rotate(${(deg + (j ? 180 : 0)).toFixed(1)})`);
          e.setAttribute('fill-opacity', seen.toFixed(3));
        }
      }
    }

    // the sections, as thick as their share of the context
    for (let c = 0; c < 4; c++) {
      const [a, bb] = B.CONTEXTS[c], sa = a, sb = 2 + bb;
      const here = sa === va && sb === vb;
      for (let k = 0; k < 4; k++) {
        const i = c * 4 + k, e = E.secs[i];
        const f = T.shown[i] += (T.f[i] - T.shown[i]) * 0.18;
        if (f < 0.002) { e.style.opacity = 0; continue; }
        line(e, P(sa, B.PAIRS[k][0]), P(sb, B.PAIRS[k][1]));
        e.setAttribute('stroke-width', (0.9 + 6.5 * f).toFixed(2));
        e.style.opacity = ((0.28 + 0.55 * f) * (near[sa] + near[sb]) / 2 * (here ? 1 : 1 - 0.7 * focus)).toFixed(3);
      }
    }

    // the trial: its context
    if (ctx && patch > 0.004) {
      E.patch.setAttribute('d', path([P(va, -0.36), P(vb, -0.36), bp[vb], bp[va]], true));
      line(E.edge, bp[va], bp[vb]); line(E.edgeglow, bp[va], bp[vb]);
      line(E.cgrad, [bp[va][0], 0], [bp[vb][0], 0]);
      show(E.patch, patch); show(E.edge, patch); show(E.edgeglow, 0.22 * patch);
    } else { show(E.patch, 0); show(E.edge, 0); show(E.edgeglow, 0); }

    // a global section, and the one it was before a box rewrote it
    const la = val('lam');
    if (view.lam && la > 0.004) {
      const pts = CYCLE.map((v) => P(v, val('lh' + v, view.lam[v])));
      const d = path(pts, true);
      E.lam.setAttribute('d', d); E.glow.setAttribute('d', d);
      E.lam.setAttribute('stroke-dasharray', `${Math.min(1, la * 1.02).toFixed(3)} 1`);
      show(E.lam, 1); show(E.glow, 0.17 * la);
      for (let v = 0; v < 4; v++) {
        const p = P(v, val('lh' + v, view.lam[v]));
        E.lamdots[v].setAttribute('cx', p[0].toFixed(1)); E.lamdots[v].setAttribute('cy', p[1].toFixed(1));
        show(E.lamdots[v], la);
      }
    } else { show(E.lam, 0); show(E.glow, 0); for (const e of E.lamdots) show(e, 0); }
    const ga = val('ghost');
    if (view.ghost && ga > 0.004) {
      E.ghost.setAttribute('d', path(CYCLE.map((v) => P(v, view.ghost[v])), true));
      show(E.ghost, 0.75 * ga);
      E.ghost.classList.toggle('flow', live);
    } else { show(E.ghost, 0); E.ghost.classList.remove('flow'); }

    // what the boxes have answered, and the section the two answers make
    const known = [view.x, view.y];
    const at = ctx ? [P(ctx[0], view.x == null ? 0.5 : view.x), P(2 + ctx[1], view.y == null ? 0.5 : view.y)] : null;
    for (let s = 0; s < 2; s++) {
      const h = s ? hy : hx;
      if (ctx && known[s] != null && h > 0.004) {
        E.halo[s].setAttribute('cx', at[s][0].toFixed(1)); E.halo[s].setAttribute('cy', at[s][1].toFixed(1));
        E.halo[s].setAttribute('r', (18.5 + 20 * (1 - h)).toFixed(1));
        show(E.halo[s], 0.25 + 0.75 * h);
      } else show(E.halo[s], 0);
    }
    const sec = val('sec');
    if (ctx && view.x != null && view.y != null && sec > 0.004) {
      const first = view.first === 'B' ? 1 : 0, p0 = at[first], p1 = mix(p0, at[1 - first], sec);
      line(E.now, p0, p1); line(E.nowglow, p0, p1);
      line(E.grad, at[0], at[1]);
      E.now.setAttribute('stroke', view.reject ? 'var(--bad)' : 'url(#bn-grad)');
      E.now.setAttribute('stroke-dasharray', view.reject ? '6 9' : 'none');
      show(E.now, 1); show(E.nowglow, view.reject ? 0 : 0.2);
    } else { show(E.now, 0); show(E.nowglow, 0); }

    // quantum boxes: the first outcome leaves the second one these shares
    const fan = val('fan');
    if (ctx && view.fan && fan > 0.004) {
      const who = view.fan.who === 'A' ? 0 : 1, from = at[1 - who], v = who ? 2 + ctx[1] : ctx[0];
      [view.fan.p, 1 - view.fan.p].forEach((p, o) => {
        line(E.fan[o], from, P(v, o));
        E.fan[o].setAttribute('class', 'bn-fan ' + party(v));
        E.fan[o].setAttribute('stroke-width', (1 + 8 * p).toFixed(2));
        show(E.fan[o], fan * (0.25 + 0.6 * p));
      });
    } else { show(E.fan[0], 0); show(E.fan[1], 0); }

    // a box that writes: from its outcome to the entries it rewrites
    const rays = val('rays');
    if (ctx && view.rays && rays > 0.004 && rays < 0.999) {
      const who = view.rays.who === 'A' ? 0 : 1;
      view.rays.to.slice(0, 2).forEach((k, j) => {
        const to = P(k, view.rays.after[k]);
        line(E.rays[j], at[who], to);
        E.rays[j].setAttribute('class', 'bn-ray ' + party(who ? 2 : 0));
        const p = mix(at[who], to, rays);
        E.raydots[j].setAttribute('cx', p[0].toFixed(1)); E.raydots[j].setAttribute('cy', p[1].toFixed(1));
        E.raydots[j].setAttribute('class', 'bn-raydot ' + party(who ? 2 : 0));
        show(E.rays[j], 0.5); show(E.raydots[j], 1);
      });
    } else { for (const e of [...E.rays, ...E.raydots]) show(e, 0); }

    // the shared location: Alice's setting reaches Bob's box along the base
    const sig = val('sig');
    if (ctx && view.signal && sig > 0.004) {
      // just above the base, so that it shows beside the edge of the context
      const up = (p) => [p[0], p[1] - 11];
      E.signal.setAttribute('d', path([up(bp[va]), up(bp[vb]), view.y == null ? P(vb, 1.2) : P(vb, view.y)]));
      show(E.signal, sig);
      E.signal.classList.toggle('flow', live);
    } else { show(E.signal, 0); E.signal.classList.remove('flow'); }
  }

  function frame(t) {
    raf = 0;
    now = t;
    if (!built) return;
    render();
    if (visible && !document.hidden && (moving() || settling() || dragging)) raf = requestAnimationFrame(frame);
  }
  const settling = () => T.f.some((f, i) => Math.abs(f - T.shown[i]) > 0.002)
    || T.share.some((s, v) => s.some((t, o) => t.some((x, j) => Math.abs(R0 + 11 * Math.sqrt(x) - T.r[v][o][j]) > 0.05)));
  let dragging = false;
  function kick() { if (!raf && built) raf = requestAnimationFrame(frame); }

  // ------------------------------------------------------------------
  // The table

  const setText = (id, text) => { if (texts[id] !== text) { texts[id] = text; document.getElementById(id).textContent = text; } };
  const setClass = (id, cls) => { if (texts[id + '.c'] !== cls) { texts[id + '.c'] = cls; document.getElementById(id).className = cls; } };

  api.table = function (st) {
    if (!built) return;
    const c = st.counts, n = [0, 1, 2, 3].map((k) => c[k * 4] + c[k * 4 + 1] + c[k * 4 + 2] + c[k * 4 + 3]);
    for (let i = 0; i < 16; i++) T.f[i] = n[i >> 2] ? c[i] / n[i >> 2] : 0;
    const judged = st.total >= 64;
    st.comparisons.forEach((cmp, v) => {
      const s = [cmp.first, cmp.second].map(([k, m]) => (m ? k / m : null));
      T.share[v] = [s.map((x) => x || 0), s.map((x) => (x == null ? 0 : 1 - x))];
      const bad = judged && cmp.violated;
      if (bad !== T.bad[v]) {
        T.bad[v] = bad;
        E.fibers[v].classList.toggle('bad', bad);
        for (const o of [0, 1]) for (const j of [0, 1]) E.halves[v][o][j].classList.toggle('bad', bad);
      }
    });

    // the global sections that stay on the lines the run has drawn
    const minN = Math.min(...n);
    const seen = (a, b, x, y) => c[((a << 1) | b) * 4 + ((x << 1) | y)] > 0;
    const fits = B.allLambdas.map((l) => minN > 0 && B.CONTEXTS.every(([a, b]) => seen(a, b, l[a], l[2 + b])));
    const loops = fits.filter(Boolean).length;
    let stray = 0;
    for (const [a, b] of B.CONTEXTS) for (const [x, y] of B.PAIRS) {
      if (seen(a, b, x, y) && !B.allLambdas.some((l, i) => fits[i] && l[a] === x && l[2 + b] === y)) stray++;
    }
    const key = fits.map((f) => (f ? 1 : 0)).join('');
    if (texts.fits !== key) { texts.fits = key; E.cells.forEach((e, i) => e.classList.toggle('in', fits[i])); }
    setText('bn-count', minN ? `${loops} / 16` : '\u2014 / 16');

    // Fine's eight CHSH sums, for a table whose sections glue
    const glued = !st.comparisons.some((cmp) => cmp.violated);
    let best = -Infinity;
    for (const s of [1, -1]) for (let k = 0; k < 4; k++) best = Math.max(best, s * (st.corr[0] + st.corr[1] + st.corr[2] + st.corr[3] - 2 * st.corr[k]));
    const se = Math.sqrt(st.corr.reduce((acc, e, k) => acc + Math.max(0, 1 - e * e) / n[k], 0));
    const soon = minN < 1000 ? 'So far: ' : '';
    const low = (s) => (soon ? soon + s[0].toLowerCase() + s.slice(1) : s);
    let say = '', cls = '';
    if (!minN || !judged) { say = ''; }
    else if (!glued) { say = 'The sections do not glue: the run signals.'; cls = 'bad'; }
    else if (!loops) { say = low('No loop closes. Strongly contextual.'); cls = 'bad'; }
    else if (stray) { say = low(`${stray} section${stray > 1 ? 's lie' : ' lies'} on no loop. Logically contextual.`); cls = 'bad'; }
    else if (minN >= 30 && best - 2 > 4 * se + 1e-9) { say = 'Every section lies on a loop, yet no mixture of loops gives this table.'; cls = 'warn'; }
    else if (minN >= 30) { say = 'A mixture of loops gives this table.'; cls = 'ok'; }
    setText('bn-say', say);
    setClass('bn-say', 'bn-say ' + cls);
    setClass('bn-glue', 'verdict' + (!judged ? '' : glued ? ' ok' : ' bad'));
    setText('bn-glue-text', judged && !glued ? 'does not glue' : 'glues');
    kick();
  };

  // ------------------------------------------------------------------
  // The trial

  // set(null) clears the trial; set({ ... }) changes what it shows:
  //   ctx [a, b]       the context
  //   lam [..]         the global section (it moves if there was one)
  //   ghost [..]       the global section before a write
  //   x, y             the outcomes; first: 'A' | 'B', who answered first
  //   reject           the two outcomes are a pair the PR box throws away
  //   fan { who, p }   the shares left for the box 'who' (quantum)
  //   rays { who, to, after }   a box rewrites the entries 'to'
  //   signal           Alice's setting reaches Bob's box (shared location)
  api.set = function (patch, instant) {
    if (!built) return;
    if (patch === null) {
      // the ring stays where the last trial turned it
      const yaw = val('yaw', YAW0);
      view = {};
      for (const k in TW) delete TW[k];
      TW.yaw = { from: yaw, to: yaw, t0: 0, dur: 0 };
      markCurrent(null);
      setLive(false);
      kick();
      return;
    }
    setLive(!instant);
    for (const k in patch) {
      const v = patch[k];
      switch (k) {
        case 'ctx':
          view.ctx = v;
          tween('patch', v ? 1 : 0, 420, v ? 0 : null, instant);
          // a played trial turns its context to the front, and the rest steps back
          if (v && !instant) { tween('focus', 1, 520, 0); tween('yaw', facing(v), 950); }
          break;
        case 'lam':
          if (v && view.lam) for (let i = 0; i < 4; i++) tween('lh' + i, v[i], 640, val('lh' + i, view.lam[i]), instant);
          else if (v) { for (let i = 0; i < 4; i++) tween('lh' + i, v[i], 0, v[i], true); tween('lam', 1, 760, 0, instant); }
          else tween('lam', 0, 200, null, instant);
          if (v) view.lam = v.slice();
          markCurrent(v);
          break;
        case 'ghost': if (v) view.ghost = v.slice(); tween('ghost', v ? 1 : 0, 320, null, instant); break;
        case 'x': case 'y':
          view[k] = v;
          if (v != null) {
            tween(k === 'x' ? 'hx' : 'hy', 1, 560, 0, instant);
            if (view.first == null) view.first = k === 'x' ? 'A' : 'B';
            if (view.x != null && view.y != null) tween('sec', 1, 520, 0, instant);
          } else { delete TW.sec; if (view.x == null && view.y == null) view.first = null; }
          break;
        case 'first': view.first = v; break;
        case 'reject': view.reject = v; break;
        case 'fan': if (v) view.fan = v; tween('fan', v ? 1 : 0, v ? 360 : 220, null, instant); break;
        case 'rays': view.rays = v; if (v) tween('rays', 1, 560, 0, instant); break;
        case 'signal': view.signal = v; tween('sig', v ? 1 : 0, 360, null, instant); break;
        default: break;
      }
    }
    kick();
  };

  // the turn of the ring that brings a context to the front, the nearest
  // way round from where the ring is; a little off centre, so that the two
  // fibers at the back do not stand behind the two in front
  const YAW0 = 0;
  function facing(ctx) {
    const a = ANG[ctx[0]] * Math.PI / 180, b = ANG[2 + ctx[1]] * Math.PI / 180;
    const mid = Math.atan2(Math.sin(a) + Math.sin(b), Math.cos(a) + Math.cos(b)) * 180 / Math.PI;
    const cur = val('yaw', YAW0);
    let to = 90 - mid + 18 - drag;
    while (to - cur > 180) to -= 360;
    while (to - cur < -180) to += 360;
    return to;
  }

  // dashes flow while a trial is played
  function setLive(on) {
    if (on === live) return;
    live = on;
  }

  function markCurrent(lam) {
    const key = lam ? lam.join('') : '';
    if (texts.cur === key) return;
    texts.cur = key;
    E.cells.forEach((e, i) => e.classList.toggle('cur', !!lam && B.allLambdas[i].join('') === key));
  }

  // which parts of the legend the scenario has
  api.scenario = function (sc) {
    if (!built) return;
    const host = document.getElementById('bundle');
    host.dataset.lam = B.hasLambda(sc.model) ? '1' : '0';
    host.dataset.write = sc.model === 'prstate' || sc.model === 'bellstate' ? '1' : '0';
    host.dataset.signal = sc.model === 'shared' ? '1' : '0';
    api.set(null);
  };

  api.init = function () {
    const svg = document.getElementById('bundle-svg');
    if (!svg) return;
    build(svg);
    buildGrid(document.getElementById('gs-grid'));
    built = true;
    if ('IntersectionObserver' in window) {
      new IntersectionObserver((es) => { visible = es[es.length - 1].isIntersecting; if (visible) kick(); }).observe(svg);
    }
    document.addEventListener('visibilitychange', kick);
    kick();
  };

  window.Bundle = api;
})();
