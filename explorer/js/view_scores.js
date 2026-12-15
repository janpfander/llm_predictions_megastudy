/* Scores: (a) the chosen measure split by a feature, (b) correlations per outcome and per intervention
 * as a heatmap, (c) a scatter of two measures or of a measure against model capability.
 *
 * Keys of this view in the URL: split, split2 (second feature of the grid), hm (measure of the heatmap:
 * r, rmse, dir), hsort (columns: ceiling, mean, name), hrows (rows: '' grouped by the split feature in label order,
 * label, score), hnum (numbers in cells),
 * sx (horizontal axis of the scatter: a measure or "eci"), part (section the page scrolls to).
 *
 * The ceiling is the one reference. The human replication row is never drawn here. */
(function () {
  'use strict';
  const EX = window.EX;
  const { h, s } = EX;
  const D = EX.data;
  const isNum = (v) => typeof v === 'number' && isFinite(v);
  const lc = (t) => t.charAt(0).toLowerCase() + t.slice(1);
  const MIN_N = 5; // no mean and hollow marks below this group size
  const NARROW = 700;

  /** Width inside the padding of a block that is already in the page. */
  function innerWidth(node) {
    const cs = getComputedStyle(node);
    return Math.floor(node.clientWidth - parseFloat(cs.paddingLeft) - parseFloat(cs.paddingRight));
  }

  /* ------------------------------------------------------------ Helpers */

  /** A row of buttons of which one is pressed. Sets one key of the state. */
  function segmented(label, key, options, current) {
    return h('div', { class: 'sc-seg', role: 'group', 'aria-label': label },
      h('span', { class: 'picker-label' }, label),
      h('span', { class: 'sc-seg-btns' }, options.map(([value, text]) =>
        h('button', { type: 'button', class: 'sc-seg-btn', 'aria-pressed': String(value === current), 'data-fk': key + ':' + value,
          onclick: () => EX.setState({ [key]: value }, { replace: true }) }, text))));
  }

  function picker(label, control) {
    return h('label', { class: 'picker' }, h('span', { class: 'picker-label' }, label), control);
  }

  function niceStep(span, count) {
    const raw = span / Math.max(1, count);
    const mag = Math.pow(10, Math.floor(Math.log10(raw)));
    const norm = raw / mag;
    return (norm >= 5 ? 10 : norm >= 2 ? 5 : norm >= 1 ? 2 : 1) * mag;
  }

  function tickText(metric, v, step) {
    const m = EX.metric(metric);
    if (m.log) return EX.fmt.num(v, v < 1 ? 1 : 0);
    return EX.fmt.num(v, step < 0.1 ? 2 : step < 1 ? 1 : 0);
  }

  /** Shown where a filter leaves nothing to draw. */
  function emptyBox(text) {
    return h('div', { class: 'sc-empty', role: 'status' },
      h('p', {}, text),
      EX.hasFilters() ? h('button', { class: 'btn', type: 'button', 'data-fk': 'sc-reset', onclick: EX.clearFilters }, 'Reset the filters') : null);
  }

  /* Tooltips with several lines. An element with the attribute data-rich and a function property exTip
   * gets the node that exTip returns. Core hides its own tooltip first (data-notip), so this one is shown
   * right after the event has run through. */
  function richTips(root) {
    const show = (e) => {
      const node = e.target.closest ? e.target.closest('[data-rich]') : null;
      if (!node || !node.exTip) return;
      setTimeout(() => {
        if (node.isConnected && (node.matches(':hover') || node === document.activeElement)) EX.tip.show(node, node.exTip());
      }, 0);
    };
    root.addEventListener('mouseover', show);
    root.addEventListener('focusin', show);
  }

  /** Reference marks of a measure: the ceiling, the target value, and every reference prediction with a value on it. */
  function refMarks(metric) {
    const m = EX.metric(metric);
    const out = [];
    const c = EX.ceiling(metric);
    if (c) out.push({ kind: 'ceiling', name: 'Ceiling', v: c.v, lo: c.lo, hi: c.hi, note: EX.ceilingNote });
    if (isNum(m.ideal)) out.push({ kind: 'ideal', name: m.idealLabel, v: m.ideal, note: 'The value at which this measure is on target.' });
    EX.refs(metric).forEach((r) => out.push({ kind: 'ref', id: r.id, name: r.label, v: r.v, lo: r.lo, hi: r.hi, note: r.explain }));
    out.forEach((mk) => {
      const range = EX.fmt.interval(metric, mk.lo, mk.hi);
      mk.text = mk.name + ' ' + EX.fmt.metric(metric, mk.v);
      mk.range = range;
      mk.tip = mk.text + (range ? ' (95% interval ' + range + '). ' : '. ') + mk.note;
    });
    return out;
  }

  /** Every way to put the labels in rows (each label starts or ends at its line), fewest rows first. */
  function placeLabels(marks, width) {
    const w = (mk) => mk.text.length * 6.2 + 6;
    const span = (mk, start) => (start ? [mk.x, mk.x + 5 + w(mk)] : [mk.x - 5 - w(mk), mk.x]);
    const n = marks.length;
    let best = null;
    const rowsOf = [];
    const anchors = [];
    const tryAll = (i) => {
      if (i === n) {
        const spans = marks.map((mk, k) => span(mk, anchors[k]));
        for (let a = 0; a < n; a++) {
          if (spans[a][0] < 0 || spans[a][1] > width) return;
          for (let b = 0; b < n; b++) {
            if (a === b) continue;
            if (rowsOf[a] === rowsOf[b] && a < b && spans[a][0] < spans[b][1] && spans[a][1] > spans[b][0]) return;
            // the line of a mark must not run through a label in a row below its own
            if (rowsOf[b] < rowsOf[a] && marks[a].x > spans[b][0] + 2 && marks[a].x < spans[b][1] - 2) return;
          }
        }
        const cost = Math.max(...rowsOf) * 10 + anchors.filter((s0) => !s0).length;
        if (!best || cost < best.cost) best = { cost, rows: rowsOf.slice(), anchors: anchors.slice() };
        return;
      }
      for (let row = 0; row < n; row++) {
        for (const start of [true, false]) {
          rowsOf[i] = row;
          anchors[i] = start;
          tryAll(i + 1);
        }
      }
    };
    if (n) tryAll(0);
    marks.forEach((mk, k) => {
      const start = best ? best.anchors[k] : mk.x < width / 2;
      mk.row = best ? best.rows[k] : k;
      mk.anchor = start ? 'start' : 'end';
      mk.tx = start ? mk.x + 5 : mk.x - 5;
    });
    return n ? Math.max(...marks.map((mk) => mk.row)) + 1 : 0;
  }

  function beeswarm(points, r, half) {
    const d = 2 * r + 1.4;
    const placed = [];
    points.forEach((p) => {
      const near = placed.filter((q) => Math.abs(q.x - p.x) < d);
      const free = (y) => near.every((q) => (q.x - p.x) ** 2 + (q.y - y) ** 2 >= d * d);
      p.y = 0;
      for (let k = 0; k * (d / 4) <= half; k++) {
        const off = k * (d / 4);
        if (free(off)) { p.y = off; break; }
        if (free(-off)) { p.y = -off; break; }
        p.y = k % 2 ? half : -half;
      }
      placed.push(p);
    });
    return Math.max(0, ...points.map((p) => Math.abs(p.y)));
  }

  /** Values of a feature that occur among the given submissions, in the order of the codebook. */
  function entriesOf(feature, subs) {
    const sc = EX.scale(feature);
    const entries = sc.present.slice();
    if (subs.some((sub) => EX.codeOf(sub, feature) == null)) entries.push(sc.get(null));
    return entries;
  }

  /** Groups of a feature among the given submissions. With keepEmpty the groups without a submission stay. */
  function groupsOf(feature, subs, entries, keepEmpty) {
    return (entries || entriesOf(feature, subs))
      .map((entry) => ({ entry, subs: subs.filter((sub) => EX.codeOf(sub, feature) === entry.value) }))
      .filter((g) => keepEmpty || g.subs.length);
  }

  const withValue = (subs, metric) => subs.filter((sub) => EX.score(sub, metric).v != null);
  const counted = (subs, metric) => withValue(subs, metric).filter(EX.passes);
  const plural = (n, one, many) => n + ' ' + (n === 1 ? one : many || one + 's');

  /* ------------------------------------------- (a) Scores, split by a feature */

  function splitTopAxis(metric, x, width) {
    const marks = refMarks(metric);
    marks.forEach((mk) => (mk.x = x(mk.v)));
    const rows = placeLabels(marks, width);
    const height = Math.max(1, rows) * 14 + 6;
    const svg = s('svg', { class: 'axis sc-top', width, height, viewBox: '0 0 ' + width + ' ' + height, 'aria-hidden': 'true' });
    marks.forEach((mk) => svg.append(s('line', { class: 'refline refline-' + mk.kind + (mk.id ? ' sc-ref-' + mk.id : ''), x1: mk.x, x2: mk.x, y1: height - 16 - mk.row * 14, y2: height })));
    marks.forEach((mk) => {
      svg.append(s('text', { class: 'reflabel reflabel-' + mk.kind, x: mk.tx, y: height - 8 - mk.row * 14, 'text-anchor': mk.anchor, 'data-tip': mk.tip }, mk.text));
    });
    return { svg, marks };
  }

  function splitBottomAxis(metric, x, width, ticks) {
    const m = EX.metric(metric);
    const step = ticks.length > 1 ? ticks[1] - ticks[0] : 1;
    const svg = s('svg', { class: 'axis sc-bottom', width, height: 36, viewBox: '0 0 ' + width + ' 36', 'aria-hidden': 'true' });
    svg.append(s('line', { class: 'baseline', x1: x.range[0], x2: x.range[1], y1: 0.5, y2: 0.5 }));
    ticks.forEach((t) => svg.append(s('text', { class: 'tick', x: x(t), y: 14, 'text-anchor': 'middle' }, tickText(metric, t, step))));
    svg.append(s('text', { class: 'axis-title', x: x.range[0], y: 31 }, m.label + (m.unit.trim() ? ' (' + m.unit.trim() + ')' : '')));
    return svg;
  }

  const STRIP = 15; // room above the dots for the label of the mean
  const MIN_BAND = 30;

  /** Geometry of a panel and of its rows, before anything is drawn. The row heights can then be shared between panels. */
  function planPanel(o) {
    const { feature, subs, metric, width, stacked } = o;
    const gutter = stacked ? 0 : Math.min(230, Math.max(150, Math.round(width * 0.19)));
    const plotW = width - gutter;
    const x = EX.xScale(metric, [12, plotW - 14]);
    const ticks = x.ticks(Math.max(4, Math.round(plotW / 80)));
    const r = plotW < 420 ? 4.2 : 5;
    const rows = (o.groups || groupsOf(feature, subs, o.entries, !!o.entries)).map((group) => {
      const pts = withValue(group.subs, metric).map((sub) => Object.assign({ sub }, EX.score(sub, metric))).sort((a, b) => a.v - b.v);
      pts.forEach((p) => (p.x = x(p.v)));
      const extent = beeswarm(pts, r, 34);
      return { group, pts, band: Math.max(MIN_BAND, 2 * (extent + r) + 12), n: counted(group.subs, metric).length };
    });
    return Object.assign({}, o, { gutter, plotW, x, ticks, r, rows });
  }

  /** The dots of one group on the shared axis. */
  function drawRow(row, plan, marks, band) {
    const { metric, x, plotW: width, ticks, r } = plan;
    const height = STRIP + band;
    const mid = STRIP + band / 2;
    row.hollow = row.n < MIN_N;
    const svg = s('svg', { class: 'sc-row-svg axis', width, height, viewBox: '0 0 ' + width + ' ' + height });
    const ceil = marks.find((mk) => mk.kind === 'ceiling');
    if (ceil && isNum(ceil.lo)) svg.append(s('rect', { class: 'ceil-band', x: x.clamp(ceil.lo), y: 0, width: Math.max(0, x.clamp(ceil.hi) - x.clamp(ceil.lo)), height, 'data-tip': ceil.tip }));
    ticks.forEach((t) => svg.append(s('line', { class: 'grid', x1: x(t), x2: x(t), y1: 0, y2: height })));
    marks.forEach((mk) => {
      svg.append(s('line', { class: 'refline refline-' + mk.kind + (mk.id ? ' sc-ref-' + mk.id : ''), x1: mk.x, x2: mk.x, y1: 0, y2: height }));
      svg.append(s('line', { class: 'hit', x1: mk.x, x2: mk.x, y1: 0, y2: height, 'data-tip': mk.tip }));
    });
    svg.append(s('line', { class: 'sc-rowline', x1: 0, x2: width, y1: 0.5, y2: 0.5 }));

    row.mean = null;
    if (!row.hollow) {
      row.mean = EX.mean(counted(row.group.subs, metric).map((sub) => EX.score(sub, metric).v));
      const mx = x(row.mean);
      const text = 'mean ' + EX.fmt.metric(metric, row.mean);
      const half = text.length * 3.2 + 2;
      svg.append(s('line', { class: 'sc-mean', x1: mx, x2: mx, y1: STRIP - 1, y2: height - 3 }));
      svg.append(s('text', { class: 'sc-mean-label', x: Math.max(half, Math.min(width - half, mx)), y: 11, 'text-anchor': 'middle' }, text));
    }
    const whisker = s('g', { class: 'whisker' });
    const dots = s('g', { class: 'dots' });
    row.pts.forEach((p) => {
      const entry = EX.entry(p.sub, EX.state.color);
      const attrs = row.hollow ? { class: 'mark sc-hollow', style: { '--c': entry.hatched ? 'var(--absent-stroke)' : entry.color } } : EX.markAttrs(entry);
      const node = EX.mark(entry.shape, p.x, mid + p.y, row.hollow ? r - 0.6 : r, attrs);
      node.setAttribute('data-sub', p.sub.id);
      node.classList.add('dot');
      dots.append(node);
      p.cy = mid + p.y;
      p.whisker = whisker;
    });
    svg.append(whisker, dots);
    row.svg = svg;
    return row;
  }

  function groupLabel(row, metric) {
    const group = row.group;
    const total = withValue(group.subs, metric).length;
    const nText = row.n === total ? 'n = ' + row.n : (row.n ? 'n = ' + row.n : 'none') + ' of ' + total + ' inside the filter';
    const missing = group.subs.length - total;
    const why = row.n && row.hollow ? ', no mean for fewer than ' + MIN_N + ' submissions' : '';
    return h('div', { class: 'sc-row-label' + (row.n ? '' : ' is-none'), 'data-tip': group.entry.explain || null },
      h('span', { class: 'sc-row-name' }, group.entry.label),
      h('span', { class: 'sc-row-n' }, nText + why + (missing ? ' · ' + missing + ' without this measure' : '')));
  }

  /** One panel: a row of dots per value of the feature, on one shared axis. bands: shared row heights by value. */
  function drawPanel(plan, bands) {
    const { feature, metric, stacked, plotW, x, ticks } = plan;
    const top = splitTopAxis(metric, x, plotW);
    const panel = h('div', { class: 'sc-panel ex-hoverable' + (stacked ? ' is-stacked' : ''), style: { '--gutter': plan.gutter + 'px' }, 'data-roving': true,
      role: 'group', 'aria-label': EX.metric(metric).label + (feature ? ' by ' + EX.scale(feature).label : '') + '. One mark per submission. Use the arrow keys to move between marks.' });
    const all = [];
    panel.append(h('div', { class: 'sc-row sc-row-axis' }, stacked ? null : h('div', {}), top.svg));
    plan.rows.forEach((row) => {
      drawRow(row, plan, top.marks, bands ? bands.get(row.group.entry.value) : row.band);
      all.push(...row.pts);
      panel.append(h('div', { class: 'sc-row' }, groupLabel(row, metric), row.svg));
    });
    panel.append(h('div', { class: 'sc-row sc-row-axis' }, stacked ? null : h('div', {}), splitBottomAxis(metric, x, plotW, ticks)));
    panel.exHover = function (id) {
      panel.querySelectorAll('.whisker').forEach((g) => g.replaceChildren());
      const p = all.find((q) => q.sub.id === id);
      if (!p || p.lo == null) return;
      const x0 = x.clamp(p.lo);
      const x1 = x.clamp(p.hi);
      p.whisker.append(s('line', { x1: x0, x2: x1, y1: p.cy, y2: p.cy }), s('line', { x1: x0, x2: x0, y1: p.cy - 4, y2: p.cy + 4 }), s('line', { x1: x1, x2: x1, y1: p.cy - 4, y2: p.cy + 4 }));
    };
    return { node: panel, rows: plan.rows, marks: top.marks };
  }

  function splitKey(metric) {
    const sample = (hollow) => {
      const svg = s('svg', { class: 'swatch', width: 14, height: 14, viewBox: '0 0 14 14', 'aria-hidden': 'true' });
      svg.append(EX.mark('circle', 7, 7, 4.4, hollow ? { class: 'mark sc-hollow', style: { '--c': 'var(--ink-2)' } } : { class: 'mark', fill: 'var(--ink-2)' }));
      return svg;
    };
    const line = s('svg', { class: 'swatch', width: 14, height: 14, viewBox: '0 0 14 14', 'aria-hidden': 'true' }, s('line', { class: 'sc-mean', x1: 7, x2: 7, y1: 1, y2: 13 }));
    return h('p', { class: 'note sc-key' },
      h('span', {}, sample(false), ' one submission, in a group of ' + MIN_N + ' or more'),
      h('span', {}, sample(true), ' hollow mark: a group of fewer than ' + MIN_N + ' submissions, shown without a mean'),
      h('span', {}, line, ' mean of a group'),
      EX.ceiling(metric) ? h('span', {}, h('i', { class: 'sc-band-key' }), ' 95% interval of the ceiling') : null);
  }

  function splitView(root, width, state) {
    const metric = state.metric;
    const m = EX.metric(metric);
    // No split is the default: one row with every submission.
    const split = state.split && EX.isColourable(state.split) ? state.split : '';
    const split2 = split && state.split2 && EX.feature(state.split2) && EX.isColourable(state.split2) && state.split2 !== split ? state.split2 : '';
    const block = h('section', { class: 'block sc-block', id: 'ex-strip' });
    root.append(block);
    block.append(
      h('h2', {}, 'How they scored: ' + lc(m.label) + (split ? ', split by ' + lc(EX.scale(split).label) : '')),
      h('p', { class: 'sub' }, m.explain + ' Each mark is one submission. Point at a mark or a line for details.'),
      h('div', { class: 'sc-controls' },
        picker('Split by', EX.featureSelect({ value: split, fk: 'split', label: 'Split by', none: 'No split', only: EX.isColourable, onchange: (v) => EX.setState({ split: v, split2: !v || v === split2 ? '' : split2 }) })),
        !split ? null : picker('Then by', EX.featureSelect({ value: split2, fk: 'split2', label: 'Second feature for a grid of panels', none: 'No second feature',
          only: (f) => EX.isColourable(f) && f !== split, onchange: (v) => EX.setState({ split2: v }) }))),
      split ? h('p', { class: 'sc-question' }, EX.feature(split).question) : '');

    const withM = withValue(EX.subs, metric);
    const shown = counted(EX.subs, metric);
    if (!shown.length) {
      block.append(emptyBox('None of the ' + plural(EX.shown().length, 'submission') + ' inside the filter has this measure. ' + EX.fmt.of(withM.length, EX.subs.length) + ' submissions have it. Release a filter or choose another measure.'));
      return;
    }

    const inner = innerWidth(block);
    let rows = null;
    let panels = null;
    if (!split2) {
      const everyone = split ? null : [{ entry: { value: '', label: 'All submissions', explain: null }, subs: EX.subs }];
      const panel = drawPanel(planPanel({ feature: split, subs: EX.subs, metric, width: inner, stacked: inner < NARROW, groups: everyone }));
      block.append(panel.node);
      rows = panel.rows;
    } else {
      const outer = groupsOf(split2, EX.subs);
      const cols = inner < NARROW ? 1 : Math.min(outer.length, inner < 1000 ? 2 : 3);
      const gap = 28;
      const w = Math.floor((inner - gap * (cols - 1)) / cols);
      const entries = entriesOf(split, EX.subs);
      const plans = outer.map((g) => planPanel({ feature: split, subs: g.subs, metric, width: w, stacked: true, entries }));
      // the same row height in every panel, so that the rows of neighbouring panels line up
      const bands = new Map(entries.map((e) => [e.value, Math.max(...plans.map((p) => p.rows.find((row) => row.group.entry === e).band))]));
      const grid = h('div', { class: 'sc-grid', style: { 'grid-template-columns': 'repeat(' + cols + ', ' + w + 'px)', gap: '22px ' + gap + 'px' } });
      panels = outer.map((g, i) => {
        const panel = drawPanel(plans[i], bands);
        const n = counted(g.subs, metric).length;
        grid.append(h('div', { class: 'sc-cell' + (n ? '' : ' is-none') },
          h('h3', { class: 'sc-cell-title' }, EX.scale(split2).label + ': ' + g.entry.label, h('span', { class: 'quiet' }, '  n = ' + n)),
          panel.node));
        return { entry: g.entry, n, rows: panel.rows };
      });
      block.append(grid);
    }
    block.append(splitKey(metric));

    block.append(h('p', { class: 'note' }, EX.fmt.of(withM.length, EX.subs.length) + ' submissions have this measure' +
      (EX.hasFilters() ? ', ' + shown.length + ' of them are inside the filter. Means and n count the submissions inside the filter, the others stay in place and fade' : '') + '.'));

  }

  /* ----------------------------------------------------- (b) Heatmap */

  const HM = {
    r: { label: 'Correlation', word: 'correlation', fmt: (v) => EX.fmt.num(v, 2), cell: (v) => EX.fmt.num(v, 2).replace(/^(−?)0\./, '$1.') },
    rmse: { label: 'Error', word: 'error', fmt: (v) => EX.fmt.metric('rmse', v), cell: (v) => EX.fmt.num(v, 1) },
    dir: { label: 'Direction correct', word: 'share of effects with the correct direction', fmt: (v) => EX.fmt.metric('directional_pct', v), cell: (v) => EX.fmt.num(v, 0) },
  };
  // by_outcome holds, per outcome, the measures across the interventions. by_intervention holds, per intervention, the measures across the outcomes.
  const DIMS = [
    { id: 'outcome', key: 'by_outcome', cols: D.outcomes, title: 'One column per outcome', one: 'outcome', across: 'interventions', twin: 'r_interventions' },
    { id: 'intervention', key: 'by_intervention', cols: D.interventions, title: 'One column per intervention', one: 'intervention', across: 'outcomes', twin: 'r_outcomes' },
  ];

  /** What a cell of a panel says, in one or two plain sentences. */
  function panelHelp(dim, measure) {
    const n = dim.id === 'outcome' ? D.interventions.length : D.outcomes.length;
    const lead = 'Each column is one ' + dim.one + '. ';
    if (measure === 'rmse') return lead + 'A cell shows the error of the submission’s predicted effects ' + (dim.id === 'outcome' ? 'on this outcome' : 'of this intervention') + ', over the ' + n + ' ' + dim.across + ', in percentage points of the scale range.';
    if (measure === 'dir') return lead + 'A cell shows for how many of the ' + n + ' ' + dim.across + ' the submission predicted the direction of the effect ' + (dim.id === 'outcome' ? 'on this outcome' : 'of this intervention') + ' correctly, in percent.';
    return lead + (dim.id === 'outcome'
      ? 'A cell shows how well the submission’s predicted effects on this outcome follow the observed effects across the ' + n + ' interventions.'
      : 'A cell shows how well the submission’s predicted effects of this intervention follow the observed effects across the ' + n + ' outcomes.') +
      ' The measure “' + EX.metric(dim.twin).label + '” asks the same for all ' + dim.one + 's at once.';
  }
  const cellMaps = new Map();
  /** Map group → cell of one submission in one dimension. */
  function cells(sub, dim) {
    const k = sub.id + '|' + dim.key;
    if (!cellMaps.has(k)) cellMaps.set(k, new Map((sub[dim.key] || []).map((c) => [c.group, c])));
    return cellMaps.get(k);
  }
  const hasMeasure = (measure) => EX.subs.some((sub) => DIMS.some((dim) => (sub[dim.key] || []).some((c) => isNum(c[measure]))));

  function rmseRange() {
    const all = EX.subs.flatMap((sub) => DIMS.flatMap((dim) => (sub[dim.key] || []).map((c) => c.rmse))).filter((v) => isNum(v) && v > 0);
    return [Math.min(...all), Math.max(...all)];
  }

  /** Position of a value on the colour scale: −1 to 1 for the two diverging measures, 0 to 1 for the error. */
  function colourPos(measure, v, range) {
    if (measure === 'r') return Math.max(-1, Math.min(1, v));
    if (measure === 'dir') return Math.max(-1, Math.min(1, (v - 50) / 50));
    return Math.max(0, Math.min(1, (Math.log(v) - Math.log(range[0])) / (Math.log(range[1]) - Math.log(range[0]))));
  }

  function cellStyle(measure, t) {
    const pole = measure === 'rmse' ? 'var(--hm-seq)' : t < 0 ? 'var(--hm-neg)' : 'var(--hm-pos)';
    return { background: 'color-mix(in oklab, ' + pole + ' ' + (Math.abs(t) * 100).toFixed(0) + '%, var(--hm-mid))' };
  }

  /** Mean of the submissions with a score in this column, and how many they are. The interval of the correlation comes from the data. */
  function colMean(dim, col, measure) {
    const vals = EX.subs.map((sub) => (cells(sub, dim).get(col.label) || {})[measure]).filter(isNum);
    const out = { v: EX.mean(vals), n: vals.length };
    return measure === 'r' ? Object.assign(out, { lo: col.mean_lo, hi: col.mean_hi }) : out;
  }

  const ZERO_CEILING = 'Ceiling of zero: the effects here differed no more than sampling noise alone would produce';

  function sortedCols(dim, sort, measure) {
    const cols = dim.cols.slice();
    if (sort === 'name') return cols.sort((a, b) => a.label.localeCompare(b.label));
    if (sort === 'mean') return cols.sort((a, b) => (measure === 'rmse' ? 1 : -1) * (colMean(dim, a, measure).v - colMean(dim, b, measure).v));
    return cols.sort((a, b) => b.ceiling - a.ceiling || b.ceiling_hi - a.ceiling_hi);
  }

  function heatHeader(dim, cols, o) {
    const noSignal = (c) => !(c.ceiling > 0);
    const names = h('div', { class: 'hm-line hm-names' }, h('span', { class: 'hm-lab' }),
      cols.map((c) => h('span', { class: 'hm-name' + (noSignal(c) ? ' is-nosignal' : ''), 'data-tip': c.label + (noSignal(c) ? '. ' + ZERO_CEILING + '.' : '') }, h('span', {}, c.label))));
    const ceil = h('div', { class: 'hm-line hm-stat' }, h('span', { class: 'hm-lab', 'data-tip': 'Ceiling of the correlation for this ' + dim.one + '. ' + EX.ceilingNote }, 'Ceiling'),
      cols.map((c) => h('span', { class: 'hm-num hm-ceil' + (noSignal(c) ? ' is-nosignal' : ''),
        'data-tip': c.label + '. ' + (noSignal(c) ? ZERO_CEILING : 'Ceiling of the correlation ' + HM.r.fmt(c.ceiling)) +
          ' (95% interval ' + HM.r.fmt(c.ceiling_lo) + ' to ' + HM.r.fmt(c.ceiling_hi) + ').' }, noSignal(c) ? '–' : HM.r.cell(c.ceiling))));
    const mean = h('div', { class: 'hm-line hm-stat hm-meanline' }, h('span', { class: 'hm-lab', 'data-tip': 'Mean ' + HM[o.measure].word + ' of the submissions with a score here. The tooltip of each column gives their number.' }, 'Mean'),
      cols.map((c) => {
        const mv = colMean(dim, c, o.measure);
        const t = colourPos(o.measure, mv.v, o.range);
        return h('span', { class: 'hm-num hm-cell' + (Math.abs(t) > 0.6 ? ' is-strong' : '') + (noSignal(c) ? ' is-nosignal' : ''), style: cellStyle(o.measure, t),
          'data-tip': c.label + '. Mean ' + HM[o.measure].word + ' of the ' + mv.n + ' submissions with a score here: ' + HM[o.measure].fmt(mv.v) +
            (isNum(mv.lo) ? ' (95% interval ' + HM.r.fmt(mv.lo) + ' to ' + HM.r.fmt(mv.hi) + ').' : '.') }, HM[o.measure].cell(mv.v));
      }));
    return h('div', { class: 'hm-head' }, names, o.measure === 'r' ? ceil : null, mean);
  }

  function heatRow(sub, dim, cols, o) {
    const map = cells(sub, dim);
    const row = h('div', { class: 'hm-line hm-row', 'data-sub': sub.id, tabindex: '-1', role: 'button', 'aria-label': sub.label + ', ' + lc(dim.title) },
      h('span', { class: 'hm-lab' }, o.swatches ? EX.swatch(EX.entry(sub, EX.state.color)) : null, sub.short));
    cols.forEach((c) => {
      const v = (map.get(c.label) || {})[o.measure];
      const grey = !(c.ceiling > 0) ? ' is-nosignal' : '';
      if (!isNum(v)) {
        row.append(h('span', { class: 'hm-cell is-empty' + grey, 'data-tip': sub.label + ' · ' + c.label + ': no value' + (o.measure === 'r' ? '. The predictions of this submission are constant here, so there is no correlation.' : '') }, '·'));
        return;
      }
      const t = colourPos(o.measure, v, o.range);
      row.append(h('span', { class: 'hm-cell' + (Math.abs(t) > 0.6 ? ' is-strong' : '') + grey, style: cellStyle(o.measure, t),
        'data-tip': sub.label + ' · ' + c.label + ': ' + HM[o.measure].fmt(v) + (grey ? ' · ' + lc(ZERO_CEILING) : '') }, o.numbers ? HM[o.measure].cell(v) : null));
    });
    return row;
  }

  function heatPanel(dim, o) {
    const cols = sortedCols(dim, o.sort, o.measure);
    const colW = (o.width - o.lab) / cols.length;
    const panel = h('div', { class: 'hm-panel' + (colW < 30 ? ' is-tight' : '') + (o.numbers && colW >= 26 ? ' has-numbers' : ''), 'data-roving': true,
      style: { '--hm-cols': cols.length, '--hm-lab': o.lab + 'px', width: o.width + 'px' } });
    const opts = Object.assign({}, o, { numbers: o.numbers && colW >= 26 });
    panel.append(h('div', { class: 'hm-intro' },
      h('h3', { class: 'hm-title' }, dim.title, h('span', { class: 'quiet' }, '  ' + cols.length + ' ' + dim.one + 's')),
      h('p', { class: 'hm-help' }, panelHelp(dim, o.measure))));
    panel.append(heatHeader(dim, cols, opts));
    o.groups.forEach((g) => {
      if (g.entry) {
        const inside = g.subs.filter(EX.passes).length;
        panel.append(h('div', { class: 'hm-group' }, g.entry.label, h('span', { class: 'quiet' }, '  n = ' + (inside < g.subs.length ? inside + ' inside the filter, ' + g.subs.length + ' in all' : g.subs.length))));
      }
      g.subs.forEach((sub) => panel.append(heatRow(sub, dim, cols, opts)));
    });
    return panel;
  }

  function heatLegend(measure, range) {
    const diverging = measure !== 'rmse';
    const ends = measure === 'r' ? [HM.r.fmt(-1), HM.r.fmt(0), HM.r.fmt(1)] : measure === 'dir' ? [HM.dir.fmt(0), HM.dir.fmt(50), HM.dir.fmt(100)] : [HM.rmse.fmt(range[0]), '', HM.rmse.fmt(range[1])];
    return h('div', { class: 'hm-legend' },
      h('span', { class: 'hm-legend-scale' },
        h('i', { class: 'hm-ramp ' + (diverging ? 'is-div' : 'is-seq') }),
        h('span', { class: 'hm-ramp-ticks' }, ends.map((t) => h('span', {}, t)))),
      h('span', { class: 'hm-legend-text' }, measure === 'r' ? 'Correlation with the observed effects. Grey is no correlation.'
        : measure === 'dir' ? 'Share of effects with the correct direction. Grey is one half.' : 'Error in percentage points of the scale range, logarithmic colour steps. A stronger colour is a larger error.'),
      h('span', { class: 'hm-legend-text' }, h('i', { class: 'hm-fade-key' }), (measure === 'r' ? '– and faded columns. ' : 'Faded columns. ') + ZERO_CEILING + '.'),
      h('span', { class: 'hm-legend-text' }, h('span', { class: 'hm-cell is-empty hm-key-empty' }, '·'), measure === 'r' ? 'no correlation, the predictions are constant here' : 'no value'));
  }

  function heatmap(root, width, state) {
    const measure = HM[state.hm] && hasMeasure(state.hm) ? state.hm : 'r';
    const sort = ['ceiling', 'mean', 'name'].includes(state.hsort) ? state.hsort : 'ceiling';
    const metric = state.metric;
    const split = state.split && EX.isColourable(state.split) ? state.split : 'pipeline_kind';
    const ownSplit = !!(state.split && EX.isColourable(state.split));
    // rows: grouped by the split feature and in label order (the default), in label order, or ordered by the measure
    // Without a split the rows stand in label order. With one they are grouped by it, unless another order is chosen.
    const rowsBy = state.hrows === 'score' || state.hrows === 'label' ? state.hrows : ownSplit ? 'group' : 'label';
    const numbers = state.hnum !== '0';
    const block = h('section', { class: 'block sc-block', id: 'sc-heat' });
    root.append(block);
    const nNo = (dim) => dim.cols.filter((c) => !(c.ceiling > 0)).length;
    const splitName = lc(EX.scale(split).label);
    const byScore = 'By score (' + lc(EX.metric(metric).label) + ')';
    block.append(
      h('h2', {}, 'Outcome by outcome and intervention by intervention'),
      h('p', { class: 'sub' }, 'Each row is one submission, each column one outcome (left) or one intervention (right). A cell shows the ' + HM[measure].word + ' within that column. ',
        h('span', { class: 'term', tabindex: 0, 'data-tip': EX.ceilingRowNote + ' Intervals are available for the measures over all effects only, so a single cell has none.' }, 'Faded columns have a ceiling of zero'), '.'),
      h('div', { class: 'sc-controls' },
        segmented('Order of rows', 'hrows', ownSplit ? [['', 'Grouped by ' + splitName], ['label', 'By label'], ['score', byScore]] : [['', 'By label'], ['score', byScore]],
          rowsBy === 'score' ? 'score' : ownSplit && rowsBy === 'label' ? 'label' : ''),
        segmented('Numbers', 'hnum', [['', 'On'], ['0', 'Off']], numbers ? '' : '0')));

    const ordered = rowsBy === 'score' ? EX.sorted(EX.subs, 'score', metric) : EX.sorted(EX.subs, 'label');
    const groups = rowsBy === 'group' ? groupsOf(split, ordered) : [{ entry: null, subs: ordered }];
    const range = rmseRange();
    block.append(heatLegend(measure, range));

    const inner = innerWidth(block);
    const side = inner >= 980;
    const gap = 30;
    const w = side ? Math.floor((inner - gap) / 2) : inner;
    const lab = w < 420 ? 34 : 56;
    const bar = document.getElementById('ex-bar');
    const wrap = h('div', { class: 'hm-wrap' + (side ? ' is-side' : ''), style: { gap: '26px ' + gap + 'px', '--hm-top': (bar && width >= 760 ? bar.offsetHeight : 0) + 'px' } });
    DIMS.forEach((dim) => wrap.append(heatPanel(dim, { measure, sort, groups, numbers, range, width: w, lab, swatches: lab > 40 })));
    block.append(wrap);
    const ns = DIMS.flatMap((dim) => dim.cols.map((c) => colMean(dim, c, measure).n));
    const short = ns.filter((n) => n < EX.subs.length).length;
    block.append(h('p', { class: 'note' }, 'The line “Mean” is the mean of the submissions with a score in the column' + (EX.hasFilters() ? ', over all ' + EX.subs.length + ' submissions and independent of the filter' : '') + '. ' +
      (short ? 'In ' + EX.fmt.of(short, ns.length) + ' columns some submissions have no score, where their predictions are constant. The smallest n of a column is ' + Math.min(...ns) + ' of ' + EX.subs.length + '. '
        : 'Every column has a score for all ' + EX.subs.length + ' submissions. ') + 'Point at a mean to see its n.'));
    const order = rowsBy === 'score' ? 'Rows are ordered by ' + lc(EX.metric(metric).label) + ', ' + EX.sortPhrase(metric) + '.'
      : rowsBy === 'label' ? 'Rows stand in label order.' : 'Rows are grouped by ' + splitName + ' (the feature chosen under “Split by” above) and stand in label order within a group.';
    block.append(h('p', { class: 'note' }, order + ' Point at a cell for the exact value, select a row to open the submission.' +
      (measure === 'r' ? '' : ' A ceiling exists for the correlation only. Columns are faded where that ceiling is zero.')));
  }

  /* The two blocks are drawn by the Overview, under the map (view_overview.js). */
  EX.scoreSplit = splitView;
  EX.scoreHeat = heatmap;
})();
