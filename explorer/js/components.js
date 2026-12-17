/* Submission explorer: shared components
 * =========================================================================
 * All components hang on window.EX (see core.js and js/README.md).
 *
 *   EX.legend(feature)                     clickable legend, toggles filters
 *   EX.scoreAxis({metric, width, ...})     axis group with ceiling band and reference marks
 *   EX.dotStrip({metric, width, ...})      one dot per submission on a scoreAxis
 *   EX.miniScore(sub, metric)              small HTML axis with one dot (cards, lists)
 *   EX.featureChip(sub, feature)           "label: value" chip, click opens the evidence
 *   EX.evidenceCard(sub, feature)          question, meaning of the code, quote, place, note
 *   EX.infoCells(sub)                      the 11 + 2 cells of effect and baseline information
 *   EX.stages() / EX.path(sub)             stage slots and the stations a submission passes
 *   EX.pipelineStrip(sub)                  mini pipeline glyph
 *   EX.pipelineSlots(sub)                  full pipeline in fixed stage slots
 *   EX.subLink(sub)                        link that opens a submission
 *   EX.stepGraph(sub) / EX.stepSummary(sub) / EX.stepExtras(sub) / EX.sourcesCard(sub, sources, basis)
 *                                          steps from window.STEPS, null when not built for the submission
 *   EX.badges(sub)                         badges of the process map
 * ========================================================================= */
(function () {
  'use strict';
  const EX = window.EX;
  const { h, s } = EX;
  const isNum = (v) => typeof v === 'number' && isFinite(v);

  /* ------------------------------------------------------------- Legend */

  /** Legend of a feature. Every entry is a button that toggles the filter on its value. */
  EX.legend = function (feature) {
    const sc = EX.scale(feature);
    const cb = EX.feature(feature);
    const active = EX.state.filters[feature] || [];
    // with a filter on, the counts say how many of each group are inside it: "Persona 12 of 35"
    const inside = EX.hasFilters() ? EX.counts(feature, EX.shown()) : null;
    const items = sc.present.map((e) =>
      h('button', {
        class: 'legend-item' + (inside && !inside.get(e.value) ? ' is-none' : ''), type: 'button', 'aria-pressed': String(active.includes(e.value)),
        'data-fk': 'legend:' + e.value, 'data-tip': e.explain ? EX.fmt.sentence(EX.plain(e.explain, feature)) : null,
        onclick: () => EX.toggleFilter(feature, e.value),
      }, EX.swatch(e), h('span', {}, e.label), h('span', { class: 'legend-n' }, inside ? EX.fmt.of(inside.get(e.value) || 0, e.n) : String(e.n)))
    );
    const tip = [cb.question ? EX.plain(cb.question, feature) : '', feature === 'main_model_eci' ? EX.capabilityNote : ''].filter(Boolean).join(' ');
    return h('div', { class: 'legend', role: 'group', 'aria-label': 'Legend: ' + sc.label },
      h('span', { class: 'legend-title', 'data-tip': tip || null, tabindex: tip ? 0 : null }, sc.label), items);
  };

  /**
   * The values of a feature as cards with their definitions. A card narrows every page to its value.
   * Pointing at a card calls EX.legendHover(subs, entry, words) where a view has set it (the map highlights the lines).
   */
  EX.legendCards = function (feature) {
    const sc = EX.scale(feature);
    const isRoute = feature === 'route';
    const active = EX.state.filters[feature] || [];
    const inside = EX.hasFilters() ? EX.counts(feature, EX.shown()) : null;
    const hover = (subs, e, words) => { if (EX.legendHover && EX.state.view === 'overview') EX.legendHover(subs, e, words); };
    const cards = sc.present.map((e) => {
      const subs = EX.subs.filter((sub) => EX.codeOf(sub, feature) === e.value);
      const kinds = isRoute ? EX.scale('pipeline_kind').present.filter((kd) => subs.some((sub) => EX.codeOf(sub, 'pipeline_kind') === kd.value)) : [];
      const plain = e.explain ? EX.fmt.sentence(EX.plain(e.explain, feature)).replace(/\.$/, '') + '.' : '';
      const words = (isRoute && EX.routeWords && EX.routeWords(e.value)) || plain;
      const btn = h('button', {
        class: 'pm-route' + (inside && !inside.get(e.value) ? ' is-none' : ''), type: 'button', 'aria-pressed': String(active.includes(e.value)), 'data-fk': 'legend:' + e.value,
        'data-tip': active.includes(e.value) ? 'Select to release this filter.' : 'Select to show only these submissions on every page.',
        onclick: () => EX.toggleFilter(feature, e.value),
      },
      h('span', { class: 'pm-route-head' }, EX.swatch(e), h('span', { class: 'pm-route-name' }, e.label),
        h('span', { class: 'legend-n' }, inside ? EX.fmt.of(inside.get(e.value) || 0, e.n) : String(e.n))),
      words ? h('span', { class: 'pm-route-words' }, words) : null,
      kinds.length ? h('span', { class: 'pm-route-kind' }, kinds.map((kd) => kd.label).join(' and ') + ' pipelines') : null);
      btn.addEventListener('mouseenter', () => hover(subs, e, words));
      btn.addEventListener('focus', () => hover(subs, e, words));
      btn.addEventListener('mouseleave', () => hover(null));
      btn.addEventListener('blur', () => hover(null));
      return btn;
    });
    const question = isRoute ? 'A route is the way a pipeline arrives at its numbers.' : EX.plain(EX.feature(feature).question || '', feature);
    return h('div', { class: 'legend-cards', role: 'group', 'aria-label': 'Values of the feature ' + sc.label },
      h('p', { class: 'pm-routes-title' }, h('span', { class: 'legend-title' }, sc.label), ' ', question, ' Select a value to narrow every page to it.'),
      h('div', { class: 'pm-routes' }, cards));
  };

  /* --------------------------------------------------------- Score axis */

  function tickText(metric, v, step) {
    const digits = v !== 0 && Math.abs(v) < 1 ? (step < 0.1 ? 2 : 1) : step < 1 && step > 0 ? 1 : 0;
    return EX.fmt.num(v, EX.metric(metric).log ? (v < 1 ? 1 : 0) : digits);
  }

  function labelRows(marks, width) {
    const ends = [];
    marks.sort((a, b) => a.x - b.x).forEach((m) => {
      const w = m.text.length * 6.1 + 10;
      m.cx = Math.max(w / 2 + 1, Math.min(width - w / 2 - 1, m.x));
      let row = 0;
      while (ends[row] != null && ends[row] > m.cx - w / 2) row++;
      ends[row] = m.cx + w / 2;
      m.row = row;
    });
    return ends.length;
  }

  function referenceMarks(metric, x, human) {
    const m = EX.metric(metric);
    const marks = [];
    const c = EX.ceiling(metric);
    if (c) marks.push({ kind: 'ceiling', v: c.v, lo: c.lo, hi: c.hi, name: 'Ceiling', tip: EX.ceilingNote });
    if (isNum(m.ideal)) marks.push({ kind: 'ideal', v: m.ideal, name: m.idealLabel, tip: m.explain });
    EX.refs(metric, { human }).forEach((r) => marks.push({ kind: 'ref', v: r.v, lo: r.lo, hi: r.hi, name: r.label, tip: r.explain }));
    marks.forEach((mk) => {
      mk.x = x(mk.v);
      mk.text = mk.name + ' ' + EX.fmt.metric(metric, mk.v);
      const range = EX.fmt.interval(metric, mk.lo, mk.hi);
      mk.tip = mk.name + ': ' + EX.fmt.metric(metric, mk.v) + (range ? ' (95% interval ' + range + '). ' : '. ') + mk.tip;
    });
    return marks;
  }

  /**
   * Horizontal axis of a metric with the ceiling band and labelled reference marks.
   * opts: {metric, width, height (of the plot area), compact, domain, pad, title, human}.
   * human: true also draws "Human replication". It is off by default, the ceiling is the one reference.
   * Returns {g, x, top, bottom, height}: put your marks between top and bottom with x(value).
   */
  EX.scoreAxis = function (opts) {
    const { metric, width, compact = false } = opts;
    const height = opts.height || 60;
    const pad = opts.pad == null ? (compact ? 6 : 14) : opts.pad;
    const x = EX.xScale(metric, [pad, width - pad], opts.domain || EX.domain(metric, { human: opts.human }));
    const marks = referenceMarks(metric, x, opts.human);
    const rows = compact ? 0 : labelRows(marks, width);
    const top = compact ? 2 : rows * 14 + 6;
    const bottom = top + height;
    const g = s('g', { class: 'axis' + (compact ? ' axis-compact' : '') });

    const ceil = marks.find((mk) => mk.kind === 'ceiling');
    if (ceil && isNum(ceil.lo)) {
      g.append(s('rect', { class: 'ceil-band', x: x.clamp(ceil.lo), y: top, width: Math.max(0, x.clamp(ceil.hi) - x.clamp(ceil.lo)), height, 'data-tip': ceil.tip }));
    }
    const ticks = x.ticks(compact ? 3 : Math.max(3, Math.round(width / 110)));
    const step = ticks.length > 1 ? ticks[1] - ticks[0] : 1;
    ticks.forEach((t) => {
      if (!compact) g.append(s('line', { class: 'grid', x1: x(t), x2: x(t), y1: top, y2: bottom }));
      if (!compact) g.append(s('text', { class: 'tick', x: x(t), y: bottom + 14, 'text-anchor': 'middle' }, tickText(metric, t, step)));
    });
    g.append(s('line', { class: 'baseline', x1: x.range[0], x2: x.range[1], y1: bottom, y2: bottom }));
    marks.forEach((mk) => {
      g.append(s('line', { class: 'refline refline-' + mk.kind, x1: mk.x, x2: mk.x, y1: compact ? top : top - 4 - mk.row * 14, y2: bottom }));
      g.append(s('line', { class: 'hit', x1: mk.x, x2: mk.x, y1: top, y2: bottom, 'data-tip': mk.tip }));
    });
    if (!compact) marks.forEach((mk) => {
      g.append(s('text', { class: 'reflabel reflabel-' + mk.kind, x: mk.cx, y: top - 8 - mk.row * 14, 'text-anchor': 'middle', 'data-tip': mk.tip }, mk.text));
    });
    let total = bottom + (compact ? 3 : 20);
    if (opts.title) {
      g.append(s('text', { class: 'axis-title', x: x.range[0], y: total + 12 }, EX.metric(metric).label + (EX.metric(metric).unit.trim() ? ' (' + EX.metric(metric).unit.trim() + ')' : '')));
      total += 18;
    }
    return { g, x, top, bottom, height: total, marks };
  };

  /* ---------------------------------------------------------- Dot strip */

  function beeswarm(points, r, half) {
    const d = 2 * r + 1.6;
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
  }

  /**
   * One mark per submission on the axis of a metric. Marks carry data-sub, so click, tooltip,
   * filter fading and linked hover come from core.
   * opts: {metric, width, height, subs, colorBy, r, compact, domain, title}.
   * The returned svg has .exInfo = {n, total} (submissions with a value).
   */
  EX.dotStrip = function (opts) {
    const metric = opts.metric || EX.state.metric;
    const colorBy = opts.colorBy || EX.state.color;
    const subs = opts.subs || EX.subs;
    const r = opts.r || 5;
    const height = opts.height || 110;
    const ax = EX.scoreAxis(Object.assign({}, opts, { metric, height }));
    const mid = ax.top + height / 2;
    const points = subs.map((sub) => Object.assign({ sub }, EX.score(sub, metric))).filter((p) => p.v != null).sort((a, b) => a.v - b.v);
    points.forEach((p) => (p.x = ax.x(p.v)));
    beeswarm(points, r, height / 2 - r - 1);

    const whisker = s('g', { class: 'whisker' });
    const dots = s('g', { class: 'dots', 'data-roving': true });
    points.forEach((p) => {
      const node = EX.mark(EX.entry(p.sub, colorBy).shape, p.x, mid + p.y, r, EX.markAttrs(EX.entry(p.sub, colorBy)));
      node.setAttribute('data-sub', p.sub.id);
      node.classList.add('dot');
      dots.append(node);
    });
    const m = EX.metric(metric);
    const svg = s('svg', {
      class: 'dotstrip ex-hoverable', width: opts.width, height: ax.height, viewBox: '0 0 ' + opts.width + ' ' + ax.height, role: 'group',
      'aria-label': m.label + ', one mark per submission, ' + points.length + ' of ' + subs.length + ' with a value. Use the arrow keys to move along the axis.',
    }, ax.g, whisker, dots);
    svg.exInfo = { n: points.length, total: subs.length };
    svg.exHover = function (id) {
      whisker.replaceChildren();
      const p = points.find((q) => q.sub.id === id);
      if (!p || p.lo == null) return;
      const y = mid + p.y;
      const x0 = ax.x.clamp(p.lo);
      const x1 = ax.x.clamp(p.hi);
      whisker.append(s('line', { x1: x0, x2: x1, y1: y, y2: y }), s('line', { x1: x0, x2: x0, y1: y - 4, y2: y + 4 }), s('line', { x1: x1, x2: x1, y1: y - 4, y2: y + 4 }));
    };
    return svg;
  };

  /** Small HTML axis with the submission as one mark, the ceiling as band and tick. Scales with its container. */
  EX.miniScore = function (sub, metric, opts = {}) {
    const id = metric || EX.state.metric;
    const x = EX.xScale(id, [0, 100], opts.domain);
    const sc = EX.score(sub, id);
    const pct = (v) => Math.max(0, Math.min(100, x(v))) + '%';
    const track = h('div', { class: 'mini-track' });
    const c = EX.ceiling(id);
    const m = EX.metric(id);
    if (c) {
      track.append(h('span', { class: 'mini-band', style: { left: pct(c.lo), width: 'calc(' + pct(c.hi) + ' - ' + pct(c.lo) + ')' } }));
      track.append(h('span', { class: 'mini-ceil', style: { left: pct(c.v) }, 'data-tip': 'Ceiling ' + EX.fmt.metric(id, c.v) }));
    }
    if (isNum(m.ideal)) track.append(h('span', { class: 'mini-ceil', style: { left: pct(m.ideal) }, 'data-tip': m.idealLabel + ' ' + EX.fmt.metric(id, m.ideal) }));
    if (m.zero && x.domain[0] < 0) track.append(h('span', { class: 'mini-zero', style: { left: pct(0) } }));
    if (sc.v != null) {
      if (opts.interval && sc.lo != null) track.append(h('span', { class: 'mini-whisker', style: { left: pct(sc.lo), width: 'calc(' + pct(sc.hi) + ' - ' + pct(sc.lo) + ')' } }));
      track.append(h('span', { class: 'mini-dot', style: { left: pct(sc.v) } }, EX.swatch(EX.entry(sub, opts.colorBy || EX.state.color))));
    }
    return h('div', { class: 'mini-score' }, track, h('span', { class: 'mini-value' }, sc.v == null ? 'no value' : EX.fmt.metric(id, sc.v)));
  };

  /* ------------------------------------------------- Chips and evidence */

  function field(label, node) {
    return node ? h('div', { class: 'ev-field' }, h('div', { class: 'ev-label' }, label), h('div', { class: 'ev-text' }, node)) : null;
  }

  /** Line under a quote that holds words in square brackets. */
  EX.bracketNote = 'Where a quote would identify a team, the words were replaced by a description in square brackets.';
  const hasBrackets = (text) => /\[[A-Za-z][^\]]*\]/.test(String(text || ''));
  // The place of a source in words. The public version leaves the line numbers out: the item of the form is enough.
  function placeText(where) {
    let t = String(where || '').replace(/_/g, ' ').trim();
    if (EX.isPublic) t = t.replace(/,? lines? \d+(?: (?:to|and) \d+)?(?: of the form)?/g, '').trim();
    return t ? EX.fmt.sentence(t) : '';
  }
  /** A quote with its place. In the public version the place alone, with a line that says so. */
  /** The submission whose deposit holds a quote: the one named in the place ("registration form of submission_3_c"), else `sub`. */
  function depositOf(where, sub) {
    const w = String(where || '');
    if (!/^(registration form|public deposit)/i.test(w)) return null;
    const other = w.match(/registration form of (submission_\d+(?:_[a-z])?)/);
    return other ? EX.byId.get(other[1]) || null : sub || null;
  }
  function quoteNode(text, where, sub) {
    const place = placeText(where);
    const target = depositOf(where, sub);
    // a quote from a registration form links to its line in the form, any other quote to the deposit
    const inForm = /^registration form/i.test(String(where || ''));
    const line = (String(where || '').match(/lines? (\d+)/) || [])[1];
    const link = !target ? null : (inForm && EX.formLink(target, target === sub ? 'open the form' : 'open the form of ' + target.label, line))
      || EX.depositLink(target, target === sub ? 'open the deposit' : 'open the deposit of ' + target.label);
    const placeLine = place || link ? h('div', { class: 'quote-where' }, place, place && link ? ' \u00b7 ' : '', link) : null;
    if (!text) {
      return h('div', { class: 'quote-where' }, (place ? place + '. ' : '') + (EX.isPublic ? EX.publicQuoteNote : 'No quote is stored.'), link ? [' ', link] : null);
    }
    return [h('blockquote', {}, text), placeLine,
      hasBrackets(text) ? h('div', { class: 'quote-note' }, EX.bracketNote) : null];
  }
  EX.quoteNode = quoteNode;

  /** What the coding says about one feature of one submission, with the quote and where it is from. */
  EX.evidenceCard = function (sub, feature) {
    const cb = EX.feature(feature);
    const sc = EX.scale(feature);
    const raw = sub.codes[feature];
    const entry = EX.entry(sub, feature);
    const ev = (sub.evidence || {})[feature] || {};
    const binned = sc.type === 'binned' && raw != null && raw !== '';
    const code = EX.rawLabel(sub, feature);
    const place = [ev.source, ev.place].filter(Boolean).join(', ');
    const third = binned ? ' This lies in the ' + entry.explain + '. The submissions of that third range from ' + entry.label.replace(' to ', ' to ') + '.' : '';
    const model = feature === 'main_model' || feature === 'main_model_eci' ? EX.models(sub) : null;
    const quote = ev.quote ? quoteNode(ev.quote, place, sub)
      : EX.isPublic ? h('span', { class: 'quiet' }, (place ? 'Source: ' + placeText(place).charAt(0).toLowerCase() + placeText(place).slice(1) + '. ' : '') + EX.publicQuoteNote)
        : h('span', { class: 'quiet' }, 'No quote is stored for this code.');
    return h('div', { class: 'evidence' },
      field('Question', EX.plain(cb.question, feature)),
      field('Code of ' + sub.label, h('span', {}, h('b', {}, code), entry.explain && !binned ? ': ' + EX.plain(entry.explain, feature) : '', third)),
      model && model.multi ? field('Several models', 'This entry uses ' + (model.n > 1 ? model.n : 'several') + ' models: ' + model.all.join(', ') + '. The coding names the first one listed as the main model, and the capability index refers to it.') : null,
      feature === 'main_model_eci' ? field('What the index is', EX.capabilityNote) : null,
      field('Quote', quote),
      ev.quote || EX.isPublic ? null : field('Where it is from', placeText(place)),
      EX.showNotes ? field('Note of the coder', EX.plain(ev.note, feature)) : null,
      field('Rule for borderline cases', EX.plain(cb.borderline_rule, feature)));
  };

  /** Chip "label: value". A click opens the evidence card in a popover. */
  EX.featureChip = function (sub, feature, opts = {}) {
    const sc = EX.scale(feature);
    const entry = EX.entry(sub, feature);
    const hasQuote = !!((sub.evidence || {})[feature] || {}).quote;
    const chip = h('button', {
      class: 'chip chip-' + entry.kind + (hasQuote ? ' has-quote' : ''), type: 'button', 'data-pop': true, 'aria-haspopup': 'dialog',
      onclick: () => EX.popover.open(chip, EX.evidenceCard(sub, feature), sc.label),
    }, opts.valueOnly ? null : h('span', { class: 'chip-label' }, sc.label), h('span', { class: 'chip-value' }, EX.rawLabel(sub, feature)));
    return chip;
  };

  /** The 11 cells of effect information and the 2 of baseline information. Filled = yes, empty = no, hatched = cannot be seen. */
  EX.infoCells = function (sub) {
    const cell = (f) => {
      const v = sub.codes[f];
      const state = v === 'yes' ? 'yes' : v === 'no' ? 'no' : 'unclear';
      return h('span', { class: 'info-cell is-' + state, 'data-tip': EX.scale(f).label + ': ' + EX.rawLabel(sub, f) });
    };
    const yes = (list) => list.filter((f) => sub.codes[f] === 'yes').length;
    return h('div', {
      class: 'info-cells', role: 'img',
      'aria-label': 'Effect information: ' + EX.fmt.of(yes(EX.effectInfo), EX.effectInfo.length) + ' elements. Baseline information: ' + EX.fmt.of(yes(EX.baselineInfo), EX.baselineInfo.length) + ' elements.',
    }, h('span', { class: 'info-group' }, EX.effectInfo.map(cell)), h('span', { class: 'info-group' }, EX.baselineInfo.map(cell)));
  };

  /** Link that opens a submission. Carries data-sub, so it takes part in linked hover. */
  EX.subLink = function (sub, text) {
    return h('a', { class: 'sub-link', href: EX.href({ sel: sub.id }), 'data-sub': sub.id, 'data-notip': true }, text || sub.label);
  };

  /* ----------------------------------------------------------- Pipeline */

  // Used while window.PROCESS_MAP is missing: one stage per coded feature, one station per code.
  const FALLBACK_STAGES = [
    ['prior_findings_in_prompt', 'Earlier findings in the prompt'],
    ['persona_content', 'Description of a person'],
    ['effect_origin', 'Origin of the effects'],
    ['q6a_model_multiplicity', 'Models'],
    ['answer_readout', 'Readout of the answer'],
    ['several_answers', 'Answers per estimate'],
    ['effect_size_adjustment', 'Correction of effect sizes'],
    ['tier', 'Submitted tier'],
  ];

  function fallbackStages() {
    return FALLBACK_STAGES.filter(([f]) => EX.feature(f)).map(([f, label]) => ({
      id: f, label, question: EX.feature(f).question, detail_columns: [f],
      nodes: EX.scale(f).present.map((e) => ({ id: f + ':' + e.value, label: e.label, description: e.explain, rule: { any: [{ [f]: [e.value] }] } })),
    }));
  }

  let stageCache = null;
  /** Stage slots of the pipeline: window.PROCESS_MAP.stages when present, a stage per coded feature otherwise. */
  EX.stages = function () {
    if (!stageCache) stageCache = window.PROCESS_MAP && window.PROCESS_MAP.stages ? window.PROCESS_MAP.stages : fallbackStages();
    return stageCache;
  };
  EX.hasProcessMap = () => !!(window.PROCESS_MAP && window.PROCESS_MAP.stages);

  function ruleHolds(rule, codes) {
    if (!rule) return false;
    if (rule.always) return true;
    return (rule.any || []).some((clause) =>
      Object.entries(clause).every(([col, allowed]) => allowed.map(String).includes(codes[col] == null ? '' : String(codes[col])))
    );
  }
  EX.ruleHolds = ruleHolds;

  /** The path of a submission: [{stage, nodes, index}] with its stations per stage (index = positions in the stage).
   *  Read from window.PROCESS_MAP.paths when present, from the station rules otherwise. */
  EX.path = function (sub) {
    const stored = window.PROCESS_MAP && window.PROCESS_MAP.paths && window.PROCESS_MAP.paths[sub.id];
    return EX.stages().map((stage) => {
      const ids = stored && stored.nodes ? stored.nodes[stage.id] || [] : null;
      const on = (n) => (ids ? ids.includes(n.id) : ruleHolds(n.rule, sub.codes));
      const index = stage.nodes.map((n, i) => (on(n) ? i : -1)).filter((i) => i >= 0);
      return { stage, index, nodes: index.map((i) => stage.nodes[i]) };
    });
  };
  /** Badges of a submission from the process map: [{id, label, description}]. Empty without the map. */
  EX.badges = function (sub) {
    const map = window.PROCESS_MAP;
    const stored = map && map.paths && map.paths[sub.id];
    return stored ? (map.badges || []).filter((b) => (stored.badges || []).includes(b.id)) : [];
  };
  EX.pathText = (sub) => EX.path(sub).map((p) => p.stage.label + ': ' + (p.nodes.map((n) => n.label).join(' and ') || 'none')).join('. ');

  /**
   * Mini pipeline glyph. One column per stage, one height per station of that stage, so two
   * submissions with the same pipeline draw the same line. opts: {step, height}.
   */
  EX.pipelineStrip = function (sub, opts = {}) {
    const path = EX.path(sub);
    const step = opts.step || Math.min(13, Math.floor((opts.width || 150) / path.length));
    const height = opts.height || 26;
    const color = EX.entry(sub, 'pipeline_kind').color;
    const width = step * path.length;
    const yOf = (stage, i) => (stage.nodes.length < 2 ? height / 2 : 4 + (i * (height - 8)) / (stage.nodes.length - 1));
    const svg = s('svg', { class: 'pipe-mini', width, height, viewBox: '0 0 ' + width + ' ' + height, role: 'img', 'aria-label': 'Pipeline. ' + EX.pathText(sub) });
    let prev = [];
    path.forEach((p, k) => {
      const x = step * k + step / 2;
      p.stage.nodes.forEach((n, i) => svg.append(s('circle', { class: 'pipe-slot', cx: x, cy: yOf(p.stage, i), r: 1 })));
      if (!p.index.length) return;
      // a stage with several stations is a branch that merges again in the next stage
      const here = p.index.map((i) => [x, yOf(p.stage, i)]);
      prev.forEach(([x0, y0]) => here.forEach(([x1, y1]) => svg.append(s('line', { class: 'pipe-line', x1: x0, y1: y0, x2: x1, y2: y1, stroke: color }))));
      prev = here;
    });
    path.forEach((p, k) => {
      const x = step * k + step / 2;
      p.index.forEach((i) => svg.append(s('circle', { class: 'pipe-stop', cx: x, cy: yOf(p.stage, i), r: 2.6, fill: color })));
    });
    return svg;
  };

  function nodeDetails(sub, stage, node) {
    const cols = new Set(stage.detail_columns || []);
    ((node.rule && node.rule.any) || []).forEach((clause) => Object.keys(clause).forEach((c) => cols.add(c)));
    const feats = [...cols].filter((f) => EX.feature(f));
    return h('div', { class: 'evidence' },
      node.description ? h('p', {}, EX.fmt.sentence(node.description)) : null,
      h('div', { class: 'ev-label' }, 'Codes behind this station'),
      h('div', { class: 'chips' }, feats.map((f) => EX.featureChip(sub, f))));
  }

  /**
   * The pipeline in fixed stage slots: every stage is a row, the stations of the submission are
   * marked, the other stations stay visible in grey. A click on a marked station opens its codes.
   */
  EX.pipelineSlots = function (sub) {
    const color = EX.entry(sub, 'pipeline_kind').color;
    const rows = EX.path(sub).map((p, k) => {
      const stations = p.stage.nodes.map((node, i) => {
        if (!p.index.includes(i)) return h('span', { class: 'slot-node' }, node.label);
        const btn = h('button', { class: 'slot-node is-on', type: 'button', 'data-pop': true, style: { '--kind': color },
          onclick: () => EX.popover.open(btn, nodeDetails(sub, p.stage, node), p.stage.label + ': ' + node.label) }, node.label);
        return btn;
      });
      return h('li', { class: 'slot-row' + (p.index.length ? '' : ' is-skipped') },
        h('span', { class: 'slot-no', 'aria-hidden': 'true' }, String(k + 1)),
        h('span', { class: 'slot-stage', 'data-tip': p.stage.question || null }, p.stage.label),
        h('span', { class: 'slot-nodes' }, stations, p.index.length ? null : h('span', { class: 'quiet' }, 'No station of this stage applies.')));
    });
    return h('ol', { class: 'slots', style: { '--kind': color } }, rows);
  };

  /* --------------------------------------------------------- Step graph */

  // Fixed lanes for the steps of window.STEPS, in reading order. Unknown stages are appended.
  const STEP_LANES = [
    ['development', 'Before the run'],
    ['materials', 'Study materials'],
    ['information', 'Information given'],
    ['persona', 'Persons described'],
    ['model_call', 'Model call'],
    ['readout', 'Readout'],
    ['aggregation', 'Aggregation'],
    ['correction', 'Correction'],
    ['delivery', 'Delivery'],
  ];
  const BASIS = {
    code: { text: 'from the coding table', cls: 'basis-code' },
    form: { text: 'read from the registration form', cls: 'basis-form' },
    not_public: { text: 'not public', cls: 'basis-hidden' },
    not_reported: { text: 'not reported', cls: 'basis-hidden' },
  };
  // "Not public" is for content that exists and cannot be read. Where the team reported nothing, the mark says "not reported".
  const NOT_REPORTED = /^No\b.*\b(reported|stated|given)\b|\bdoes not (say|state|describe|name|give|report)\b|\bnot (recorded|reported|documented|stated)\b|\bstates? no\b/i;
  function basisKey(basis, text, sources) {
    if (basis !== 'not_public') return BASIS[basis] ? basis : 'form';
    const notes = (Array.isArray(sources) ? sources : sources ? [sources] : []).map((x) => (x && x.type === 'not_public' ? x.note || '' : '')).join(' ');
    return NOT_REPORTED.test(String(text || '')) || (!/not public|withheld|escrow|cannot be (read|seen)/i.test(String(text || '')) && NOT_REPORTED.test(notes)) ? 'not_reported' : 'not_public';
  }
  const ACTORS = {
    team: { label: 'Team', tip: 'Done by the team', icon: 'M6 5.6a2.3 2.3 0 1 0 0-4.6 2.3 2.3 0 0 0 0 4.6ZM1.5 11c.3-2.4 2.1-3.7 4.5-3.7s4.2 1.3 4.5 3.7' },
    model: { label: 'Model', tip: 'Done by a language model', icon: 'M6 1l1.3 3.7L11 6 7.3 7.3 6 11 4.7 7.3 1 6l3.7-1.3Z' },
    agent: { label: 'Agent', tip: 'Done by an agent built on a language model', icon: 'M2.5 4h7v6.5h-7ZM6 4V1.5M4.4 6.6v1.2M7.6 6.6v1.2' },
    code: { label: 'Code', tip: 'Done by code', icon: 'M4.2 3L1.2 6l3 3M7.8 3l3 3-3 3' },
  };
  const EXTRA_KINDS = [
    ['cost', 'Cost'],
    ['runtime', 'Runtime'],
    ['model_calls', 'Model calls'],
    ['tokens', 'Tokens'],
    ['hardware', 'Hardware'],
    ['prompt_excerpt', 'Prompt excerpt'],
    ['validation_result', 'Checks reported by the team'],
    ['validation', 'Checks reported by the team'],
    ['limitation', 'Limitations stated by the team'],
  ];
  /** Words for the basis of a statement. Pass the statement as second argument to tell "not reported" from "not public". */
  EX.basisText = (basis, st) => BASIS[st ? basisKey(basis, st.text, st.sources || st.source) : BASIS[basis] ? basis : 'form'].text;
  EX.basisKey = basisKey;
  const stepsOf = (sub) => (window.STEPS && window.STEPS[sub.id]) || null;

  function actorTag(actor) {
    const a = ACTORS[actor];
    if (!a) return actor ? h('span', { class: 'actor' }, EX.fmt.sentence(actor)) : null;
    return h('span', { class: 'actor actor-' + actor, 'data-tip': a.tip },
      s('svg', { width: 12, height: 12, viewBox: '0 0 12 12', 'aria-hidden': 'true' }, s('path', { d: a.icon })), a.label);
  }

  function sourceNode(sub, src, key) {
    if (src.type === 'code' && EX.feature(src.feature)) {
      const ev = (sub.evidence || {})[src.feature] || {};
      const unsure = /^uncertain/i.test(String(ev.note || ''));
      return h('div', { class: 'src' }, h('div', { class: 'ev-label' }, 'Coded feature'), EX.featureChip(sub, src.feature),
        unsure ? h('span', { class: 'src-who' }, ' marked as uncertain') : null);
    }
    if (src.type === 'quote') return h('div', { class: 'src' }, h('div', { class: 'ev-label' }, src.quote ? 'Quote' : 'Source'), quoteNode(src.quote, src.where, sub));
    const hidden = src.type === 'not_public';
    const detail = src.note || src.text || src.where;
    return h('div', { class: 'src' }, h('div', { class: 'ev-label' }, hidden ? (key === 'not_reported' ? 'Not reported' : 'Not public') : 'Source'),
      h('div', {}, detail ? EX.plain(detail) : hidden && EX.isPublic ? 'The note on this is not shown in the public version.' : 'No detail is stored.'));
  }

  /** Sources of a statement, an extra or a summary: quotes with their place, and coded features as chips that open the evidence.
   *  `text` (the statement) lets the card tell "not reported" from "not public". */
  EX.sourcesCard = function (sub, sources, basis, text) {
    const list = (Array.isArray(sources) ? sources : sources ? [sources] : []).filter(Boolean);
    const key = basis ? basisKey(basis, text, list) : null;
    return h('div', { class: 'evidence sources' },
      key ? h('div', { class: 'basis ' + BASIS[key].cls }, h('span', { class: 'stm-mark', 'aria-hidden': 'true' }), EX.fmt.sentence(BASIS[key].text) + '.') : null,
      list.length ? list.map((src) => sourceNode(sub, src, key)) : h('span', { class: 'quiet' }, 'No source is stored.'));
  };

  let uid = 0;
  /** A button that shows and hides a panel built on first use. The panel sits in `host` (default: right after the button). */
  function disclose(btn, build, host) {
    const id = 'ex-d' + ++uid;
    let panel = null;
    btn.setAttribute('aria-expanded', 'false');
    btn.setAttribute('aria-controls', id);
    btn.addEventListener('click', () => {
      const open = btn.getAttribute('aria-expanded') !== 'true';
      if (!panel) {
        panel = h('div', { class: 'disclosed', id }, build());
        if (host) host.append(panel);
        else btn.after(panel);
      }
      panel.hidden = !open;
      btn.setAttribute('aria-expanded', String(open));
    });
    return btn;
  }

  /** One statement with the mark of its basis. A click shows the sources under it. */
  // A statement from the coding table gets a tag when a code behind it is marked as uncertain.
  function coderTag(sub, st) {
    if (st.basis !== 'code') return null;
    const feats = (Array.isArray(st.sources) ? st.sources : []).filter((x) => x && x.type === 'code' && EX.feature(x.feature)).map((x) => x.feature);
    const unsure = feats.some((f) => /^uncertain/i.test(String(((sub.evidence || {})[f] || {}).note || '')));
    return unsure ? h('span', { class: 'stm-tag', 'data-tip': 'A code behind this statement is marked as uncertain.' }, 'uncertain') : null;
  }

  // Step ids of the data ("s4") read as the numbers of the diagram ("4").
  function stepWords(sub, text) {
    const no = stepNumbers(sub);
    return String(text == null ? '' : text).replace(/\b[Ss]teps? (s\d+[a-z]?)((?:(?:, | and | to | or )s\d+[a-z]?)*)/g, (m) => m.replace(/\bs\d+[a-z]?\b/g, (id) => (no.has(id) ? String(no.get(id)) : id)))
      .replace(/\(s\d+[a-z]?\)/g, (m) => (no.has(m.slice(1, -1)) ? '(step ' + no.get(m.slice(1, -1)) + ')' : m));
  }

  /** One statement with the mark of its basis. A click shows the sources under it. */
  function statement(sub, st, cls) {
    const key = basisKey(st.basis, st.text, st.sources || st.source);
    const b = BASIS[key];
    const btn = h('button', { class: 'stm-btn', type: 'button' },
      h('span', { class: 'stm-mark', 'data-tip': EX.fmt.sentence(b.text) }),
      h('span', { class: 'stm-text' }, stepWords(sub, st.text), key === 'not_reported' || key === 'not_public' ? h('span', { class: 'stm-tag' }, b.text) : null, coderTag(sub, st),
        h('span', { class: 'sr-only' }, ' (' + b.text + ')')),
      h('span', { class: 'stm-more', 'aria-hidden': 'true' }));
    disclose(btn, () => EX.sourcesCard(sub, st.sources || st.source, st.basis, st.text));
    return h('div', { class: 'stm ' + b.cls + (cls ? ' ' + cls : '') }, btn);
  }

  function countChips(sub, counts) {
    if (!counts.length) return null;
    const host = h('div', { class: 'count-src' });
    const chips = counts.map((c) => {
      const said = c.text != null && c.text !== '' ? c.text : c.value != null ? String(c.value) : '';
      const btn = h('button', { class: 'count', type: 'button' }, c.what || c.label ? h('span', { class: 'count-what' }, c.what || c.label) : null, h('b', {}, said));
      return disclose(btn, () => EX.sourcesCard(sub, c.source, c.source && c.source.type === 'code' ? 'code' : 'form'), host);
    });
    return h('div', { class: 'counts' }, h('div', { class: 'count-row' }, chips), host);
  }

  function ioLine(step) {
    const ins = step.inputs || [];
    const outs = step.outputs || [];
    if (!ins.length && !outs.length) return null;
    const side = (list, label) => h('span', { class: 'io-side' }, h('span', { class: 'sr-only' }, label + ': '), list.length ? list.join(', ') : '–');
    return h('div', { class: 'io' }, side(ins, 'Goes in'), h('span', { class: 'io-arrow', 'aria-hidden': 'true' }, '→'), side(outs, 'Comes out'));
  }

  function stepCard(sub, step, info) {
    const dev = step.stage === 'development';
    const then = (step.next || []).map((id) => info.get(id)).filter(Boolean);
    const jump = (t) => h('a', { href: '#', onclick(e) {
      e.preventDefault();
      const card = document.getElementById(t.dom);
      if (card) { card.scrollIntoView({ block: 'nearest' }); card.focus({ preventScroll: true }); }
    } }, 'step ' + t.no + ', ' + t.title);
    const thenLine = then.length
      ? h('div', { class: dev ? 'then' : 'then sr-only' }, dev ? 'Result used in ' : 'Continues in ', then.map((t, i) => [i ? ' and ' : '', dev ? jump(t) : 'step ' + t.no]))
      : null;
    const me = info.get(step.id);
    return h('article', { class: 'sg-card' + (dev ? ' is-dev' : ''), id: me.dom, tabindex: -1, 'data-step': step.id, 'aria-label': 'Step ' + me.no + ': ' + step.title },
      h('header', { class: 'sg-head' }, h('span', { class: 'sg-no', 'aria-hidden': 'true' }, String(me.no)), h('span', { class: 'sg-title' }, step.title), actorTag(step.actor)),
      h('div', { class: 'stms' }, (step.statements || []).map((st) => statement(sub, st))),
      (step.models || []).length ? h('div', { class: 'models' }, h('span', { class: 'sr-only' }, 'Models: '), step.models.map((m) => h('span', { class: 'model' }, EX.modelName(m)))) : null,
      ioLine(step),
      countChips(sub, step.counts || []),
      thenLine);
  }

  // Lanes (stages of the diagram) of a submission with their rows of steps, and the number of every step in reading order.
  function laidOut(sub) {
    const steps = stepsOf(sub).steps;
    const known = STEP_LANES.map(([id]) => id);
    const lanes = STEP_LANES.concat([...new Set(steps.map((st) => st.stage))].filter((id) => !known.includes(id)).map((id) => [id, EX.fmt.sentence(id)]));
    return lanes.map(([id, label]) => ({ id, label, rows: laneRows(steps.filter((st) => st.stage === id)) }));
  }
  const numberCache = new Map();
  function stepNumbers(sub) {
    if (!numberCache.has(sub.id)) {
      const no = new Map();
      if (stepsOf(sub) && (stepsOf(sub).steps || []).length) laidOut(sub).forEach((lane) => lane.rows.forEach((row) => row.forEach((st) => no.set(st.id, no.size + 1))));
      numberCache.set(sub.id, no);
    }
    return numberCache.get(sub.id);
  }

  /** True when window.STEPS holds the steps of this submission. */
  EX.hasSteps = (sub) => !!(stepsOf(sub) && (stepsOf(sub).steps || []).length);

  // Rows inside a lane: a step sits one row below the steps of the same lane that point to it.
  function laneRows(steps) {
    const ids = new Set(steps.map((st) => st.id));
    const rank = new Map(steps.map((st) => [st.id, 0]));
    for (let pass = 0; pass < steps.length; pass++) {
      steps.forEach((st) => (st.next || []).forEach((t) => {
        if (ids.has(t) && t !== st.id && rank.get(t) < rank.get(st.id) + 1 && rank.get(st.id) < steps.length) rank.set(t, rank.get(st.id) + 1);
      }));
    }
    const rows = [];
    steps.forEach((st) => (rows[rank.get(st.id)] = rows[rank.get(st.id)] || []).push(st));
    return rows.filter(Boolean);
  }

  /* Connectors. Cards are laid out by the stylesheet, then measured. An edge between cards in
   * neighbouring rows is a curve. Any other edge (a jump over rows, a step back, work before the
   * run) runs through the free space between the rows to a rail on the right and back in. */
  function roundedPath(pts, r) {
    let d = 'M' + pts[0][0] + ',' + pts[0][1];
    for (let i = 1; i < pts.length - 1; i++) {
      const [x0, y0] = pts[i - 1], [x1, y1] = pts[i], [x2, y2] = pts[i + 1];
      const r1 = Math.min(r, Math.hypot(x1 - x0, y1 - y0) / 2, Math.hypot(x2 - x1, y2 - y1) / 2);
      const ax = x1 - Math.sign(x1 - x0) * r1, ay = y1 - Math.sign(y1 - y0) * r1;
      const bx = x1 + Math.sign(x2 - x1) * r1, by = y1 + Math.sign(y2 - y1) * r1;
      d += 'L' + ax + ',' + ay + 'Q' + x1 + ',' + y1 + ' ' + bx + ',' + by;
    }
    const last = pts[pts.length - 1];
    return d + 'L' + last[0] + ',' + last[1];
  }

  function measure(root, steps) {
    const base = root.getBoundingClientRect();
    const boxes = new Map();
    steps.forEach((st) => {
      const card = root.querySelector('[data-step="' + st.id + '"]');
      if (!card) return;
      const r = card.getBoundingClientRect();
      boxes.set(st.id, { id: st.id, dev: st.stage === 'development', left: r.left - base.left, right: r.right - base.left, top: r.top - base.top, bottom: r.bottom - base.top, cx: (r.left + r.right) / 2 - base.left });
    });
    const tops = [...new Set([...boxes.values()].map((b) => Math.round(b.top)))].sort((a, b) => a - b);
    boxes.forEach((b) => (b.row = tops.indexOf(Math.round(b.top))));
    return boxes;
  }

  function planEdges(steps, boxes) {
    const edges = [];
    steps.forEach((st) => (st.next || []).forEach((t) => {
      const a = boxes.get(st.id), b = boxes.get(t);
      if (a && b && a !== b) edges.push({ a, b, dev: a.dev, rail: b.row !== a.row + 1 });
    }));
    // ports: curves spread along the edge of the card in the order of the cards they reach, rails leave and arrive on the right
    const ports = (list, self, other) => {
      const groups = new Map();
      list.forEach((e) => groups.set(e[self], (groups.get(e[self]) || []).concat([e])));
      groups.forEach((group, box) => {
        group.sort((p, q) => (p.rail - q.rail) || (p[other].cx - q[other].cx));
        const gap = Math.min(24, (box.right - box.left - 28) / Math.max(1, group.length - 1));
        group.forEach((e, i) => (e[self + 'x'] = Math.round(box.cx + (i - (group.length - 1) / 2) * gap)));
        // rails that leave one card start as one line and part at the rail
        if (self === 'a') { const trunk = group.filter((e) => e.rail); trunk.forEach((e) => (e.ax = trunk[trunk.length - 1].ax)); }
      });
    };
    ports(edges, 'a', 'b');
    ports(edges, 'b', 'a');
    // rails: edges that leave one card share a rail, so do edges that arrive at one card. Short jumps take the inner rail.
    const rails = edges.filter((e) => e.rail);
    const bundles = new Map();
    rails.forEach((e) => {
      const fromMany = rails.filter((o) => o.a === e.a).length > 1;
      const toMany = rails.filter((o) => o.b === e.b).length > 1;
      const key = fromMany ? 'a:' + e.a.id : toMany ? 'b:' + e.b.id : 'e:' + e.a.id + '>' + e.b.id;
      bundles.set(key, (bundles.get(key) || []).concat([e]));
      e.y0 = e.a.bottom + 10;
      e.y1 = e.b.top - 17;
    });
    const spans = [...bundles.values()].map((list) => ({
      list, lo: Math.min(...list.map((e) => Math.min(e.y0, e.y1))) - 6, hi: Math.max(...list.map((e) => Math.max(e.y0, e.y1))) + 6,
    })).sort((p, q) => (p.hi - p.lo) - (q.hi - q.lo));
    const lanes = [];
    spans.forEach((sp) => {
      let k = 0;
      while ((lanes[k] || []).some(([l, u]) => sp.lo < u && sp.hi > l)) k++;
      (lanes[k] = lanes[k] || []).push([sp.lo, sp.hi]);
      sp.list.forEach((e) => {
        e.lane = k;
        e.y0 += (k % 3) * 5;
        e.y1 -= (k % 3) * 5;
      });
    });
    return { edges, lanes: lanes.length };
  }

  function drawEdges(svg, plan, railX, railStep) {
    svg.replaceChildren();
    plan.edges.forEach((e) => {
      const x0 = e.ax, y0 = e.a.bottom, x1 = e.bx, y1 = e.b.top - 1;
      let d;
      if (e.rail) {
        const rx = railX + e.lane * railStep;
        d = roundedPath([[x0, y0], [x0, e.y0], [rx, e.y0], [rx, e.y1], [x1, e.y1], [x1, y1 - 6]], 6);
      } else {
        const mid = (y0 + y1) / 2;
        d = 'M' + x0 + ',' + y0 + 'C' + x0 + ',' + mid + ' ' + x1 + ',' + mid + ' ' + x1 + ',' + (y1 - 6);
      }
      const cls = 'wire' + (e.dev ? ' wire-dev' : '') + (e.rail && !e.dev && e.b.row <= e.a.row ? ' wire-back' : '');
      svg.append(s('g', { class: cls, 'data-from': e.a.id, 'data-to': e.b.id },
        s('path', { class: 'wire-halo', d }), s('path', { class: 'wire-line', d }),
        s('path', { class: 'wire-head', d: 'M' + (x1 - 5.5) + ',' + (y1 - 9) + 'L' + x1 + ',' + y1 + 'L' + (x1 + 5.5) + ',' + (y1 - 9) + 'Z' })));
    });
  }

  function wire(root, svg, steps) {
    let frame = 0;
    const layout = () => {
      frame = 0;
      if (!root.isConnected || !root.clientWidth) return;
      const railStep = root.clientWidth < 520 ? 8 : 11;
      let plan = null;
      for (let pass = 0; pass < 3; pass++) {
        plan = planEdges(steps, measure(root, steps));
        const gutter = plan.lanes ? 10 + plan.lanes * railStep : 0;
        if (root.exGutter === gutter) break;
        root.exGutter = gutter;
        root.style.setProperty('--sg-gutter', gutter + 'px');
      }
      const lanes = root.querySelector('.sg-lanes');
      svg.setAttribute('width', root.clientWidth);
      svg.setAttribute('height', root.clientHeight);
      drawEdges(svg, plan, lanes.offsetLeft + lanes.offsetWidth + 9, railStep);
    };
    const schedule = () => { if (!frame) frame = requestAnimationFrame(layout); };
    if (window.ResizeObserver) new ResizeObserver(schedule).observe(root);
    else setTimeout(layout, 0);
    const hot = (id) => svg.querySelectorAll('.wire').forEach((g) => g.classList.toggle('is-hot', !!id && (g.dataset.from === id || g.dataset.to === id)));
    root.addEventListener('mouseover', (e) => { const card = e.target.closest('.sg-card'); hot(card ? card.dataset.step : null); });
    root.addEventListener('mouseleave', () => hot(null));
    root.addEventListener('focusin', (e) => { const card = e.target.closest('.sg-card'); hot(card ? card.dataset.step : null); });
  }

  /**
   * The pipeline of a submission as a diagram, from window.STEPS. Every stage is a lane in a fixed
   * order, so two pipelines compare by eye. Lanes without a step stay visible in grey. Steps are
   * cards, connectors follow the `next` edges with their branches and merges. Work before the run
   * sits in its own lane on top and points with a dashed line to the step that uses its result.
   * The cards flow into as many columns as the container has room for (one column in a narrow one).
   * opts: {legend: true} puts EX.stepLegend() on top. Returns null when the submission has no steps yet.
   */
  EX.stepGraph = function (sub, opts = {}) {
    if (!EX.hasSteps(sub)) return null;
    const steps = stepsOf(sub).steps;
    const laid = laidOut(sub);
    const key = 'sg' + ++uid;
    const info = new Map();
    laid.forEach((lane) => lane.rows.forEach((row) => row.forEach((st) => info.set(st.id, { no: info.size + 1, title: st.title, dom: key + '-' + st.id }))));
    const items = laid.map((lane) => {
      const dev = lane.id === 'development';
      if (!lane.rows.length) {
        return dev ? null : h('li', { class: 'sg-lane is-empty' }, h('div', { class: 'sg-stage' }, lane.label), h('div', { class: 'sg-none' }, 'no step'));
      }
      return h('li', { class: 'sg-lane' + (dev ? ' is-dev' : '') },
        h('div', { class: 'sg-stage' }, lane.label),
        h('div', { class: 'sg-rows' }, lane.rows.map((row) => h('div', { class: 'sg-row' }, row.map((st) => stepCard(sub, st, info))))));
    });
    const svg = s('svg', { class: 'sg-wires', 'aria-hidden': 'true', focusable: 'false' });
    const root = h('div', { class: 'sg', style: { '--kind': EX.entry(sub, 'pipeline_kind').color } }, svg, h('ol', { class: 'sg-lanes', 'aria-label': 'Steps of the pipeline of ' + sub.label }, items));
    wire(root, svg, steps);
    return opts.legend ? h('div', {}, EX.stepLegend(), root) : root;
  };

  /** Compact legend of the step diagram: marks of the statements, connectors, who does a step, and the note on square brackets. */
  EX.stepLegend = function () {
    const mark = (basis, text) => h('span', { class: 'lg-item stm ' + BASIS[basis].cls + (basis === 'not_public' ? ' is-hidden-mark' : '') }, h('span', { class: 'stm-mark', 'aria-hidden': 'true' }), text || BASIS[basis].text);
    const line = (cls, text) => h('span', { class: 'lg-item' },
      s('svg', { class: 'lg-wire ' + cls, width: 26, height: 10, viewBox: '0 0 26 10', 'aria-hidden': 'true' },
        s('path', { class: 'wire-line', d: 'M1,5L20,5' }), s('path', { class: 'wire-head', d: 'M19,1L25,5L19,9Z' })), text);
    return h('div', { class: 'sg-legend', role: 'note' },
      h('div', { class: 'lg-row' }, h('span', { class: 'lg-title' }, 'Statements'), mark('code'), mark('form'), mark('not_public', 'not public or not reported')),
      h('details', { class: 'lg-more' }, h('summary', {}, 'How to read the diagram'),
        h('div', { class: 'lg-row lg-text' }, 'Select a statement or a count to see its sources.' + (EX.isPublic ? ' ' + EX.publicQuoteNote : ' ' + EX.bracketNote)),
        h('div', { class: 'lg-row' }, h('span', { class: 'lg-title' }, 'Lines'), line('wire', 'the output goes to this step'), line('wire wire-dev', 'result of work before the run')),
        h('div', { class: 'lg-row' }, h('span', { class: 'lg-title' }, 'Done by'), Object.keys(ACTORS).map((a) => actorTag(a)))));
  };

  /** One-sentence summary of the pipeline from window.STEPS, as a statement that shows its sources. null when missing. */
  EX.stepSummary = function (sub) {
    const entry = stepsOf(sub);
    return entry && entry.summary && entry.summary.text ? statement(sub, entry.summary, 'stm-summary') : null;
  };

  /**
   * Facts from the form that are no step (cost, runtime, model calls, tokens, hardware, prompt excerpt,
   * checks on earlier studies, limitations stated by the team, other details) as a definition list,
   * and what is not public. Every line shows its source on a click. null when there is nothing.
   */
  EX.stepExtras = function (sub) {
    const entry = stepsOf(sub);
    if (!entry) return null;
    const extras = entry.extras || [];
    const named = new Map(EXTRA_KINDS);
    const groups = new Map();
    EXTRA_KINDS.forEach(([, label]) => groups.set(label, []));
    groups.set('Other details', []);
    extras.forEach((x) => groups.get(named.get(x.kind) || 'Other details').push(x));
    const asStatement = (x) => {
      const src = x.sources || x.source;
      const first = Array.isArray(src) ? src[0] : src;
      return statement(sub, { text: x.text || x.note || '', basis: x.basis || (first && first.type === 'not_public' ? 'not_public' : first && first.type === 'code' ? 'code' : 'form'), sources: src });
    };
    // in the public version a prompt excerpt is a verbatim quote, so only its place is shown
    const rows = [...groups].filter(([, list]) => list.length).map(([label, list]) => h('div', { class: 'xrow', 'data-kind': list[0].kind }, h('dt', {}, label), h('dd', {}, list.map(asStatement))));
    const hidden = (entry.not_public || []).map((x) => (typeof x === 'string' ? x : x.text || x.note || '')).filter(Boolean);
    const plainRow = (label, list) => h('div', { class: 'xrow' }, h('dt', {}, label),
      h('dd', {}, list.map((text) => h('div', { class: 'stm basis-hidden is-plain' }, h('span', { class: 'stm-mark', 'aria-hidden': 'true' }), h('span', { class: 'stm-text' }, stepWords(sub, text))))));
    const silent = hidden.filter((text) => basisKey('not_public', text) === 'not_reported');
    const closed = hidden.filter((text) => !silent.includes(text));
    if (closed.length) rows.push(plainRow('Not public', closed));
    if (silent.length) rows.push(plainRow('Not reported', silent));
    return rows.length ? h('dl', { class: 'extras' }, rows) : null;
  };
})();
