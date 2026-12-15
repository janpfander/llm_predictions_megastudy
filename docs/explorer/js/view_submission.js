/* Submission: everything about one submission. Shown in the drawer (renderInto) and as a page (deep link).
 * Header with the scores, then the sections pipeline, how it is built, scores, closest relatives.
 * On a wide page the pipeline stands left and a sticky column with scores and features stands right. */
(function () {
  'use strict';
  const EX = window.EX;
  const { h, s } = EX;
  const D = EX.data;
  const isNum = (v) => typeof v === 'number' && isFinite(v);

  const SCORE_ROWS = ['pearson_r', 'r_outcomes', 'r_interventions', 'beta', 'rmse', 'directional_pct', 'spearman_rho', 'baseline_rmse', 'mean_vr'];

  const TWO_COLUMNS = 1180;
  const HEAD_FEATURES = ['tier', 'pipeline_kind', 'route'];

  function section(title, note, ...kids) {
    return h('section', { class: 'sub-section', tabindex: -1, 'aria-label': title }, h('h3', {}, title), note ? h('p', { class: 'note' }, note) : null, kids);
  }

  /* ------------------------------------------------------------- Header */

  const TERMS = {
    Tier: () => 'The tier says what the submitted file holds. ' + EX.scale('tier').present.map((e) => e.label + ': ' + e.explain).join(' '),
    Kind: () => 'The kind says where the submitted effects come from. ' + EX.scale('pipeline_kind').present.map((e) => e.label + ': ' + e.explain).join(' '),
    Materials: () => 'The registration form, the predictions and the materials the team made public, archived on Zenodo in the version that was scored.',
    Route: () => 'The route is the finer division of the kind: how the pipeline arrives at its prediction. Select the value to read what it means.',
  };

  function modelFact(sub) {
    const m = EX.models(sub);
    const index = h('span', { class: 'quiet cap', 'data-tip': m.tip, tabindex: 0 }, m.eci != null ? 'capability index ' + m.eci : 'no capability index');
    return h('span', {}, h('span', { class: 'model-first' }, m.text), ' \u00b7 ', index,
      m.multi && m.all.length > 1 ? h('span', { class: 'model-all' }, 'All models: ' + m.all.join(', ') + '.') : null);
  }

  // The scores at the top: the main measure with its interval, and four other measures as one compact row.
  function headScores(sub) {
    const main = 'pearson_r';
    const sc = EX.score(sub, main);
    const c = EX.ceiling(main);
    const tipOf = (id) => {
      const m = EX.metric(id);
      const v = EX.score(sub, id);
      return m.label + ': ' + EX.fmt.metric(id, v.v) + (v.lo != null ? ' (95% interval ' + EX.fmt.interval(id, v.lo, v.hi) + ')' : '') + '. ' + m.explain + (EX.ceiling(id) ? ' ' + EX.ceilingNote : '');
    };
    return h('div', { class: 'head-scores', role: 'group', 'aria-label': 'Scores of ' + sub.label },
      h('div', { class: 'hs-main', 'data-tip': tipOf(main), tabindex: 0 },
        h('div', { class: 'hs-label' }, EX.metric(main).label + ', the main measure'),
        h('div', { class: 'hs-value' }, h('b', {}, EX.fmt.metric(main, sc.v)),
          sc.lo != null ? h('span', { class: 'hs-int' }, '95% interval ' + EX.fmt.interval(main, sc.lo, sc.hi)) : null,
          c ? h('span', { class: 'hs-int' }, 'ceiling ' + EX.fmt.metric(main, c.v)) : null),
        EX.miniScore(sub, main, { interval: true, colorBy: 'pipeline_kind' })));
  }

  // Cost, runtime and calls in the words of the team, shortened. null when the step data hold none of them.
  function costLine(sub, toDetails) {
    const facts = EX.costFacts(sub);
    if (!facts.length) return null;
    return h('p', { class: 'cost-line' },
      h('span', { class: 'cost-title' }, 'As reported by the team'),
      facts.map((f) => h('span', { class: 'cost-item' + (f.missing ? ' is-missing' : ''), 'data-tip': f.full, tabindex: 0 }, h('span', { class: 'cost-k' }, f.label + ' '), f.text)),
      toDetails ? h('button', { class: 'link-btn', type: 'button', onclick: toDetails }, 'details') : null);
  }

  function header(sub, opts, toDetails) {
    const facts = [
      ['Tier', EX.featureChip(sub, 'tier', { valueOnly: true })],
      ['Kind', EX.featureChip(sub, 'pipeline_kind', { valueOnly: true })],
      ['Route', EX.featureChip(sub, 'route', { valueOnly: true })],
      [EX.models(sub).multi ? 'Models' : 'Main model', modelFact(sub)],
      sub.deposit ? ['Materials', h('span', {}, EX.formLink(sub), EX.formLink(sub) ? ' \u00b7 ' : null, EX.depositLink(sub, 'Public deposit'), sub.deposit.class !== 'A' ? h('span', { class: 'model-all' }, EX.depositNote[sub.deposit.class]) : null)] : null,
    ].filter(Boolean);
    const flags = [];
    if (sub.late) flags.push(h('span', { class: 'flag', 'data-tip': EX.lateNote, tabindex: 0 }, 'Late deposit'));
    if (sub.n_entries_team > 1) {
      flags.push(h('span', { class: 'flag flag-quiet', tabindex: 0,
        'data-tip': EX.teamNote + (sub.primary ? ' The primary entry of a team is the one that stands for the team where an analysis uses one entry per team.' : '') },
        (sub.primary ? 'Primary entry, one of ' : 'One of ') + sub.n_entries_team + ' entries of its team'));
    }
    return h('header', { class: 'sub-head' },
      h('div', { class: 'sub-head-top' },
        h('div', { class: 'sub-head-id' },
          h(opts.drawer ? 'h2' : 'h1', { class: 'sub-title' }, EX.swatch(EX.entry(sub, 'pipeline_kind')), sub.label),
          flags.length ? h('div', { class: 'flags' }, flags) : null,
          h('dl', { class: 'facts' }, facts.map(([k, v]) => h('div', { class: /model/i.test(k) ? 'fact-wide' : null }, h('dt', { 'data-tip': TERMS[k] ? TERMS[k]() : null, tabindex: TERMS[k] ? 0 : null }, k), h('dd', {}, v))))),
        headScores(sub)),
      costLine(sub, toDetails));
  }

  /* ----------------------------------------------------------- Pipeline */

  // Marks on the path of a submission (the same marks as under the process map), after the diagram and in neutral words.
  function badges(sub) {
    const list = EX.badges(sub);
    if (!list.length) return null;
    return [h('h4', {}, 'Marks on the path'),
      h('p', { class: 'note' }, 'Marks record properties of a pipeline that are no station of its own. They describe and do not judge.'),
      h('ul', { class: 'path-marks' }, list.map((b) => h('li', {}, h('b', {}, b.label + '. '), b.description)))];
  }

  function stations(sub) {
    return [
      h('p', { class: 'note' }, 'Every submission is shown in the same stages, so two pipelines can be compared by eye. Marked stations are the ones this submission passes. Select one to see the codes behind it.'),
      EX.pipelineSlots(sub),
    ];
  }

  function relatedBySteps(sub) {
    const entry = window.STEPS && window.STEPS[sub.id];
    const related = entry ? (entry.related || []).map((id) => EX.byId.get(id)).filter(Boolean) : [];
    return related.length ? h('p', { class: 'note sg-related' }, 'The registration form links this entry to ', related.map((o, i) => [i ? ', ' : '', EX.subLink(o)]),
      '. Linked entries reuse model outputs of one another, are built from one another, or share a form. The steps above say which.') : null;
  }

  function pipeline(sub, refs) {
    if (!EX.hasSteps(sub)) {
      return section('Pipeline', null, stations(sub), badges(sub),
        h('p', { class: 'note quiet-box' }, 'The step-by-step description read from the registration form is not built yet for this submission. The stations above come from the coding table.'));
    }
    const n = window.STEPS[sub.id].steps.length;
    const extras = EX.stepExtras(sub);
    const extrasHead = extras ? h('h4', { tabindex: -1 }, 'Cost, runtime and other details from the form') : null;
    refs.details = extrasHead;
    return section('Pipeline', null,
      EX.stepSummary(sub),
      h('p', { class: 'note' }, 'The ' + n + ' steps of this pipeline, each under its stage. The stages have the same order for every submission, so two pipelines can be compared by eye. A stage without a step says "no step".'),
      EX.stepLegend(), EX.stepGraph(sub), relatedBySteps(sub),
      extras ? [extrasHead, extras] : null);
  }

  /* ----------------------------------------------------- How it is built */

  function chipsOf(sub, features) {
    return EX.blocks.map((block) => {
      const feats = features.filter((f) => EX.feature(f).block === block);
      return feats.length ? h('div', { class: 'chip-block' }, h('h4', {}, block), h('div', { class: 'chips' }, feats.map((f) => EX.featureChip(sub, f)))) : null;
    });
  }

  function built(sub) {
    const info = EX.effectInfo.concat(EX.baselineInfo);
    // tier, kind and route stand in the header of the submission, with the same card behind them
    const main = EX.defaultFeatures.concat(info).filter((f) => !HEAD_FEATURES.includes(f));
    const rest = D.codebook.map((c) => c.feature).filter((f) => !main.includes(f) && !HEAD_FEATURES.includes(f) && sub.codes[f] != null && sub.codes[f] !== '');
    return section('How it is built',
      'Each chip is one coded feature of the coding table. Select a chip to read the question, the meaning of the code, ' + (EX.isPublic ? 'and where it is from' : 'the quote and where it is from') + '.' + (EX.isPublic ? '' : ' A chip with a mark on the left has a quote.'),
      chipsOf(sub, main),
      h('details', { class: 'more' }, h('summary', {}, 'More coded features (' + rest.length + ')'), chipsOf(sub, rest)));
  }

  /* ------------------------------------------------------------- Scores */

  // What a value says in plain words, for the measures where the number alone is hard to read.
  function meaning(metric, v) {
    if (v == null) return '';
    if (metric === 'mean_vr') return ' The simulated answers have ' + EX.fmt.num(v, 2) + ' times the variance of the human answers.';
    if (metric === 'beta') return v < 1 ? ' The slope is below 1: the predicted effects were larger than the observed ones.' : v > 1 ? ' The slope is above 1: the predicted effects were smaller than the observed ones.' : '';
    return '';
  }

  function bulletTip(sub, metric) {
    const m = EX.metric(metric);
    const sc = EX.score(sub, metric);
    const c = EX.ceiling(metric);
    const refs = EX.refs(metric).map((r) => r.label + ' ' + EX.fmt.metric(metric, r.v)).join(', ');
    return m.label + ' of ' + sub.label + ': ' + EX.fmt.metric(metric, sc.v) + (sc.lo != null ? ' (95% interval ' + EX.fmt.interval(metric, sc.lo, sc.hi) + ')' : ', no interval in the data') + '.' +
      meaning(metric, sc.v) + (c ? ' Ceiling ' + EX.fmt.metric(metric, c.v) + '.' : '') + (isNum(m.ideal) ? ' Target value ' + EX.fmt.metric(metric, m.ideal) + '.' : '') + (refs ? ' Reference predictions: ' + refs + '.' : '');
  }

  function bullet(sub, metric, width) {
    const sc = EX.score(sub, metric);
    const m = EX.metric(metric);
    const head = h('div', { class: 'bullet-head' },
      h('span', { class: 'bullet-label', 'data-tip': m.explain, tabindex: 0 }, m.label),
      h('span', { class: 'bullet-value' }, sc.v == null ? h('span', { class: 'quiet' }, 'not available for this entry') : h('b', {}, EX.fmt.metric(metric, sc.v)),
        sc.lo != null ? h('span', { class: 'quiet' }, '  ' + EX.fmt.interval(metric, sc.lo, sc.hi)) : null));
    if (sc.v == null) return h('div', { class: 'bullet is-empty' }, head);
    const ax = EX.scoreAxis({ metric, width, height: 18, compact: true });
    const mid = (ax.top + ax.bottom) / 2;
    const svg = s('svg', { class: 'bullet-svg', width, height: ax.height + 13, viewBox: '0 0 ' + width + ' ' + (ax.height + 13), role: 'img',
      'aria-label': bulletTip(sub, metric) }, ax.g);
    // axis values, so the place of 0, of the ceiling and of the target value can be read
    const ticks = ax.x.ticks(4);
    const step = ticks.length > 1 ? Math.abs(ticks[1] - ticks[0]) : 1;
    const digits = m.log ? null : step >= 1 ? 0 : step >= 0.1 ? 1 : 2;
    ticks.forEach((t, i) => {
      if (m.log && ticks.length > 5 && !/^1/.test(String(t / Math.pow(10, Math.floor(Math.log10(t)))))) return;
      svg.append(s('line', { class: 'btick', x1: ax.x(t), x2: ax.x(t), y1: ax.bottom, y2: ax.bottom + 3 }));
      svg.append(s('text', { class: 'tick', x: ax.x(t), y: ax.bottom + 13, 'text-anchor': i === 0 ? 'start' : i === ticks.length - 1 ? 'end' : 'middle' }, EX.fmt.num(t, digits == null ? (t < 1 ? 1 : 0) : digits)));
    });
    EX.subs.forEach((other) => {
      const v = EX.score(other, metric).v;
      if (v != null && other !== sub) svg.append(s('line', { class: 'field-tick', x1: ax.x(v), x2: ax.x(v), y1: mid - 5, y2: mid + 5 }));
    });
    if (sc.lo != null) svg.append(s('line', { class: 'own-whisker', x1: ax.x.clamp(sc.lo), x2: ax.x.clamp(sc.hi), y1: mid, y2: mid }));
    const entry = EX.entry(sub, 'pipeline_kind');
    svg.append(EX.mark(entry.shape, ax.x(sc.v), mid, 5.5, { fill: entry.color, class: 'mark own-mark' }));
    return h('div', { class: 'bullet', 'data-tip': bulletTip(sub, metric) }, head, svg);
  }

  function breakdownScale(width) {
    const pad = 8;
    const x = (v) => pad + ((v + 1) / 2) * (width - 2 * pad);
    return x;
  }

  function breakdownRow(sub, item, meta, x, width, across) {
    const dead = !meta || !(meta.ceiling > 0);
    const hgt = 22;
    const mid = hgt / 2;
    const svg = s('svg', { class: 'row-svg', width, height: hgt, viewBox: '0 0 ' + width + ' ' + hgt, 'aria-hidden': 'true' });
    svg.append(s('line', { class: 'baseline', x1: x(-1), x2: x(1), y1: mid, y2: mid }), s('line', { class: 'zero', x1: x(0), x2: x(0), y1: 3, y2: hgt - 3 }));
    if (meta) {
      svg.append(s('rect', { class: 'ceil-band', x: x(meta.ceiling_lo), y: 3, width: Math.max(0, x(meta.ceiling_hi) - x(meta.ceiling_lo)), height: hgt - 6 }));
      svg.append(s('line', { class: 'refline refline-ceiling', x1: x(meta.ceiling), x2: x(meta.ceiling), y1: 2, y2: hgt - 2 }));
    }
    if (meta && isNum(meta.mean_r)) {
      svg.append(s('line', { class: 'mean-whisker', x1: x(meta.mean_lo), x2: x(meta.mean_hi), y1: mid, y2: mid }));
      svg.append(EX.mark('diamond', x(meta.mean_r), mid, 4, { class: 'mean-mark' }));
    }
    const entry = EX.entry(sub, 'pipeline_kind');
    if (isNum(item.r)) svg.append(EX.mark(entry.shape, x(item.r), mid, 5, { fill: entry.color, class: 'mark own-mark' }));
    const f2 = (v) => EX.fmt.num(v, 2);
    const ceil = meta ? 'Ceiling: ' + f2(meta.ceiling) + ' (' + f2(meta.ceiling_lo) + ' to ' + f2(meta.ceiling_hi) + ').' : '';
    const zero = across.endsWith('interventions')
      ? ' The effects on this outcome differed no more between interventions than sampling noise alone would produce.'
      : ' The effects of this intervention differed no more between outcomes than sampling noise alone would produce.';
    const tip = item.group + '. Correlation of this submission across the ' + across + ': ' + f2(item.r) +
      (meta ? '. Mean of the submissions with a score here: ' + f2(meta.mean_r) + ' (95% interval ' + f2(meta.mean_lo) + ' to ' + f2(meta.mean_hi) + '). ' + ceil + (dead ? zero : '') : '.') +
      (isNum(item.dir) ? ' Direction correct: ' + EX.fmt.num(item.dir, 0) + '%.' : '') + (isNum(item.rmse) ? ' Error: ' + EX.fmt.num(item.rmse, 1) + ' pp.' : '');
    return h('div', { class: 'brow' + (dead ? ' is-dead' : ''), 'data-tip': tip, tabindex: 0 },
      h('span', { class: 'brow-label' }, item.group, dead ? h('span', { class: 'brow-dead' }, 'ceiling of zero') : null),
      svg, h('span', { class: 'brow-value' }, isNum(item.r) ? f2(item.r) : '–'));
  }

  function breakdown(sub, items, metas, title, across, width) {
    const labelW = Math.min(210, Math.round(width * 0.42));
    const plotW = width - labelW - 56;
    const x = breakdownScale(plotW);
    const meta = new Map(metas.map((m) => [m.label, m]));
    const order = items.slice().sort((a, b) => ((meta.get(b.group) || {}).ceiling || 0) - ((meta.get(a.group) || {}).ceiling || 0) || a.group.localeCompare(b.group));
    const axis = s('svg', { class: 'row-svg', width: plotW, height: 16, viewBox: '0 0 ' + plotW + ' 16', 'aria-hidden': 'true' },
      [-1, -0.5, 0, 0.5, 1].map((t) => s('text', { class: 'tick', x: x(t), y: 12, 'text-anchor': 'middle' }, EX.fmt.num(t, t % 1 ? 1 : 0))));
    return h('div', { class: 'breakdown', style: { '--label-w': labelW + 'px' } },
      h('h4', {}, title),
      h('div', { class: 'brow brow-axis' }, h('span', { class: 'brow-label' }), axis, h('span', { class: 'brow-value' }, 'r')),
      order.map((item) => breakdownRow(sub, item, meta.get(item.group), x, plotW, across)));
  }

  function spreadRows(sub, width) {
    if (!sub.variance_ratio || !sub.variance_ratio.length) return null;
    const labelW = Math.min(210, Math.round(width * 0.42));
    const plotW = width - labelW - 56;
    const all = EX.subs.flatMap((o) => (o.variance_ratio || []).map((r) => r.variance_ratio)).filter((v) => isNum(v) && v > 0);
    const lo = Math.log(Math.min(...all, 1) / 1.1);
    const hi = Math.log(Math.max(...all, 1) * 1.1);
    const x = (v) => 8 + ((Math.log(v) - lo) / (hi - lo)) * (plotW - 16);
    const entry = EX.entry(sub, 'pipeline_kind');
    const rows = sub.variance_ratio.filter((r) => isNum(r.variance_ratio) && r.variance_ratio > 0).map((r) => {
      const svg = s('svg', { class: 'row-svg', width: plotW, height: 22, viewBox: '0 0 ' + plotW + ' 22', 'aria-hidden': 'true' },
        s('line', { class: 'baseline', x1: 8, x2: plotW - 8, y1: 11, y2: 11 }),
        s('line', { class: 'refline refline-ideal', x1: x(1), x2: x(1), y1: 2, y2: 20 }),
        EX.mark(entry.shape, x(r.variance_ratio), 11, 5, { fill: entry.color, class: 'mark own-mark' }));
      return h('div', { class: 'brow', tabindex: 0, 'data-tip': r.outcome + '. Variance of the simulated answers divided by the variance of the human answers: ' + EX.fmt.num(r.variance_ratio, 2) + '. The line marks the same spread.' },
        h('span', { class: 'brow-label' }, r.outcome), svg, h('span', { class: 'brow-value' }, EX.fmt.num(r.variance_ratio, 2)));
    });
    return h('div', { class: 'breakdown', style: { '--label-w': labelW + 'px' } }, h('h4', {}, 'Answer spread relative to humans in the control condition, per outcome (logarithmic axis)'), rows);
  }

  function scoreKey() {
    const sw = (cls, text) => h('span', { class: 'key-item' }, h('span', { class: 'key-mark ' + cls, 'aria-hidden': 'true' }), text);
    return h('div', { class: 'key' },
      sw('key-own', 'this submission with its 95% interval'), sw('key-field', 'every other submission'),
      sw('key-band', 'ceiling with its interval'), sw('key-ref', 'reference predictions and target values'), sw('key-mean', 'mean of all submissions with its 95% interval (per outcome and per intervention)'));
  }

  function scores(sub, width) {
    return section('Scores',
      'Point at a measure, an outcome or an intervention for the numbers. ' + EX.intervalNote + ' Under “Per outcome” and “Per intervention” the horizontal line belongs to the mean of all submissions, the hollow diamond. The data hold no interval for a single submission there.',
      scoreKey(),
      h('div', { class: 'bullets' }, SCORE_ROWS.map((m) => bullet(sub, m, width))),
      breakdown(sub, sub.by_outcome, D.outcomes, 'Per outcome: correlation across the ' + D.interventions.length + ' interventions', D.interventions.length + ' interventions', width),
      breakdown(sub, sub.by_intervention, D.interventions, 'Per intervention: correlation across the ' + D.outcomes.length + ' outcomes', D.outcomes.length + ' outcomes', width),
      spreadRows(sub, width),
      h('p', { class: 'note' }, EX.ceilingRowNote + ' A correlation is not defined where a submission predicts the same effect on every outcome of an intervention, or for every intervention on an outcome.'));
  }

  /* ---------------------------------------------------------- Relatives */

  function differences(a, b) {
    return EX.defaultFeatures.filter((f) => EX.codeOf(a, f) !== EX.codeOf(b, f));
  }

  function relativeItem(sub, other, text) {
    return h('li', { class: 'relative' },
      h('div', { class: 'relative-head' }, EX.subLink(other), h('span', { class: 'quiet' }, ' · ' + EX.entry(other, 'pipeline_kind').label + ' · tier ' + other.tier),
        h('span', { class: 'relative-score' }, EX.metric(EX.state.metric).short + ' ' + EX.fmt.metric(EX.state.metric, EX.score(other, EX.state.metric).v))),
      text ? h('div', { class: 'relative-diff' }, text) : null);
  }

  function diffText(sub, other) {
    const diff = differences(sub, other);
    if (!diff.length) {
      // numbers count as the same within a third, so two entries with different models can show no difference: say what differs inside
      const inside = EX.defaultFeatures.filter((f) => ['binned'].includes(EX.scale(f).type) && sub.codes[f] !== other.codes[f])
        .map((f) => EX.scale(f).label + ' (' + EX.rawLabel(sub, f) + ' here, ' + EX.rawLabel(other, f) + ' there, both in the same third)');
      const models = EX.models(sub).first !== EX.models(other).first ? ' The main models differ: ' + EX.models(sub).first + ' here, ' + EX.models(other).first + ' there.' : '';
      return 'Same code on all ' + EX.defaultFeatures.length + ' analysed features.' + models + (inside.length ? ' Numbers that differ within one third: ' + inside.join(', ') + '.' : '');
    }
    // tier and kind stand in the line above, so the list starts with the other features
    const shown = diff.filter((f) => !['tier', 'pipeline_kind'].includes(f)).slice(0, 5).map((f) => EX.scale(f).label + ' (' + EX.rawLabel(sub, f) + ' here, ' + EX.rawLabel(other, f) + ' there)');
    return 'Differs in ' + diff.length + ' of ' + EX.defaultFeatures.length + ' analysed features: ' + shown.join(', ') + (diff.length > shown.length ? ' and ' + (diff.length - shown.length) + ' more' : '') + '.';
  }

  function relatives(sub) {
    const team = EX.subs.filter((o) => o.team_no === sub.team_no && o !== sub);
    const same = EX.subs.filter((o) => o !== sub && (o.codes.same_pipeline_as === sub.id || sub.codes.same_pipeline_as === o.id));
    const near = EX.subs.filter((o) => o.team_no !== sub.team_no)
      .map((o) => ({ o, d: differences(sub, o).length })).sort((a, b) => a.d - b.d || a.o.idx - b.o.idx).slice(0, 3);
    const list = (items) => h('ul', { class: 'relatives' }, items);
    return section('Closest relatives', null,
      h('h4', {}, 'Other entries of the same team (' + team.length + ')'),
      team.length ? list(team.map((o) => relativeItem(sub, o, diffText(sub, o)))) : h('p', { class: 'quiet' }, 'This team made one entry.'),
      same.length ? h('h4', {}, 'Reuses the same model outputs in full (' + same.length + ')') : null,
      same.length ? h('p', { class: 'note' }, 'The coding table links two entries of a team when one reuses the model outputs of the other in full, in another format or with one factor changed. Other coded features of the two entries can still differ.') : null,
      same.length ? list(same.map((o) => relativeItem(sub, o, diffText(sub, o)))) : null,
      h('h4', {}, 'Most similar entries of other teams'),
      h('p', { class: 'note' }, 'The ' + near.length + ' entries that differ in the fewest of the ' + EX.defaultFeatures.length + ' analysed features. Numeric features count as different when they fall in different thirds.'),
      list(near.map(({ o, d }) => relativeItem(sub, o, 'Differs in ' + EX.fmt.of(d, EX.defaultFeatures.length) + ' analysed features.'))),
      h('p', { class: 'note' }, h('a', { href: EX.href({ view: 'compare', cmp: [sub.id], sel: '' }) }, 'Compare this submission with others')));
  }

  /* ------------------------------------------------------------- Render */

  // Short navigation inside the submission. The buttons scroll to the sections, the address does not change.
  function sectionNav(targets) {
    const go = (node) => () => { node.scrollIntoView({ block: 'start' }); node.focus({ preventScroll: true }); };
    return h('nav', { class: 'sub-nav', 'aria-label': 'Sections of this submission' },
      targets.map(([label, node]) => h('button', { class: 'btn-quiet', type: 'button', onclick: go(node) }, label)));
  }

  function renderInto(root, sub, opts = {}) {
    const cs = getComputedStyle(root);
    const inner = root.clientWidth - parseFloat(cs.paddingLeft) - parseFloat(cs.paddingRight);
    const wide = !!opts.page && inner >= TWO_COLUMNS;
    // in two columns the scores stand in the side column, which takes about two fifths of the width
    const sideW = wide ? Math.max(380, Math.round((inner - 40) * 0.4)) : 0;
    const width = wide ? sideW - 30 : Math.max(240, Math.min(opts.width || inner || 480, 820));
    const refs = {};
    const pipe = pipeline(sub, refs);
    const how = built(sub);
    const score = scores(sub, width);
    const rel = relatives(sub);
    const nav = sectionNav([['Pipeline', pipe], ['How it is built', how], ['Scores', score], ['Relatives', rel]]);
    const toDetails = refs.details ? () => { refs.details.scrollIntoView({ block: 'start' }); refs.details.focus({ preventScroll: true }); } : null;
    const head = header(sub, opts, toDetails);
    const body = wide
      ? h('div', { class: 'sub-cols', style: { '--side-w': sideW + 'px' } },
        h('div', { class: 'sub-main' }, pipe, rel),
        h('aside', { class: 'sub-side', 'aria-label': 'Scores and features of ' + sub.label }, score, how))
      : [pipe, how, score, rel];
    root.append(h('article', { class: 'submission' + (wide ? ' is-wide' : '') + (opts.drawer ? ' in-drawer' : '') }, head, nav, body));
  }

  function pageNav(sub) {
    const order = EX.order();
    return h('nav', { class: 'page-nav', 'aria-label': 'Submissions' },
      h('a', { class: 'btn-quiet', href: EX.href({ view: 'list', sel: '' }) }, '← All submissions'),
      h('span', { class: 'spacer' }),
      h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'page-prev', onclick: () => EX.step(-1) }, '← Previous'),
      h('span', { class: 'drawer-pos' }, EX.fmt.of(order.indexOf(sub.id) + 1, order.length)),
      h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'page-next', onclick: () => EX.step(1) }, 'Next →'),
      h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'page-pin', 'aria-pressed': String(EX.state.cmp.includes(sub.id)), onclick: () => EX.togglePin(sub.id) },
        EX.state.cmp.includes(sub.id) ? 'Pinned' : 'Pin to compare'));
  }

  EX.registerView({
    id: 'submission',
    title: 'Submission',
    tab: false,
    order: 9,
    rerenderOnSel: true,
    renderInto,
    render(root, state) {
      const sub = EX.byId.get(state.sel);
      if (!sub) return window.EXPLORER_VIEWS.list.render(root, state);
      const page = h('div', { class: 'sub-page' });
      root.append(pageNav(sub), page);
      renderInto(page, sub, { page: true, width: Math.min(root.clientWidth, 820) });
    },
  });
})();
