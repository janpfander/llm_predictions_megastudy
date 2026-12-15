/* Compare: up to three pinned submissions side by side (state.cmp).
 * Sections: pipelines aligned by stage, feature table, scores on shared axes.
 * With fewer than two pinned submissions the view offers ready pairs computed from the data.
 * Own keys in the state: cdiff ("all" shows features with equal codes too), cmore ("1" lists every coded feature),
 * pfeat and pmax (the list "pairs that differ in one chosen feature"), pall ("1" shows that list in full).
 * Which steps and folds are open is kept in this file, so it survives a re-render. */
(function () {
  'use strict';
  const EX = window.EX;
  const { h, s } = EX;
  const D = EX.data;
  const isNum = (v) => typeof v === 'number' && isFinite(v);

  const MAX = 3;
  const NARROW = 760;
  const MAIN_METRICS = ['pearson_r', 'r_outcomes', 'r_interventions', 'beta', 'rmse'];
  const MORE_METRICS = ['directional_pct', 'spearman_rho', 'baseline_rmse', 'median_vr'];
  const N_CLOSEST = 12;
  const N_FEATURE_PAIRS = 12;
  const NUMBER_WORDS = ['no', 'one', 'two', 'three'];

  // Slots of the steps in window.STEPS, in reading order. Stages that are not listed are appended.
  const STEP_STAGES = [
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
  const ACTORS = { team: 'team', model: 'model', agent: 'agent', code: 'code' };

  /* ------------------------------------------------------------ Helpers */

  const pinned = () => EX.state.cmp.map((id) => EX.byId.get(id)).filter(Boolean);
  const kindOf = (sub) => EX.entry(sub, 'pipeline_kind');
  const loadHref = (subs) => EX.href({ view: 'compare', cmp: subs.map((x) => x.id), sel: '' });
  const listText = (items) => (items.length < 2 ? items.join('') : items.slice(0, -1).join(', ') + ' and ' + items[items.length - 1]);
  const labelsText = (subs) => (subs.length ? 'Submission' + (subs.length > 1 ? 's ' : ' ') + listText(subs.map((x) => x.short)) : '');

  let codeCache = null;
  /** Codes of all submissions on the analysed features, as categories (numbers in thirds). */
  function analysedCodes() {
    if (!codeCache) codeCache = new Map(EX.subs.map((sub) => [sub.id, EX.defaultFeatures.map((f) => EX.codeOf(sub, f))]));
    return codeCache;
  }
  /** Analysed features on which two submissions carry different codes. */
  function differences(a, b) {
    const ca = analysedCodes().get(a.id);
    const cb = analysedCodes().get(b.id);
    return EX.defaultFeatures.filter((f, i) => ca[i] !== cb[i]);
  }
  /** True when the submissions do not all carry the same code on the feature. */
  const differs = (subs, f) => new Set(subs.map((sub) => EX.codeOf(sub, f))).size > 1;

  let pairCache = null;
  /** All pairs of submissions with their differing analysed features, fewest differences first. */
  function allPairs() {
    if (pairCache) return pairCache;
    pairCache = [];
    EX.subs.forEach((a, i) => EX.subs.slice(i + 1).forEach((b) => pairCache.push({ a, b, diff: differences(a, b), team: a.team_no === b.team_no })));
    pairCache.sort((p, q) => p.diff.length - q.diff.length || p.a.idx - q.a.idx || p.b.idx - q.b.idx);
    return pairCache;
  }

  /** The code same_pipeline_as: the same model outputs are reused in full. Coded features can still differ (tier, a correction). */
  function sameOutputs(a, b) {
    return a.codes.same_pipeline_as === b.id || b.codes.same_pipeline_as === a.id;
  }
  const SAME_OUTPUTS = 'reuses the same model outputs';

  /* Open steps and folds, by a key. A <details> that is given a key opens again after a re-render. */
  const openKeys = new Set();
  function remember(details, key) {
    details.open = openKeys.has(key);
    details.addEventListener('toggle', () => {
      if (details.open) openKeys.add(key);
      else openKeys.delete(key);
    });
    return details;
  }

  /** Both entries inside the global filter. */
  const inFilter = (p) => EX.passes(p.a) && EX.passes(p.b);

  function emptyBox(text) {
    return h('div', { class: 'cmp-emptybox', role: 'status' }, h('p', {}, text),
      h('button', { class: 'btn', type: 'button', 'data-fk': 'cmp-reset', onclick: EX.clearFilters }, 'Reset the filters'));
  }

  function section(title, note, ...kids) {
    return h('section', { class: 'cmp-section' }, h('h2', {}, title), note ? h('p', { class: 'note' }, note) : null, kids);
  }

  /** A row of the comparison: a label and one cell per pinned submission. */
  function row(label, cells, cls) {
    return h('div', { class: 'cmp-row' + (cls ? ' ' + cls : '') }, h('div', { class: 'cmp-label' }, label), cells.map((c) => h('div', { class: 'cmp-cell' }, c)));
  }
  const differsTag = () => h('span', { class: 'cmp-tag' }, 'differs');

  /** Column head of a submission inside a section, so the columns stay named far down the page. */
  function columnKey(subs) {
    return row(null, subs.map((sub) => h('span', { class: 'cmp-colname' }, EX.swatch(kindOf(sub)), sub.label)), 'cmp-key-row');
  }

  /* ------------------------------------------------------- Add a submission */

  function haystack(sub) {
    return [sub.label, sub.short, 'tier ' + sub.tier, kindOf(sub).label, EX.entry(sub, 'route').label, sub.codes.main_model || ''].join(' ').toLowerCase();
  }

  function option(sub, onPick) {
    return h('li', { role: 'none' },
      h('button', { class: 'cmp-option', type: 'button', role: 'option', onclick: () => onPick(sub) },
        h('span', { class: 'cmp-option-label' }, EX.swatch(kindOf(sub)), sub.label),
        h('span', { class: 'cmp-option-meta' }, kindOf(sub).label + ' · tier ' + sub.tier),
        h('span', { class: 'cmp-option-model' }, sub.codes.main_model || 'model not listed')));
  }

  /** Searchable list of the submissions that are not pinned yet. */
  function picker() {
    const cmp = EX.state.cmp;
    if (cmp.length >= MAX) return h('span', { class: 'quiet cmp-full' }, EX.fmt.sentence(NUMBER_WORDS[MAX]) + ' submissions are pinned. Remove one to add another.');
    const pool = EX.subs.filter((sub) => !cmp.includes(sub.id));
    const list = h('ul', { class: 'cmp-options', id: 'cmp-options', role: 'listbox', 'aria-label': 'Submissions', hidden: true });
    const status = h('div', { class: 'cmp-options-n', 'aria-live': 'polite' });
    const box = h('div', { class: 'cmp-drop', hidden: true }, status, list);
    const input = h('input', {
      class: 'cmp-search', type: 'search', placeholder: 'Label, kind, tier or model', autocomplete: 'off', 'data-fk': 'cmp-search',
      role: 'combobox', 'aria-expanded': 'false', 'aria-controls': 'cmp-options', 'aria-label': 'Add a submission: search by label, kind, tier or model',
    });
    const show = (on) => {
      box.hidden = !on;
      list.hidden = !on;
      input.setAttribute('aria-expanded', String(on));
    };
    const pick = (sub) => EX.setState({ view: 'compare', cmp: cmp.concat([sub.id]).slice(0, MAX) });
    const fill = () => {
      const words = input.value.toLowerCase().split(/\s+/).filter(Boolean);
      const query = words.join(' ');
      const inLabel = (sub) => (query && (sub.short === query || sub.label.toLowerCase().includes(query)) ? 0 : 1);
      const hits = pool.filter((sub) => words.every((w) => haystack(sub).includes(w))).sort((x, y) => inLabel(x) - inLabel(y) || x.idx - y.idx);
      list.replaceChildren(...hits.map((sub) => option(sub, pick)));
      status.textContent = EX.fmt.of(hits.length, pool.length) + ' submissions that are not pinned';
      show(true);
    };
    const buttons = () => [...list.querySelectorAll('button')];
    input.addEventListener('input', fill);
    input.addEventListener('focus', fill);
    input.addEventListener('keydown', (e) => {
      if (e.key === 'ArrowDown' && buttons().length) { e.preventDefault(); buttons()[0].focus(); }
      if (e.key === 'Enter' && buttons().length === 1) buttons()[0].click();
      if (e.key === 'Escape') { e.stopPropagation(); show(false); }
    });
    list.addEventListener('keydown', (e) => {
      const all = buttons();
      const i = all.indexOf(document.activeElement);
      if (e.key === 'ArrowDown' && all[i + 1]) { e.preventDefault(); all[i + 1].focus(); }
      if (e.key === 'ArrowUp') { e.preventDefault(); (all[i - 1] || input).focus(); }
      if (e.key === 'Escape') { e.stopPropagation(); show(false); input.focus(); }
    });
    const wrap = h('div', { class: 'cmp-picker' }, h('label', { class: 'picker-label', for: 'cmp-search' }, cmp.length ? 'Add a submission' : 'Choose a submission'), input, box);
    input.id = 'cmp-search';
    wrap.addEventListener('focusout', (e) => { if (!wrap.contains(e.relatedTarget)) show(false); });
    return wrap;
  }

  function toolbar(subs) {
    return h('div', { class: 'cmp-toolbar' },
      picker(),
      h('span', { class: 'cmp-count' }, EX.fmt.of(subs.length, MAX) + ' places used'),
      subs.length ? h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'cmp-clear', onclick: () => EX.setState({ cmp: [] }) }, 'Remove all') : null);
  }

  /* ------------------------------------------------------------- Header */

  function headCell(sub, narrow) {
    const eci = sub.codes.main_model_eci;
    const flags = [];
    if (sub.late) flags.push(h('span', { class: 'flag', 'data-tip': EX.lateNote, tabindex: 0 }, 'Late deposit'));
    const metric = EX.state.metric;
    const sc = EX.score(sub, metric);
    const range = sc.lo != null ? EX.fmt.interval(metric, sc.lo, sc.hi) : '';
    if (sub.n_entries_team > 1) flags.push(h('span', { class: 'flag flag-quiet' }, (sub.primary ? 'Primary entry, one of ' : 'One of ') + sub.n_entries_team + ' entries of its team'));
    return h('div', { class: 'cmp-head', style: { '--kind': kindOf(sub).color } },
      h('div', { class: 'cmp-head-top' },
        h('h2', { class: 'cmp-head-title' }, EX.swatch(kindOf(sub)), narrow ? h('span', { class: 'cmp-head-word' }, 'Submission ') : null, EX.subLink(sub, narrow ? sub.short : null)),
        h('button', { class: 'icon-btn', type: 'button', 'aria-label': 'Remove ' + sub.label + ' from the comparison', 'data-tip': 'Remove from the comparison', 'data-fk': 'cmp-remove-' + sub.id,
          onclick: () => EX.togglePin(sub.id) }, '×')),
      h('dl', { class: 'cmp-facts' },
        [['Tier', 'tier'], ['Kind', 'pipeline_kind'], ['Route', 'route']].map(([k, f]) => h('div', {}, h('dt', {}, k), h('dd', {}, EX.featureChip(sub, f, { valueOnly: true })))),
        h('div', {}, h('dt', {}, 'Main model'), h('dd', {}, sub.codes.main_model || 'not listed', eci ? h('span', { class: 'quiet' }, ' · capability index ' + eci) : null)),
        h('div', {}, h('dt', { 'data-tip': EX.metric(metric).explain }, EX.metric(metric).short), h('dd', { class: 'cmp-head-score' },
          sc.v == null ? h('span', { class: 'quiet' }, 'no value on this measure') : [h('b', {}, EX.fmt.metric(metric, sc.v)), range ? h('span', { class: 'quiet' }, ' (95% interval ' + range + ')') : null]))),
      flags.length ? h('div', { class: 'flags' }, flags) : null,
      h('div', { class: 'cmp-head-strip' }, EX.pipelineStrip(sub, { width: 150 })));
  }

  function header(subs, lay) {
    const tight = lay.narrow && subs.length > 1;
    return h('div', { class: 'cmp-header' }, row(null, subs.map((sub) => headCell(sub, tight)), 'cmp-head-row'));
  }

  /* ----------------------------------------------- Section 1: pipelines */

  function stationCard(sub, stage, node) {
    const feats = (stage.detail_columns || []).filter((f) => EX.feature(f));
    return h('div', { class: 'evidence' },
      node.description ? h('p', {}, EX.fmt.sentence(node.description)) : null,
      feats.length ? h('div', { class: 'ev-label' }, 'Codes of ' + sub.label + ' in this stage') : null,
      feats.length ? h('div', { class: 'chips' }, feats.map((f) => EX.featureChip(sub, f))) : null);
  }

  function stationCell(sub, p) {
    if (!p.nodes.length) return h('span', { class: 'cmp-none' }, 'no station');
    return h('div', { class: 'cmp-stations', style: { '--kind': kindOf(sub).color } }, p.nodes.map((node) => {
      const btn = h('button', { class: 'cmp-station', type: 'button', 'data-pop': true, 'aria-haspopup': 'dialog',
        onclick: () => EX.popover.open(btn, stationCard(sub, p.stage, node), p.stage.label + ': ' + node.label) }, node.label);
      return btn;
    }));
  }

  function stageRows(subs) {
    const paths = subs.map((sub) => EX.path(sub));
    let nDiff = 0;
    const rows = EX.stages().map((stage, k) => {
      const mine = paths.map((path) => path[k]);
      const diff = new Set(mine.map((p) => p.index.join(','))).size > 1;
      if (diff) nDiff++;
      const label = [h('span', { class: 'cmp-no', 'aria-hidden': 'true' }, String(k + 1)),
        h('span', { class: 'cmp-label-main' }, h('span', { class: 'cmp-label-text', 'data-tip': stage.question || null, tabindex: stage.question ? 0 : null }, stage.label), diff ? differsTag() : null)];
      return row(label, mine.map((p, i) => stationCell(subs[i], p)), diff ? 'is-diff' : 'is-same');
    });
    const badges = subs.map((sub) => EX.badges(sub));
    if (badges.some((b) => b.length)) {
      rows.push(row(h('span', { class: 'cmp-label-text' }, 'Marks on the path'),
        badges.map((list) => (list.length ? h('div', { class: 'flags' }, list.map((b) => h('span', { class: 'flag flag-quiet', 'data-tip': b.description, tabindex: 0 }, b.label))) : h('span', { class: 'cmp-none' }, 'none'))), 'is-same'));
    }
    return { rows, nDiff, nStages: EX.stages().length };
  }

  /* --------------------------------------------------- Section 1: steps */

  const stepsOf = (sub) => (window.STEPS && window.STEPS[sub.id] && (window.STEPS[sub.id].steps || []).length ? window.STEPS[sub.id].steps : null);

  function stepSlots(lists) {
    const known = STEP_STAGES.map(([id]) => id);
    const extra = [...new Set(lists.flatMap((steps) => (steps || []).map((st) => st.stage)))].filter((id) => !known.includes(id));
    return STEP_STAGES.concat(extra.map((id) => [id, EX.fmt.sentence(id)]));
  }

  // classes of the shared statement marks in style.css
  const BASIS_CLASS = { code: 'basis-code', form: 'basis-form', not_public: 'basis-hidden' };

  function statementButton(sub, st, title) {
    const btn = h('button', { class: 'cmp-statement stm ' + (BASIS_CLASS[st.basis] || BASIS_CLASS.form), type: 'button', 'data-pop': true, 'aria-haspopup': 'dialog',
      onclick: () => EX.popover.open(btn, EX.sourcesCard(sub, st.sources, st.basis), title) },
      h('span', { class: 'stm-mark', 'aria-hidden': 'true' }),
      h('span', { class: 'cmp-statement-text' }, st.text, h('span', { class: 'cmp-basis' }, EX.basisText(st.basis))));
    return btn;
  }

  function stepItem(sub, step, number) {
    const meta = [step.actor ? 'done by the ' + (ACTORS[step.actor] || step.actor) : null, (step.models || []).length ? step.models.join(', ') : null].filter(Boolean).join(' · ');
    return remember(h('details', { class: 'cmp-step' },
      h('summary', {}, h('span', { class: 'cmp-step-no' }, String(number)), h('span', { class: 'cmp-step-title' }, step.title), meta ? h('span', { class: 'cmp-step-meta' }, meta) : null),
      h('div', { class: 'cmp-statements' }, (step.statements || []).map((st) => statementButton(sub, st, sub.label + ': ' + step.title)))), 'step:' + sub.id + ':' + step.id);
  }

  function stepRows(subs) {
    const lists = subs.map(stepsOf);
    const slots = stepSlots(lists);
    const numbers = lists.map((steps) => {
      const number = new Map();
      slots.forEach(([id]) => (steps || []).filter((st) => st.stage === id).forEach((st) => number.set(st.id, number.size + 1)));
      return number;
    });
    return slots.map(([id, label], k) => {
      const cells = lists.map((steps, i) => {
        const name = h('span', { class: 'cmp-cell-name' }, subs[i].short);
        if (!steps) return k === 0 ? [name, h('span', { class: 'cmp-none' }, 'The steps of this submission are not built yet.')] : null;
        const mine = steps.filter((st) => st.stage === id);
        return [name, mine.length ? h('div', { class: 'cmp-steplist' }, mine.map((st) => stepItem(subs[i], st, numbers[i].get(st.id)))) : h('span', { class: 'cmp-none' }, 'no step')];
      });
      const counts = lists.map((steps) => (steps ? steps.filter((st) => st.stage === id).length : null)).filter((n) => n != null);
      return row(h('span', { class: 'cmp-label-text' }, label), cells, counts.some((n) => n) ? 'is-steps' : 'is-steps is-skipped');
    });
  }

  function fullSteps(subs) {
    const holder = h('div', { class: 'cmp-fullsteps' });
    const details = h('details', { class: 'more' }, h('summary', {}, 'Full step cards with inputs and outputs'), holder);
    const fill = () => {
      if (!details.open || holder.hasChildNodes()) return;
      subs.forEach((sub) => holder.append(h('div', { class: 'cmp-fullsteps-col' }, h('h4', {}, sub.label), EX.stepGraph(sub) || h('p', { class: 'quiet' }, 'Not built yet for this submission.'))));
    };
    details.addEventListener('toggle', fill);
    remember(details, 'fullsteps');
    fill();
    return details;
  }

  /** Cost, runtime, model calls and the other details the forms give, side by side. */
  function extrasBlock(subs) {
    const lists = subs.map((sub) => (EX.stepExtras ? EX.stepExtras(sub) : null));
    if (!lists.some(Boolean)) return null;
    return remember(h('details', { class: 'more' }, h('summary', {}, 'Cost, runtime and other details from the forms'),
      h('p', { class: 'note' }, 'As the teams report them in their forms. Some teams report one figure for several of their entries. Select a line to see its source.'),
      h('div', { class: 'cmp-fullsteps' }, subs.map((sub, i) => h('div', { class: 'cmp-fullsteps-col' }, h('h4', {}, sub.label), lists[i] || h('p', { class: 'quiet' }, 'No such details are stored for this submission.'))))), 'extras');
  }

  function stepsBlock(subs) {
    if (!subs.some(stepsOf)) {
      return h('p', { class: 'note quiet-box' }, 'The step-by-step descriptions read from the registration forms are not built yet for these submissions.');
    }
    const rows = h('div', { class: 'cmp-rows cmp-steps' }, columnKey(subs), stepRows(subs));
    const setAll = (open) => rows.querySelectorAll('details.cmp-step').forEach((d) => (d.open = open)); // the toggle event of each step keeps the memory in step
    return [
      h('div', { class: 'cmp-subhead' }, h('h3', {}, 'Steps, aligned by stage'),
        h('span', { class: 'cmp-subhead-controls' },
          h('button', { class: 'btn-quiet', type: 'button', onclick: () => setAll(true) }, 'Open all steps'),
          h('button', { class: 'btn-quiet', type: 'button', onclick: () => setAll(false) }, 'Close all steps'))),
      h('p', { class: 'note' }, 'Every step sits in the slot of its stage, so the steps of the pipelines can be read across. Open a step to read what happens in it. Select a statement to see its sources.'),
      EX.stepLegend ? EX.stepLegend() : null, rows, fullSteps(subs), extrasBlock(subs),
    ];
  }

  function pipelines(subs) {
    const st = stageRows(subs);
    const line = subs.length > 1
      ? 'The pipelines pass different stations in ' + EX.fmt.of(st.nDiff, st.nStages) + ' stages.' + (st.nDiff ? ' These stages carry the mark "differs".' : '')
      : null;
    return section('Pipelines, aligned by stage',
      'One row per stage of the process map. Each column shows the stations its submission passes. Select a station to see the codes behind it.',
      EX.hasProcessMap() ? null : h('p', { class: 'note quiet-box' }, 'The process map is not built yet. The stages below come from single coded features.'),
      line ? h('p', { class: 'cmp-countline' }, line) : null,
      h('div', { class: 'cmp-rows' }, columnKey(subs), st.rows),
      stepsBlock(subs));
  }

  /* ------------------------------------------------ Section 2: features */

  function check(label, on, fk, onchange) {
    const input = h('input', { type: 'checkbox', 'data-fk': fk, onchange: (e) => onchange(e.target.checked) });
    input.checked = on;
    return h('label', { class: 'check' }, input, label);
  }

  function pairCounts(subs) {
    const out = [];
    subs.forEach((a, i) => subs.slice(i + 1).forEach((b) => out.push(a.short + ' and ' + b.short + ' in ' + differences(a, b).length)));
    return out;
  }

  function featureCountLine(subs) {
    const total = EX.defaultFeatures.length;
    const n = EX.defaultFeatures.filter((f) => differs(subs, f)).length;
    if (subs.length === 2) return subs[0].label + ' and ' + subs[1].label + ' differ in ' + EX.fmt.of(n, total) + ' analysed features.';
    return 'At least two of the ' + NUMBER_WORDS[subs.length] + ' submissions differ in ' + EX.fmt.of(n, total) + ' analysed features. In pairs: ' + pairCounts(subs).join(', ') + '.';
  }

  function featureRow(subs, f, diff) {
    const cb = EX.feature(f);
    const label = [h('span', { class: 'cmp-label-text', 'data-tip': cb.question || null, tabindex: cb.question ? 0 : null }, cb.label), diff ? differsTag() : null];
    return row(label, subs.map((sub) => EX.featureChip(sub, f, { valueOnly: true })), diff ? 'is-diff' : 'is-same');
  }

  function features(subs, state) {
    const several = subs.length > 1;
    const onlyDiff = several && state.cdiff !== 'all';
    const more = state.cmore === '1';
    const all = D.codebook.map((c) => c.feature);
    const coded = all.filter((f) => subs.some((sub) => sub.codes[f] != null && sub.codes[f] !== ''));
    const pool = more ? coded : EX.defaultFeatures;
    const shown = pool.filter((f) => !onlyDiff || differs(subs, f));
    const blocks = EX.blocks.map((block) => {
      const feats = shown.filter((f) => EX.feature(f).block === block);
      return feats.length ? [h('h4', { class: 'cmp-block' }, block, h('span', { class: 'cmp-block-n' }, String(feats.length))), feats.map((f) => featureRow(subs, f, several && differs(subs, f)))] : null;
    });
    const hidden = pool.length - shown.length;
    const extra = more && several ? ' Of the ' + pool.length + ' coded features listed with "more features", ' + pool.filter((f) => differs(subs, f)).length + ' differ.' : '';
    return section('Features',
      'One row per coded feature. Select a chip to read the question, the meaning of the code, the quote and where it is from. Numeric features count as different when they fall in different thirds of the ' + EX.subs.length + ' submissions.',
      several ? h('p', { class: 'cmp-countline' }, featureCountLine(subs) + extra) : null,
      h('div', { class: 'cmp-controls' },
        several ? check('Differences only', onlyDiff, 'cmp-diff', (on) => EX.setState({ cdiff: on ? '' : 'all' }, { replace: true })) : null,
        check('More features (all ' + coded.length + ' with a code)', more, 'cmp-more', (on) => EX.setState({ cmore: on ? '1' : '' }, { replace: true }))),
      h('div', { class: 'cmp-rows cmp-features' }, columnKey(subs), blocks,
        shown.length ? null : h('p', { class: 'quiet cmp-empty-rows' }, 'No feature in this list differs.')),
      hidden ? h('p', { class: 'note' }, hidden + ' ' + (hidden === 1 ? 'feature with the same code is' : 'features with the same code are') + ' hidden. Switch off "Differences only" to see ' + (hidden === 1 ? 'it' : 'them') + '.') : null);
  }

  /* -------------------------------------------------- Section 3: scores */

  function lane(svg, ax, x0, sub, metric, y, opts) {
    const sc = EX.score(sub, metric);
    const entry = EX.entry(sub, EX.state.color);
    svg.append(s('text', { class: 'cmp-lane-label', x: x0 - 8, y: y + 4, 'text-anchor': 'end' }, sub.short));
    if (sc.v == null) {
      svg.append(s('text', { class: 'cmp-lane-none', x: x0 + ax.x.range[0] + 2, y: y + 4 }, 'no value for this entry'));
      return;
    }
    if (sc.lo != null) {
      const a = x0 + ax.x.clamp(sc.lo);
      const b = x0 + ax.x.clamp(sc.hi);
      svg.append(s('line', { class: 'cmp-whisker', x1: a, x2: b, y1: y, y2: y }), s('line', { class: 'cmp-whisker', x1: a, x2: a, y1: y - 4, y2: y + 4 }), s('line', { class: 'cmp-whisker', x1: b, x2: b, y1: y - 4, y2: y + 4 }));
    }
    const node = EX.mark(entry.shape, x0 + ax.x.clamp(sc.v), y, 5.5, EX.markAttrs(entry));
    node.setAttribute('data-sub', sub.id);
    node.classList.add('dot');
    svg.append(node);
    const range = opts.wide && sc.lo != null ? ' (' + EX.fmt.interval(metric, sc.lo, sc.hi) + ')' : '';
    svg.append(s('text', { class: 'cmp-lane-value', x: x0 + ax.x.range[1] + 12, y: y + 4 }, s('tspan', { class: 'cmp-lane-v' }, EX.fmt.metric(metric, sc.v)), range));
  }

  /** One measure: the pinned submissions as labelled marks with intervals on the axis of all submissions. */
  function metricPanel(subs, metric, width) {
    const m = EX.metric(metric);
    const wide = width >= 440;
    const left = 34;
    const right = wide ? 136 : 58;
    const plotW = width - left - right;
    const step = 20;
    const ax = EX.scoreAxis({ metric, width: plotW, height: subs.length * step + 14, pad: 8 });
    const field = EX.subs.map((sub) => EX.score(sub, metric).v).filter(isNum);
    const svg = s('svg', { class: 'cmp-metric-svg', width, height: ax.height, viewBox: '0 0 ' + width + ' ' + ax.height, role: 'group',
      'aria-label': m.label + '. ' + subs.map((sub) => sub.label + ': ' + EX.fmt.metric(metric, EX.score(sub, metric).v)).join('. ') + '.' });
    svg.append(s('g', { transform: 'translate(' + left + ',0)' }, ax.g,
      field.map((v) => s('line', { class: 'cmp-rug', x1: ax.x(v), x2: ax.x(v), y1: ax.bottom - 6, y2: ax.bottom }))));
    const marks = s('g', { 'data-roving': true });
    svg.append(marks);
    subs.forEach((sub, i) => lane(marks, ax, left, sub, metric, ax.top + 4 + step * i + step / 2, { wide }));
    return h('div', { class: 'cmp-metric' },
      h('div', { class: 'cmp-metric-head' },
        h('span', { class: 'cmp-metric-label', 'data-tip': m.explain, tabindex: 0 }, m.label),
        h('span', { class: 'quiet' }, EX.fmt.of(field.length, EX.subs.length) + ' submissions have a value')),
      svg);
  }

  function metricGrid(subs, metrics, width) {
    const cols = width >= 900 ? 2 : 1;
    const w = Math.floor((width - (cols - 1) * 32) / cols);
    return h('div', { class: 'cmp-metrics', style: { '--cols': String(cols) } }, metrics.map((metric) => metricPanel(subs, metric, w)));
  }

  function scoreKey() {
    const item = (cls, text) => h('span', { class: 'key-item' }, h('span', { class: 'key-mark ' + cls, 'aria-hidden': 'true' }), text);
    return h('div', { class: 'key' },
      item('key-own', 'pinned submission with its 95% interval'), item('key-field', 'every submission, as a short tick on the axis'),
      item('key-band', 'ceiling with its interval'), item('key-ref', 'reference predictions and target values, named above each axis'));
  }

  const rScale = (width) => (v) => 7 + ((Math.max(-1, Math.min(1, v)) + 1) / 2) * (width - 14);

  function breakdownCell(sub, item, meta, width, across) {
    const x = rScale(width);
    const hgt = 22;
    const mid = hgt / 2;
    const dead = !meta || !(meta.ceiling > 0);
    const svg = s('svg', { class: 'cmp-brow-svg', width, height: hgt, viewBox: '0 0 ' + width + ' ' + hgt, 'aria-hidden': 'true' });
    svg.append(s('line', { class: 'cmp-brow-base', x1: x(-1), x2: x(1), y1: mid, y2: mid }), s('line', { class: 'cmp-brow-zero', x1: x(0), x2: x(0), y1: 4, y2: hgt - 4 }));
    if (!dead) {
      svg.append(s('rect', { class: 'ceil-band', x: x(meta.ceiling_lo), y: 3, width: Math.max(0, x(meta.ceiling_hi) - x(meta.ceiling_lo)), height: hgt - 6 }));
      svg.append(s('line', { class: 'refline refline-ceiling', x1: x(meta.ceiling), x2: x(meta.ceiling), y1: 2, y2: hgt - 2 }));
    }
    if (meta && isNum(meta.mean_r)) svg.append(EX.mark('diamond', x(meta.mean_r), mid, 3.6, { class: 'mean-mark' }));
    const entry = EX.entry(sub, EX.state.color);
    const has = item && isNum(item.r);
    if (has) svg.append(EX.mark(entry.shape, x(item.r), mid, 5, EX.markAttrs(entry)));
    const f2 = (v) => EX.fmt.num(v, 2);
    const tip = sub.label + ', ' + (meta ? meta.label : item ? item.group : '') + '. ' +
      (has ? 'Correlation across the ' + across + ': ' + f2(item.r) + '.' : 'No value.') +
      (meta && isNum(meta.mean_r) ? ' Mean of the submissions with a score here: ' + f2(meta.mean_r) + ' (95% interval ' + f2(meta.mean_lo) + ' to ' + f2(meta.mean_hi) + ').' : '') +
      (dead ? ' Ceiling of zero: the effects here differed no more than sampling noise alone would produce.' : ' Ceiling: ' + f2(meta.ceiling) + ' (' + f2(meta.ceiling_lo) + ' to ' + f2(meta.ceiling_hi) + ').') +
      (has && isNum(item.dir) ? ' Direction correct: ' + EX.fmt.num(item.dir, 0) + '%.' : '') + (has && isNum(item.rmse) ? ' Error: ' + EX.fmt.num(item.rmse, 1) + ' pp.' : '');
    return h('div', { class: 'cmp-brow', 'data-tip': tip, tabindex: 0 }, svg, h('span', { class: 'cmp-brow-value' }, has ? f2(item.r) : 'none'));
  }

  function breakdownAxis(width) {
    const x = rScale(width);
    const ticks = width >= 170 ? [-1, -0.5, 0, 0.5, 1] : [-1, 0, 1];
    return h('div', { class: 'cmp-brow cmp-brow-axis', 'aria-hidden': 'true' },
      s('svg', { class: 'cmp-brow-svg', width, height: 14, viewBox: '0 0 ' + width + ' 14' }, ticks.map((t) => s('text', { class: 'tick', x: x(t), y: 11, 'text-anchor': 'middle' }, EX.fmt.num(t, t % 1 ? 1 : 0)))),
      h('span', { class: 'cmp-brow-value' }, 'value'));
  }

  function breakdownKey() {
    const item = (cls, text) => h('span', { class: 'key-item' }, h('span', { class: 'key-mark ' + cls, 'aria-hidden': 'true' }), text);
    return h('div', { class: 'key cmp-brow-key' },
      item('cmp-key-dot', 'the submission, its correlation is the number at the right'), item('key-mean', 'mean of all submissions'), item('key-band', 'ceiling with its 95% interval'));
  }

  function breakdown(subs, key, metas, title, help, across, plotW) {
    const order = metas.slice().sort((a, b) => (b.ceiling || 0) - (a.ceiling || 0) || a.label.localeCompare(b.label));
    const rows = order.map((meta) => {
      const dead = !(meta.ceiling > 0);
      const label = [h('span', { class: 'cmp-label-text' }, meta.label), dead ? h('span', { class: 'cmp-dead' }, 'ceiling of zero') : null];
      return row(label, subs.map((sub) => breakdownCell(sub, (sub[key] || []).find((it) => it.group === meta.label), meta, plotW, across)), 'is-brow' + (dead ? ' is-dead' : ''));
    });
    return [h('div', { class: 'cmp-subhead' }, h('h3', {}, title)),
      h('p', { class: 'note' }, help + ' The axis runs from −1 to 1. Intervals are available for the measures over all effects only, so single values are shown here. Outcomes and interventions are ordered by their ceiling.'),
      breakdownKey(),
      h('div', { class: 'cmp-rows cmp-breakdown' }, columnKey(subs), row(null, subs.map(() => breakdownAxis(plotW)), 'is-brow cmp-axis-row'), rows)];
  }

  function scores(subs, lay) {
    const plotW = Math.max(60, Math.floor(lay.colW) - 52);
    const nI = D.interventions.length;
    const nO = D.outcomes.length;
    return section('Scores on shared axes',
      'Each measure has one axis for all pinned submissions, with the value and its 95% interval printed at the right. ' + EX.intervalNote,
      scoreKey(),
      metricGrid(subs, MAIN_METRICS, lay.W),
      remember(h('details', { class: 'more' }, h('summary', {}, 'More measures (' + MORE_METRICS.length + ')'), metricGrid(subs, MORE_METRICS, lay.W)), 'more-metrics'),
      breakdown(subs, 'by_outcome', D.outcomes, 'Outcome by outcome: correlation across the ' + nI + ' interventions',
        'One row per outcome. A value shows how well the submission’s predicted effects on this outcome follow the observed effects across the ' + nI + ' interventions.', nI + ' interventions', plotW),
      breakdown(subs, 'by_intervention', D.interventions, 'Intervention by intervention: correlation across the ' + nO + ' outcomes',
        'One row per intervention. A value shows how well the submission’s predicted effects of this intervention follow the observed effects across the ' + nO + ' outcomes.', nO + ' outcomes', plotW),
      h('p', { class: 'note' }, EX.ceilingRowNote));
  }

  /* -------------------------------------------------------- Ready pairs */

  function miniLane(sub, metric, asLink) {
    const width = 132;
    const sc = EX.score(sub, metric);
    const ax = EX.scoreAxis({ metric, width, height: 14, compact: true });
    const mid = (ax.top + ax.bottom) / 2;
    const svg = s('svg', { class: 'cmp-mini', width, height: ax.height, viewBox: '0 0 ' + width + ' ' + ax.height, 'aria-hidden': 'true' }, ax.g);
    if (sc.lo != null) {
      const a = ax.x.clamp(sc.lo);
      const b = ax.x.clamp(sc.hi);
      svg.append(s('line', { class: 'cmp-whisker', x1: a, x2: b, y1: mid, y2: mid }), s('line', { class: 'cmp-whisker', x1: a, x2: a, y1: mid - 3.5, y2: mid + 3.5 }), s('line', { class: 'cmp-whisker', x1: b, x2: b, y1: mid - 3.5, y2: mid + 3.5 }));
    }
    // the same mark as in the score panels: colour and shape of the feature chosen in the bar
    const entry = EX.entry(sub, EX.state.color);
    if (sc.v != null) svg.append(EX.mark(entry.shape, ax.x.clamp(sc.v), mid, 5, EX.markAttrs(entry)));
    const name = asLink ? h('a', { class: 'cmp-lane-name', href: loadHref([sub]) }, sub.short) : h('span', { class: 'cmp-lane-name' }, sub.short);
    return h('div', { class: 'cmp-pair-lane' }, name, svg,
      h('span', { class: 'cmp-pair-value' }, sc.v == null ? h('span', { class: 'quiet' }, 'no value') : h('b', {}, EX.fmt.metric(metric, sc.v)),
        sc.lo != null ? h('span', { class: 'quiet' }, ' (' + EX.fmt.interval(metric, sc.lo, sc.hi) + ')') : null),
      h('span', { class: 'cmp-pair-kind' }, kindOf(sub).label + ' · tier ' + sub.tier));
  }

  function featureNames(feats, limit) {
    const names = feats.slice(0, limit).map((f) => EX.scale(f).label);
    return names.join(', ') + (feats.length > limit ? ' and ' + (feats.length - limit) + ' more' : '');
  }

  /** Differences that the count of analysed features does not show: numbers in the same third, and the name of the main model. */
  function unseenDiffs(subs) {
    const out = [];
    const models = [...new Set(subs.map((sub) => sub.codes.main_model).filter(Boolean))];
    if (models.length > 1) out.push('the main models differ (' + listText(models) + ')');
    EX.defaultFeatures.filter((f) => EX.scale(f).type === 'binned' && !differs(subs, f)).forEach((f) => {
      const raw = [...new Set(subs.map((sub) => sub.codes[f]).filter((v) => v != null && v !== ''))];
      if (raw.length > 1) out.push(EX.scale(f).label.toLowerCase() + ' is ' + listText(raw.map(String)) + ', in the same third of the submissions');
    });
    return out;
  }

  function diffLine(subs) {
    const total = EX.defaultFeatures.length;
    const feats = EX.defaultFeatures.filter((f) => differs(subs, f));
    if (!feats.length) {
      const unseen = unseenDiffs(subs);
      return 'Same code on all ' + total + ' analysed features.' + (unseen.length ? ' ' + EX.fmt.sentence(unseen.join(', and ')) + '.' : '');
    }
    return (subs.length > 2 ? 'At least two differ in ' : 'Differ in ') + EX.fmt.of(feats.length, total) + ' analysed features: ' + featureNames(feats, 4) + '.';
  }

  /** Text for a pair that reuses the same model outputs: how many coded features differ, with examples from the data. */
  function sameOutputsLine(a, b) {
    const total = EX.defaultFeatures.length;
    const feats = differences(a, b);
    if (!feats.length) return 'The same model outputs, and the same code on all ' + total + ' analysed features.';
    const names = feats.slice(0, 2).map((f) => EX.scale(f).label.toLowerCase());
    return 'The same model outputs. They differ in ' + EX.fmt.of(feats.length, total) + ' analysed coded features, ' + (feats.length <= 2 ? 'namely ' + listText(names) : 'for example ' + listText(names)) + '.';
  }

  /** A group of submissions with their scores. With opts.load the whole card is a link that pins them. */
  function groupCard(subs, opts = {}) {
    const metric = EX.state.metric;
    const load = opts.load !== false;
    const body = [
      h('span', { class: 'cmp-pair-title' }, opts.title || labelsText(subs), opts.tag ? h('span', { class: 'cmp-pair-tag' }, opts.tag) : null),
      h('span', { class: 'cmp-pair-diff' }, opts.text || diffLine(subs)),
      h('span', { class: 'cmp-pair-lanes' }, subs.map((sub) => miniLane(sub, metric, !load))),
    ];
    if (!load) return h('li', {}, h('div', { class: 'cmp-pair is-open' }, body, h('span', { class: 'cmp-pair-diff' }, 'Select one entry to pin it and see its pairs.')));
    return h('li', {}, h('a', { class: 'cmp-pair', href: loadHref((opts.base || []).concat(subs.filter((x) => !(opts.base || []).includes(x))).slice(0, MAX)),
      'aria-label': 'Compare ' + labelsText(opts.shown || subs) + '. ' + (opts.text || diffLine(subs)) }, body));
  }

  function cards(items) {
    return h('ul', { class: 'cmp-pairs' }, items);
  }

  function pairGroup(title, note, items, empty) {
    return h('div', { class: 'cmp-group' }, h('h3', {}, title), note ? h('p', { class: 'note' }, note) : null,
      items.length ? cards(items) : h('p', { class: 'quiet' }, empty || 'None.'));
  }

  function teamGroup() {
    const teams = [...new Set(EX.subs.map((sub) => sub.team_no))].map((no) => EX.subs.filter((sub) => sub.team_no === no)).filter((list) => list.length > 1);
    const inside = teams.map((list) => list.filter(EX.passes)).filter((list) => list.length > 1);
    const items = inside.map((list) => groupCard(list, { load: list.length <= MAX, title: 'Team ' + list[0].team_no }));
    return pairGroup('By team',
      teams.length + ' of the ' + EX.nTeams + ' teams made more than one entry' + (EX.hasFilters() ? ', ' + inside.length + ' of them have at least two entries inside the filter' : '') +
      '. The number of a team is the number in the labels of its entries. A team with up to ' + NUMBER_WORDS[MAX] + ' entries loads with one click.', items, 'No team has two entries inside the filter.');
  }

  function sameGroup() {
    const all = allPairs().filter((p) => sameOutputs(p.a, p.b));
    const pairs = all.filter(inFilter);
    const withDiff = all.filter((p) => p.diff.length).length;
    return pairGroup('Entries that reuse the same model outputs',
      all.length + ' pairs of entries of one team are coded as using the same model outputs in full. The entries then differ in what is done with these outputs, for example the tier they are delivered in or a correction. ' +
      withDiff + ' of the ' + all.length + ' pairs differ in at least one analysed coded feature.' + (EX.hasFilters() ? ' ' + pairs.length + ' pairs are inside the filter.' : ''),
      pairs.map((p) => groupCard([p.a, p.b], { text: sameOutputsLine(p.a, p.b) })), all.length ? 'No such pair is inside the filter.' : 'No entries are coded this way.');
  }

  function closestGroup() {
    const pairs = allPairs();
    const other = pairs.filter((p) => !p.team);
    const top = other.filter(inFilter).slice(0, N_CLOSEST);
    return pairGroup('Closest pairs of different teams',
      'Of the ' + pairs.length.toLocaleString('en-US') + ' pairs among the ' + EX.subs.length + ' submissions, ' + (pairs.length - other.length) + ' are entries of one team. These are the ' + top.length +
      ' pairs of different teams' + (EX.hasFilters() ? ' inside the filter' : '') + ' that differ in the fewest of the ' + EX.defaultFeatures.length + ' analysed features. Pairs with equal counts stand in label order.',
      top.map((p) => groupCard([p.a, p.b])), 'No pair of different teams is inside the filter.');
  }

  function featurePairs(f, max) {
    return allPairs().filter((p) => inFilter(p) && p.diff.includes(f) && p.diff.length - 1 <= max);
  }

  function defaultPairFeature(max) {
    let best = EX.defaultFeatures[0];
    let bestN = -1;
    EX.defaultFeatures.forEach((f) => {
      const n = featurePairs(f, max).length;
      if (n > bestN) { best = f; bestN = n; }
    });
    return best;
  }

  function featurePairText(p, f) {
    const others = p.diff.filter((x) => x !== f);
    return EX.scale(f).label + ': ' + EX.rawLabel(p.a, f) + ' in ' + p.a.short + ', ' + EX.rawLabel(p.b, f) + ' in ' + p.b.short + '. ' +
      (others.length ? 'Also differ in ' + featureNames(others, 3) + '.' : 'Same code on the other ' + (EX.defaultFeatures.length - 1) + ' analysed features.');
  }

  function byFeatureGroup(state) {
    const max = ['0', '1', '2'].includes(state.pmax) ? +state.pmax : 1;
    const f = EX.defaultFeatures.includes(state.pfeat) ? state.pfeat : defaultPairFeature(max);
    const pairs = featurePairs(f, max);
    const withF = allPairs().filter((p) => inFilter(p) && p.diff.includes(f));
    const least = withF.length ? withF[0].diff.length - 1 : null;
    const nearest = pairs.length || least == null ? [] : withF.filter((p) => p.diff.length - 1 === least);
    const list = pairs.length ? pairs : nearest;
    const all = state.pall === '1';
    const shown = all ? list : list.slice(0, N_FEATURE_PAIRS);
    const maxSel = h('select', { 'data-fk': 'cmp-pmax', 'aria-label': 'Other differing features allowed', onchange: (e) => EX.setState({ pmax: e.target.value, pall: '' }, { replace: true }) },
      [0, 1, 2].map((k) => h('option', { value: String(k) }, k === 0 ? 'no other feature' : 'at most ' + k + ' other feature' + (k > 1 ? 's' : ''))));
    maxSel.value = String(max);
    return h('div', { class: 'cmp-group' }, h('h3', {}, 'Pairs that differ in one chosen feature'),
      h('div', { class: 'cmp-controls' },
        h('label', { class: 'picker' }, h('span', { class: 'picker-label' }, 'Differ in'),
          EX.featureSelect({ value: f, fk: 'cmp-pfeat', label: 'Feature the pairs differ in', onchange: (v) => EX.setState({ pfeat: v, pall: '' }, { replace: true }) })),
        h('label', { class: 'picker' }, h('span', { class: 'picker-label' }, 'and in'), maxSel)),
      h('p', { class: 'cmp-countline' }, pairs.length + (pairs.length === 1 ? ' pair' : ' pairs') + (EX.hasFilters() ? ' inside the filter' : '') + (pairs.length === 1 ? ' differs' : ' differ') + ' in "' + EX.scale(f).label + '" and in ' + (max === 0 ? 'no other analysed feature' : 'at most ' + max + ' other analysed feature' + (max > 1 ? 's' : '')) + '.' +
        (nearest.length ? ' The closest ' + (nearest.length === 1 ? 'pair that differs in this feature differs' : nearest.length + ' pairs that differ in this feature differ') + ' in ' + least + ' other analysed features.' : '') +
        (shown.length < list.length ? ' The first ' + shown.length + ' are shown, fewest other differences first.' : '')),
      shown.length ? cards(shown.map((p) => groupCard([p.a, p.b], { text: featurePairText(p, f), tag: p.team ? 'one team' : null }))) : null,
      shown.length < list.length ? h('button', { class: 'btn', type: 'button', 'data-fk': 'cmp-pall', onclick: () => EX.setState({ pall: '1' }, { replace: true }) }, 'Show all ' + list.length + ' pairs') : null);
  }

  function pairNote() {
    return h('p', { class: 'cmp-caution' },
      'A pair is two submissions and no experiment. Two entries that share every coded feature can still differ in things that were never coded, and the intervals of two scores often overlap. ' +
      'The lists say what differs and show both scores on "' + EX.metric(EX.state.metric).label + '" with their 95% intervals. Change the measure in the bar above.');
  }

  function filterLine() {
    if (!EX.hasFilters()) return null;
    return h('p', { class: 'cmp-countline' }, 'A filter is on. The lists below hold only pairs with both entries among the ' + EX.fmt.of(EX.shown().length, EX.subs.length) + ' submissions inside the filter. Pinned submissions stay pinned.');
  }

  function readyPairs(state, noted) {
    if (EX.shown().length < 2) return [emptyBox(EX.shown().length ? 'One submission is inside the filter, so there is no pair to offer. Release a filter to see pairs.' : 'No submission is in the current selection. Release a filter to see pairs.')];
    const open = state.pmore === '1';
    const more = h('details', { class: 'more cmp-more', open: open ? '' : null },
      h('summary', { 'data-fk': 'cmp-more' }, 'More pairs: same model outputs, closest pairs of different teams, pairs that differ in one feature'),
      open ? [noted ? null : pairNote(), sameGroup(), closestGroup(), byFeatureGroup(state)] : null);
    more.addEventListener('toggle', () => { if (more.open !== open) EX.setState({ pmore: more.open ? '1' : '' }, { replace: true }); });
    return [filterLine(), teamGroup(), more].filter(Boolean);
  }

  /** Pairs of the one pinned submission: its team, entries that reuse the same model outputs, the closest of other teams. */
  function pairsOf(sub) {
    const mine = allPairs().filter((p) => p.a === sub || p.b === sub).map((p) => ({ other: p.a === sub ? p.b : p.a, p })).filter((x) => EX.passes(x.other));
    const card = ({ other, p }, tag, text) => groupCard([sub, other], { base: [sub], tag, text });
    const team = mine.filter((x) => x.p.team);
    const near = mine.filter((x) => !x.p.team).slice(0, 6);
    const within = EX.hasFilters() ? ' inside the filter' : '';
    return h('div', { class: 'cmp-group' }, h('h3', {}, 'Pairs with ' + sub.label),
      h('p', { class: 'note' }, team.length
        ? 'The ' + team.length + ' other ' + (team.length === 1 ? 'entry' : 'entries') + ' of its team' + within + ', then the ' + near.length + ' entries of other teams' + within + ' that differ in the fewest analysed features.'
        : (sub.n_entries_team > 1 ? 'No other entry of its team is inside the filter. ' : 'Its team made one entry. ') + 'These are the ' + near.length + ' entries of other teams' + within + ' that differ in the fewest analysed features.'),
      cards(team.map((x) => (sameOutputs(sub, x.other) ? card(x, 'same team, ' + SAME_OUTPUTS, sameOutputsLine(sub, x.other)) : card(x, 'same team'))).concat(near.map((x) => card(x, null)))));
  }

  /* ------------------------------------------------------------- Render */

  function layout(root, n) {
    const W = root.clientWidth;
    const narrow = W < NARROW;
    const labelW = narrow ? 0 : Math.min(220, Math.max(150, Math.round(W * 0.16)));
    const gap = narrow ? 10 : 20;
    const colW = (W - labelW - gap * (narrow ? n - 1 : n)) / n;
    return { W, narrow, labelW, gap, colW, n };
  }

  function intro(subs) {
    const text = subs.length > 1
      ? 'The pinned submissions stand in columns. Rows that differ carry the mark "differs". A comparison is ' + NUMBER_WORDS[subs.length] + ' submissions and no experiment: they can differ in things that were never coded.'
      : 'Pin up to ' + NUMBER_WORDS[MAX] + ' submissions to see their pipelines, features and scores side by side. Search for a submission or load the entries of a team.';
    return h('div', { class: 'cmp-intro' }, h('h1', {}, 'Compare'), h('p', { class: 'lede' }, text));
  }

  function render(root, state) {
    const subs = pinned();
    const lay = layout(root, Math.max(1, subs.length));
    const bar = document.getElementById('ex-bar');
    const sticky = bar && getComputedStyle(bar).position === 'sticky' ? bar.offsetHeight : 0;
    const wrap = h('div', { class: 'cmp' + (lay.narrow ? ' is-narrow' : '') + ' cmp-n' + subs.length,
      style: { '--n': String(Math.max(1, subs.length)), '--label-w': lay.labelW + 'px', '--gap': lay.gap + 'px', '--cmp-top': sticky + 'px' } });
    root.append(wrap);
    wrap.append(intro(subs), toolbar(subs));
    if (subs.length === 0) {
      wrap.append(...readyPairs(state));
    } else if (subs.length === 1) {
      wrap.append(header(subs, lay), h('p', { class: 'cmp-countline' }, 'One submission is pinned. Add a second one with the search box above or from the pairs below.'),
        pairNote(), pairsOf(subs[0]), ...readyPairs(state, true));
    } else {
      wrap.append(header(subs, lay), pipelines(subs), features(subs, state), scores(subs, lay));
    }
  }

  EX.registerView({ id: 'compare', title: 'Compare', order: 5, render });
})();
