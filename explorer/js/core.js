/* Submission explorer: core
 * =========================================================================
 * Everything hangs on one global, window.EX. Views register themselves and
 * draw into the root element they are given. The full API with examples is
 * in js/README.md. In brief:
 *
 *   Data        EX.data, EX.subs, EX.byId, EX.codebook, EX.defaultFeatures,
 *               EX.effectInfo, EX.baselineInfo, EX.nEffects
 *   State       EX.state, EX.setState(patch, {replace, reset}), EX.href(patch),
 *               EX.passes(sub), EX.shown(), EX.sorted(subs, sort), EX.order(),
 *               EX.toggleFilter(feature, value), EX.clearFilters()
 *   Views       EX.registerView({id, title, order, tab, render(root, state)})
 *   Features    EX.feature(f), EX.scale(f), EX.codeOf(sub, f), EX.entry(sub, f),
 *               EX.valueLabel(f, value), EX.counts(f, subs)
 *   Metrics     EX.metrics, EX.metric(id), EX.score(row, id), EX.refs(id),
 *               EX.ceiling(id), EX.xScale(id, range, domain), EX.mean(values)
 *   Formatting  EX.fmt.label(id), .short(id), .num(v, d), .metric(id, v),
 *               .interval(id, lo, hi), .of(k, n)
 *   DOM         EX.h(tag, attrs, ...kids), EX.s(tag, attrs, ...kids) for SVG,
 *               EX.mark(shape, x, y, r, attrs), EX.markAttrs(entry)
 *   Overlays    EX.tip.show(target, node), EX.tip.hide(),
 *               EX.popover.open(anchor, node, title), EX.popover.close()
 *   Conventions an element with data-sub="<id>" is a submission mark: core
 *               opens the submission on click or Enter, shows the tooltip,
 *               and keeps the classes is-out (filtered out), is-sel, is-cmp
 *               and is-hover in step. data-tip="text" gives a text tooltip.
 *               data-fk="key" keeps keyboard focus across a re-render.
 *
 * Shared components (scoreAxis, dotStrip, featureChip, pipelineStrip, ...)
 * are in components.js.
 * ========================================================================= */
(function () {
  'use strict';

  const D = window.EXPLORER_DATA;
  const EX = (window.EX = {});
  const VIEWS = (window.EXPLORER_VIEWS = window.EXPLORER_VIEWS || {});
  EX.data = D;

  /* ---------------------------------------------------------------- DOM */

  const SVGNS = 'http://www.w3.org/2000/svg';

  function append(el, kids) {
    for (const kid of kids) {
      if (kid == null || kid === false) continue;
      if (Array.isArray(kid)) append(el, kid);
      else el.append(kid instanceof Node ? kid : document.createTextNode(String(kid)));
    }
    return el;
  }

  function build(el, attrs, kids) {
    for (const [k, v] of Object.entries(attrs || {})) {
      if (v == null || v === false) continue;
      if (k === 'text') el.textContent = v;
      else if (k === 'style' && typeof v === 'object') {
        for (const [p, val] of Object.entries(v)) el.style.setProperty(p, val);
      } else if (k.startsWith('on') && typeof v === 'function') el.addEventListener(k.slice(2), v);
      else el.setAttribute(k, v === true ? '' : v);
    }
    return append(el, kids);
  }

  /** HTML element. Text is always set as text, never as markup. */
  EX.h = (tag, attrs, ...kids) => build(document.createElement(tag), attrs, kids);
  /** SVG element. */
  EX.s = (tag, attrs, ...kids) => build(document.createElementNS(SVGNS, tag), attrs, kids);
  const h = EX.h;

  /* --------------------------------------------------------- Formatting */

  const MINUS = '−';
  const isNum = (v) => typeof v === 'number' && isFinite(v);

  function parseId(id) {
    const m = /^submission_(\d+)(?:_([a-z]))?$/.exec(id || '');
    return m ? { no: +m[1], letter: m[2] || '' } : null;
  }

  EX.fmt = {
    short(id) {
      const p = parseId(id);
      return p ? p.no + p.letter : String(id);
    },
    label(id) {
      return parseId(id) ? 'Submission ' + EX.fmt.short(id) : String(id);
    },
    num(v, digits = 2) {
      if (!isNum(v)) return 'no value';
      const out = Math.abs(v).toFixed(digits);
      return (v < 0 && +out !== 0 ? MINUS : '') + out;
    },
    metric(id, v) {
      const m = EX.metric(id);
      return isNum(v) ? EX.fmt.num(v, m.digits) + m.unit : 'no value';
    },
    interval(id, lo, hi) {
      if (!isNum(lo) || !isNum(hi)) return '';
      const m = EX.metric(id);
      return EX.fmt.num(lo, m.digits) + ' to ' + EX.fmt.num(hi, m.digits);
    },
    of: (k, n) => k + ' of ' + n,
    sentence(text) {
      const t = String(text).replace(/_/g, ' ').trim();
      return t.charAt(0).toUpperCase() + t.slice(1);
    },
  };

  EX.mean = (values) => {
    const v = values.filter(isNum);
    return v.length ? v.reduce((a, b) => a + b, 0) / v.length : null;
  };

  /* ----------------------------------------------------------- Codebook */

  /** Split a codebook `codes` string into [{value, explain}]. Semicolons inside brackets stay. */
  EX.parseCodes = function (codes) {
    const parts = [];
    let depth = 0;
    let cur = '';
    for (const ch of String(codes || '')) {
      if (ch === '(') depth++;
      if (ch === ')') depth = Math.max(0, depth - 1);
      if (ch === ';' && depth === 0) {
        parts.push(cur);
        cur = '';
      } else cur += ch;
    }
    parts.push(cur);
    return parts
      .map((p) => p.trim())
      .filter(Boolean)
      .map((p) => {
        const i = p.indexOf(' = ');
        return i < 0 ? { value: p, explain: '' } : { value: p.slice(0, i).trim(), explain: p.slice(i + 3).trim() };
      });
  };

  // the codebook points to a figure of the paper, which a reader of this page may not have at hand
  const cleanQuestion = (q) => (q == null ? q : String(q).replace(/\s*\(Figure \d+\)/g, ''));
  EX.codebook = new Map(D.codebook.map((c) => [c.feature, Object.assign({}, c, { question: cleanQuestion(c.question), values: EX.parseCodes(c.codes) })]));
  EX.feature = (f) => EX.codebook.get(f);
  EX.blocks = [...new Set(D.codebook.map((c) => c.block))];

  EX.subs = D.submissions.map((s, idx) =>
    Object.assign({}, s, { idx, label: EX.fmt.label(s.id), short: EX.fmt.short(s.id) })
  );
  EX.byId = new Map(EX.subs.map((s) => [s.id, s]));
  EX.nTeams = new Set(EX.subs.map((s) => s.team_no)).size;
  EX.nEffects = D.outcomes.length * D.interventions.length;
  EX.teamNote = 'Entries with the same number come from the same team.';
  /** Build mode: the internal version shows verbatim quotes and coder notes, the public version shows where a source is. */
  EX.mode = ['public', 'teams'].includes(D.mode) ? D.mode : 'internal';
  EX.showNotes = EX.mode === 'internal';
  EX.isPublic = EX.mode === 'public';
  EX.publicQuoteNote = 'Verbatim quotes are not shown in the public version.';

  EX.defaultFeatures = D.codebook.filter((c) => c.analyse === 'yes' || c.feature === 'route').map((c) => c.feature);
  const inBlock = (block) => D.codebook.filter((c) => c.block === block).map((c) => c.feature);
  /** The 11 elements of effect information and the 2 of baseline information. */
  EX.effectInfo = inBlock('Effect information').filter((f) => /^(es|dir|out|int)_/.test(f));
  EX.baselineInfo = inBlock('Baseline information');

  /* ------------------------------------------------- Scales per feature */

  const LABELS = {
    tier: (v) => 'Tier ' + v,
    pipeline_kind: (v) => ({ persona: 'Persona', forecast: 'Forecast' }[v]),
    route: (v) =>
      ({
        respondents: 'Simulated respondents',
        group_means: 'Group means',
        forecast: 'Forecast of effects',
        forecast_generate: 'Forecast, then generated data',
      }[v]),
  };
  // Plain words for the four routes and the three tiers, shown wherever the value is explained.
  const EXPLAINS = {
    route: {
      respondents: 'A model is given one described person at a time and answers for that person, or predicts that person\u2019s answers. The effects are differences between the answers under an intervention and under the control condition.',
      group_means: 'A model states the average answer of a group or of the population under each condition. The effects are differences between these averages.',
      forecast: 'A model states the treatment effects themselves, or parts from which a formula computes them. No respondent is simulated.',
      forecast_generate: 'A model forecasts the effects first. A program then generates respondents or group means whose averages reproduce the forecast.',
    },
    tier: {
      1: 'The submitted file holds simulated respondents, one row per person. Scored on effects, on group means and on the spread of the answers.',
      2: 'The submitted file holds means per condition and per demographic group. Scored on effects and on group means.',
      3: 'The submitted file holds the average treatment effects only. Scored on effects.',
    },
    pipeline_kind: {
      persona: 'The effects are computed from what a model answers or represents for one described person at a time.',
      forecast: 'A model is asked for the result in the population, or supplies parts from which the effects are computed.',
    },
  };
  // Plain display labels for coded values that read as internal names. Station labels of the process map come on top (see stationLabels).
  const VALUE_LABELS = {
    prior_findings_in_prompt: { specific: 'Findings from named studies' },
    evidence_selection: { none: 'No earlier findings', fixed: 'Fixed set for all predictions', per_prediction: 'Chosen per prediction', unclear: 'Prompt not public' },
    effect_origin: { simulated_difference: 'Difference of simulated answers', group_means_difference: 'Difference of group means' },
    effect_size_adjustment: { none: 'No correction coded' },
    persona_source: { none: 'No person described', synthetic_demographics: 'Constructed demographic profiles', survey_microdata_short: 'Short records from a survey', survey_record: 'Full survey records', own_texts: 'Texts written by the person', interview: 'Interviews', generated_biography: 'Generated biographies', unclear: 'Not public' },
    model_type: { chat: 'Chat model', base_completion: 'Base model', fine_tuned: 'Fine-tuned model', mixed: 'Mixed' },
    answer_readout: { stated_number: 'Stated number', distribution_then_draw: 'Stated answer distribution', mixed: 'Number and distribution' },
    study_context: { design_and_population: 'Design and population', population_only: 'Population only', none: 'Not described', unclear: 'Prompt not public' },
    stimulus_completeness: { full: 'Full texts', shortened_some: 'Some texts shortened', summary: 'Summaries', unclear: 'Cannot be seen' },
    persons_across_conditions: { same_persons: 'Same persons', separate_persons: 'Separate persons' },
    tuned_on_prior_studies: { tuned: 'Tuned', checked: 'Checked only', no: 'No' },
    pipeline_designer: { team: 'Team', model_or_agent: 'Model or agent', mixed: 'Agent under team rules' },
    model_tools: { none: 'None', other_tools: 'Tools', unclear: 'Cannot be seen' },
    adjustment_scope: { none: 'No correction', global: 'One rule for all effects', by_outcome: 'By outcome', by_intervention: 'By intervention', by_outcome_and_intervention: 'By outcome and intervention' },
    forecast_unit: { percent_or_pp: 'Percent or percentage points', scale_points: 'Scale points', levels: 'Answer levels' },
    interventions_per_call: {},
    knowledge_selected_by: { none: 'No effect information', researcher: 'Team member', agent: 'Agent', agent_reviewed: 'Agent, reviewed by team', both: 'Team and agent', unclear: 'Cannot be seen' },
  };
  const GENERIC_LABELS = { nr: 'Not reported', na: 'Not applicable', selected: 'Yes', 'not selected': 'No' };

  /* One vocabulary: where a station of the process map stands for exactly one value of one feature,
   * the station label is the display label of that value in chips, legends and filters. */
  let stationCache = null;
  function stationLabels() {
    if (stationCache) return stationCache;
    stationCache = new Map();
    const skip = new Set(['yes', 'no']);
    ((window.PROCESS_MAP && window.PROCESS_MAP.stages) || []).forEach((stage) => (stage.nodes || []).forEach((node) => {
      const any = node.rule && node.rule.any;
      if (!any || any.length !== 1) return;
      const keys = Object.keys(any[0]);
      if (keys.length !== 1 || any[0][keys[0]].length !== 1) return;
      const f = keys[0];
      const v = String(any[0][f][0]);
      // tier and route keep their own names, and "partial" persons is a station of another stage
      if (LABELS[f] || f === 'simulates_persons' || skip.has(v.toLowerCase())) return;
      if (!stationCache.has(f + '\u0000' + v)) stationCache.set(f + '\u0000' + v, { label: node.label, explain: node.description });
    }));
    return stationCache;
  }
  /** Station of the process map that stands for this one value, or null: {label, explain}. */
  EX.stationOf = (f, value) => stationLabels().get(f + '\u0000' + value) || null;

  /** A number as a label: integers as they are (grouped from 10,000), other numbers with at most two decimals. */
  function numLabel(v) {
    const x = +v;
    if (!isFinite(x) || String(v).trim() === '') return String(v);
    if (Number.isInteger(x)) return Math.abs(x) >= 10000 ? x.toLocaleString('en-US') : String(x);
    const d = Math.abs(x) >= 100 ? 0 : Math.abs(x) >= 10 ? 1 : 2;
    return String(+x.toFixed(d));
  }
  EX.fmt.plainNumber = numLabel;

  /** Display name of a model: the name without the path of the provider ("vendor/model" becomes "model"). */
  EX.modelName = (name) => String(name == null ? '' : name).trim().replace(/^[A-Za-z0-9_.-]+\//, '');

  const FIXED = {
    pipeline_kind: {
      forecast: { color: 'var(--kind-forecast)', shape: 'circle' },
      persona: { color: 'var(--kind-persona)', shape: 'diamond' },
    },
    route: {
      respondents: { color: 'var(--route-respondents)', shape: 'diamond' },
      group_means: { color: 'var(--route-group_means)', shape: 'square' },
      forecast: { color: 'var(--route-forecast)', shape: 'circle' },
      forecast_generate: { color: 'var(--route-forecast_generate)', shape: 'triangle' },
    },
  };
  const SHAPES = ['circle', 'square', 'diamond', 'triangle', 'tri-down', 'hex'];
  const SEQ = ['var(--seq-1)', 'var(--seq-2)', 'var(--seq-3)', 'var(--seq-4)', 'var(--seq-5)'];
  const NEUTRAL = {
    absent: { color: 'var(--absent)' },
    unclear: { color: 'var(--absent)', hatched: true },
    na: { color: 'var(--na)' },
    other: { color: 'var(--cat-other)' },
  };

  function neutralKind(value) {
    const v = String(value).toLowerCase();
    if (['no', 'none', '0', 'not selected'].includes(v)) return 'absent';
    if (['unclear', 'unknown', 'nr'].includes(v)) return 'unclear';
    if (v === 'na' || v.includes('not applicable')) return 'na';
    return null;
  }

  const MODEL_FEATURES = ['main_model', 'models'];
  function niceValue(f, value, explain) {
    if (LABELS[f] && LABELS[f](value)) return LABELS[f](value);
    const station = EX.stationOf(f, value);
    if (station) return station.label;
    if (VALUE_LABELS[f] && VALUE_LABELS[f][value]) return VALUE_LABELS[f][value];
    if (parseId(value)) return EX.fmt.label(value);
    if (MODEL_FEATURES.includes(f)) return String(value).split(';').map(EX.modelName).join(', ');
    const generic = GENERIC_LABELS[String(value).toLowerCase()];
    if (generic) return generic;
    if (/^\d+$/.test(value) && explain && explain.split(' ').length <= 3) return GENERIC_LABELS[explain.toLowerCase()] || EX.fmt.sentence(explain);
    return /[A-Z]/.test(value) ? value : EX.fmt.sentence(value);
  }
  function niceExplain(f, value, explain, label) {
    if (EXPLAINS[f] && EXPLAINS[f][value]) return EXPLAINS[f][value];
    const station = EX.stationOf(f, value);
    if (station && station.explain) return station.explain;
    // an explanation that only repeats the label adds nothing ("Selected: selected")
    if (explain && [String(label).toLowerCase(), String(value).toLowerCase()].includes(explain.toLowerCase())) return '';
    if (explain && GENERIC_LABELS[explain.toLowerCase()]) return '';
    return explain || '';
  }

  function binnedEntries(f, numbers) {
    const sorted = numbers.slice().sort((a, b) => a - b);
    const q = (p) => sorted[Math.min(sorted.length - 1, Math.floor(p * sorted.length))];
    const cuts = [...new Set([q(1 / 3), q(2 / 3)])];
    const binOf = (x) => (x <= cuts[0] ? 0 : cuts.length > 1 && x <= cuts[1] ? 1 : 2);
    const names = ['low', 'mid', 'high'];
    const explains = ['lower third of the submissions', 'middle third of the submissions', 'upper third of the submissions'];
    const entries = [];
    [0, 1, 2].forEach((b) => {
      const inBin = sorted.filter((x) => binOf(x) === b);
      if (!inBin.length) return;
      const lo = inBin[0];
      const hi = inBin[inBin.length - 1];
      entries.push({
        value: names[b],
        label: lo === hi ? numLabel(lo) : numLabel(lo) + ' to ' + numLabel(hi),
        explain: explains[b],
        kind: 'slot',
        color: SEQ[[0, 2, 4][b]],
        shape: 'circle',
      });
    });
    return { entries, code: (raw) => names[binOf(+raw)] };
  }

  function buildScale(f) {
    const cb = EX.feature(f);
    const raw = EX.subs.map((s) => s.codes[f]).filter((v) => v != null && v !== '');
    const distinct = [...new Set(raw)];
    const known = new Set(cb.values.map((p) => p.value));
    const allNumeric = distinct.length > 0 && distinct.every((v) => v !== '' && isFinite(+v));
    const coded = distinct.some((v) => known.has(v));
    let type = 'categorical';
    if (allNumeric && !coded) type = distinct.length <= 5 ? 'ordinal' : 'binned';
    else if (distinct.length > 12) type = 'text';

    let entries;
    let code = (v) => v;
    if (type === 'binned') {
      ({ entries, code } = binnedEntries(f, raw.map(Number)));
    } else if (type === 'ordinal') {
      const order = distinct.slice().sort((a, b) => a - b);
      entries = order.map((v, i) => ({
        value: v,
        label: numLabel(v),
        explain: '',
        kind: 'slot',
        color: SEQ[Math.round((i * (SEQ.length - 1)) / Math.max(1, order.length - 1))],
        shape: 'circle',
      }));
    } else {
      const extra = distinct.filter((v) => !known.has(v));
      const all = cb.values.filter((p) => type !== 'text' || distinct.includes(p.value)).concat(extra.map((v) => ({ value: v, explain: '' })));
      let slot = 0;
      entries = all.map((p) => {
        const label = niceValue(f, p.value, p.explain);
        const e = { value: p.value, label, explain: niceExplain(f, p.value, p.explain, label) };
        const fixed = FIXED[f] && FIXED[f][p.value];
        const neutral = neutralKind(p.value);
        if (fixed) Object.assign(e, { kind: 'slot' }, fixed);
        else if (neutral) Object.assign(e, { kind: neutral, shape: 'circle' }, NEUTRAL[neutral]);
        else if (type === 'text' || slot >= SHAPES.length) Object.assign(e, { kind: 'other', shape: 'circle' }, NEUTRAL.other);
        else {
          Object.assign(e, { kind: 'slot', color: 'var(--cat-' + (slot + 1) + ')', shape: SHAPES[slot] });
          slot++;
        }
        return e;
      });
    }

    const n = new Map();
    EX.subs.forEach((s) => {
      const v = s.codes[f];
      if (v != null && v !== '') n.set(code(v), (n.get(code(v)) || 0) + 1);
    });
    entries.forEach((e) => (e.n = n.get(e.value) || 0));
    if (type === 'text') entries.sort((a, b) => b.n - a.n);
    const byValue = new Map(entries.map((e) => [e.value, e]));
    const missing = { value: null, label: 'Not coded', explain: '', kind: 'na', color: 'var(--na)', shape: 'circle', n: 0 };
    return {
      feature: f,
      label: cb.label,
      block: cb.block,
      type,
      values: entries,
      present: entries.filter((e) => e.n > 0),
      code,
      get: (v) => byValue.get(v) || missing,
    };
  }

  const scaleCache = new Map();
  /** Scale of a feature: values with label, explanation, n, colour and shape. */
  // "No colouring" is the default of the colour picker: one neutral entry for every submission.
  EX.NO_COLOUR = 'none';
  let plainScale = null;
  function noColourScale() {
    if (!plainScale) {
      const e = { value: 'all', label: 'All submissions', explain: '', n: EX.subs.length, kind: 'slot', color: 'var(--ink-3)', shape: 'circle', hatched: false };
      plainScale = { label: 'No colouring', block: '', type: 'categorical', values: [e], present: [e], get: () => e, code: () => 'all' };
    }
    return plainScale;
  }
  EX.scale = function (f) {
    if (f === EX.NO_COLOUR) return noColourScale();
    if (!EX.feature(f)) return null;
    if (!scaleCache.has(f)) scaleCache.set(f, buildScale(f));
    return scaleCache.get(f);
  };
  /** The code of a submission as a category (numeric features are binned). null when not coded. */
  EX.codeOf = function (sub, f) {
    if (f === EX.NO_COLOUR) return 'all';
    const v = sub.codes[f];
    return v == null || v === '' ? null : EX.scale(f).code(v);
  };
  /** Scale entry (label, colour, shape) of a submission on a feature. */
  EX.entry = (sub, f) => EX.scale(f).get(EX.codeOf(sub, f));
  EX.valueLabel = (f, value) => (value == null || value === '' || value === 'not coded' ? 'Not coded' : EX.scale(f).get(value).label || String(value));
  /** Label of the raw code of a submission (unbinned for numbers). */
  EX.rawLabel = function (sub, f) {
    const v = sub.codes[f];
    if (v == null || v === '') return 'Not coded';
    const sc = EX.scale(f);
    return sc.type === 'binned' || sc.type === 'ordinal' ? numLabel(v) : sc.get(v).label;
  };
  EX.counts = function (f, subs) {
    const n = new Map();
    (subs || EX.subs).forEach((s) => {
      const v = EX.codeOf(s, f);
      n.set(v, (n.get(v) || 0) + 1);
    });
    return n;
  };
  // Features that are no categories a reader would group by: currencies, dates, free text, pointers to other entries.
  const NOT_CATEGORIES = new Set(['q7a_currency_unit', 'q2a_lookup_date', 'same_pipeline_as', 'q6a_prediction_models', 'models_verbatim', 'adjustment_factor']);
  /** Whether a feature can colour or group submissions: it has between 2 values and a dozen, and its values are categories. */
  EX.isColourable = (f) => EX.scale(f).type !== 'text' && !NOT_CATEGORIES.has(f) && EX.scale(f).present.length > 1;
  EX.isGroupable = EX.isColourable;

  /**
   * Text of the coding table for the page: names of features and of codes are replaced by their display
   * labels, and pointers to working files and to numbered clarifications of the coding rules are taken out.
   */
  EX.plain = function (text, feature) {
    if (text == null || text === '') return text;
    let out = String(text);
    const quote = (label) => '\u201c' + label + '\u201d';
    if (feature && EX.feature(feature)) {
      EX.scale(feature).values.forEach((e) => {
        if (/_/.test(String(e.value))) out = out.split(new RegExp('\\b' + e.value + '\\b')).join(quote(e.label));
      });
    }
    out = out.replace(/`?\b([a-z][a-z0-9]*(?:_[a-z0-9]+)+)\b`?/g, (m, id) => {
      if (EX.feature(id)) return quote(EX.feature(id).label);
      if (parseId(id)) return EX.fmt.label(id);
      return m;
    });
    out = out.replace(/\s*\((?:sources|data|build)\/[^)]*\)/g, '')
      .replace(/\s*\[(submission_\d+(?:_[a-z])?)\]/g, (m, id) => ' (' + EX.fmt.label(id) + ')')
      .replace(/\b(?:under |see |per |by )?Clarification \d+\b/g, (m) => (/^[a-z]/.test(m) ? m.split(' ')[0] + ' a clarification of the coding rules' : 'A clarification of the coding rules'))
      .replace(/\bq(\d)([a-z]{1,2})\b/g, 'item $1$2 of the coding form')
      .replace(/\bNR\b/g, 'not reported');
    return out;
  };

  /**
   * The prediction models of a submission: {first, all[], n, multi, eci, text, tip}.
   * The coding names one "main model", the first model listed. For an entry with several models
   * `text` says so ("first of 4 models: X"), and the capability index refers to that first model.
   */
  EX.models = function (sub) {
    const c = sub.codes;
    const all = String(c.models || c.main_model || '').split(';').map(EX.modelName).filter(Boolean);
    const first = EX.modelName(c.main_model) || all[0] || '';
    const n = Math.max(+c.n_prediction_models || 0, all.length, first ? 1 : 0);
    const multi = n > 1 || c.q6a_model_multiplicity === 'Multiple models';
    const eci = c.main_model_eci != null && c.main_model_eci !== '' ? c.main_model_eci : null;
    const text = !first ? 'Model not listed' : multi ? 'first of ' + (n > 1 ? n : 'several') + ' models: ' + first : first;
    const tip = 'The capability index is the Epoch Capabilities Index of the main model, a score that combines many benchmarks of language models.' +
      (multi ? ' This entry uses several models. The index refers to the first model listed, ' + first + '.' : '') +
      (eci == null ? ' No index is available for this model.' : '');
    return { first, all, n, multi, eci, text, tip };
  };
  /** The public deposit of a submission (the scored version on Zenodo). The deposit names its authors. */
  EX.depositNote = {
    A: 'All materials of this submission are public.',
    B: 'Part of the materials is sealed in escrow and is not public.',
    C: 'Part of the materials is withheld and is not public.',
  };
  EX.depositLink = function (sub, text) {
    const d = sub && sub.deposit;
    if (!d || !d.url) return null;
    return h('a', { class: 'deposit-link', href: d.url, target: '_blank', rel: 'noopener noreferrer',
      'data-tip': 'Opens the archived deposit of ' + sub.label + ' on Zenodo, in a new tab. The deposit names its authors. ' + (EX.depositNote[d.class] || '') }, text || 'Public deposit of this submission');
  };
  /** Link to the registration form of a submission, a page of its own that opens in a new tab. line: jumps to that line. */
  EX.formLink = function (sub, text, line) {
    if (!sub || EX.isPublic) return null;
    return h('a', { class: 'deposit-link', href: 'forms/' + sub.id + '.html' + (line ? '#L' + line : ''), target: '_blank', rel: 'noopener',
      'data-tip': 'Opens the registration form of ' + sub.label + ' as the team deposited it, in a new tab. Email addresses are masked on this website.' }, text || 'Registration form');
  };
  EX.capabilityNote = 'The capability index is the Epoch Capabilities Index of the main model of a submission. For a submission with several models it refers to the first model listed.';

  /**
   * Cost, runtime and model calls as the team reported them, shortened: [{kind, label, text, full}].
   * From the step data (window.STEPS extras). The text of the team is cut, no number is computed.
   */
  EX.costFacts = function (sub) {
    const entry = window.STEPS && window.STEPS[sub.id];
    const kinds = [['cost', 'Cost'], ['runtime', 'Runtime'], ['model_calls', 'Calls']];
    const shorten = (text) => {
      let t = String(text).split(/(?<=[a-z0-9)])\. /)[0].replace(/\.$/, '');
      const cut = t.search(/, (?!\d{3}\b)| \(/);
      if (cut >= 10) t = t.slice(0, cut);
      return t.length > 58 ? t.slice(0, 56).replace(/\s+\S*$/, '') + '\u2026' : t;
    };
    const out = [];
    kinds.forEach(([kind, label]) => {
      const x = ((entry && entry.extras) || []).find((e) => e.kind === kind && e.text);
      if (!x) return;
      const src = Array.isArray(x.sources || x.source) ? (x.sources || x.source)[0] : x.sources || x.source;
      const missing = (src && src.type === 'not_public') || /^No\b[^.]*\b(is|are) (reported|stated)\b/.test(x.text);
      out.push({ kind, label, full: x.text, missing, text: missing ? 'not reported' : shorten(x.text) });
    });
    return out;
  };

  /* ------------------------------------------------------------ Metrics */

  const within = (start) => D.ceilings_within.find((c) => c.scope.startsWith(start)) || null;
  const nWith = (key) => EX.subs.filter((s) => isNum(s.scores[key])).length;

  const nSpread = Math.max(0, ...EX.subs.map((s) => (s.variance_ratio || []).length));
  // direction share of the reference prediction with a positive effect everywhere
  function allPositiveNote() {
    const row = D.references.find((r) => r.submission === 'Floor: all positive');
    return row && isNum(row.directional_pct) ? ' A prediction of a positive effect everywhere reaches ' + Math.round(row.directional_pct) + '%, because most observed effects are positive.' : '';
  }

  EX.metrics = [
    {
      id: 'pearson_r',
      label: 'Correlation across all effects',
      short: 'r, all effects',
      explain: 'Correlation between predicted and observed treatment effects across all ' + EX.nEffects + ' effects. This is the main measure.',
      better: 'higher', digits: 2, unit: '', zero: true, picker: true,
      ceiling: D.ceiling_all,
    },
    {
      id: 'r_outcomes',
      label: 'Correlation across outcomes',
      short: 'r, across outcomes',
      explain: 'One correlation over all ' + EX.nEffects + ' effects, after the mean effect of each intervention is subtracted from the predicted and from the observed effects. It shows which outcomes change more than others.',
      better: 'higher', digits: 2, unit: '', zero: true, picker: true,
      ceiling: within('Within interventions'),
    },
    {
      id: 'r_interventions',
      label: 'Correlation across interventions',
      short: 'r, across interventions',
      explain: 'One correlation over all ' + EX.nEffects + ' effects, after the mean effect on each outcome is subtracted from the predicted and from the observed effects. It shows which interventions have larger effects than others.',
      better: 'higher', digits: 2, unit: '', zero: true, picker: true,
      ceiling: within('Within outcomes'),
    },
    {
      id: 'beta',
      label: 'Calibration slope',
      short: 'slope',
      explain: 'Slope of a regression of the observed effects on the predicted effects. It shows how much the observed effects change when the predicted effects change by one unit. A slope below 1 means that the predicted effects were too large.',
      better: 'one', ideal: 1, idealLabel: 'Sizes match', digits: 2, unit: '', zero: true, picker: true,
    },
    {
      id: 'rmse',
      label: 'Error of the predicted effects',
      short: 'error',
      explain: 'Root mean squared error between predicted and observed effects, in percentage points of the scale range. Lower is closer. The axis is logarithmic.',
      better: 'lower', digits: 1, unit: ' pp', log: true, picker: true,
    },
    {
      id: 'directional_pct',
      label: 'Direction correct',
      short: 'direction',
      explain: 'Share of the ' + EX.nEffects + ' effects with the predicted sign equal to the observed sign. A predicted effect of exactly zero counts as half.' + allPositiveNote(),
      better: 'higher', digits: 0, unit: '%', picker: true, supplementary: true,
    },
    {
      id: 'spearman_rho',
      label: 'Rank correlation',
      short: 'rank correlation',
      explain: 'Spearman rank correlation between predicted and observed effects across all ' + EX.nEffects + ' effects.',
      better: 'higher', digits: 2, unit: '', zero: true, picker: true, supplementary: true,
    },
    {
      id: 'gap',
      label: 'Distance to the ceiling',
      short: 'distance to ceiling',
      explain: 'The ceiling minus the correlation across all effects. Smaller is closer to the ceiling.',
      better: 'lower', digits: 2, unit: '', zero: true, picker: true,
    },
    {
      id: 'baseline_rmse',
      label: 'Error of group means',
      short: 'group means error',
      explain: 'Error of the predicted means of demographic groups in the control condition, in percentage points of the scale range, averaged over six demographic characteristics and the outcomes. ' + nWith('baseline_rmse') + ' of ' + EX.subs.length + ' submissions have this measure, those that delivered respondents or group means.',
      better: 'lower', digits: 1, unit: ' pp', picker: true,
    },
    {
      id: 'mean_vr',
      label: 'Answer spread relative to humans',
      short: 'answer spread',
      explain: 'Variance of the simulated answers divided by the variance of the human answers, mean over the ' + nSpread + ' continuous outcomes, in the control condition. A value of 1 means the same spread. ' + nWith('mean_vr') + ' of ' + EX.subs.length + ' submissions have this measure, those that delivered simulated respondents. The axis is logarithmic.',
      better: 'one', ideal: 1, idealLabel: 'Same spread', digits: 2, unit: '', log: true, picker: true,
    },
    {
      id: 'alpha',
      label: 'Calibration intercept',
      short: 'intercept',
      explain: 'Intercept of the regression of the observed effects on the predicted effects, in percentage points.',
      better: 'zero', digits: 2, unit: ' pp', zero: true, picker: true, supplementary: true,
    },
  ];
  const metricById = new Map(EX.metrics.map((m) => [m.id, m]));
  // the answer spread was a median over outcomes in the first build, the old id still resolves
  const METRIC_ALIAS = { median_vr: 'mean_vr' };
  EX.metric = (id) => metricById.get(METRIC_ALIAS[id] || id);

  /** Value and interval of a metric for a submission or a reference row: {v, lo, hi}. */
  EX.score = function (row, id) {
    id = METRIC_ALIAS[id] || id;
    const sc = row.scores || row;
    const pick = (k) => (isNum(sc[k]) ? sc[k] : null);
    const v = pick(id) != null ? pick(id) : pick(id + '_value');
    return { v, lo: pick(id + '_lo'), hi: pick(id + '_hi') };
  };

  const REFS = [
    { id: 'human', row: 'Human replication', label: 'Two halves of the human sample', shape: 'diamond', explain: 'One half of the human sample scored against the other half. It is not scored against the same sample as the submissions.' },
    { id: 'crowd', row: 'Wisdom of crowds', label: 'Wisdom of crowds', shape: 'triangle', explain: 'The mean prediction of all submissions, scored like a submission.' },
    { id: 'floor_none', row: 'Floor: no effect', label: 'No effect predicted', shape: 'square', explain: 'A prediction of no effect for every intervention and outcome.' },
    { id: 'floor_pos', row: 'Floor: all positive', label: 'All effects positive', shape: 'square', explain: 'A prediction of a positive effect for every intervention and outcome.' },
  ];
  /**
   * Reference rows that have a value on this metric: [{id, label, explain, v, lo, hi}].
   * The ceiling is the one reference for what can be reached, so "Human replication" is left out
   * unless it is asked for with opts.human (the About view explains it).
   */
  EX.refs = function (id, opts = {}) {
    return REFS.filter((r) => r.id !== 'human' || opts.human).map((r) => {
      const row = D.references.find((x) => x.submission === r.row);
      return row ? Object.assign({}, r, EX.score(row, id)) : null;
    }).filter((r) => r && r.v != null);
  };
  /** Ceiling of a metric as {v, lo, hi}, or null. */
  EX.ceiling = function (id) {
    const c = EX.metric(id).ceiling;
    return c ? { v: c.ceiling, lo: c.ceiling_lo, hi: c.ceiling_hi } : null;
  };
  EX.ceilingNote = 'The ceiling is the correlation a perfect prediction is expected to reach, given sampling noise in the human data.';
  /** Texts shared by several views, worded as in the paper. */
  EX.ceilingRowNote = 'A ceiling of zero means that the estimated differences between the effects of an outcome, or of an intervention, were no larger than sampling noise alone would produce. The ceiling of a single outcome rests on ' +
    D.interventions.length + ' effects and that of a single intervention on ' + D.outcomes.length + '. Such ceilings are imprecise, so submissions can score above them.';
  EX.intervalNote = 'All intervals on this page are 95% intervals from a bootstrap over the human participants with ' + D.n_boot + ' draws. They state how much a value would be expected to vary with another human sample of the same size, with the predictions held fixed.';
  EX.lateNote = 'Deposited after the public talk on the human results (September 2, 2026). The team declared that no member attended the talk.';

  function niceStep(span, count) {
    const raw = span / Math.max(1, count);
    const mag = Math.pow(10, Math.floor(Math.log10(raw)));
    const norm = raw / mag;
    return (norm >= 5 ? 10 : norm >= 2 ? 5 : norm >= 1 ? 2 : 1) * mag;
  }

  /** Default domain of a metric: all submissions, references, ceiling and ideal value. */
  EX.domain = function (id, opts) {
    const m = EX.metric(id);
    const vals = EX.subs.map((s) => EX.score(s, id).v).filter(isNum);
    EX.refs(id, opts).forEach((r) => vals.push(r.v));
    const c = EX.ceiling(id);
    if (c) vals.push(c.v, c.hi);
    if (isNum(m.ideal)) vals.push(m.ideal);
    if (m.zero) vals.push(0);
    let lo = Math.min(...vals);
    let hi = Math.max(...vals);
    if (m.log) return [lo / 1.12, hi * 1.12];
    const step = niceStep(hi - lo, 6);
    const half = step / 2;
    lo = Math.floor((lo - step * 0.1) / half) * half;
    hi = Math.ceil((hi + step * 0.1) / half) * half;
    return [lo, hi];
  };

  /** Scale function for a metric. x(value) gives a pixel, x.ticks() the tick values, x.clamp(value) stays in range. */
  EX.xScale = function (id, range, domain) {
    const m = EX.metric(id) || {};
    const [d0, d1] = domain || EX.domain(id);
    const t = m.log ? Math.log : (v) => v;
    const x = (v) => range[0] + ((t(v) - t(d0)) / (t(d1) - t(d0))) * (range[1] - range[0]);
    x.domain = [d0, d1];
    x.range = range;
    x.clamp = (v) => x(Math.min(d1, Math.max(d0, v)));
    x.ticks = function (count = 6) {
      const out = [];
      if (m.log) {
        for (let k = Math.floor(Math.log10(d0)); k <= Math.ceil(Math.log10(d1)); k++) {
          [1, 2, 5].forEach((b) => {
            const v = b * Math.pow(10, k);
            if (v >= d0 && v <= d1) out.push(v);
          });
        }
        return out;
      }
      const step = niceStep(d1 - d0, count);
      for (let v = Math.ceil(d0 / step - 1e-9) * step; v <= d1 + 1e-9; v += step) out.push(+v.toFixed(10));
      return out;
    };
    return x;
  };

  /* -------------------------------------------------------------- Marks */

  /** An SVG mark of the given shape centred on (x, y). Shapes: circle, square, diamond, triangle, tri-down, hex. */
  EX.mark = function (shape, x, y, r, attrs) {
    const s = EX.s;
    const pts = (list) => list.map(([dx, dy]) => (x + dx * r).toFixed(1) + ',' + (y + dy * r).toFixed(1)).join(' ');
    if (shape === 'square') return s('rect', Object.assign({ x: x - r * 0.86, y: y - r * 0.86, width: r * 1.72, height: r * 1.72, rx: 1 }, attrs));
    if (shape === 'diamond') return s('polygon', Object.assign({ points: pts([[0, -1.22], [1.22, 0], [0, 1.22], [-1.22, 0]]) }, attrs));
    if (shape === 'triangle') return s('polygon', Object.assign({ points: pts([[0, -1.2], [1.14, 0.86], [-1.14, 0.86]]) }, attrs));
    if (shape === 'tri-down') return s('polygon', Object.assign({ points: pts([[0, 1.2], [1.14, -0.86], [-1.14, -0.86]]) }, attrs));
    if (shape === 'hex') return s('polygon', Object.assign({ points: pts([[0, -1.15], [1, -0.58], [1, 0.58], [0, 1.15], [-1, 0.58], [-1, -0.58]]) }, attrs));
    return s('circle', Object.assign({ cx: x, cy: y, r }, attrs));
  };
  /** Fill attributes for a scale entry in SVG (hatched when the code is unclear). */
  EX.markAttrs = (entry) =>
    entry.hatched ? { fill: 'url(#ex-hatch)', class: 'mark is-hatched' } : { fill: entry.color, class: 'mark mark-' + entry.kind };
  /** A small HTML swatch for a scale entry: colour plus shape. */
  EX.swatch = function (entry) {
    const svg = EX.s('svg', { class: 'swatch', width: 14, height: 14, viewBox: '0 0 14 14', 'aria-hidden': 'true' });
    svg.append(EX.mark(entry.shape || 'circle', 7, 7, 4.6, EX.markAttrs(entry)));
    return svg;
  };

  /* -------------------------------------------------------------- State */

  const DEFAULTS = { view: 'overview', metric: 'pearson_r', color: 'none', split: '', sort: 'label', sel: '' };
  const CORE_KEYS = Object.keys(DEFAULTS);
  const blank = () => Object.assign({}, DEFAULTS, { cmp: [], filters: {} });
  EX.state = blank();

  // What a link asked for and the page does not have. Shown once in the bar, see linkNotice().
  let dropped = [];
  function parseHash(hash) {
    const st = blank();
    dropped = [];
    hash.replace(/^#/, '').split('&').forEach((part) => {
      const i = part.indexOf('=');
      if (i < 1) return;
      const key = decodeURIComponent(part.slice(0, i));
      const list = part.slice(i + 1).split('|').map(decodeURIComponent).filter(Boolean);
      if (key.startsWith('f.')) st.filters[key.slice(2)] = list;
      else if (key === 'cmp') {
        if (list.length > 3) dropped.push('more than three pinned submissions');
        st.cmp = list.slice(0, 3);
      } else st[key] = list.join('|');
    });
    return validate(st, dropped);
  }

  // `note` collects, in words, what was asked for and is unknown (only when a link is read).
  function validate(st, note) {
    const drop = (text) => { if (note) note.push(text); };
    const subName = (id) => (parseId(id) ? EX.fmt.label(id) : '"' + String(id).slice(0, 40) + '"');
    if (!VIEWS[st.view]) { drop('the view "' + String(st.view).slice(0, 30) + '"'); st.view = DEFAULTS.view; }
    if (!EX.metric(st.metric)) { drop('the measure "' + String(st.metric).slice(0, 30) + '"'); st.metric = DEFAULTS.metric; }
    st.metric = EX.metric(st.metric).id;
    if (st.color !== 'none' && !EX.feature(st.color)) { drop('the colour feature "' + String(st.color).slice(0, 30) + '"'); st.color = DEFAULTS.color; }
    if (st.split && !EX.feature(st.split)) st.split = '';
    if (st.sel && !EX.byId.has(st.sel)) { drop(subName(st.sel)); st.sel = ''; }
    st.cmp.filter((id) => !EX.byId.has(id)).forEach((id) => drop(subName(id)));
    st.cmp = [...new Set(st.cmp.filter((id) => EX.byId.has(id)))];
    Object.keys(st.filters).forEach((f) => {
      if (EX.feature(f)) {
        const known = new Set(EX.scale(f).values.map((e) => String(e.value)).concat([EX.NOT_CODED]));
        st.filters[f].filter((v) => !known.has(v)).forEach((v) => drop('the filter value "' + String(v).slice(0, 30) + '" of ' + EX.scale(f).label));
        st.filters[f] = st.filters[f].filter((v) => known.has(v));
      } else drop('the filter "' + String(f).slice(0, 30) + '"');
      if (!EX.feature(f) || !st.filters[f].length) delete st.filters[f];
    });
    return st;
  }

  function toHash(st) {
    const enc = encodeURIComponent;
    const parts = [];
    const extra = Object.keys(st).filter((k) => !CORE_KEYS.includes(k) && k !== 'cmp' && k !== 'filters').sort();
    CORE_KEYS.concat(extra).forEach((k) => {
      if (st[k] != null && st[k] !== '' && st[k] !== DEFAULTS[k]) parts.push(enc(k) + '=' + enc(st[k]));
    });
    if (st.cmp.length) parts.push('cmp=' + st.cmp.map(enc).join('|'));
    Object.keys(st.filters).sort().forEach((f) => parts.push('f.' + enc(f) + '=' + st.filters[f].map(enc).join('|')));
    return '#' + parts.join('&');
  }

  function merged(patch, reset) {
    const base = reset ? blank() : Object.assign({}, EX.state, { cmp: EX.state.cmp.slice(), filters: Object.assign({}, EX.state.filters) });
    return validate(Object.assign(base, patch));
  }

  /** Hash for a link that changes part of the state: h('a', {href: EX.href({view: 'compare'})}). */
  EX.href = (patch, opts) => toHash(merged(patch, opts && opts.reset));

  /**
   * Change the state. The URL hash follows and the page re-renders.
   * Views may keep their own keys in the state (plain strings). An empty string removes a key.
   * opts.replace: no new history entry. opts.reset: start from the defaults.
   */
  EX.setState = function (patch, opts = {}) {
    const next = merged(patch, opts.reset);
    const hash = toHash(next);
    if (hash === toHash(EX.state)) return;
    try {
      if (opts.replace) history.replaceState(null, '', hash);
      else history.pushState(null, '', hash);
    } catch (e) {
      location.hash = hash; // the hashchange listener applies the state
      return;
    }
    applyState(next);
  };

  /** Filter value of a submission without a code on the feature. */
  EX.NOT_CODED = 'not coded';
  const filterValue = (v) => (v == null || v === '' ? EX.NOT_CODED : v);
  // A station of the map whose rule spans several features is held in the state key `stn` (view_map.js) and filters like any other.
  EX.passes = (sub) => Object.entries(EX.state.filters).every(([f, vals]) => vals.includes(filterValue(EX.codeOf(sub, f)))) && (!EX.mapPasses || EX.mapPasses(sub));
  EX.shown = () => EX.subs.filter(EX.passes);
  EX.hasFilters = () => Object.keys(EX.state.filters).length > 0 || !!EX.state.stn;
  EX.toggleFilter = function (f, value) {
    value = filterValue(value);
    const filters = Object.assign({}, EX.state.filters);
    const cur = filters[f] || [];
    filters[f] = cur.includes(value) ? cur.filter((v) => v !== value) : cur.concat([value]);
    EX.setState({ filters });
  };
  EX.clearFilters = () => EX.setState({ filters: {}, stn: '' });

  /** How 'score' orders a metric, in words: "highest first", "lowest first", "closest to 1 first" or "closest to 0 first". */
  EX.sortPhrase = function (metricId) {
    const m = EX.metric(metricId || EX.state.metric);
    return { higher: 'highest first', lower: 'lowest first', one: 'closest to 1 first', zero: 'closest to 0 first' }[m.better];
  };

  /** Sort submissions by 'label', 'score' (in the order EX.sortPhrase names for the metric), 'capability' or 'cost' (reported amount, lowest first, entries without one last). */
  EX.sorted = function (subs, sort, metricId) {
    const id = metricId || EX.state.metric;
    const m = EX.metric(id);
    const key = {
      label: (s) => s.idx,
      capability: (s) => (isFinite(+s.codes.main_model_eci) && s.codes.main_model_eci != null ? -s.codes.main_model_eci : Infinity),
      cost: (s) => (s.codes.q7a_cost_amount != null && s.codes.q7a_cost_amount !== '' && isFinite(+s.codes.q7a_cost_amount) ? +s.codes.q7a_cost_amount : Infinity),
      score(s) {
        const v = EX.score(s, id).v;
        if (v == null) return Infinity;
        if (m.better === 'zero') return Math.abs(v);
        return m.better === 'lower' ? v : m.better === 'one' ? Math.abs(Math.log(Math.max(v, 1e-6))) : -v;
      },
    }[sort] || ((s) => s.idx);
    return subs.slice().sort((a, b) => key(a) - key(b) || a.idx - b.idx);
  };
  /** Ids in the order the arrow keys step through: the shown submissions in the current sort. */
  EX.order = function () {
    const shown = EX.shown();
    const pool = EX.state.sel && !shown.some((s) => s.id === EX.state.sel) ? EX.subs : shown;
    const view = VIEWS[EX.state.view];
    if (view && typeof view.rowOrder === 'function') {
      const ids = view.rowOrder(EX.state);
      if (Array.isArray(ids) && ids.includes(EX.state.sel)) return ids;
    }
    return EX.sorted(pool, EX.state.sort).map((s) => s.id);
  };
  EX.step = function (delta) {
    const order = EX.order();
    const i = order.indexOf(EX.state.sel);
    if (i < 0 || !order.length) return;
    EX.setState({ sel: order[(i + delta + order.length) % order.length] }, { replace: true });
  };
  EX.togglePin = function (id) {
    const cmp = EX.state.cmp.includes(id) ? EX.state.cmp.filter((x) => x !== id) : EX.state.cmp.concat([id]).slice(-3);
    EX.setState({ cmp }, { replace: true });
  };

  /* -------------------------------------------------------------- Views */

  /** Register a view: {id, title, order, tab (default true), render(root, state), rerenderOnSel, chrome(state)}. */
  EX.registerView = function (view) {
    VIEWS[view.id] = Object.assign({ tab: true, order: 99 }, view);
  };

  /* ----------------------------------------------------------- Overlays */

  const el = (id) => document.getElementById(id);

  function place(box, rect, gap, prefer) {
    const w = box.offsetWidth;
    const hgt = box.offsetHeight;
    let left = rect.left + rect.width / 2 - w / 2;
    left = Math.max(8, Math.min(left, window.innerWidth - w - 8));
    let top = prefer === 'below' ? rect.bottom + gap : rect.top - hgt - gap;
    if (top < 8) top = rect.bottom + gap;
    if (top + hgt > window.innerHeight - 8) top = Math.max(8, rect.top - hgt - gap);
    box.style.left = left + 'px';
    box.style.top = top + 'px';
  }

  EX.tip = {
    show(target, node) {
      const box = el('ex-tip');
      box.replaceChildren(node instanceof Node ? node : document.createTextNode(node));
      box.hidden = false;
      place(box, target.getBoundingClientRect(), 10, 'above');
    },
    hide() {
      el('ex-tip').hidden = true;
    },
  };

  /** Default tooltip of a submission: label, kind, value and interval on the current metric. */
  EX.subTip = function (sub) {
    const st = EX.state;
    const sc = EX.score(sub, st.metric);
    const m = EX.metric(st.metric);
    const rows = [
      h('strong', {}, sub.label),
      h('div', { class: 'tip-meta' }, 'Tier ' + sub.tier + ' · ' + EX.entry(sub, 'pipeline_kind').label + ' · ' + EX.entry(sub, 'route').label),
      h('div', {}, m.label + ': ', h('b', {}, EX.fmt.metric(st.metric, sc.v))),
    ];
    if (sc.lo != null) rows.push(h('div', { class: 'tip-meta' }, '95% interval ' + EX.fmt.interval(st.metric, sc.lo, sc.hi)));
    if (!['none', 'pipeline_kind', 'route', 'tier'].includes(st.color)) rows.push(h('div', {}, EX.scale(st.color).label + ': ' + EX.rawLabel(sub, st.color)));
    if (!EX.passes(sub)) rows.push(h('div', { class: 'tip-meta' }, 'Outside the current filter'));
    return h('div', {}, rows);
  };

  /* Popover: opens next to its anchor, on the side with more room, and never over the bar of the
   * drawer or the filter bar. It follows the anchor when the page scrolls. A popover opened from
   * inside the popover (a feature chip in a list of codes) keeps the place and gets a Back button. */
  let popAnchor = null;
  let popStack = [];

  function popLimits(anchor) {
    const edge = 8;
    const lim = { top: edge, left: edge, right: window.innerWidth - edge, bottom: window.innerHeight - edge };
    const drawer = anchor.closest('#ex-drawer');
    if (drawer) {
      const bar = drawer.querySelector('.drawer-bar');
      if (bar) lim.top = Math.max(lim.top, bar.getBoundingClientRect().bottom + 4);
      if (window.innerWidth >= 760) lim.left = Math.max(lim.left, drawer.getBoundingClientRect().left + edge);
    } else {
      const bar = el('ex-bar');
      if (bar && getComputedStyle(bar).position === 'sticky') lim.top = Math.max(lim.top, bar.getBoundingClientRect().bottom + 4);
    }
    return lim;
  }

  function placePop() {
    const box = el('ex-pop');
    if (box.hidden || !popAnchor) return;
    if (!popAnchor.isConnected) return EX.popover.close();
    const rect = popAnchor.getBoundingClientRect();
    const lim = popLimits(popAnchor);
    if (rect.bottom < lim.top || rect.top > lim.bottom) return EX.popover.close();
    const gap = 6;
    box.style.maxHeight = '';
    const hgt = box.offsetHeight;
    const below = lim.bottom - rect.bottom - gap;
    const above = rect.top - gap - lim.top;
    const under = hgt <= below || below >= above;
    const room = Math.max(120, under ? below : above);
    if (hgt > room) box.style.maxHeight = room + 'px';
    const used = Math.min(hgt, room);
    const w = box.offsetWidth;
    box.style.left = Math.max(lim.left, Math.min(rect.left, lim.right - w)) + 'px';
    box.style.top = Math.max(lim.top, under ? rect.bottom + gap : rect.top - gap - used) + 'px';
  }

  function fillPop(body, title) {
    const box = el('ex-pop');
    const close = h('button', { class: 'icon-btn', type: 'button', 'aria-label': 'Close', onclick: () => EX.popover.close(true) }, '×');
    const back = popStack.length
      ? h('button', { class: 'btn-quiet pop-back', type: 'button', 'data-pop': true, 'aria-label': 'Back to ' + popStack[popStack.length - 1].title, onclick() {
        const prev = popStack.pop();
        fillPop(prev.body, prev.title);
      } }, '← Back')
      : null;
    box.replaceChildren(h('div', { class: 'pop-head' }, back, h('strong', {}, title || ''), close), body);
    box.setAttribute('aria-label', title || 'Details');
    box.scrollTop = 0;
    placePop();
    (back || close).focus({ preventScroll: true });
  }

  EX.popover = {
    open(anchor, node, title) {
      const box = el('ex-pop');
      const nested = !box.hidden && box.contains(anchor) && popAnchor;
      if (nested) popStack.push({ body: box.querySelector('.pop-body'), title: box.getAttribute('aria-label') });
      else {
        popStack = [];
        popAnchor = anchor;
      }
      box.hidden = false;
      fillPop(h('div', { class: 'pop-body' }, node), title);
    },
    close(refocus) {
      const box = el('ex-pop');
      if (box.hidden) return false;
      box.hidden = true;
      box.replaceChildren();
      popStack = [];
      if (refocus && popAnchor && popAnchor.isConnected) popAnchor.focus({ preventScroll: true });
      popAnchor = null;
      return true;
    },
    isOpen: () => !el('ex-pop').hidden,
    place: placePop,
  };

  /* ------------------------------------------------------------- Chrome */

  const ui = { more: false };

  /** A <select> of features, grouped by block. opts: {value, onchange, more, none, only, fk, label}. */
  EX.featureSelect = function (opts) {
    const allowed = (f) => (opts.only ? opts.only(f) : true);
    let pool = D.codebook.map((c) => c.feature).filter((f) => (opts.more ? true : EX.defaultFeatures.includes(f)) && allowed(f));
    if (opts.value && !pool.includes(opts.value) && EX.feature(opts.value)) pool = pool.concat([opts.value]);
    const sel = h('select', { 'data-fk': opts.fk, 'aria-label': opts.label, onchange: (e) => opts.onchange(e.target.value) });
    if (opts.none) sel.append(h('option', { value: '' }, opts.none));
    EX.blocks.forEach((block) => {
      const feats = pool.filter((f) => EX.feature(f).block === block);
      if (!feats.length) return;
      sel.append(h('optgroup', { label: block }, feats.map((f) => h('option', { value: f }, EX.feature(f).label))));
    });
    sel.value = opts.value || '';
    return sel;
  };

  function picker(label, control) {
    return h('label', { class: 'picker' }, h('span', { class: 'picker-label' }, label), control);
  }

  function filterChips() {
    const chips = [];
    Object.entries(EX.state.filters).forEach(([f, vals]) =>
      vals.forEach((v) => {
        const text = EX.scale(f).label + ': ' + EX.valueLabel(f, v);
        chips.push(
          h('button', { class: 'fchip', type: 'button', 'data-fk': 'chip:' + f + ':' + v, 'aria-label': 'Remove filter ' + text, onclick: () => EX.toggleFilter(f, v) },
            text, h('span', { class: 'fchip-x', 'aria-hidden': 'true' }, '×'))
        );
      })
    );
    String(EX.state.stn || '').split('.').filter((id) => id && EX.mapItem && EX.mapItem(id)).forEach((id) => {
      const it = EX.mapItem(id);
      const text = (it.stage ? it.stage.label + ': ' : '') + it.label;
      chips.push(h('button', { class: 'fchip', type: 'button', 'data-fk': 'chip:stn:' + id, 'aria-label': 'Remove filter ' + text,
        onclick: () => EX.setState({ stn: EX.state.stn.split('.').filter((x) => x !== id).join('.') }) },
        text, h('span', { class: 'fchip-x', 'aria-hidden': 'true' }, '×')));
    });
    return chips;
  }

  /** Search box for features. A hit becomes the feature of the bar. The hits stand in a row under the bar. */
  function featureSearch() {
    const results = h('div', { class: 'panel-results bar-results' });
    const input = h('input', { type: 'search', class: 'panel-search', placeholder: 'Find a feature', 'aria-label': 'Find a feature by name', 'data-fk': 'feature-search',
      oninput(e) {
        const q = e.target.value.trim().toLowerCase();
        const hits = q ? D.codebook.filter((c) => EX.isColourable(c.feature) && (c.label + ' ' + (c.question || '')).toLowerCase().includes(q)) : [];
        results.replaceChildren(...hits.slice(0, 8).map((c) => h('button', { class: 'btn-quiet', type: 'button', onclick() {
          if (!EX.defaultFeatures.includes(c.feature)) ui.more = true;
          EX.setState({ color: c.feature });
        } }, c.label)), q && !hits.length ? h('span', { class: 'quiet' }, 'No feature with this text.') : null);
      } });
    return { input, results };
  }

  /** One line that says what a link asked for and the page does not have. The address is cleaned at the same time. */
  function linkNotice() {
    if (!dropped.length) return null;
    const text = 'This link asked for something the page does not have: ' + [...new Set(dropped)].join(', ') + '. It was left out.';
    return h('div', { class: 'bar-notice', role: 'status' }, h('span', {}, text),
      h('button', { class: 'icon-btn', type: 'button', 'aria-label': 'Dismiss', 'data-fk': 'notice-x', onclick() { dropped = []; renderBar(true); } }, '\u00d7'));
  }

  /** Button that copies the address of the current view. Every view is fully described by its address. */
  function copyLink() {
    const btn = h('button', { class: 'btn-quiet copy-link', type: 'button', 'data-fk': 'copy-link', 'data-tip': 'The address holds the whole view: filters, measure, colour and the open submission.' }, 'Copy link');
    const done = (ok) => {
      btn.textContent = ok ? 'Link copied' : 'Copy the address from the address bar';
      setTimeout(() => { if (btn.isConnected) btn.textContent = 'Copy link'; }, 2200);
    };
    btn.addEventListener('click', () => {
      const url = location.href;
      const fallback = () => {
        const ta = h('textarea', { class: 'sr-only', 'aria-hidden': 'true' }, url);
        document.body.append(ta);
        ta.select();
        let ok = false;
        try { ok = document.execCommand('copy'); } catch (e) { ok = false; }
        ta.remove();
        btn.focus({ preventScroll: true });
        done(ok);
      };
      if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(url).then(() => done(true), fallback);
      else fallback();
    });
    return btn;
  }

  function renderBar(keepFocus) {
    const bar = el('ex-bar');
    const fk = keepFocus && document.activeElement && bar.contains(document.activeElement) ? document.activeElement.dataset.fk : null;
    const st = EX.state;
    const nShown = EX.shown().length;
    const metricSel = h('select', { 'data-fk': 'metric', 'aria-label': 'Measure', onchange: (e) => EX.setState({ metric: e.target.value }) },
      EX.metrics.filter((m) => m.picker && !m.supplementary).map((m) => h('option', { value: m.id }, m.label)),
      h('optgroup', { label: 'Supplementary measures' }, EX.metrics.filter((m) => m.picker && m.supplementary).map((m) => h('option', { value: m.id }, m.label + ' (supplementary)'))));
    metricSel.value = st.metric;
    // One feature at a time: it colours the marks, and its values (the cards above the map, or the legend row) narrow the page.
    const MORE = '__more';
    const colorSel = EX.featureSelect({ value: st.color === 'none' ? '' : st.color, none: 'None', more: ui.more, fk: 'color', label: 'Feature', only: EX.isColourable,
      onchange(v) {
        if (v !== MORE) return EX.setState({ color: v });
        ui.more = !ui.more;
        renderBar(true);
      } });
    colorSel.append(h('option', { value: MORE }, ui.more ? 'Fewer features' : 'More features (all ' + D.codebook.length + ')'));
    const find = featureSearch();
    bar.classList.toggle('has-filters', EX.hasFilters());
    bar.replaceChildren(...[
      linkNotice(),
      h('div', { class: 'bar-row' },
        h('div', { class: 'bar-filters' }, picker('Feature', colorSel), find.input, filterChips(),
          h('span', { class: 'bar-count', 'aria-live': 'polite' }, EX.hasFilters() ? EX.fmt.of(nShown, EX.subs.length) + ' submissions shown, on every page' : 'All ' + EX.subs.length + ' submissions'),
          EX.hasFilters() || st.color !== 'none' ? h('button', { class: 'btn bar-reset', type: 'button', 'data-fk': 'reset', 'data-tip': 'Remove every filter and the feature.',
            onclick: () => EX.setState({ filters: {}, stn: '', color: '' }) }, 'Reset') : null),
        h('div', { class: 'bar-pickers' }, picker('Measure', metricSel), copyLink())),
      find.results,
      // The compact key of the feature. It shows once the cards under the bar have scrolled away (class cards-away on the bar).
      st.color !== 'none' && EX.legend ? h('div', { class: 'bar-float' }, EX.legend(st.color)) : null,
    ].filter(Boolean));
    // The cards of the feature stand under the bar and scroll with the page. The bar itself stays on screen.
    const cards = el('ex-cards');
    if (cards) {
      const had = cards.contains(document.activeElement) ? document.activeElement.dataset.fk : null;
      cards.hidden = st.color === 'none';
      cards.replaceChildren(...(st.color === 'none' || !EX.legendCards ? [] : [EX.legendCards(st.color)]));
      const back = had && cards.querySelector('[data-fk="' + CSS.escape(had) + '"]');
      if (back) back.focus({ preventScroll: true });
    }
    if (fk) {
      const again = bar.querySelector('[data-fk="' + CSS.escape(fk) + '"]') || bar.querySelector('[data-fk="color"]');
      if (again) again.focus();
    }
    // sticky parts of a view (the side column of a submission) start below the bar
    document.documentElement.style.setProperty('--bar-h', (getComputedStyle(bar).position === 'sticky' ? bar.offsetHeight : 0) + 'px');
  }

  function renderTabs() {
    const tabs = Object.values(VIEWS).filter((v) => v.tab).sort((a, b) => a.order - b.order);
    const pins = EX.state.cmp.length;
    el('ex-tabs').replaceChildren(
      ...tabs.map((v) => h('a', { class: 'tab', href: EX.href({ view: v.id, sel: '', sec: '' }), 'aria-current': v.id === EX.state.view ? 'page' : null },
        v.title, v.id === 'compare' && pins ? h('span', { class: 'tab-n', 'aria-label': pins + ' pinned' }, ' (' + pins + ')') : null))
    );
    const all = el('ex-all');
    if (all) all.setAttribute('href', EX.href({ view: 'list', sel: '', sec: '' }));
    const foot = el('ex-foot');
    if (foot) foot.replaceChildren('Associations among self-selected submissions. Features come in bundles. ',
      h('a', { href: EX.href({ view: 'about', sel: '', sec: 'associations' }) }, 'What this means'), '.');
    const tag = el('ex-mode');
    if (tag) {
      tag.hidden = EX.isPublic;
      if (EX.mode === 'teams') { tag.textContent = 'Draft for review by the teams'; tag.title = 'This version is a draft. The teams are asked to check the description of their own submissions.'; }
    }
  }

  /* -------------------------------------------------------------- Search */

  /** Submissions that match a text: label ("15f", "submission 15"), model names, tier, kind and route in words. */
  EX.search = function (query) {
    const q = String(query || '').toLowerCase().replace(/\bsubmission\b/g, '').replace(/\s+/g, ' ').trim();
    if (!q) return [];
    const compact = q.replace(/[\s_]/g, '');
    const scored = [];
    EX.subs.forEach((sub) => {
      const short = sub.short.toLowerCase();
      const no = String(sub.team_no != null && parseId(sub.id) ? parseId(sub.id).no : '');
      const hay = (EX.models(sub).all.join(' ') + ' ' + (sub.codes.models_verbatim || '') + ' tier ' + sub.tier + ' ' + EX.entry(sub, 'pipeline_kind').label + ' ' + EX.entry(sub, 'route').label).toLowerCase();
      let rank = -1;
      if (short === compact) rank = 0;
      else if (no === compact) rank = 1;
      else if (/^\d/.test(compact) && short.startsWith(compact)) rank = 2;
      else if (!/^\d+[a-z]?$/.test(compact) && q.split(' ').every((w) => hay.includes(w))) rank = 3;
      if (rank >= 0) scored.push({ sub, rank });
    });
    return scored.sort((a, b) => a.rank - b.rank || a.sub.idx - b.sub.idx).map((x) => x.sub);
  };

  function setupSearch() {
    const input = el('ex-search');
    const list = el('ex-search-list');
    if (!input || !list) return;
    let hits = [];
    let active = 0;
    const close = () => { list.hidden = true; input.setAttribute('aria-expanded', 'false'); input.removeAttribute('aria-activedescendant'); };
    const go = (sub) => {
      input.value = '';
      close();
      input.blur();
      EX.setState({ sel: sub.id });
    };
    const draw = () => {
      const q = input.value.trim();
      hits = EX.search(q);
      active = Math.min(active, Math.max(0, hits.length - 1));
      if (!q) return close();
      const max = 12;
      list.replaceChildren(...hits.slice(0, max).map((sub, i) => {
        const m = EX.models(sub);
        return h('li', { id: 'ex-hit-' + i, role: 'option', 'aria-selected': String(i === active), class: i === active ? 'is-active' : null, onmousedown(e) { e.preventDefault(); go(sub); } },
          h('span', { class: 'hit-label' }, EX.swatch(EX.entry(sub, 'pipeline_kind')), sub.label),
          h('span', { class: 'hit-meta' }, 'Tier ' + sub.tier + ' \u00b7 ' + EX.entry(sub, 'route').label + (m.first ? ' \u00b7 ' + m.first : '')));
      }));
      if (!hits.length) list.append(h('li', { class: 'hit-none', role: 'option', 'aria-disabled': 'true' }, 'No submission matches. Try a label such as 15f, or the name of a model.'));
      else if (hits.length > max) list.append(h('li', { class: 'hit-none', role: 'option', 'aria-disabled': 'true' }, (hits.length - max) + ' more. Type more to narrow the list.'));
      list.hidden = false;
      input.setAttribute('aria-expanded', 'true');
      if (hits.length) input.setAttribute('aria-activedescendant', 'ex-hit-' + active);
    };
    input.addEventListener('input', () => { active = 0; draw(); });
    input.addEventListener('focus', draw);
    input.addEventListener('blur', close);
    input.addEventListener('keydown', (e) => {
      if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
        e.preventDefault();
        if (hits.length) active = (active + (e.key === 'ArrowDown' ? 1 : -1) + Math.min(hits.length, 12)) % Math.min(hits.length, 12);
        draw();
      } else if (e.key === 'Enter') {
        e.preventDefault();
        if (hits[active]) go(hits[active]);
      } else if (e.key === 'Escape') {
        e.stopPropagation();
        if (input.value) { input.value = ''; close(); } else input.blur();
      }
    });
  }

  /* ------------------------------------------------------------- Drawer */

  const WIDE = 1100;
  const drawerWanted = (st) => !!st.sel && st.view !== 'submission';

  function renderDrawer(opened) {
    const drawer = el('ex-drawer');
    const st = EX.state;
    const open = drawerWanted(st);
    document.body.classList.toggle('has-drawer', open);
    drawer.hidden = !open;
    if (!open) return drawer.replaceChildren();
    const fk = drawer.contains(document.activeElement) ? document.activeElement.dataset.fk : null;
    const sub = EX.byId.get(st.sel);
    const order = EX.order();
    const pinned = st.cmp.includes(sub.id);
    const body = h('div', { class: 'drawer-body' });
    drawer.setAttribute('aria-label', sub.label);
    drawer.replaceChildren(
      h('div', { class: 'drawer-bar' },
        h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'prev', 'aria-label': 'Previous submission', onclick: () => EX.step(-1) }, '← Previous'),
        h('span', { class: 'drawer-pos' }, EX.fmt.of(order.indexOf(sub.id) + 1, order.length)),
        h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'next', 'aria-label': 'Next submission', onclick: () => EX.step(1) }, 'Next →'),
        h('span', { class: 'spacer' }),
        h('button', { class: 'btn-quiet', type: 'button', 'data-fk': 'pin', 'aria-pressed': String(pinned), onclick: () => EX.togglePin(sub.id) }, pinned ? 'Pinned' : 'Pin to compare'),
        h('a', { class: 'btn-quiet', href: EX.href({ view: 'submission' }), 'data-fk': 'page' }, 'Open as page'),
        h('button', { class: 'icon-btn', type: 'button', 'data-fk': 'close', 'aria-label': 'Close', onclick: () => closeDrawer() }, '×')),
      body
    );
    if (VIEWS.submission && VIEWS.submission.renderInto) VIEWS.submission.renderInto(body, sub, { drawer: true });
    const focus = drawer.querySelector('[data-fk="' + (fk || 'close') + '"]');
    if ((opened || fk) && focus) focus.focus({ preventScroll: true });
    if (!fk) drawer.scrollTop = 0;
  }

  // What had the focus when the drawer opened: the element, and its place among the marks of the same submission
  // (the view may be drawn again while the drawer is open, so the element alone is not enough).
  let opener = null;
  const focusable = (n) => n && n.isConnected && (n.hasAttribute('tabindex') || /^(A|BUTTON|INPUT|SELECT)$/.test(n.tagName));

  function rememberOpener(id) {
    const node = document.activeElement;
    if (!node || node === document.body || el('ex-drawer').contains(node)) return (opener = null);
    const marks = [...document.querySelectorAll('[data-sub="' + id + '"]')];
    opener = { node, fk: node.dataset ? node.dataset.fk : null, index: marks.indexOf(node.closest('[data-sub]')) };
  }

  function closeDrawer() {
    const id = EX.state.sel;
    const from = opener;
    opener = null;
    EX.setState({ sel: '' }, { replace: true });
    const marks = [...el('ex-main').querySelectorAll('[data-sub="' + id + '"]')];
    const back = [from && from.node, from && from.fk ? document.querySelector('[data-fk="' + CSS.escape(from.fk) + '"]') : null, from ? marks[from.index] : null]
      .concat(marks).find(focusable);
    if (back) back.focus({ preventScroll: true });
  }

  /** Tab stays inside a dialog (the drawer): from the last control it goes to the first. */
  function trapTab(e, box) {
    const items = [...box.querySelectorAll('a[href], button, input, select, summary, [tabindex]')]
      .filter((n) => !n.disabled && n.tabIndex >= 0 && n.getClientRects().length);
    if (!items.length) return;
    const first = items[0];
    const last = items[items.length - 1];
    if (e.shiftKey && (document.activeElement === first || !box.contains(document.activeElement))) { e.preventDefault(); last.focus(); }
    else if (!e.shiftKey && (document.activeElement === last || !box.contains(document.activeElement))) { e.preventDefault(); first.focus(); }
  }

  /* ------------------------------------------------------------- Render */

  let lastWidth = 0;

  function applyMarks() {
    const st = EX.state;
    document.querySelectorAll('[data-sub]').forEach((node) => {
      const id = node.dataset.sub;
      const sub = EX.byId.get(id);
      if (!sub) return;
      node.classList.toggle('is-out', !EX.passes(sub));
      node.classList.toggle('is-sel', id === st.sel);
      node.classList.toggle('is-cmp', st.cmp.includes(id));
      if (!node.hasAttribute('aria-label') && node instanceof SVGElement) node.setAttribute('aria-label', sub.label);
    });
    document.querySelectorAll('[data-roving]').forEach((group) => {
      const items = [...group.querySelectorAll('[data-sub]')];
      const current = items.find((n) => n.dataset.sub === st.sel) || items[0];
      items.forEach((n) => {
        n.setAttribute('tabindex', n === current ? '0' : '-1');
        if (!n.hasAttribute('role')) n.setAttribute('role', 'button');
      });
    });
  }
  EX.applyMarks = applyMarks;

  function renderView() {
    const main = el('ex-main');
    const view = VIEWS[EX.state.view];
    const active = document.activeElement;
    const inside = main.contains(active);
    const fk = inside ? active.dataset.fk : null;
    const subFocus = inside && !fk ? active.dataset.sub : null;
    EX.popover.close();
    EX.tip.hide();
    // the page keeps its height while the view is drawn again, so the scroll position holds
    const y = window.scrollY;
    main.style.minHeight = main.offsetHeight + 'px';
    main.replaceChildren();
    main.className = 'view view-' + view.id;
    view.render(main, EX.state);
    main.style.minHeight = '';
    if (window.scrollY !== y) window.scrollTo(0, y);
    lastWidth = main.clientWidth;
    const again = fk ? main.querySelector('[data-fk="' + CSS.escape(fk) + '"]') : subFocus ? main.querySelector('[data-sub="' + subFocus + '"]') : null;
    if (again) again.focus({ preventScroll: true });
  }

  function onlySelChanged(prev, next) {
    const strip = (s) => toHash(Object.assign({}, s, { sel: '' }));
    return strip(prev) === strip(next);
  }

  function applyState(next) {
    const prev = EX.state;
    EX.state = next;
    const view = VIEWS[next.view];
    const drawerToggled = drawerWanted(prev) !== drawerWanted(next);
    if (drawerToggled && drawerWanted(next)) rememberOpener(next.sel);
    document.title = (next.view === 'submission' && next.sel ? EX.fmt.label(next.sel) : view.title) + ' · Submission explorer';
    renderTabs();
    // a filter chip more or less changes the height of the bar: the content keeps its place on the screen
    const bar = el('ex-bar');
    const barBefore = bar.offsetHeight;
    renderBar(true);
    const barGrew = bar.offsetHeight - barBefore;
    if (barGrew && prev.view === next.view && window.scrollY > bar.offsetTop) window.scrollBy(0, barGrew);
    renderDrawer(drawerToggled);
    const reflow = drawerToggled && window.innerWidth >= WIDE;
    if (!onlySelChanged(prev, next) || view.rerenderOnSel || reflow || !el('ex-main').hasChildNodes()) renderView();
    if (prev.view !== next.view || (next.view === 'submission' && prev.sel !== next.sel)) window.scrollTo(0, 0);
    Object.values(VIEWS).forEach((v) => v.chrome && v.chrome(next));
    if (next.sec && (prev.view !== next.view || prev.sec !== next.sec)) {
      const target = document.getElementById('sec-' + next.sec);
      if (target) target.scrollIntoView({ block: 'start' });
    }
    applyMarks();
  }

  /** Render the current view again (after a change that is no part of the state). */
  EX.refresh = function () {
    renderView();
    applyMarks();
  };

  /* ------------------------------------------------------------- Events */

  let hoverId = null;

  function setHover(id) {
    if (id === hoverId) return;
    hoverId = id;
    document.querySelectorAll('.is-hover').forEach((n) => n.classList.remove('is-hover'));
    if (id) document.querySelectorAll('[data-sub="' + id + '"]').forEach((n) => n.classList.add('is-hover'));
    document.querySelectorAll('.ex-hoverable').forEach((n) => n.exHover && n.exHover(id));
  }
  /** Highlight a submission everywhere (null clears). Elements of class ex-hoverable get their exHover(id) called. */
  EX.hover = setHover;

  function onPoint(e) {
    const target = e.target instanceof Element ? e.target : null;
    const subEl = target && target.closest('[data-sub]');
    const tipEl = target && target.closest('[data-tip]');
    if (tipEl && (!subEl || subEl.contains(tipEl))) {
      setHover(subEl ? subEl.dataset.sub : null);
      return EX.tip.show(tipEl, tipEl.dataset.tip);
    }
    if (subEl && EX.byId.has(subEl.dataset.sub)) {
      setHover(subEl.dataset.sub);
      if (!subEl.hasAttribute('data-notip')) EX.tip.show(subEl, EX.subTip(EX.byId.get(subEl.dataset.sub)));
      else EX.tip.hide();
      return;
    }
    setHover(null);
    EX.tip.hide();
  }

  function onClick(e) {
    const target = e.target instanceof Element ? e.target : null;
    if (!target) return;
    if (EX.popover.isOpen() && !target.closest('#ex-pop') && !target.closest('[data-pop]')) EX.popover.close();
    if (target.closest('a, button, input, select, label, [data-pop]')) return;
    const subEl = target.closest('[data-sub]');
    if (subEl && EX.byId.has(subEl.dataset.sub)) EX.setState({ sel: subEl.dataset.sub }, { replace: !!EX.state.sel });
  }

  function roving(e, subEl) {
    const group = subEl.closest('[data-roving]');
    if (!group) return false;
    const items = [...group.querySelectorAll('[data-sub]')];
    const i = items.indexOf(subEl);
    const next = items[i + (e.key === 'ArrowRight' || e.key === 'ArrowDown' ? 1 : -1)];
    if (next) {
      items.forEach((n) => n.setAttribute('tabindex', n === next ? '0' : '-1'));
      next.focus();
    }
    return true;
  }

  function onKey(e) {
    const target = e.target instanceof Element ? e.target : document.body;
    const typing = target.closest('input, select, textarea');
    if (e.key === 'Escape') {
      if (EX.popover.close(true)) return;
      if (drawerWanted(EX.state)) return closeDrawer();
      return;
    }
    if (e.key === 'Tab' && !EX.popover.isOpen()) {
      const drawer = el('ex-drawer');
      if (drawerWanted(EX.state) && drawer.contains(target)) return trapTab(e, drawer);
    }
    if (typing || e.metaKey || e.ctrlKey || e.altKey) return;
    if (e.key === '/' && el('ex-search')) {
      e.preventDefault();
      return el('ex-search').focus();
    }
    const subEl = target.closest('[data-sub]');
    if ((e.key === 'Enter' || e.key === ' ') && subEl && subEl === target) {
      e.preventDefault();
      return EX.setState({ sel: subEl.dataset.sub }, { replace: !!EX.state.sel });
    }
    const arrow = ['ArrowLeft', 'ArrowRight', 'ArrowUp', 'ArrowDown'].includes(e.key);
    if (!arrow) return;
    const horizontal = e.key === 'ArrowLeft' || e.key === 'ArrowRight';
    if (EX.state.sel && horizontal) {
      e.preventDefault();
      return EX.step(e.key === 'ArrowRight' ? 1 : -1);
    }
    if (subEl && subEl === target && roving(e, subEl)) e.preventDefault();
  }

  let resizeTimer = null;
  function onResize() {
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(() => {
      if (el('ex-main').clientWidth !== lastWidth) EX.refresh();
    }, 150);
  }

  /** Start the page. Called once from main.js after all views have registered. */
  EX.start = function () {
    // The compact key in the bar appears when the cards under the bar leave the screen.
    if (window.IntersectionObserver && el('ex-cards')) {
      new IntersectionObserver((entries) => {
        el('ex-bar').classList.toggle('cards-away', !entries[0].isIntersecting);
      }, { rootMargin: '-90px 0px 0px 0px' }).observe(el('ex-cards'));
    }
    document.addEventListener('mouseover', onPoint);
    document.addEventListener('focusin', onPoint);
    document.addEventListener('focusout', (e) => { if (!e.relatedTarget) EX.tip.hide(); });
    // on a touch screen a tooltip would stay after the tap: a touch anywhere else takes it away
    document.addEventListener('touchstart', (e) => {
      if (!(e.target instanceof Element && e.target.closest('[data-tip], [data-sub]'))) { EX.tip.hide(); setHover(null); }
    }, { passive: true });
    setupSearch();
    document.addEventListener('click', onClick);
    document.addEventListener('keydown', onKey);
    document.addEventListener('scroll', (e) => {
      EX.tip.hide();
      if (!(e.target instanceof Element && e.target.closest('#ex-pop'))) placePop();
    }, true);
    window.addEventListener('resize', onResize);
    window.addEventListener('resize', placePop);
    window.addEventListener('hashchange', () => {
      const next = parseHash(location.hash);
      if (dropped.length) { try { history.replaceState(null, '', toHash(next)); } catch (e) { /* keep the address */ } }
      if (toHash(next) !== toHash(EX.state) || dropped.length) applyState(next);
    });
    el('ex-skip').addEventListener('click', () => el('ex-main').focus());
    const first = parseHash(location.hash);
    // a link with unknown parts: the address is cleaned, the notice in the bar says what was left out
    if (dropped.length) { try { history.replaceState(null, '', toHash(first)); } catch (e) { /* keep the address */ } }
    applyState(first);
  };
})();
