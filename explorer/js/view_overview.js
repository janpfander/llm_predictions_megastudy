/* Overview: the process map from study materials to prediction, the score plot and the heatmap of view_scores.js under it.
 * The map is EX.processMap (view_map.js, from window.PROCESS_MAP). Without that data the four routes
 * of the coded feature `route` are drawn as a simple flow (routes() below).
 * The block "Design choices at a glance" under the map is built by the map (its property exGlance). */
(function () {
  'use strict';
  const EX = window.EX;
  const { h, s } = EX;
  const D = EX.data;
  const NARROW = 760;
  const LANE_H = 68;
  const LINE_Y = 50;
  const TRUNK_W = 150;

  /* ------------------------------------------------------------- Routes */

  // The codebook explains the four routes in one sentence each ("name: text.").
  function routeDescription(value) {
    const rule = EX.feature('route').borderline_rule || '';
    const m = new RegExp('(?:^|\\. )' + value + ': ([^.]*)\\.').exec(rule);
    return m ? EX.fmt.sentence(m[1].replace(/\s*\([^)]*\)/g, '')) + '.' : '';
  }

  function kindOfRoute(subs) {
    const kinds = [...new Set(subs.map((sub) => sub.codes.pipeline_kind))];
    return kinds.length === 1 ? EX.valueLabel('pipeline_kind', kinds[0]).toLowerCase() + ' pipeline' : '';
  }

  function laneDot(sub) {
    return h('span', { class: 'lane-dot', 'data-sub': sub.id, 'aria-label': sub.label }, EX.swatch(EX.entry(sub, EX.state.color)));
  }

  function lane(entry) {
    const subs = EX.sorted(EX.subs.filter((sub) => sub.codes.route === entry.value), 'score');
    const active = (EX.state.filters.route || []).includes(entry.value);
    return h('div', { class: 'lane', 'data-route': entry.value, style: { '--route': entry.color } },
      h('div', { class: 'lane-head' },
        h('button', { class: 'lane-btn', type: 'button', 'aria-pressed': String(active), 'data-fk': 'lane:' + entry.value,
          'data-tip': active ? 'Remove this filter' : 'Show only this route', onclick: () => EX.toggleFilter('route', entry.value) },
          EX.swatch(entry), entry.label),
        h('span', { class: 'lane-n' }, 'n = ' + subs.length),
        h('span', { class: 'lane-kind' }, kindOfRoute(subs)),
        h('span', { class: 'lane-desc' }, routeDescription(entry.value))),
      h('div', { class: 'lane-line' }, h('span', { class: 'lane-dots', 'data-roving': true }, subs.map(laneDot))));
  }

  function trunk(entries, side) {
    const height = LANE_H * entries.length;
    const mid = height / 2;
    const svg = s('svg', { class: 'flow-trunk flow-' + side, width: TRUNK_W, height, viewBox: '0 0 ' + TRUNK_W + ' ' + height, 'aria-hidden': 'true' });
    const station = side === 'start' ? 88 : TRUNK_W - 88;
    const edge = side === 'start' ? TRUNK_W : 0;
    const bend = side === 'start' ? 0.5 : 0.5;
    entries.forEach((e, i) => {
      const y = i * LANE_H + LINE_Y;
      const c1 = station + (edge - station) * bend;
      svg.append(s('path', { class: 'flow-branch', d: 'M' + station + ',' + mid + ' C' + c1 + ',' + mid + ' ' + c1 + ',' + y + ' ' + edge + ',' + y, stroke: e.color, fill: 'none' }));
    });
    svg.append(s('circle', { class: 'flow-station', cx: station, cy: mid, r: 8 }));
    const lines = side === 'start' ? ['Study', 'materials'] : ['Prediction'];
    lines.forEach((t, k) => svg.append(s('text', { class: 'flow-label', x: station + (side === 'start' ? -16 : 16), y: mid + 4 - (lines.length - 1) * 7 + k * 14, 'text-anchor': side === 'start' ? 'end' : 'start' }, t)));
    return svg;
  }

  function routes(root, narrow) {
    const entries = EX.scale('route').present;
    const lanes = h('div', { class: 'lanes' }, entries.map(lane));
    const flow = h('div', { class: 'flow ex-hoverable' + (narrow ? ' flow-narrow' : '') },
      narrow ? null : trunk(entries, 'start'), lanes, narrow ? null : trunk(entries, 'end'));
    flow.exHover = (id) => {
      const route = id && EX.byId.get(id) ? EX.byId.get(id).codes.route : null;
      lanes.querySelectorAll('.lane').forEach((l) => l.classList.toggle('is-hot', l.dataset.route === route));
    };
    root.append(
      h('section', { class: 'block' },
        h('h2', {}, 'Routes from the study materials to a prediction'),
        h('p', { class: 'sub' }, 'Every pipeline starts from the same intervention texts and questionnaire and takes one of ' + entries.length +
          ' routes. Each mark is one submission. Within a route the marks are ordered by the chosen measure. Select a route to filter, or a mark to open the submission.'),
        flow,
        h('p', { class: 'note' }, 'This panel shows the route of each submission only. The stations of a pipeline are listed in the view of each submission.')));
  }

  /* -------------------------------------------------------- Process map */

  const hasMap = () => !!(EX.processMap && window.PROCESS_MAP && window.PROCESS_MAP.stages && window.PROCESS_MAP.paths);

  // A station, mark or line under the pointer dims the other marks of the score strip.
  function dimStrip(set) {
    const strip = document.getElementById('ex-strip');
    if (!strip) return;
    strip.classList.toggle('is-dimming', !!set);
    strip.querySelectorAll('.dot[data-sub]').forEach((dot) => dot.classList.toggle('is-lit', !!set && set.has(EX.byId.get(dot.dataset.sub))));
  }

  // Draws the map and returns a function that appends the list of all stages (drawn after the score strip).
  function processMap(root) {
    const wrap = h('div', { class: 'pm-wrap' });
    const nStages = window.PROCESS_MAP.stages.length;
    root.append(
      h('section', { class: 'block', id: 'ex-map' },
        h('h1', {}, 'From the study materials to a prediction'),
        h('p', { class: 'sub' }, 'Each thin line is one submission, from the study materials to the tier in which it was submitted. ' +
          'Select a station to filter every page, or a line to open the submission.'),
        wrap));
    // The map is drawn once the block is in the page, so it gets the true width.
    const map = EX.processMap({ width: wrap.clientWidth, onHighlight: dimStrip });
    wrap.append(map);
  }

  function syncMap(state) {
    const map = state.view === 'overview' && document.querySelector('#ex-map .pm');
    if (map && map.exSelect) map.exSelect(state.sel);
  }

  /* ------------------------------------------------------------- Scores */

  // The score plot and the heatmap come from view_scores.js. Marks outside a selection made on the map are faded.
  function scores(root, width, state) {
    if (!EX.shown().length) {
      root.append(h('div', { class: 'empty-state', role: 'status' }, h('p', {}, h('b', {}, 'No submission is in the current selection. ')),
        h('button', { class: 'btn', type: 'button', 'data-fk': 'ov-reset', onclick: EX.clearFilters }, 'Show all again')));
      return;
    }
    EX.scoreSplit(root, width, state);
    const strip = document.getElementById('ex-strip');
    if (strip && EX.mapPasses) strip.querySelectorAll('.dot[data-sub]').forEach((dot) => dot.classList.toggle('is-mapout', !EX.mapPasses(EX.byId.get(dot.dataset.sub))));
    EX.scoreHeat(root, width, state);
  }

  /* ------------------------------------------------------------- Render */

  EX.registerView({
    id: 'overview',
    title: 'Overview',
    order: 1,
    render(root) {
      const width = root.clientWidth;
      const narrow = width < NARROW;
      // The score strip follows the map directly. The list of all stages comes after it.
      if (hasMap()) processMap(root);
      else routes(root, narrow);
      scores(root, width, EX.state);
      syncMap(EX.state);
    },
    chrome(state) {
      syncMap(state);
    },
  });
})();
