/* Process map: every submission as one thin line through the stations of window.PROCESS_MAP.
 * =========================================================================
 *   EX.processMap({width, onHighlight})   the full map with legend, controls, marks and caption.
 *                                         Its property exGlance is the block "Design choices at a glance"
 *   EX.processMapMini(sub, opts)          one submission's path as a small glyph
 *   EX.mapPasses(sub)                     false when a highlight made on the map excludes the submission
 *   EX.mapStageIds(state)                 ids of the stages the map shows in this state
 *   EX.mapItem(id), EX.mapStations(stageId), EX.mapLocalItems()   stations and marks with their submissions
 *   EX.routeWords(value), EX.tierNote     plain definitions of the routes and of the tiers
 *
 * State keys of the map (plain strings in the URL hash):
 *   stages   '' = main stages, 'all', or stage ids joined by '.'
 *   stn      ids of selected stations whose rule spans several features, joined by '.' (see below)
 *
 * Selection. A rule of the map is {any: [clauses]}, a clause maps coded features to allowed values.
 * A rule with ONE clause is turned into filters of the core, one per feature, so every view follows it.
 * A rule with several alternative clauses cannot be held by the core (it joins features with "and").
 * Such a station is drawn dashed, selecting it highlights on the Overview only, and it is kept in `stn`.
 *
 * Layout in short: stage columns from left to right, one station per node, one horizontal slot
 * per submission in every station. Lines of one colour run side by side, so the width of a bundle
 * is the number of submissions. The order of the stations within a stage is chosen to keep the
 * crossings between neighbouring stages low (all orders of a stage are tried in turn).
 * ========================================================================= */
(function () {
  'use strict';
  const EX = window.EX;
  const { h, s } = EX;
  const MAP = window.PROCESS_MAP && window.PROCESS_MAP.stages && window.PROCESS_MAP.paths ? window.PROCESS_MAP : null;

  // The stages of the default view: where information enters, who is described, what the model
  // is asked for, whether sizes are corrected, and how the output becomes the submitted file.
  const MAIN = ['materials', 'findings', 'persona', 'task', 'correction', 'delivery', 'tier'];
  const ORDER_BY = 'route';   // stations are ordered once, by the routes, so they keep their place under any colour
  // Stacking order of the four lines inside a station. Forecasts with generated data sit next to the
  // simulated respondents, because both end in Tier 1. Values missing here follow in the order of the scale.
  const ROUTE_STACK = ['respondents', 'forecast_generate', 'group_means', 'forecast'];
  const PILL = 9;             // width of a station
  const PAD = 3;              // room above and below the lines inside a station
  const LINE_H = 13;          // line height of station labels
  const NARROW = 760;

  const r1 = (v) => Math.round(v * 10) / 10;
  const stageById = new Map(MAP ? MAP.stages.map((st) => [st.id, st]) : []);
  const nodesOf = (id, stageId) => (MAP.paths[id] && MAP.paths[id].nodes[stageId]) || [];
  const passers = (stageId, nodeId) => EX.subs.filter((sub) => nodesOf(sub.id, stageId).includes(nodeId));
  const carriers = (badgeId) => EX.subs.filter((sub) => ((MAP.paths[sub.id] || {}).badges || []).includes(badgeId));

  /* --------------------------------------------------------------- State */

  EX.mapStageIds = function (state) {
    if (!MAP) return [];
    const all = MAP.stages.map((st) => st.id);
    const want = (state || EX.state).stages || '';
    const picked = want === 'all' ? all : want ? all.filter((id) => want.split('.').includes(id)) : all.filter((id) => MAIN.includes(id));
    return picked.length >= 2 ? picked : all.filter((id) => MAIN.includes(id));
  };

  function stagesValue(ids) {
    const all = MAP.stages.map((st) => st.id);
    const main = all.filter((id) => MAIN.includes(id));
    const kept = all.filter((id) => ids.includes(id));
    if (kept.join() === main.join()) return '';
    return kept.length === all.length ? 'all' : kept.join('.');
  }

  /* --------------------------------------- Stations, marks and the filter */

  // A rule of the map is {any: [clauses]}, a clause maps coded features to allowed values.
  const clausesOf = (rule) => ((rule && rule.any) || []).map((cl) => Object.keys(cl).map((f) => ({ feature: f, values: cl[f].map(String) })));
  const matches = (sub, clause) => clause.every((c) => c.values.includes(EX.codeOf(sub, c.feature)));
  const sameSubs = (a, b) => a.length === b.length && a.every((sub) => b.includes(sub));

  // A rule with one clause becomes filters of the core, one per feature of the clause (the core joins them with "and").
  // The check against the stored paths guards against features that the core bins or does not know.
  function coreFilters(clauses, members) {
    if (clauses.length !== 1 || !clauses[0].length || clauses[0].some((c) => !EX.feature(c.feature))) return null;
    return sameSubs(EX.subs.filter((sub) => matches(sub, clauses[0])), members) ? clauses[0] : null;
  }

  let itemCache = null;
  /**
   * All selectable things of the map: stations ({kind: 'node', stage}) and marks ({kind: 'badge'}).
   * `filters` is set when the core can hold the rule, `always` when every submission passes,
   * `local` when the rule has alternative clauses: the station is then held in the state key `stn` and filters like the others.
   */
  function items() {
    if (itemCache) return itemCache;
    itemCache = new Map();
    const add = (rec, rule) => {
      const clauses = clausesOf(rule);
      const filters = coreFilters(clauses, rec.subs);
      const always = !!(rule && rule.always) || (!filters && rec.subs.length === EX.subs.length);
      itemCache.set(rec.id, Object.assign(rec, { clauses, filters, always, local: !filters && !always }));
    };
    MAP.stages.forEach((stage) => stage.nodes.forEach((node) =>
      add({ id: node.id, kind: 'node', group: stage.id, stage, label: node.label, description: node.description || '', subs: passers(stage.id, node.id) }, node.rule)));
    (MAP.badges || []).forEach((b) => add({ id: b.id, kind: 'badge', group: b.id, label: b.label, description: b.description || '', subs: carriers(b.id) }, b.rule));
    return itemCache;
  }

  /** A station or mark of the map by id: {id, kind, label, description, subs, filters, local, always}. */
  EX.mapItem = (id) => (MAP ? items().get(id) : null) || null;
  /** The stations of one stage, in the order of the data. */
  EX.mapStations = (stageId) => (MAP ? [...items().values()].filter((it) => it.kind === 'node' && it.group === stageId) : []);
  /** Stations and marks that the filter of the core cannot hold. Selecting one highlights on the Overview only. */
  EX.mapLocalItems = () => (MAP ? [...items().values()].filter((it) => it.local) : []);

  const localIds = (state) => ((state || EX.state).stn || '').split('.').filter((id) => MAP && items().has(id) && items().get(id).local);

  function isActive(item) {
    if (item.always) return false;
    if (!item.filters) return localIds().includes(item.id);
    return item.filters.every((c) => c.values.every((v) => (EX.state.filters[c.feature] || []).includes(v)));
  }

  // Not selected as such, and still wholly inside the filter: the first feature of its rule is filtered and every one of its submissions passes.
  function isCovered(item) {
    if (!item.filters || isActive(item) || !item.subs.length) return false;
    return !!EX.state.filters[item.filters[0].feature] && item.subs.every((sub) =>
      item.filters.every((c) => !EX.state.filters[c.feature] || EX.state.filters[c.feature].includes(EX.codeOf(sub, c.feature))));
  }

  /** False when the highlight made on the map (state key `stn`) excludes the submission. Stations of one stage are alternatives. */
  EX.mapPasses = function (sub) {
    if (!MAP) return true;
    const groups = new Map();
    localIds().forEach((id) => {
      const it = items().get(id);
      groups.set(it.group, (groups.get(it.group) || []).concat([it]));
    });
    return [...groups.values()].every((list) => list.some((it) => it.subs.includes(sub)));
  };
  const inSelection = (sub) => EX.passes(sub) && EX.mapPasses(sub);
  const hasSelection = () => EX.hasFilters() || localIds().length > 0;

  function addFilters(filters, item) {
    item.filters.forEach((c) => (filters[c.feature] = [...new Set((filters[c.feature] || []).concat(c.values))]));
  }

  // Take the values of an item out of the filters, except those that a keeper (another selected station) needs.
  function dropFilters(filters, item, keepers) {
    item.filters.forEach((c) => {
      const needed = (v) => keepers.some((k) => k.filters.some((kc) => kc.feature === c.feature && kc.values.includes(v)));
      const kept = (filters[c.feature] || []).filter((v) => !c.values.includes(v) || needed(v));
      if (kept.length) filters[c.feature] = kept;
      else delete filters[c.feature];
    });
  }

  // Select or release a station or mark. Stations of one stage add up as alternatives where the filters of the
  // core can express "this one or that one" (checked against the submissions). Otherwise the new one replaces the old.
  function toggleItem(item) {
    if (item.always) return;
    let filters = {};
    Object.keys(EX.state.filters).forEach((f) => (filters[f] = EX.state.filters[f].slice()));
    let local = localIds();
    const peers = [...items().values()].filter((it) => it.group === item.group && it !== item && isActive(it));
    const corePeers = peers.filter((p) => p.filters);
    if (isActive(item)) {
      if (item.filters) dropFilters(filters, item, corePeers);
      else local = local.filter((id) => id !== item.id);
    } else if (item.filters) {
      local = local.filter((id) => !peers.some((p) => p.id === id));
      const trial = {};
      Object.keys(filters).forEach((f) => (trial[f] = filters[f].slice()));
      addFilters(trial, item);
      const feats = [...new Set(corePeers.concat([item]).flatMap((p) => p.filters.map((c) => c.feature)))];
      const want = EX.subs.filter((sub) => item.subs.includes(sub) || corePeers.some((p) => p.subs.includes(sub)));
      const got = EX.subs.filter((sub) => feats.every((f) => trial[f].includes(EX.codeOf(sub, f))));
      if (sameSubs(got, want)) filters = trial;
      else {
        corePeers.forEach((p) => dropFilters(filters, p, []));
        addFilters(filters, item);
      }
    } else {
      corePeers.forEach((p) => dropFilters(filters, p, []));
      local.push(item.id);
    }
    EX.setState({ filters, stn: local.join('.') });
  }

  /* ------------------------------------------- The rule of a station in words */

  const plural = (n, one, many) => n + ' ' + (n === 1 ? one : many);
  const quoted = (t) => '“' + t + '”';
  const listed = (parts) => (parts.length < 2 ? parts.join('') : parts.slice(0, -1).join(', ') + ' and ' + parts[parts.length - 1]);
  const clauseWords = (clause) => clause.map((c) => quoted(EX.scale(c.feature).label + ': ' + c.values.map((v) => EX.valueLabel(c.feature, v)).join(' or '))).join(' and ');

  const mainFeatureCache = new Map();
  // The coded feature that most stations of a stage are defined on.
  function mainFeature(stage) {
    if (mainFeatureCache.has(stage.id)) return mainFeatureCache.get(stage.id);
    const tally = new Map();
    stage.nodes.forEach((node) => {
      const first = clausesOf(node.rule)[0];
      if (first && first[0]) tally.set(first[0].feature, (tally.get(first[0].feature) || 0) + 1);
    });
    const best = [...tally.entries()].sort((a, b) => b[1] - a[1])[0];
    const f = best && EX.feature(best[0]) ? best[0] : null;
    mainFeatureCache.set(stage.id, f);
    return f;
  }

  // Where submissions pass at the stage of an item, other than the item itself: “A” (3) and “B” (2).
  function elsewhere(subs, item) {
    const others = EX.mapStations(item.group).filter((it) => it !== item)
      .map((it) => ({ it, n: subs.filter((sub) => it.subs.includes(sub)).length })).filter((o) => o.n);
    return listed(others.map((o) => quoted(o.it.label) + (others.length > 1 || o.n !== subs.length ? ' (' + o.n + ')' : '')));
  }

  /**
   * How the coding table decides who passes a station or carries a mark, in plain words and with counts.
   * It also says where a count of the map differs from the count of a coded value, for example a station defined on
   * two features ("44 are coded None, 43 of them pass here, the other 1 passes ...").
   */
  function ruleWords(item) {
    if (item.always) return 'Every submission passes this station.';
    const n = item.subs.length;
    const out = [];
    if (item.clauses.length === 1) {
      const cl = item.clauses[0];
      const first = EX.subs.filter((sub) => matches(sub, [cl[0]]));
      const rest = first.filter((sub) => !item.subs.includes(sub));
      if (cl.length === 1 || !first.length) out.push(plural(n, 'submission is', 'submissions are') + ' coded ' + clauseWords(cl) + '.');
      else {
        out.push(plural(first.length, 'submission is', 'submissions are') + ' coded ' + clauseWords([cl[0]]) + '.');
        const also = ' also coded ' + clauseWords(cl.slice(1));
        if (!rest.length) out.push((first.length === 1 ? 'It is' : 'All of them are') + also + '.');
        else out.push(n + ' of them ' + (n === 1 ? 'is' : 'are') + also + (item.kind === 'node' ? ' and ' + (n === 1 ? 'passes' : 'pass') + ' this station.' : '.'));
        const where = rest.length && item.kind === 'node' ? elsewhere(rest, item) : '';
        if (where) out.push('The other ' + rest.length + ' ' + (rest.length === 1 ? 'passes ' : 'pass ') + where + '.');
      }
    } else if (item.clauses.length > 1) {
      const seen = new Set();
      const parts = item.clauses.map((cl) => {
        const fresh = EX.subs.filter((sub) => matches(sub, cl) && !seen.has(sub));
        fresh.forEach((sub) => seen.add(sub));
        return fresh.length ? plural(fresh.length, 'submission', 'submissions') + ' coded ' + clauseWords(cl) : '';
      }).filter(Boolean);
      out.push('No single code defines it. It holds ' + parts.join(', plus ') + '.');
    }
    const main = item.kind === 'node' ? mainFeature(item.stage) : null;
    if (main && n && !item.clauses.some((cl) => cl.some((c) => c.feature === main))) {
      const counts = EX.counts(main, item.subs);
      const codes = EX.scale(main).present.filter((e) => counts.get(e.value));
      out.push('On ' + quoted(EX.scale(main).label) + (n === 1 ? ' it is coded ' + quoted(codes[0].label) : ' they are coded ' + listed(codes.map((e) => quoted(e.label) + ' (' + counts.get(e.value) + ')'))) + '.');
    }
    return out.join(' ');
  }

  // What a selection does, for tooltips and captions.
  function actionWords(item, active) {
    if (item.always) return '';
    if (active) return 'Select to release it.';
    return 'Select to show only these in every view.';
  }

  // Plain definitions where a term first appears. The routes are the lines of the map, the tiers its last stage.
  const ROUTE_WORDS = {
    respondents: 'Described persons are simulated one at a time. Their answers are the basis of the prediction.',
    group_means: 'A model states results for groups or for the whole population. No single person is simulated.',
    forecast: 'A model states the treatment effects directly. The submitted file holds the average effects only.',
    forecast_generate: 'A forecast sets the effects. A program then generates respondents or group cells whose averages reproduce it.',
  };
  const TIER_NOTE = 'A tier is the form of the submitted file. Every tier is scored on the same average effects. Tiers 1 and 2 are also scored on the means of demographic groups, and Tier 1 on the spread of the answers.';
  const extraWords = (item) => (item.kind === 'node' && item.group === 'tier' ? TIER_NOTE : '');
  /** One plain sentence or two on a route of the coded feature `route`. */
  EX.routeWords = (value) => ROUTE_WORDS[value] || '';
  EX.tierNote = TIER_NOTE;

  /* ----------------------------------------------- Order of the stations */

  const permCache = new Map();
  function perms(n) {
    if (permCache.has(n)) return permCache.get(n);
    const out = [];
    const walk = (rest, acc) => {
      if (!rest.length) return out.push(acc);
      rest.forEach((x, i) => walk(rest.slice(0, i).concat(rest.slice(i + 1)), acc.concat([x])));
    };
    walk([...Array(n).keys()], []);
    permCache.set(n, out);
    return out;
  }

  // Crossings between two neighbouring stages, counted line by line as they are drawn: inside a station the
  // lines are stacked by route, and only crossings of lines of different routes count (others cannot be seen).
  // nodeA and nodeB hold the node index of every submission, pairs the pairs of submissions on different routes.
  function crossCost(nodeA, nodeB, posA, posB, group, pairs, G) {
    let cost = 0;
    for (let k = 0; k < pairs.length; k += 2) {
      const u = pairs[k];
      const v = pairs[k + 1];
      const da = (posA[nodeA[u]] - posA[nodeA[v]]) * G + group[u] - group[v];
      const db = (posB[nodeB[u]] - posB[nodeB[v]]) * G + group[u] - group[v];
      if (da * db < 0) cost++;
    }
    // A small pull toward level lines.
    const mA = Math.max(1, posA.length - 1);
    const mB = Math.max(1, posB.length - 1);
    for (let u = 0; u < nodeA.length; u++) cost += 0.3 * Math.abs(posA[nodeA[u]] / mA - posB[nodeB[u]] / mB);
    return cost;
  }

  /** Values of a colour feature in the order in which their lines are stacked inside a station. */
  function stackOrder(feature) {
    const values = EX.scale(feature).present.map((e) => e.value);
    if (feature !== 'route') return values;
    return ROUTE_STACK.filter((v) => values.includes(v)).concat(values.filter((v) => !ROUTE_STACK.includes(v)));
  }

  const orderCache = new Map();
  /** Position of every node within its stage for this set of stages: Map stage id → array (node index → position). */
  function nodeOrder(stageIds) {
    const key = stageIds.join('.');
    if (orderCache.has(key)) return orderCache.get(key);
    const stages = stageIds.map((id) => stageById.get(id));
    const routes = stackOrder(ORDER_BY);
    // Start: stations ordered by the mean position of their routes.
    const start = stages.map((st) => {
      const lean = st.nodes.map((n) => EX.mean(passers(st.id, n.id).map((sub) => routes.indexOf(sub.codes[ORDER_BY]))) || 0);
      const order = st.nodes.map((_, i) => i).sort((x, y) => lean[x] - lean[y] || x - y);
      const pos = [];
      order.forEach((nodeIdx, p) => (pos[nodeIdx] = p));
      return pos;
    });
    const group = EX.subs.map((sub) => routes.indexOf(sub.codes[ORDER_BY]));
    const G = routes.length + 1;
    const pairs = [];
    EX.subs.forEach((_, u) => EX.subs.forEach((__, v) => { if (u < v && group[u] !== group[v]) pairs.push(u, v); }));
    // A submission with two stations in a stage counts at the first of them.
    const at = stages.map((st) => EX.subs.map((sub) => Math.max(0, st.nodes.findIndex((n) => nodesOf(sub.id, st.id).includes(n.id)))));
    const between = (i, posA, posB) => crossCost(at[i], at[i + 1], posA, posB, group, pairs, G);
    const drift = (i, cand) => 0.001 * cand.reduce((sum, p, k) => sum + Math.abs(p - start[i][k]), 0);
    const totalCost = (pos) => stages.slice(0, -1).reduce((sum, _, i) => sum + between(i, pos[i], pos[i + 1]), 0) + pos.reduce((sum, p, i) => sum + drift(i, p), 0);
    // Each stage in turn takes its best order given its neighbours. Sweeps from both ends, the cheaper result wins.
    const descend = (seq) => {
      const pos = start.map((p) => p.slice());
      const around = (i, cand) =>
        (i > 0 ? between(i - 1, pos[i - 1], cand) : 0) + (i < stages.length - 1 ? between(i, cand, pos[i + 1]) : 0) + drift(i, cand);
      for (let sweep = 0, moved = true; sweep < 8 && moved; sweep++) {
        moved = false;
        seq.forEach((i) => {
          const m = stages[i].nodes.length;
          if (m < 2 || m > 7) return;
          let best = pos[i];
          let bestCost = around(i, best);
          perms(m).forEach((cand) => {
            const c = around(i, cand);
            if (c < bestCost - 1e-9) { best = cand; bestCost = c; }
          });
          if (best !== pos[i]) { pos[i] = best.slice(); moved = true; }
        });
      }
      return pos;
    };
    const forward = stages.map((_, i) => i);
    const tries = [start, descend(forward), descend(forward.slice().reverse())];
    const pos = tries.reduce((best, cand) => (totalCost(cand) < totalCost(best) - 1e-9 ? cand : best));
    const out = new Map(stages.map((st, i) => [st.id, pos[i]]));
    orderCache.set(key, out);
    return out;
  }

  /* ---------------------------------------------------------------- Text */

  let ctx = null;
  let family = '';
  function textWidth(text, weight, size) {
    if (!ctx) {
      ctx = document.createElement('canvas').getContext('2d');
      family = getComputedStyle(document.body).fontFamily;
    }
    ctx.font = weight + ' ' + size + 'px ' + family;
    return ctx.measureText(text).width;
  }

  // A word wider than the line is cut with a hyphen, so no label runs into the next station.
  function hyphenate(word, maxW, weight, size) {
    const parts = [];
    let rest = word;
    while (rest.length > 3 && textWidth(rest, weight, size) > maxW) {
      let cut = rest.length - 2;
      while (cut > 2 && textWidth(rest.slice(0, cut) + '-', weight, size) > maxW) cut--;
      parts.push(rest.slice(0, cut) + '-');
      rest = rest.slice(cut);
    }
    return parts.concat([rest]);
  }

  function wrap(text, maxW, weight, size) {
    const lines = [];
    let line = '';
    String(text).split(/\s+/).flatMap((word) => hyphenate(word, maxW, weight, size)).forEach((word) => {
      const trial = line ? line + ' ' + word : word;
      if (line && textWidth(trial, weight, size) > maxW) { lines.push(line); line = word; }
      else line = trial;
    });
    if (line) lines.push(line);
    return lines;
  }

  const textLines = (cls, x, y, lines, lineH) =>
    s('text', { class: cls, x, y }, lines.map((t, i) => s('tspan', { x, dy: i ? lineH : 0 }, t)));

  /* -------------------------------------------------------------- Colour */

  // The lines take the colour feature chosen in the bar. Without one they are drawn in one neutral colour.
  function colourFeature() {
    const f = EX.state.color;
    return f === EX.NO_COLOUR || EX.isColourable(f) ? f : EX.NO_COLOUR;
  }

  /* -------------------------------------------------------------- Layout */

  function buildLayout(stageIds, width, colorBy) {
    const narrow = width < NARROW;
    const stages = stageIds.map((id) => stageById.get(id));
    const k = stages.length;
    const pitch = narrow ? 2.6 : 3;
    const tail = narrow ? 104 : 124;
    const step = Math.max(narrow ? 120 : 92, (width - 2 - PILL - tail) / (k - 1));
    const total = Math.ceil(2 + PILL + tail + step * (k - 1));
    const dense = step < 112;                 // many stages: smaller labels that keep inside their column
    const fs = dense ? 10.5 : 11.5;
    const lineH = dense ? 12 : LINE_H;
    const labelW = dense ? step - PILL - 14 : Math.max(step * 0.56, Math.min(step - 24, 86));
    const order = nodeOrder(stageIds);
    const groups = stackOrder(colorBy);
    const groupOf = (sub) => { const g = groups.indexOf(EX.codeOf(sub, colorBy)); return g < 0 ? groups.length : g; };
    const posOf = (sub, i) => (i < 0 || i >= k ? 0 : Math.min(...nodesOf(sub.id, stages[i].id).map((id) => order.get(stages[i].id)[stages[i].nodes.findIndex((n) => n.id === id)])));

    const cols = stages.map((stage, i) => {
      const x = 2 + i * step;
      const last = i === k - 1;
      const headW = last ? tail + PILL - 6 : step - 16;
      const head = { label: wrap(stage.label, headW, 650, 12), question: wrap(stage.question || '', headW, 400, 11.5) };
      const maxW = last ? tail - 12 : labelW;
      const nodes = stage.nodes.map((node, idx) => ({ node, idx, item: items().get(node.id) }))
        .sort((a, b) => order.get(stage.id)[a.idx] - order.get(stage.id)[b.idx])
        .map((rec) => {
          const subs = rec.item.subs;
          const reserve = textWidth(' ' + subs.length + ' of ' + subs.length, 400, fs);
          const lines = wrap(rec.node.label, maxW, 600, fs);
          const lastW = textWidth(lines[lines.length - 1], 600, fs);
          const ownLine = lastW + reserve > maxW + 8;
          const textW = Math.max(...lines.map((t) => textWidth(t, 600, fs)), 0);
          return Object.assign(rec, {
            stage, subs, lines, ownLine, x, textW, lineH,
            plateW: Math.max(textW, ownLine ? reserve : lastW + reserve),
            labelH: (lines.length + (ownLine ? 1 : 0)) * lineH + 5,
            h: subs.length * pitch + 2 * PAD,
          });
        });
      const run = Math.max(8, Math.min(Math.max(...nodes.map((n) => n.textW)) + 6 - PILL, step - PILL - Math.max(40, step * 0.4)));
      return { stage, x, head, nodes, run, colH: nodes.reduce((sum, n) => sum + n.labelH + n.h, 0) + (nodes.length - 1) * 10 };
    });

    const headH = Math.max(...cols.map((c) => c.head.label.length * 15 + c.head.question.length * 14)) + 14;
    const bodyH = Math.max(...cols.map((c) => c.colH));
    cols.forEach((col) => {
      const m = col.nodes.length;
      const spare = bodyH - col.colH;
      const gap = 10 + (m > 1 ? Math.min(spare / (m - 1), 34) : 0);
      let y = headH + (bodyH - col.colH - (gap - 10) * (m - 1)) / 2;
      col.nodes.forEach((n) => {
        n.labelY = y;
        n.y = y + n.labelH;
        y = n.y + n.h + gap;
      });
    });

    // One slot per submission on each side of a station. The station hides the change of order between its two sides.
    cols.forEach((col, i) => col.nodes.forEach((n) => {
      const slots = (dir) => {
        const sorted = n.subs.slice().sort((a, b) => groupOf(a) - groupOf(b) || posOf(a, i + dir) - posOf(b, i + dir) || a.idx - b.idx);
        return new Map(sorted.map((sub, rank) => [sub.id, n.y + PAD + (rank + 0.5) * pitch]));
      };
      n.left = slots(-1);
      n.right = slots(1);
    }));

    const links = [];
    cols.slice(0, -1).forEach((col, i) => {
      const next = cols[i + 1];
      const x0 = col.x + PILL / 2;
      const xs = col.x + PILL + col.run;
      const x1 = next.x + PILL / 2;
      const xe = next.x - 5;
      const xm = (xs + xe) / 2;
      EX.subs.forEach((sub) => col.nodes.filter((a) => a.right.has(sub.id)).forEach((a) => next.nodes.filter((b) => b.left.has(sub.id)).forEach((b) => {
        const y0 = r1(a.right.get(sub.id));
        const y1 = r1(b.left.get(sub.id));
        links.push({ sub, group: groupOf(sub), d: 'M' + r1(x0) + ',' + y0 + 'H' + r1(xs) + 'C' + r1(xm) + ',' + y0 + ' ' + r1(xm) + ',' + y1 + ' ' + r1(xe) + ',' + y1 + 'H' + r1(x1) });
      })));
    });
    return { stages, cols, links, width: total, height: Math.ceil(headH + bodyH + 6), headH, pitch, dense, scrolls: total > width + 1 };
  }

  /* --------------------------------------------------------------- Parts */

  function pathKey(sub, stageIds) {
    return stageIds.map((id) => nodesOf(sub.id, id).join('+')).join('>');
  }

  function pathWords(sub, stageIds) {
    return stageIds.map((id) => nodesOf(sub.id, id).map((n) => items().get(n).label).join(' and ')).join(' → ');
  }

  function byGroup(subs, feature) {
    const counts = EX.counts(feature, subs);
    return EX.scale(feature).present.filter((e) => counts.get(e.value)).map((e) => counts.get(e.value) + ' ' + e.label).join(', ');
  }

  // One tab stop for a row of buttons, arrow keys move inside it. `current` names the button that holds the tab stop.
  function rove(group, selector, memo) {
    const all = () => [...group.querySelectorAll(selector)];
    const hold = (btn) => all().forEach((b) => b.setAttribute('tabindex', b === btn ? '0' : '-1'));
    const start = all().find((b) => b.dataset.fk === memo.fk) || all()[0];
    if (start) hold(start);
    group.addEventListener('focusin', (e) => {
      const btn = e.target.closest(selector);
      if (!btn) return;
      memo.fk = btn.dataset.fk;
      hold(btn);
    });
    group.addEventListener('keydown', (e) => {
      const delta = { ArrowRight: 1, ArrowDown: 1, ArrowLeft: -1, ArrowUp: -1 }[e.key];
      const btn = e.target.closest(selector);
      if (!btn || (!delta && e.key !== 'Home' && e.key !== 'End')) return;
      const list = all();
      const next = e.key === 'Home' ? list[0] : e.key === 'End' ? list[list.length - 1] : list[list.indexOf(btn) + delta];
      e.preventDefault();
      e.stopPropagation();
      if (next) next.focus();
    });
  }
  const memos = { chips: {}, badges: {}, glance: {}, routes: {} };
  let roveNode = null;       // station that holds the tab stop of the map
  let chipsOpen = false;     // the row of single stages is folded away until asked for

  // After a selection the element that was acted on stays where it was on the screen. The page is drawn anew on
  // every change of the state, and the filter bar above can change its height.
  function holdPlace(target) {
    const el = target instanceof Element ? target.closest('[data-fk]') : null;
    const fk = el ? el.dataset.fk : null;
    const scroller = document.querySelector('#ex-main .pm-scroll');
    const anchor = el || scroller;
    if (!anchor) return;
    const top = anchor.getBoundingClientRect().top;
    const left = scroller ? scroller.scrollLeft : 0;
    requestAnimationFrame(() => {
      const sc = document.querySelector('#ex-main .pm-scroll');
      if (sc && sc.scrollLeft !== left) sc.scrollLeft = left;
      const again = (fk && document.querySelector('#ex-main [data-fk="' + CSS.escape(fk) + '"]')) || sc;
      if (!again) return;
      const shift = again.getBoundingClientRect().top - top;
      if (Math.abs(shift) > 0.5) window.scrollBy(0, shift);
    });
  }

  function keepPlace(node) {
    node.addEventListener('click', (e) => holdPlace(e.target), true);
    node.addEventListener('keydown', (e) => { if (e.key === 'Enter' || e.key === ' ') holdPlace(e.target); }, true);
    return node;
  }

  // Labels of the coded features that the rules of a stage's stations read.
  function stageFeatures(stage) {
    const feats = new Set();
    stage.nodes.forEach((node) => ((node.rule && node.rule.any) || []).forEach((clause) => Object.keys(clause).forEach((f) => { if (EX.feature(f)) feats.add(EX.scale(f).label); })));
    return [...feats];
  }

  // Options of one stage (or of all) as a list above the map: definitions, counts, and a click narrows every page.
  function optionPicker() {
    const sel = h('select', { 'data-fk': 'pm-options', 'aria-label': 'Show the options of a stage', onchange: (e) => { memos.optStage = e.target.value; EX.refresh(); } },
      h('option', { value: '' }, 'Choose a stage'),
      MAP.stages.map((st, i) => h('option', { value: st.id }, (i + 1) + '. ' + st.label)),
      h('option', { value: 'all' }, 'All ' + MAP.stages.length + ' stages'));
    sel.value = memos.optStage || '';
    return h('label', { class: 'picker pm-options' }, h('span', { class: 'pm-controls-label' }, 'Options of a stage'), sel);
  }

  function stageControls(stageIds) {
    const all = MAP.stages.map((st) => st.id);
    const main = all.filter((id) => MAIN.includes(id));
    const mode = stagesValue(stageIds);
    const custom = mode !== '' && mode !== 'all';
    const preset = (label, value, fk) => h('button', {
      class: 'btn-quiet pm-preset', type: 'button', 'aria-pressed': String(mode === value), 'data-fk': fk, onclick: () => EX.setState({ stages: value }),
    }, label);
    const chip = (id) => h('button', {
      class: 'pm-chip', type: 'button', 'aria-pressed': String(stageIds.includes(id)), 'data-fk': 'pm-stage:' + id, 'data-tip': stageById.get(id).question,
      onclick: () => {
        const next = stageIds.includes(id) ? stageIds.filter((x) => x !== id) : stageIds.concat([id]);
        if (next.length >= 2) EX.setState({ stages: stagesValue(next) });
      },
    }, stageById.get(id).label);
    const open = chipsOpen || custom;
    const chips = open ? h('div', { class: 'pm-chips', id: 'pm-chips', role: 'group', 'aria-label': 'Switch single stages on or off' }, all.map(chip)) : null;
    if (chips) rove(chips, '.pm-chip', memos.chips);
    return h('div', { class: 'pm-controls' },
      h('div', { class: 'pm-presets', role: 'group', 'aria-label': 'Stages shown' },
        h('span', { class: 'pm-controls-label' }, 'Stages'),
        preset('Main stages (' + main.length + ')', '', 'pm-main'),
        preset('All ' + all.length + ' stages', 'all', 'pm-all'),
        h('button', {
          class: 'btn-quiet pm-preset', type: 'button', 'aria-expanded': String(open), 'aria-controls': 'pm-chips', 'data-fk': 'pm-choose',
          'aria-pressed': String(custom),
          onclick: () => { chipsOpen = !open; EX.refresh(); },
        }, custom ? 'Own choice (' + stageIds.length + ')' : 'Choose stages'),
        optionPicker()),
      chips);
  }

  function selectionRow() {
    const local = [];   // every selected station now stands as a pill in the bar
    if (!local.length) return null;
    return h('div', { class: 'pm-local' },
      h('span', { class: 'pm-controls-label' }, 'Highlight only'),
      local.map((it) => h('button', { class: 'fchip pm-localchip', type: 'button', 'data-fk': 'pm-local:' + it.id, 'data-tip': 'Remove this highlight', onclick: () => toggleItem(it) },
        (it.kind === 'node' ? it.stage.label + ': ' : 'Mark: ') + it.label + ' ', h('span', { class: 'fchip-x', 'aria-hidden': 'true' }, '×'))),
      h('span', { class: 'pm-local-note' }, 'No single code defines ' + (local.length === 1 ? 'this station' : 'these stations') +
        ', so the filter bar cannot hold ' + (local.length === 1 ? 'it' : 'them') + '. The highlight applies to this page, and the count in the bar and the other views do not follow.'));
  }

  /* ------------------------------------------------------------- The map */

  /**
   * The process map. opts: {width, onHighlight(set of submissions or null)}.
   * Returns a div of class ex-hoverable. exHover(id) draws the path of one submission, exSelect(id) keeps one drawn.
   * Its property exGlance is the block "Design choices at a glance" (all stages with their stations as bars),
   * wired to the same selection and highlight. Put it anywhere in the page.
   */
  EX.processMap = function (opts = {}) {
    if (!MAP) return h('p', { class: 'note' }, 'The process map is not built yet.');
    const width = opts.width || 900;
    const stageIds = EX.mapStageIds();
    const colorBy = colourFeature();
    const scale = EX.scale(colorBy);
    const L = buildLayout(stageIds, width, colorBy);
    const N = EX.subs.length;
    const chosen = EX.subs.filter(inSelection);
    const selecting = hasSelection();

    const gStrands = s('g', { class: 'pm-strands' });
    const gOver = s('g', { class: 'pm-overlay' });
    const gNodes = s('g', { class: 'pm-nodes' });
    const gStops = s('g', { class: 'pm-stops' });
    const gHead = s('g', { class: 'pm-heads' });

    // Drawn group by group. Under each group lies a casing in the colour of the surface, so a bundle that
    // crosses another reads as passing over it.
    const linksBySub = new Map();
    const drawn = L.links.slice().sort((a, b) => a.group - b.group);
    drawn.forEach((link, i) => {
      if (!i || drawn[i - 1].group !== link.group) drawn.filter((o) => o.group === link.group).forEach((o) => gStrands.append(s('path', { class: 'pm-casing', d: o.d })));
      const entry = EX.entry(link.sub, colorBy);
      const node = s('path', {
        class: 'pm-strand' + (entry.hatched ? ' is-hatched' : '') + (EX.mapPasses(link.sub) ? '' : ' is-mapout'),
        d: link.d, 'data-sub': link.sub.id, style: { '--c': entry.kind === 'absent' || entry.kind === 'unclear' || entry.kind === 'na' ? 'var(--absent-stroke)' : entry.color },
      });
      link.node = node;
      gStrands.append(node);
      linksBySub.set(link.sub.id, (linksBySub.get(link.sub.id) || []).concat([link]));
    });

    L.cols.forEach((col, i) => {
      const hx = col.x;
      gHead.append(textLines('pm-head', hx, 12, col.head.label, 15));
      if (col.head.question.length) gHead.append(textLines('pm-question', hx, 12 + col.head.label.length * 15 + 1, col.head.question, 14));
      gHead.append(s('line', { class: 'pm-headrule', x1: hx, x2: i === L.cols.length - 1 ? L.width : hx + (L.cols[i + 1].x - hx) - 16, y1: L.headH - 8, y2: L.headH - 8 }));
    });

    /* Caption: what the map shows right now, in words. */
    const caption = h('p', { class: 'pm-caption' });
    const say = (...parts) => caption.replaceChildren(...parts.filter(Boolean));
    const strong = (t) => h('b', {}, t);
    const insideWords = (n, verb) => (!selecting ? '' : n === chosen.length && n ? 'All ' + chosen.length + ' submissions of the current selection ' + verb + '. '
      : EX.fmt.of(n, chosen.length) + ' submissions of the current selection ' + verb + '. ');

    function itemCaption(item) {
      const inside = item.subs.filter(inSelection).length;
      const lead = item.kind === 'node'
        ? [strong(EX.fmt.of(item.subs.length, N) + ' submissions'), (item.subs.length === 1 ? ' passes ' : ' pass ') + quoted(item.label) + ' at the stage ' + quoted(item.stage.label) + '. ']
        : [strong(EX.fmt.of(item.subs.length, N) + ' submissions'), (item.subs.length === 1 ? ' carries' : ' carry') + ' the mark ' + quoted(item.label) + '. '];
      return lead.concat([
        item.description + ' ',
        h('span', { class: 'pm-rule' }, 'In the coding table: ' + ruleWords(item) + ' '),
        extraWords(item) ? extraWords(item) + ' ' : '',
        insideWords(inside, item.kind === 'node' ? 'pass it' : 'carry it'),
        item.subs.length && colorBy !== EX.NO_COLOUR ? scale.label + ': ' + byGroup(item.subs, colorBy) + '. ' : '',
      ]);
    }
    const tipWords = (item, active) => [item.label + ' · ' + EX.fmt.of(item.subs.length, N) + ' submissions.', item.description, ruleWords(item), actionWords(item, active)].filter(Boolean).join(' ');

    /* Highlights: a set of submissions (station, mark or line under the pointer) or one submission. */
    let hoverSub = null;
    let selSub = EX.byId.get(EX.state.sel) || null;
    let lit = null;
    const badgeButtons = new Map();
    const glanceRows = new Map();

    function focusSet(subs, captionParts) {
      lit = subs ? { set: new Set(subs), caption: captionParts } : null;
      if (opts.onHighlight) opts.onHighlight(lit ? lit.set : null);
      redraw();
    }

    // Pointing at or focusing a station, mark or option highlights its submissions.
    function wire(el, item) {
      const on = () => focusSet(item.subs, itemCaption(item));
      const off = () => focusSet(null);
      el.addEventListener('mouseenter', on);
      el.addEventListener('focus', on);
      el.addEventListener('mouseleave', off);
      el.addEventListener('blur', off);
    }

    const nodeRecs = L.cols.flatMap((col) => col.nodes);
    if (!nodeRecs.some((n) => n.node.id === roveNode)) roveNode = (nodeRecs.find((n) => isActive(n.item)) || nodeRecs[0]).node.id;

    // Arrow keys: up and down within a stage, left and right to the nearest station of the neighbouring stage.
    function moveFocus(n, key) {
      const ci = L.cols.findIndex((col) => col.nodes.includes(n));
      const i = L.cols[ci].nodes.indexOf(n);
      const mid = (m) => m.y + m.h / 2;
      const nearest = (col) => col && col.nodes.slice().sort((a, b) => Math.abs(mid(a) - mid(n)) - Math.abs(mid(b) - mid(n)))[0];
      const target = { ArrowUp: L.cols[ci].nodes[i - 1], ArrowDown: L.cols[ci].nodes[i + 1], ArrowLeft: nearest(L.cols[ci - 1]), ArrowRight: nearest(L.cols[ci + 1]),
        Home: nearest(L.cols[0]), End: nearest(L.cols[L.cols.length - 1]) }[key];
      if (target && target !== n) target.g.focus();
    }

    nodeRecs.forEach((n) => {
      const item = n.item;
      const shownN = n.subs.filter(inSelection).length;
      const base = selecting ? EX.fmt.of(shownN, n.subs.length) : String(n.subs.length);
      const active = isActive(item);
      const label = s('text', { class: 'pm-label', x: n.x, y: n.labelY + (L.dense ? 9 : 10) });
      n.lines.forEach((t, j) => label.append(s('tspan', { x: n.x, dy: j ? n.lineH : 0 }, t)));
      n.count = s('tspan', Object.assign({ class: 'pm-count' }, n.ownLine ? { x: n.x, dy: n.lineH } : { dx: 5 }), base);
      n.base = base;
      label.append(n.count);
      const boxW = Math.max(n.plateW, 40) + 8;
      const cls = 'pm-node' + (active ? ' is-active' : '') + (isCovered(item) ? ' is-in' : '') + (item.always ? ' is-fixed' : '') + (selecting && !shownN ? ' is-empty' : '');
      const g = s('g', Object.assign({
        class: cls, tabindex: n.node.id === roveNode ? 0 : -1, 'data-fk': 'pm-node:' + n.node.id, 'data-tip': tipWords(item, active),
        'aria-label': n.stage.label + ': ' + n.node.label + '. ' + EX.fmt.of(n.subs.length, N) + ' submissions pass this station. ' + item.description + ' ' + actionWords(item, active),
      }, item.always ? { role: 'img' } : { role: 'button', 'aria-pressed': String(active) }),
      s('rect', { class: 'pm-hit', x: n.x - 4, y: n.labelY, width: boxW + 4, height: n.labelH + n.h + 3 }),
      s('rect', { class: 'pm-plate', x: n.x - 2, y: r1(n.labelY - 1), width: r1(n.plateW + 6), height: n.labelH - 2, rx: 2 }),
      s('rect', { class: 'pm-pill', x: n.x, y: r1(n.y), width: PILL, height: r1(n.h), rx: PILL / 2 }),
      label);
      n.g = g;
      wire(g, item);
      g.addEventListener('focus', () => {
        roveNode = n.node.id;
        nodeRecs.forEach((m) => m.g.setAttribute('tabindex', m === n ? '0' : '-1'));
        // The tooltip of a station reached by keyboard. The browser may scroll first, which hides tooltips.
        if (g.matches(':focus-visible')) requestAnimationFrame(() => { if (document.activeElement === g) EX.tip.show(g, g.dataset.tip); });
      });
      g.addEventListener('click', () => toggleItem(item));
      g.addEventListener('keydown', (e) => {
        if (['ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Home', 'End'].includes(e.key)) {
          e.preventDefault();
          e.stopPropagation();
          return moveFocus(n, e.key);
        }
        if (e.key !== 'Enter' && e.key !== ' ') return;
        e.preventDefault();
        toggleItem(item);
      });
      gNodes.append(g);
    });

    const svg = s('svg', {
      class: 'pm-svg' + (L.dense ? ' is-dense' : ''), width: L.width, height: L.height, viewBox: '0 0 ' + L.width + ' ' + L.height, role: 'group',
      'aria-label': 'Process map. ' + L.stages.length + ' stages from ' + L.stages[0].label + ' to ' + L.stages[L.stages.length - 1].label + ', one line per submission, ' + N +
        ' lines. The stations are buttons. Arrow keys move between stations, Enter selects one, and the submissions of a selection are listed under the map.',
    }, gHead, gStrands, gOver, gNodes, gStops);

    function restCaption() {
      const keys = new Map();
      chosen.forEach((sub) => keys.set(pathKey(sub, stageIds), (keys.get(pathKey(sub, stageIds)) || []).concat([sub])));
      const top = [...keys.values()].sort((a, b) => b.length - a.length)[0];
      const single = [...keys.values()].filter((list) => list.length === 1).length;
      const lastCol = L.cols[L.cols.length - 1];
      const ends = lastCol.nodes.map((n) => ({ n: n.subs.filter(inSelection).length, label: n.node.label })).filter((e) => e.n).map((e) => e.n + ' at ' + e.label).join(', ');
      if (!chosen.length) return say(strong('No submission'), ' is in the current selection. Release a filter to see lines again.');
      say(
        selecting ? strong(EX.fmt.of(chosen.length, N) + ' submissions') : strong('All ' + N + ' submissions'),
        selecting ? (chosen.length === 1 ? ' is' : ' are') + ' in the current selection. ' : ' start from the same study materials. ',
        'On the ' + stageIds.length + ' stages shown ' + (chosen.length === 1 ? 'it follows ' : 'they follow ') + plural(keys.size, 'path', 'different paths') +
        (keys.size > 1 ? ', and ' + plural(single, 'path is', 'paths are') + ' taken by one submission only. ' : '. '),
        top.length > 1 && keys.size > 1 ? 'The most travelled path carries ' + top.length + ' submissions: ' + pathWords(top[0], stageIds) + '. ' : '',
        keys.size === 1 ? 'The path: ' + pathWords(top[0], stageIds) + '. ' : '',
        (chosen.length === 1 ? 'It ends' : 'They end') + ' with ' + ends + '.');
    }

    function subCaption(sub, selected) {
      const twins = EX.subs.filter((o) => o !== sub && pathKey(o, stageIds) === pathKey(sub, stageIds)).length;
      const marks = EX.badges(sub).map((b) => b.label);
      return [
        strong(sub.label), selected ? ' (open) ' : ' ', 'runs: ' + pathWords(sub, stageIds) + '. ',
        marks.length ? 'Marks on its path: ' + marks.join(', ') + '. ' : 'Its path carries no mark. ',
        twins ? plural(twins, 'other submission follows', 'other submissions follow') + ' the same path on the stages shown.' : 'No other submission follows the same path on the stages shown.',
      ];
    }

    function drawPath(sub, cls) {
      (linksBySub.get(sub.id) || []).forEach((link) => gOver.append(s('path', { class: 'pm-halo', d: link.d })));
      (linksBySub.get(sub.id) || []).forEach((link) => gOver.append(s('path', { class: cls, d: link.d })));
      nodeRecs.filter((n) => n.subs.includes(sub)).forEach((n) => {
        const y = ((n.left.get(sub.id) || 0) + (n.right.get(sub.id) || 0)) / 2;
        gStops.append(s('circle', { class: 'pm-stop ' + cls + '-stop', cx: n.x + PILL / 2, cy: r1(y), r: 3.4 }));
      });
    }

    function redraw() {
      gOver.replaceChildren();
      gStops.replaceChildren();
      const one = hoverSub || (lit ? null : selSub);
      svg.classList.toggle('has-set', !!lit);
      svg.classList.toggle('has-sub', !!hoverSub);
      L.links.forEach((link) => link.node.classList.toggle('is-lit', !!lit && lit.set.has(link.sub)));
      // With a filter on, the counts of the stations stay those of the filter. Without one they follow the pointer.
      const live = !!lit && !selecting;
      nodeRecs.forEach((n) => {
        const text = live ? EX.fmt.of(n.subs.filter((sub) => lit.set.has(sub)).length, n.subs.length) : n.base;
        if (n.count.textContent !== text) n.count.textContent = text;
        n.count.classList.toggle('is-live', live);
      });
      if (selSub && selSub !== hoverSub) drawPath(selSub, 'pm-sel');
      if (hoverSub) drawPath(hoverSub, 'pm-hover');
      const marksOf = (sub) => (MAP.paths[sub.id] || {}).badges || [];
      badgeButtons.forEach((btn, id) => btn.classList.toggle('is-on', !!one && marksOf(one).includes(id)));
      glanceRows.forEach((row, id) => row.classList.toggle('is-on', !!one && items().get(id).subs.includes(one)));
      if (lit) say(...lit.caption);
      else if (one) say(...subCaption(one, one === selSub && !hoverSub));
      else restCaption();
    }

    /* Marks on a path (badges): a legend with counts. Pointing highlights, selecting filters. */
    const badgeRow = h('div', { class: 'pm-badges', role: 'group', 'aria-label': 'Marks on a path' },
      h('span', { class: 'pm-controls-label', 'data-tip': 'Features of a pipeline that would multiply the paths without adding a station.' }, 'Marks on a path'),
      (MAP.badges || []).map((b) => {
        const it = items().get(b.id);
        const active = isActive(it);
        const shownN = it.subs.filter(inSelection).length;
        const btn = h('button', {
          class: 'pm-badge', type: 'button', 'aria-pressed': String(active), 'data-fk': 'pm-badge:' + b.id, 'data-tip': tipWords(it, active),
          onclick: () => toggleItem(it),
        }, h('span', {}, b.label), h('span', { class: 'legend-n' }, selecting ? EX.fmt.of(shownN, it.subs.length) : String(it.subs.length)));
        wire(btn, it);
        badgeButtons.set(b.id, btn);
        return btn;
      }));
    rove(badgeRow, '.pm-badge', memos.badges);

    /* Legend of the lines. The routes carry their definitions. Any other colour feature gets the legend of the core. */
    // The cards of the feature stand under the bar (EX.legendCards). Pointing at one highlights its lines here.
    EX.legendHover = (subs, e, words) => (subs ? focusSet(subs, [strong(EX.fmt.of(subs.length, N) + ' submissions'), ' run on the line ' + quoted(e.label) + '. ', words || '']) : focusSet(null));
    const legend = colorBy === EX.NO_COLOUR
      ? h('p', { class: 'pm-routes-title' }, 'Choose a feature in the bar to colour the lines by it, for example the route to the prediction.')
      : null;

    /* Key of the two kinds of station, and the submissions of a selection as links (the way to a single line by keyboard). */
    const locals = nodeRecs.filter((n) => n.item.local).map((n) => n.item);
    const keyLine = h('p', { class: 'pm-key' },
      h('span', { class: 'pm-key-item' }, s('svg', { width: 12, height: 18, viewBox: '0 0 12 18', 'aria-hidden': 'true' }, s('rect', { class: 'pm-pill', x: 2, y: 1.5, width: 8, height: 15, rx: 4 })),
        'Station: select it to filter every page.'),
      h('span', { class: 'pm-key-item' }, 'Keyboard: arrow keys move between stations, Enter selects.'));

    const subList = selecting && chosen.length ? h('p', { class: 'pm-sublist' },
      h('span', { class: 'pm-controls-label' }, plural(chosen.length, 'submission', 'submissions') + ' in the selection'),
      h('span', { class: 'pm-sublist-items' }, chosen.map((sub) => EX.subLink(sub, sub.short))),
      h('span', { class: 'pm-local-note' }, EX.teamNote)) : null;

    /* Sideways scrolling on narrow screens: a fading edge on the side that holds more of the map. */
    const scroller = h('div', Object.assign({ class: 'pm-scroll' + (L.scrolls ? ' is-scrolling' : '') },
      L.scrolls ? { tabindex: 0, role: 'group', 'aria-label': 'Process map, scrolls sideways' } : {}), svg);
    const frame = h('div', { class: 'pm-frame' }, scroller, L.scrolls ? h('span', { class: 'pm-edge pm-edge-r', 'aria-hidden': 'true' }, '›') : null,
      L.scrolls ? h('span', { class: 'pm-edge pm-edge-l', 'aria-hidden': 'true' }, '‹') : null);
    const edges = () => {
      frame.classList.toggle('at-start', scroller.scrollLeft < 4);
      frame.classList.toggle('at-end', scroller.scrollLeft + scroller.clientWidth > scroller.scrollWidth - 4);
    };
    if (L.scrolls) {
      scroller.addEventListener('scroll', edges, { passive: true });
      frame.classList.add('at-start');
    }

    /* Design choices at a glance: every stage with its question and its stations as bars. A row acts like its station. */
    const glance = buildGlance();

    function buildGlance() {
      const card = (stage, i) => {
        const shown = stageIds.includes(stage.id);
        const sum = stage.nodes.reduce((t, node) => t + items().get(node.id).subs.length, 0);
        const rows = stage.nodes.map((node) => {
          const it = items().get(node.id);
          const active = isActive(it);
          const inside = it.subs.filter(inSelection).length;
          const row = h(it.always ? 'div' : 'button', Object.assign({
            class: 'pg-row' + (isCovered(it) ? ' is-in' : '') + (it.always ? ' is-fixed' : '') + (selecting && !inside ? ' is-empty' : ''),
            'data-tip': [ruleWords(it), extraWords(it), actionWords(it, active)].filter(Boolean).join(' '),
          }, it.always ? {} : { type: 'button', 'aria-pressed': String(active), 'data-fk': 'pg:' + it.id, onclick: () => toggleItem(it) }),
          h('span', { class: 'pg-line' },
            h('span', { class: 'pg-name' }, it.label),
            h('span', { class: 'pg-n' }, selecting ? EX.fmt.of(inside, it.subs.length) : String(it.subs.length))),
          h('span', { class: 'pg-bar', 'aria-hidden': 'true' },
            h('span', { class: 'pg-bar-all', style: { width: (100 * it.subs.length) / N + '%' } }),
            h('span', { class: 'pg-bar-in', style: { width: (100 * (selecting ? inside : it.subs.length)) / N + '%' } })),
          h('span', { class: 'pg-words' }, it.description));
          wire(row, it);
          glanceRows.set(it.id, row);
          return row;
        });
        return h('section', { class: 'pg-stage' },
          h('h3', { class: 'pg-head' }, h('span', { class: 'pg-no' }, String(i + 1)), stage.label),
          h('p', { class: 'pg-question' }, stage.question,
            sum > N ? ' A submission can take several options here, so the counts add up to ' + sum + '.' : ''),
          stageFeatures(stage).length ? h('p', { class: 'pg-question' }, 'Coded ' + (stageFeatures(stage).length === 1 ? 'feature' : 'features') + ' behind this stage: ' + stageFeatures(stage).join(', ') + '.') : null,
          rows,
          shown ? null : h('button', { class: 'pg-show', type: 'button', 'data-fk': 'pg-show:' + stage.id,
            onclick: () => EX.setState({ stages: stagesValue(stageIds.concat([stage.id])) }) }, 'Show this stage on the map'));
      };
      const pick = memos.optStage || '';
      const grid = h('div', { class: 'pg-grid' + (pick && pick !== 'all' ? ' is-one' : '') }, MAP.stages.map((stage, i) => (pick === 'all' || pick === stage.id ? card(stage, i) : null)));
      rove(grid, 'button.pg-row', memos.glance);
      return keepPlace(h('div', { class: 'pg ex-hoverable' }, grid));
    }

    // The key of the stations and the marks on a path are folded away. The fold stays open across a redraw.
    const readFold = h('details', { class: 'more pm-read', open: memos.readOpen ? '' : null },
      h('summary', { 'data-fk': 'pm-read' }, 'How to read the map, and marks on a path'), keyLine, badgeRow);
    readFold.addEventListener('toggle', () => { memos.readOpen = readFold.open; });
    const root = keepPlace(h('div', { class: 'pm ex-hoverable' },
      legend,
      h('div', { class: 'pm-top' }, stageControls(stageIds)),
      memos.optStage ? glance : null,
      L.scrolls ? h('p', { class: 'pm-hint' }, h('span', { class: 'pm-hint-arrow', 'aria-hidden': 'true' }, '↔ '), 'The map is wider than the screen. Swipe it sideways to follow the lines. ',
        h('button', { class: 'pm-hint-link', type: 'button', onclick: () => { memos.optStage = 'all'; EX.refresh(); } }, 'The same stages as a list')) : null,
      frame, selectionRow(), caption, subList, readFold));
    root.exHover = (id) => { hoverSub = (id && EX.byId.get(id)) || null; redraw(); };
    root.exSelect = (id) => { selSub = (id && EX.byId.get(id)) || null; redraw(); };
    redraw();

    /* The caption follows the submission under the pointer, also when the pointer is on a plot further down.
     * Its height is held at the tallest caption of a submission, so the page below it does not move. */
    let reservedAt = 0;
    const reserve = () => {
      const width = caption.offsetWidth;
      if (!width || width === reservedAt || !caption.parentNode) return;
      reservedAt = width;
      const probe = caption.cloneNode(false);
      probe.style.cssText = 'position:absolute;visibility:hidden;min-height:0;width:' + width + 'px';
      caption.parentNode.append(probe);
      caption.style.minHeight = '';
      let tallest = caption.offsetHeight; // the caption shown now, which can be the tallest (no submission under the pointer)
      EX.subs.forEach((sub) => [false, true].forEach((kept) => {
        probe.replaceChildren(...subCaption(sub, kept).filter(Boolean));
        tallest = Math.max(tallest, probe.offsetHeight);
      }));
      probe.remove();
      caption.style.minHeight = tallest + 'px';
    };
    if (window.ResizeObserver) new ResizeObserver(reserve).observe(caption);
    if (L.scrolls) requestAnimationFrame(edges);
    return root;
  };

  /* ---------------------------------------------------------------- Mini */

  /**
   * One submission's path as a small glyph: a column per stage, a faint dot per station, the stations
   * of the submission joined by a line in the colour of its route.
   * opts: {stages: 'main' (default) | 'all' | [stage ids], width, height, colorBy}. Returns an svg, or null without the map.
   */
  EX.processMapMini = function (sub, opts = {}) {
    if (!MAP || !sub || !MAP.paths[sub.id]) return null;
    const ids = Array.isArray(opts.stages) ? MAP.stages.map((st) => st.id).filter((id) => opts.stages.includes(id))
      : EX.mapStageIds({ stages: opts.stages === 'all' ? 'all' : '' });
    const width = opts.width || 150;
    const height = opts.height || 34;
    const order = nodeOrder(MAP.stages.map((st) => st.id)); // one order for every glyph, so glyphs compare
    const color = EX.entry(sub, opts.colorBy || 'route').color;
    const pad = 4;
    const x = (i) => pad + (ids.length < 2 ? 0 : (i * (width - 2 * pad)) / (ids.length - 1));
    const y = (stage, idx) => (stage.nodes.length < 2 ? height / 2 : pad + (order.get(stage.id)[idx] * (height - 2 * pad)) / (stage.nodes.length - 1));
    const ghosts = s('g', { class: 'pm-mini-ghosts' });
    const lines = s('g', { class: 'pm-mini-lines', stroke: color });
    const stops = s('g', { class: 'pm-mini-stops', fill: color });
    let prev = [];
    ids.forEach((id, i) => {
      const stage = stageById.get(id);
      const mine = [];
      stage.nodes.forEach((node, idx) => {
        const on = nodesOf(sub.id, id).includes(node.id);
        if (!on) return ghosts.append(s('circle', { cx: r1(x(i)), cy: r1(y(stage, idx)), r: 1.2 }));
        mine.push({ x: r1(x(i)), y: r1(y(stage, idx)) });
        stops.append(s('circle', { cx: r1(x(i)), cy: r1(y(stage, idx)), r: 2.6, 'data-tip': stage.label + ': ' + node.label }));
      });
      prev.forEach((a) => mine.forEach((b) => lines.append(s('line', { x1: a.x, y1: a.y, x2: b.x, y2: b.y }))));
      prev = mine;
    });
    return s('svg', { class: 'pm-mini', width, height, viewBox: '0 0 ' + width + ' ' + height, role: 'img', 'aria-label': 'Path of ' + sub.label + ': ' + pathWords(sub, ids) + '.' }, ghosts, lines, stops);
  };
})();
