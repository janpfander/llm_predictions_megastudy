/* All submissions: one row per submission with kind, route, tier, main model and score.
 * Sort by label, score, model capability or reported cost. Group by team, route, kind or tier.
 * A row opens the submission in the side panel. The top bar links here ("All submissions"). */
(function () {
  'use strict';
  const EX = window.EX;
  const { h } = EX;

  const sorts = () => [
    ['label', 'Label'],
    ['score', 'Score, ' + EX.sortPhrase()],
    ['capability', 'Model capability, highest first'],
    ['cost', 'Reported cost, lowest first'],
  ];
  const GROUPS = [['', 'No grouping'], ['team', 'Team'], ['route', 'Route'], ['pipeline_kind', 'Kind of pipeline'], ['tier', 'Tier']];

  function row(sub) {
    const metric = EX.state.metric;
    const sc = EX.score(sub, metric);
    const kind = EX.entry(sub, 'pipeline_kind');
    const route = EX.entry(sub, 'route');
    const m = EX.models(sub);
    return h('div', { class: 'sl-row', 'data-sub': sub.id, role: 'button', tabindex: 0 },
      h('span', { class: 'sl-label' }, EX.swatch(kind), sub.label, sub.late ? h('span', { class: 'flag', 'data-tip': EX.lateNote }, 'Late') : null),
      h('span', { class: 'sl-kind' }, kind.label, h('span', { class: 'quiet' }, ' · ' + route.label)),
      h('span', { class: 'sl-tier' }, 'Tier ' + sub.tier),
      h('span', { class: 'sl-model' }, m.first ? m.text : 'Model not listed'),
      h('span', { class: 'sl-score' }, EX.miniScore(sub)),
      h('span', { class: 'sl-value quiet' }, sc.v == null ? 'no value' : sc.lo != null ? EX.fmt.interval(metric, sc.lo, sc.hi) : 'no interval'));
  }

  function head() {
    const m = EX.metric(EX.state.metric);
    return h('div', { class: 'sl-row sl-head', 'aria-hidden': 'true' },
      h('span', {}, 'Submission'), h('span', {}, 'Kind and route'), h('span', {}, 'Tier'), h('span', {}, 'Main model'),
      h('span', {}, m.label), h('span', {}, '95% interval'));
  }

  function table(subs) {
    return h('div', { class: 'sl-table' }, head(), subs.map(row));
  }

  // Groups in the order of the sorted list. A team is named by the number its labels carry.
  function grouped(group, subs) {
    const key = (sub) => (group === 'team' ? sub.team_no : EX.codeOf(sub, group));
    const name = (sub) => (group === 'team' ? 'Team ' + sub.team_no : EX.scale(group).label + ': ' + EX.entry(sub, group).label);
    const keys = [...new Set(subs.map(key))];
    if (group === 'team') keys.sort((a, b) => a - b);
    return keys.map((k) => {
      const members = subs.filter((sub) => key(sub) === k);
      return h('section', { class: 'sl-group' },
        h('h2', {}, name(members[0]), h('span', { class: 'group-n' }, members.length === 1 ? '1 entry' : members.length + ' entries')),
        table(members));
    });
  }

  let shownIds = [];

  EX.registerView({
    id: 'list',
    title: 'All submissions',
    tab: false,
    order: 8,
    rowOrder: () => shownIds,
    render(root, state) {
      const sort = sorts().some(([v]) => v === state.sort) ? state.sort : 'label';
      const group = GROUPS.some(([v]) => v === state.group) ? state.group : '';
      const select = (key, options, value, label) => {
        const sel = h('select', { 'data-fk': 'list-' + key, 'aria-label': label, onchange: (e) => EX.setState({ [key]: e.target.value }) },
          options.map(([v, t]) => h('option', { value: v }, t)));
        sel.value = value;
        return h('label', { class: 'picker' }, h('span', { class: 'picker-label' }, label), sel);
      };
      const all = EX.sorted(EX.subs, sort);
      const inside = all.filter(EX.passes);
      const outside = all.filter((sub) => !EX.passes(sub));
      const draw = (subs) => (group ? grouped(group, subs) : [table(subs)]);
      shownIds = inside.map((sub) => sub.id);
      root.append(...[
        h('div', { class: 'view-head' },
          h('h1', {}, EX.hasFilters() ? EX.fmt.of(inside.length, EX.subs.length) + ' submissions' : 'All ' + EX.subs.length + ' submissions'),
          h('div', { class: 'view-controls' }, select('sort', sorts(), sort, 'Sort by'), select('group', GROUPS, group, 'Group by'))),
        h('p', { class: 'note' }, EX.teamNote + ' Select a row to open the submission.' +
          (sort === 'cost' ? ' Sorted by the amount in the coding table, in the currency the team gave. Entries without a reported amount come last.' : '')),
        EX.hasFilters() && !inside.length ? h('div', { class: 'empty-state', role: 'status' },
          h('p', {}, h('b', {}, 'No submission matches the current filters. ')),
          h('button', { class: 'btn', type: 'button', 'data-fk': 'list-reset', onclick: EX.clearFilters }, 'Show all again')) : null,
        ...draw(inside),
        outside.length ? h('details', { class: 'not-matching' }, h('summary', {}, outside.length + ' outside the filter'), ...draw(outside)) : null,
      ].filter(Boolean));
    },
  });
})();
