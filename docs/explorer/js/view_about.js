/* Methods (view id `about`): tiers and labels, what the measures mean, where the coding comes from. */
(function () {
  'use strict';
  const EX = window.EX;
  const { h } = EX;
  const D = EX.data;

  const TARGETS = { full: 'the full human sample', split: 'one half of the human sample, as preregistered' };

  function para(...kids) {
    return h('p', {}, kids);
  }

  function measures() {
    return h('dl', { class: 'deflist' }, EX.metrics.map((m) => {
      const c = EX.ceiling(m.id);
      return h('div', {}, h('dt', {}, m.label, m.supplementary ? h('span', { class: 'quiet' }, 'supplementary measure') : null),
        h('dd', {}, m.explain, c ? ' Ceiling: ' + EX.fmt.metric(m.id, c.v) + ' (95% interval ' + EX.fmt.interval(m.id, c.lo, c.hi) + ').' : ''));
    }));
  }

  function references() {
    const seen = new Map();
    EX.metrics.forEach((m) => EX.refs(m.id).forEach((r) => seen.set(r.id, r)));
    return h('dl', { class: 'deflist' },
      [...seen.values()].map((r) => h('div', {}, h('dt', {}, r.label), h('dd', {}, r.explain + ' It is a reference prediction and no part of the ' + EX.subs.length + ' submissions.'))));
  }

  function ceilings() {
    const zero = (list) => list.filter((o) => !(o.ceiling > 0));
    const zOut = zero(D.outcomes);
    const zInt = zero(D.interventions);
    const names = (list) => list.map((o) => o.label).join(', ');
    const all = EX.ceiling('pearson_r');
    return [
      para(EX.ceilingNote + ' The human effects are estimates from a sample and carry sampling noise. The ceiling is an expectation that a single score can exceed by chance.'),
      para('For the correlation across all ' + EX.nEffects + ' effects the ceiling is ' + EX.fmt.metric('pearson_r', all.v) + ' (95% interval ' + EX.fmt.interval('pearson_r', all.lo, all.hi) + '). It is drawn as a line with a grey band for its interval. It is the one reference on the score axes for what can be reached.'),
      para('Each outcome and each intervention has a ceiling of its own. ' + EX.ceilingRowNote),
      para('The ceiling is zero for ' + EX.fmt.of(zOut.length, D.outcomes.length) + ' outcomes' + (zOut.length ? ' (' + names(zOut) + ')' : '') + ' and for ' +
        EX.fmt.of(zInt.length, D.interventions.length) + ' interventions' + (zInt.length ? ' (' + names(zInt) + ')' : '') + '. These outcomes and interventions are marked "ceiling of zero".'),
    ];
  }

  function humanReplication() {
    const r = EX.refs('pearson_r', { human: true }).find((x) => x.id === 'human');
    if (!r) return null;
    return para('The stored results also hold a comparison of two halves of the human sample: ' + r.explain.charAt(0).toLowerCase() + r.explain.slice(1) +
      ' Its correlation across all effects is ' + EX.fmt.metric('pearson_r', r.v) + '. The score axes on this page leave it out.');
  }

  function sortNote() {
    const starts = { higher: 'the highest value', lower: 'the lowest value', one: 'the value closest to 1', zero: 'the value closest to 0' };
    const names = (b) => EX.metrics.filter((m) => m.better === b && m.picker).map((m) => m.label.toLowerCase()).join(', ');
    return para('A list sorted by score starts with ' + Object.keys(starts).filter(names).map((b) => starts[b] + ' for ' + names(b)).join('. It starts with ') + '.');
  }

  function marks() {
    const row = (basis, title, text) => h('div', {}, h('dt', { class: 'stm basis-' + (basis === 'not_public' ? 'hidden' : basis) }, h('span', { class: 'stm-mark', 'aria-hidden': 'true' }), title), h('dd', {}, text));
    const steps = Object.values(window.STEPS || {});
    const all = steps.flatMap((e) => (e.steps || []).flatMap((st) => st.statements || []));
    const count = (basis) => all.filter((x) => x.basis === basis).length;
    if (!steps.length) return para('The step diagrams are not built yet.');
    const silent = all.filter((x) => x.basis === 'not_public' && EX.basisKey('not_public', x.text, x.sources) === 'not_reported').length;
    return [
      para('The diagram of a pipeline is made of statements. Every statement carries one of three marks, and a click on it shows its sources.'),
      h('dl', { class: 'deflist' },
        row('code', 'From the coding table', 'A solid bar. The statement says what the coding table says and nothing more. Its sources are coded features (' + count('code') + ' statements).'),
        row('form', 'Read from the registration form', 'A dashed bar. The statement was read from the registration form of the submission, and a verbatim quote is stored with its place in the form (' + count('form') + ' statements).'),
        row('not_public', 'Not public or not reported', 'A hollow bar and grey text. The statement says that something cannot be read in the public materials, or that the form does not report it. The tag on the statement says which (' + (count('not_public') - silent) + ' statements not public, ' + silent + ' not reported).')),
      para(EX.isPublic ? 'This is the public version. It names the place of each source, for example the item of the registration form. ' + EX.publicQuoteNote
        : EX.mode === 'teams' ? 'This version shows verbatim quotes. ' + EX.bracketNote
        : 'This is the internal version. It shows verbatim quotes and the notes of the coders. ' + EX.bracketNote + ' The version for the teams leaves out the notes of the coders.'),
    ];
  }

  function tiers() {
    const sc = EX.scale('tier');
    return h('ul', {}, sc.present.map((e) => h('li', {}, e.label + ' (n = ' + e.n + '). ' + e.explain)));
  }

  EX.registerView({
    id: 'about',
    title: 'Methods',
    order: 6,
    render(root) {
      root.append(h('article', { class: 'prose' },
        h('h1', {}, 'Methods and definitions'),

        h('h2', { id: 'sec-benchmark' }, 'Submissions, tiers and labels'),
        para('Predictions were deposited with a time stamp before the results were presented in public, except the ' + EX.subs.filter((s) => s.late).length + ' submissions marked late. Late means: ' + EX.lateNote.charAt(0).toLowerCase() + EX.lateNote.slice(1)),
        para('A submission arrives in one of ' + EX.scale('tier').present.length + ' tiers. The tier says what the submitted file holds, and with it which measures can be computed.'),
        tiers(),
        para('Submissions appear under neutral labels. ' + EX.teamNote + ' A letter marks the entries of a team with several entries.'),

        h('h2', { id: 'sec-measures' }, 'The measures'),
        measures(),
        para(EX.intervalNote + ' The table of all scores in the Supplement of ', h('a', { href: '../paper.html' }, 'the paper'), ' gives the preregistered intervals for slope and intercept, which differ from the ones shown here.'),
        para('Scores are computed against ' + (TARGETS[D.results_target] || D.results_target) + (D.results_target === 'full' ? ', a deviation from the preregistered half that the paper reports' : '') + '. Direction correct, rank correlation and the intercept are supplementary measures in ', h('a', { href: '../paper.html' }, 'the paper'), '.'),
        sortNote(),

        h('h2', { id: 'sec-ceiling' }, 'The ceiling'),
        ceilings(),

        h('h2', { id: 'sec-references' }, 'Reference predictions'),
        references(),
        humanReplication(),

        h('h2', { id: 'sec-coding' }, 'Where the coding comes from'),
        para('The description of each pipeline rests on a coding table with one row per submission and ' + D.codebook.length + ' features. The sources are the registration form and the public deposit of each submission. Three independent coders reviewed the approaches with AI assistance, then merged and cross-verified their results.'),
        para('Select any feature of a submission to read the question, the code and ' + (EX.isPublic ? 'the place of its source' : 'the quote with its place') + '.'),
        para('Submissions appear under neutral labels, and the page names no team. The deposit of every submission is public on Zenodo and is linked from its page and from the quotes. A deposit holds the registration form and the predictions in the version that was scored, and it names its authors. For ' + EX.subs.filter((s) => s.deposit && s.deposit.class !== 'A').length + ' submissions part of the materials is sealed in escrow or withheld, and those parts are not public.'),
        para('No part of the coding was blind to the results. The coders knew the scores, and the scheme for effect information was written with knowledge of the results.'),
        para('The ' + EX.effectInfo.length + ' elements of effect information record what a pipeline was told about the effects to expect. The ' + EX.baselineInfo.length + ' elements of baseline information record what it was told about the level and distribution of the answers.'),

        h('h2', { id: 'sec-marks' }, 'The three marks in a pipeline diagram'),
        marks(),

        h('h2', { id: 'sec-associations' }, 'How to read associations'),
        para('These are associations among ' + EX.subs.length + ' self-selected submissions. Features come in bundles. A group of submissions that shares one feature usually shares others as well, so a difference in scores between groups cannot be assigned to one feature.'),
        para('Every group is shown with its number of submissions. Groups of fewer than 5 submissions are drawn with hollow marks and get no mean.'),

        h('h2', { id: 'sec-page' }, 'This page'),
        para('Data built on ' + D.built + '. ' + 'The teams were asked to check the descriptions of their own submissions.' + ' Every number on the page is computed from the stored results when the page loads.'),
        para('Every view is fully described by its address, so a view can be shared with the button "Copy link" in the bar.')));
    },
  });
})();
