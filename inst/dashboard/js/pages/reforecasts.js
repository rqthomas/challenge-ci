// Reforecasts: forecasts made now for past dates, with only the data and weather forecasts that
// existed on each date. A test bed before real time. Per set: its files, the leaderboard (each
// model's latest forecast of each cell), the forecasts of one reference date, events, and the check against real time (a model
// whose real-time skill falls below its reforecast skill is flagged).

import { h, mount, safeUrl } from '../dom.js';
import * as data from '../data.js';
import { boot, chips, empty, typePill, positionSelect } from '../common.js';
import { readState, writeState, remembered } from '../state.js';
import { sparkline, forecastChart, SERIES_COLORS } from '../chart.js';
import { skill, num, integer, dayYear, MS_DAY } from '../fmt.js';

const pct = (x) => (x === null || x === undefined ? '–' : `${Math.round(x * 100)}%`);
const interval = (pair, f) => (pair && pair.length === 2 && pair[0] !== null ? `${f(pair[0])} to ${f(pair[1])}` : '');

function realtimeCell(m) {
  const r = m.realtime;
  if (!r) return h('span', { class: 'muted' }, 'not forecasting in real time');
  const text = `${skill(r.skill)} real time (${integer(r.dates)} dates)`;
  const basis = r.basis === 'first_submission'
    ? ' Compared with its first reforecast of each date (it was forecasting in real time before the set was published).'
    : '';
  if (r.flag === true) {
    return h('span', { class: 'pill pill-warn', title: `Below its reforecast skill (${interval(r.reforecast_interval, skill)}).${basis}` }, `Flag: ${text}`);
  }
  if (r.flag === false) return h('span', { class: 'pill pill-ok', title: `Within or above its reforecast skill (${interval(r.reforecast_interval, skill)}).${basis}` }, text);
  if (r.status === 'reforecast_after_live') {
    return h('span', { class: 'muted', title: 'Only reforecasts submitted before a model’s first real-time forecast are compared with it, so that they describe the model that then ran live.' },
      `${text}; its reforecasts were made after it went live, so not compared`);
  }
  return h('span', { class: 'muted' }, `${text}; too few dates to compare`);
}

function table(headers, rows) {
  return h('div', { class: 'table-wrap' }, h('table', { class: 'hub-table' },
    h('thead', null, h('tr', null, headers.map((x) => h('th', null, x)))),
    h('tbody', null, rows)));
}

// "1 day ahead", "7 days ahead", as on the real-time leaderboard.
const horizonLabel = (d) => `${d} day${d === 1 ? '' : 's'} ahead`;

// The leaderboard shown: one variable's (its completeness and scores are measured against that variable's
// cells only, so a model of one variable ranks fully on it) or all of the set's variables together,
// over all reference dates or one block of the year (`periods`).
// A variable with more than one position (depth, grid cell) also has a leaderboard per position
// (`positions`, each with its own periods); `position` is one's key, or null for all of them.
function view(board, variable, period, position = null) {
  if (!board) return {};
  let shown = variable === 'all' ? board : (board.variables || []).find((v) => v.variable === variable) || {};
  if (position !== null) shown = (shown.positions || []).find((p) => p.key === position) || shown;
  if (period === 'all') return shown;
  const part = (shown.periods || []).find((p) => p.period === period);
  return part ? { ...part, events: [], whole: shown } : shown;
}

// The rows of the table, ranked as the real-time leaderboard ranks: by skill against the reference on
// the cells both scored (by mean CRPS when there is none), once a model has `minDates` reference dates
// (the real-time page's minimum forecast days); the others are listed below, not ranked. Completeness (`coverage` in the data) is
// shown, not ranked on: a model of some depths or sites only ranks on those. With a horizon, the
// scores at that lead time.
function rankRows(models, { horizon, exclude, minDates }) {
  const rows = models.filter((m) => !exclude(m)).map((m) => {
    if (horizon === null) return { m, skill: m.skill ?? null, crps: m.crps ?? null };
    const i = (m.h?.h || []).indexOf(horizon);
    return i < 0 ? null : { m, skill: m.h.skill[i] ?? null, crps: m.h.crps[i] ?? null };
  }).filter(Boolean);
  const bySkill = rows.some((r) => r.skill !== null);
  const value = (r) => (bySkill ? r.skill : r.crps === null ? null : -r.crps);
  const enough = (r) => (r.m.n_reference_dates ?? 0) >= minDates;
  const ranked = rows.filter((r) => enough(r) && value(r) !== null).sort((a, b) => value(b) - value(a));
  const rest = rows.filter((r) => !ranked.includes(r)).sort((a, b) => (b.m.n_reference_dates ?? 0) - (a.m.n_reference_dates ?? 0));
  ranked.forEach((r, i) => { r.rank = i + 1; });
  rest.forEach((r) => { r.rank = null; });
  return { rows: [...ranked, ...rest], bySkill };
}

function leaderboardTable(shown, realtimeOf, ctx, state, reference) {
  const { info } = ctx;
  const isBaseline = (m) => Boolean(m.reference || info.get(m.model_id)?.baseline);
  const exclude = (m) => (state.show === 'participants' && isBaseline(m)) || (state.show === 'baselines' && !isBaseline(m));
  const minDates = ctx.minForecasts;
  const { rows, bySkill } = rankRows(shown.models || [], { horizon: state.horizon, exclude, minDates });
  if (rows.length === 0) {
    return empty(state.horizon === null ? 'No models match this filter.'
      : `No reforecasts were scored ${horizonLabel(state.horizon)} for this choice.`);
  }
  const best = Math.max(0.0001, ...rows.map((r) => (bySkill ? r.skill ?? 0 : 0)));
  const worstCrps = Math.max(0.0001, ...rows.map((r) => r.crps ?? 0));
  const mine = state.mine.trim();
  const body = rows.map((r) => {
    const m = r.m;
    const about = info.get(m.model_id) || {};
    const width = bySkill ? Math.max(0, (r.skill ?? 0) / best) : 1 - (r.crps ?? worstCrps) / worstCrps + 0.05;
    const whole = state.horizon === null;
    return h('tr', { class: mine && m.model_id === mine ? 'is-mine' : null },
      h('td', { class: 'num muted' }, r.rank ?? '–'),
      h('td', null,
        h('a', { href: `model.html#model=${encodeURIComponent(m.model_id)}` }, m.model_id),
        mine && m.model_id === mine ? h('span', { class: 'pill', style: 'margin-left:8px' }, 'you') : null,
        m.reference ? h('span', { class: 'muted small' }, ' reference') : null,
        about.long_name && about.long_name !== m.model_id ? h('div', { class: 'small muted' }, about.long_name) : null),
      h('td', null, typePill(about.model_type, isBaseline(m))),
      h('td', { style: 'min-width:200px' },
        h('div', { style: 'display:flex;align-items:center;gap:10px' },
          h('span', { class: 'bar', style: 'flex:1 1 auto' }, h('span', { style: `width:${Math.round(Math.min(1, width) * 100)}%` })),
          h('strong', { class: 'num', style: 'width:52px;text-align:right' }, bySkill ? skill(r.skill) : num(r.crps, 3))),
        whole && bySkill ? h('div', { class: 'small muted' }, interval(m.skill_interval, skill)) : null),
      h('td', { class: 'num', title: whole ? interval(m.crps_interval, (x) => num(x, 3)) : '' }, num(r.crps, 3)),
      h('td', { class: 'num', title: 'Share of the forecasts the reference model was scored on (each reference date, site, depth and day) that this model was scored on too' }, pct(m.coverage)),
      h('td', { class: 'num muted' }, r.rank === null ? `${integer(m.n_reference_dates)} (not ranked)` : integer(m.n_reference_dates)),
      h('td', { class: 'num' }, (m.h?.skill || []).length > 1
        ? sparkline(bySkill ? m.h.skill : m.h.crps, { label: `${bySkill ? 'Skill' : 'CRPS'} by horizon, 1 to ${m.h.h[m.h.h.length - 1]} days ahead` })
        : h('span', { class: 'muted' }, '–')),
      h('td', null, m.reference ? '' : realtimeCell({ realtime: realtimeOf(m.model_id) })),
      h('td', { class: 'small' }, (m.last_submitted || '').slice(0, 10)));
  });
  const ranked = rows.filter((r) => r.rank !== null).length;
  return h('div', { class: 'table-wrap' },
    h('table', { class: 'hub-table' },
      h('thead', null, h('tr', null,
        h('th', { class: 'num' }, '#'), h('th', null, 'Model'), h('th', null, 'Type'),
        h('th', null, bySkill ? `Skill vs ${reference}` : 'Mean CRPS'),
        h('th', { class: 'num' }, 'CRPS'), h('th', { class: 'num' }, 'Completeness'),
        h('th', { class: 'num' }, 'Reference dates'), h('th', { class: 'num' }, 'By horizon'),
        h('th', null, 'Real time'), h('th', null, 'Last submitted'))),
      h('tbody', null, body)),
    h('div', { class: 'table-foot' },
      h('span', null, `${ranked} ranked, ${rows.length - ranked} not yet ranked (fewer than ${minDates} reference dates)`)));
}

// The files of one reference date, chosen from the set's: links to the files themselves (a folder
// address is not an object in the store, so a browser gets an error page for it).
function fileUrl(kind, folder, date) {
  return kind === 'manifest' ? `${folder}reference_date=${date}.json`
    : `${folder}reference_date=${date}/part-0.parquet`;
}

function packageFiles(set, files, first) {
  const links = h('span');
  const show = (date) => {
    links.replaceChildren(...files.map(([kind, folder], i) =>
      [i ? ', ' : '', h('a', { href: safeUrl(fileUrl(kind, folder, date)) }, kind)]).flat());
  };
  const menu = h('select', { class: 'select', 'aria-label': 'Reference date',
    style: 'width:auto;display:inline-block;margin:0 6px', onChange: (e) => show(e.target.value) },
  set.reference_dates.map((d) => h('option', { value: d }, d)));
  show(first);
  return h('p', { class: 'small', style: 'margin:0 0 6px' }, 'Data for one reference date: ',
    h('code', null, `challenge reforecast get ${set.id} --reference-date ${first}`), ', or download', menu, links, '.');
}

// The positions of a variable: buttons when there are a few, else a menu (a reservoir's profile
// has a dozen depths). null is all of them.
function positionChoice(positions, selected, onChange) {
  const options = [{ value: null, label: 'All positions' }, ...positions.map((p) => ({ value: p.key, label: p.label }))];
  if (positions.length <= 6) return chips(options, selected, onChange);
  return h('select', { class: 'select', 'aria-label': 'Position', style: 'width:auto',
    onChange: (e) => onChange(e.target.value === '' ? null : e.target.value) },
  options.map((o) => {
    const opt = h('option', { value: o.value ?? '' }, o.label);
    if (o.value === selected) opt.selected = true;
    return opt;
  }));
}

// The forecasts of one reference date, as on the forecast explorer: each model's median and 95%
// interval, with what was observed. Follows the leaderboard's variable and position; its own site,
// reference date and models. Its data are one file per variable, site and reference date
// (`explorer` in the set's file lists what there is).
function explorerCard(set, board, state, ctx) {
  const card = h('div', { class: 'card' });
  const index = (board && board.explorer) || [];
  if (!index.length) return null;
  const entry = index.find((e) => e.variable === state.variable) || index[0];
  const sites = Object.keys(entry.sites || {});
  const ex = state.explorer;
  // A position chosen on the leaderboard is at some sites only: show one of them.
  const chosen = (view(board, entry.variable, 'all').positions || []).find((p) => p.key === state.position);
  if (chosen && state.position !== ex.followed && !(chosen.sites || []).includes(ex.site)) ex.site = (chosen.sites || [])[0];
  if (!sites.includes(ex.site)) ex.site = sites[0];
  const dates = entry.sites[ex.site] || [];
  if (!dates.includes(ex.date)) ex.date = dates[0];

  // The default models: the leaderboard's top two and the reference model.
  const ranked = (view(board, entry.variable, 'all').models || []).filter((m) => !m.reference)
    .sort((a, b) => (b.skill ?? -1e9) - (a.skill ?? -1e9)).map((m) => m.model_id);
  const reference = (board && board.reference) || set.references[0];

  async function draw() {
    const whole = await data.reforecastForecast(set.id, entry.variable, ex.site, ex.date);
    const positions = whole?.positions || [];
    // A position chosen on the leaderboard is followed (until one is chosen here); else the one
    // chosen here, else the first.
    if (state.position && state.position !== ex.followed) { ex.position = state.position; ex.followed = state.position; }
    const file = positions.length ? (positions.find((p) => p.key === ex.position) || positions[0]) : whole;
    if (positions.length) ex.position = file.key;
    const models = Object.keys(file?.models || {}).sort();
    if (!ex.selected || !ex.selected.some((m) => models.includes(m))) {
      ex.selected = [...ranked.filter((m) => models.includes(m)).slice(0, 2), ...(models.includes(reference) ? [reference] : [])];
    }
    ex.selected = ex.selected.filter((m) => models.includes(m)).slice(0, SERIES_COLORS.length);
    const referenceTime = Date.parse(`${ex.date}T00:00:00Z`);
    const series = ex.selected.map((id, i) => {
      const m = file.models[id];
      return { id, color: SERIES_COLORS[i], points: m.d.map((x, k) => ({ x, m: m.m[k], l: m.l[k], u: m.u[k] })) };
    });
    const maxDay = Math.max(1, ...series.flatMap((s) => s.points.map((p) => p.x)));
    const obs = (file?.obs?.t || []).map((t, i) => ({ x: (Date.parse(t) - referenceTime) / MS_DAY, y: file.obs.v[i] }))
      .filter((o) => o.x >= -30 && o.x <= maxDay && Number.isFinite(o.y));
    const toggle = (m) => {
      const on = ex.selected.includes(m);
      if (on) ex.selected = ex.selected.filter((x) => x !== m);
      else if (ex.selected.length < SERIES_COLORS.length) ex.selected = [...ex.selected, m];
      draw();
    };
    const field = (label, control) => h('div', null, h('span', { class: 'field-label' }, label), control);
    mount(card,
      h('div', { class: 'card-head', style: 'padding:0 0 8px' },
        h('h3', { style: 'margin:0' }, 'Reforecasts of one reference date'),
        h('span', { class: 'small muted' }, `${ctx.label(entry.variable)} at ${ex.site}${file?.label ? `, ${file.label}` : ''} · median with 95% interval`)),
      h('section', { class: 'filters', 'aria-label': 'Reforecast plot' },
        sites.length > 1 ? field('Site', chips(sites.map((x) => ({ value: x, label: x })), ex.site, (x) => { ex.site = x; ctx.redraw(); })) : null,
        field('Reference date', h('select', { class: 'select', 'aria-label': 'Reference date', style: 'width:auto',
          onChange: (e) => { ex.date = e.target.value; draw(); } },
        dates.map((d) => { const o = h('option', { value: d }, d); if (d === ex.date) o.selected = true; return o; }))),
        positions.length > 1 ? positionSelect(positions, file.key, (k) => { ex.position = k; draw(); }, { id: 'reforecast-position' }) : null),
      !file ? empty('No reforecasts for this reference date.')
        : series.length ? forecastChart({ series, obs, reference: referenceTime, label: `Reforecasts of ${ctx.label(entry.variable)} at ${ex.site}, ${ex.date}` })
          : empty('Switch on a model to see its reforecast.'),
      h('div', { class: 'legend' },
        h('span', null, h('span', { class: 'swatch', style: 'background:var(--ink);border-radius:50%;width:8px;height:8px' }), 'observed'),
        series.map((x) => h('span', null, h('span', { class: 'swatch', style: `background:${x.color}` }), x.id))),
      h('div', { class: 'small muted', style: 'margin:8px 0 4px' }, `Models (up to ${SERIES_COLORS.length})`),
      h('div', { style: 'display:flex;flex-wrap:wrap;gap:6px' }, models.map((m) => {
        const i = ex.selected.indexOf(m);
        return h('button', { type: 'button', class: 'model-toggle', style: 'width:auto', 'aria-pressed': String(i >= 0), onClick: () => toggle(m) },
          h('span', { class: 'swatch', style: i >= 0 ? `background:${SERIES_COLORS[i]}` : 'border:2px solid var(--line)' }),
          h('span', { class: 'name' }, m));
      })),
      h('div', { class: 'small muted', style: 'margin-top:8px' },
        `Each model’s latest reforecast made ${dayYear(referenceTime)}, from the data known then; the observations are those it was scored on.`));
  }
  draw();
  return card;
}

function setCards(set, board, state, ctx) {
  const shown = view(board, state.variable, state.period, state.position);
  const whole = view(board, state.variable, 'all', state.position);
  const positions = state.variable === 'all' ? [] : (view(board, state.variable, 'all').positions || []);
  const realtimeOf = (id) => (whole.models || []).find((m) => m.model_id === id)?.realtime;
  const files = Object.entries(set.files || {});
  const results = Object.entries(set.results || {});
  const first = set.reference_dates[0];
  const last = set.reference_dates[set.reference_dates.length - 1];
  const reference = (board && board.reference) || set.references[0];
  const title = h('h2', { style: 'font-size:24px;margin:0' }, set.title);
  // About the set, below the leaderboard: what it covers and where its data are.
  const details = h('div', { class: 'card' },
    h('h3', { style: 'margin:0 0 6px' }, 'About this set'),
    h('p', { class: 'small', style: 'margin:0 0 6px' },
      `${set.reference_dates.length} reference dates, ${first} to ${last}: `,
      `${set.variables.map((v) => ctx.label(v)).join(', ')}, up to ${set.horizon} days ahead.`),
    packageFiles(set, files, first),
    results.length ? h('details', { class: 'small' },
      h('summary', { style: 'cursor:pointer' }, 'Everyone’s submitted reforecasts and scores (folders to open with duckdb or arrow)'),
      results.map(([kind, url]) => h('div', null, `${kind}: `, h('code', null, url)))) : null);

  // The filters, as on the real-time leaderboard.
  const variables = ((board && board.variables) || []).map((v) => ({ value: v.variable, label: ctx.label(v.variable) }));
  if (variables.length > 1) variables.push({ value: 'all', label: 'All variables' });
  const periods = (whole.periods || []).map((p) => p.period);
  const horizons = (ctx.horizons || []).filter((d) => d <= set.horizon);
  const field = (label, control) => h('div', null, h('span', { class: 'field-label' }, label), control);
  const controls = h('section', { class: 'filters', 'aria-label': 'Filters' },
    variables.length > 1 ? field('Variable', chips(variables, state.variable, (v) => ctx.set({ variable: v }))) : null,
    positions.length ? field('Position', positionChoice(positions, state.position, (p) => ctx.set({ position: p }))) : null,
    periods.length ? field('Reference dates', chips([{ value: 'all', label: 'All' }, ...periods.map((p) => ({ value: p, label: p }))],
      state.period, (p) => ctx.set({ period: p }))) : null,
    horizons.length ? field('Horizon', chips([{ value: null, label: 'All horizons' }, ...horizons.map((d) => ({ value: d, label: horizonLabel(d) }))],
      state.horizon, (d) => ctx.set({ horizon: d }))) : null,
    field('Show', chips([{ value: 'all', label: 'All models' }, { value: 'participants', label: 'Participants' }, { value: 'baselines', label: 'Baselines' }],
      state.show, (v) => ctx.set({ show: v }))),
    h('div', null, h('label', { class: 'field-label', for: 'mine' }, 'My model'),
      h('input', {
        class: 'input mono', id: 'mine', type: 'text', list: 'reforecast-model-ids', value: state.mine, placeholder: 'model_id',
        onChange: (e) => { remembered('my-model', e.target.value.trim()); ctx.set({ mine: e.target.value.trim() }); },
      }),
      h('datalist', { id: 'reforecast-model-ids' }, (whole.models || []).filter((m) => !m.reference).map((m) => h('option', { value: m.model_id })))));

  const where = positions.find((p) => p.key === state.position);
  const what = [state.variable === 'all' ? 'all variables' : ctx.label(state.variable),
    ...(where ? [where.label] : []),
    state.period === 'all' ? 'all reference dates' : `reference dates in ${state.period}`,
    state.horizon === null ? 'all horizons' : horizonLabel(state.horizon)].join(' · ');
  const leaderboard = h('div', { class: 'card flush' },
    h('div', { class: 'card-head' }, h('h3', { style: 'margin:0' }, 'Leaderboard'),
      h('span', { class: 'small muted' }, `${what} · each model’s latest forecast of each day`)),
    state.variable === 'all' ? h('p', { class: 'small muted', style: 'padding:0 16px;margin:0 0 8px' },
      'Completeness and scores over every variable of the set: a model of fewer variables is less complete here, and its scores mix fewer variables than the others’.') : null,
    state.horizon !== null ? h('p', { class: 'small muted', style: 'padding:0 16px;margin:0 0 8px' },
      'Skill and CRPS at this lead time only; completeness and the intervals are over all horizons.') : null,
    (shown.models || []).length
      ? leaderboardTable(shown, realtimeOf, ctx, state, reference)
      : h('p', { class: 'muted', style: 'padding:12px 16px' }, 'Nothing scored yet.'));
  const eventRows = (shown.events || []).map((e) => h('tr', null,
    h('td', null, e.event), h('td', null, e.model_id), h('td', null, num(e.crps, 3)), h('td', null, skill(e.skill))));
  const events = eventRows.length
    ? h('div', { class: 'card flush' }, h('div', { class: 'card-head' }, h('h3', { style: 'margin:0' }, 'Events')),
      table(['Event', 'Model', 'CRPS', 'Skill'], eventRows))
    : null;
  const note = h('p', { class: 'small muted' },
    'Models are ranked by skill = 1 − CRPS_model ÷ CRPS_reference on the cells both scored, as on the real-time leaderboard; a model with fewer than ', String(ctx.minForecasts), ' reference dates is listed but not ranked. Completeness is the share of the forecasts the reference model was scored on (each reference date, site, depth and day) that a model was scored on too: 100% is the whole set; a model of some sites, depths or days only is ranked on those. ',
    'Reforecasts are a test bed. The challenge scores them, but it cannot verify how they were made: the observations they are scored on are public. ',
    'Real-time forecasts are the evaluation of record. The Real time column compares each model’s real-time skill with its reforecast skill over all reference dates, in the same months of the year.');
  return [title, controls, leaderboard, explorerCard(set, board, state, ctx), events, details, note];
}

// What reforecasts are, and what part they play in the challenge.
function about() {
  const item = (title, ...text) => h('li', { style: 'margin-bottom:6px' }, h('strong', null, title), ' ', ...text);
  return h('details', { class: 'card', open: true },
    h('summary', { style: 'cursor:pointer;font-weight:600' }, 'About reforecasts: what they are for'),
    h('ul', { class: 'small', style: 'margin:10px 0 0;padding-left:18px' },
      item('A test bed before real time.',
        'Real-time forecasts are scored only as observations arrive, so a model takes weeks or months to build a record. ',
        'A reforecast set is a list of past reference dates for which a model can be run now and scored at once, on many seasons and conditions, ',
        'to develop it, compare versions and choose settings before, or while, it forecasts in real time.'),
      item('The same data a forecaster had then.',
        'For each reference date the challenge publishes the targets known at the reference date (train), the NOAA GEFS weather forecast made at the reference date and the weather before it, ',
        'cut so that nothing after the reference date is in them, and the observations a forecast from the reference date is scored on (eval), frozen so that later revisions never change a score. ',
        'The reference models (the challenge\'s baselines) are run on the same files, so skill is measured against what they could do with the same information.'),
      item('Scored by the challenge, but not verified.',
        'The challenge computes every reforecast score itself, on the frozen observations. What it cannot check is how a forecast was made: ',
        'a real-time forecast is made before its observations exist, but a reforecast is made after them, from public data, so the challenge ',
        'cannot prove that it used only what was known at its reference date. That rests on the team. ',
        'Reforecast results do not count on the real-time leaderboard; the real-time forecasts remain the challenge\'s evaluation.'),
      item('Checked against real time.',
        'For a model that also forecasts in real time, its real-time skill is compared with the skill of the reforecasts it submitted before it started forecasting in real time, ',
        'in the same months of the year. A clear drop is flagged in the Real time column: a sign the reforecasts saw more than they should, or the model was tuned to them.'),
      item('How to take part.',
        'See the optional reforecast step on the ', h('a', { href: 'participate.html#reforecasts' }, 'Participate'), ' page: get a reference date\'s files, ',
        'run your model, put the files in reforecasts/<set id>/ with a reforecast_id column, and push. Each model\'s newest submission for a reference date is the one shown.')));
}

export function init() {
  boot(async (root, meta) => {
    const index = await data.reforecasts();
    if (!index || !index.sets.length) {
      mount(root, empty('This challenge has no reforecast sets.'));
      return;
    }
    const models = await data.models().catch(() => ({ models: [] }));
    const info = new Map((models?.models || []).map((m) => [m.model_id, m]));
    const names = new Map((meta.variables || []).map((v) => [v.variable, v.long_name || v.variable]));
    const saved = readState();
    const state = {
      set: index.sets.some((s) => s.id === saved.set) ? saved.set : index.sets[0].id,
      variable: saved.variable,
      position: saved.position || null,
      period: saved.period || 'all',
      horizon: (meta.horizons || []).includes(Number(saved.horizon)) ? Number(saved.horizon) : null,
      show: ['all', 'participants', 'baselines'].includes(saved.show) ? saved.show : 'all',
      mine: remembered('my-model') || '',
      explorer: { site: null, date: null, position: null, followed: null, selected: null },
    };
    const body = h('div', { class: 'stack' });
    const picker = h('div');
    const ctx = {
      info, horizons: meta.horizons || [], label: (v) => names.get(v) || v, minForecasts: meta.min_forecasts || 5,
      set: (change) => { Object.assign(state, change); draw(); },
      redraw: () => draw(),
    };

    async function draw() {
      if (index.sets.length > 1) {
        mount(picker, chips(index.sets.map((s) => ({ value: s.id, label: s.title })), state.set, (v) => { state.set = v; draw(); }));
      }
      const set = index.sets.find((s) => s.id === state.set);
      const board = await data.reforecast(set.id);
      // A variable of this set (the one chosen before, if it is), else the set's first; a block of
      // the year the set has, else all reference dates.
      const known = ((board && board.variables) || []).map((v) => v.variable);
      if (state.variable !== 'all' && !known.includes(state.variable)) state.variable = known[0] || 'all';
      // A position of this variable (the one chosen before, if it has it), else all of them.
      const positions = state.variable === 'all' ? [] : (view(board, state.variable, 'all').positions || []);
      if (!positions.some((p) => p.key === state.position)) state.position = null;
      const periods = (view(board, state.variable, 'all', state.position).periods || []).map((p) => p.period);
      if (state.period !== 'all' && !periods.includes(state.period)) state.period = 'all';
      writeState({ set: state.set, variable: state.variable, position: state.position, period: state.period, horizon: state.horizon, show: state.show });
      mount(body, ...setCards(set, board, state, ctx));
    }

    mount(root,
      h('h1', null, 'Reforecasts'),
      h('p', { class: 'page-lead' }, 'Forecasts made now for past dates, using only the data and the weather forecasts that existed on each date. Develop a model here, then forecast in real time.'),
      about(), picker, body);
    await draw();
  });
}
