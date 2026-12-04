// Reforecasts: forecasts made now for past dates, with only the data and weather forecasts that
// existed on each date. A test bed before real time. Per set: its files, the leaderboard (each
// model's latest submission for each reference date), events, and the check against real time (a model
// whose real-time skill falls below its reforecast skill is flagged).

import { h, mount, safeUrl } from '../dom.js';
import * as data from '../data.js';
import { boot, chips, empty } from '../common.js';
import { readState, writeState } from '../state.js';
import { skill, num, integer } from '../fmt.js';

const pct = (x) => (x === null || x === undefined ? '–' : `${Math.round(x * 100)}%`);
const interval = (pair, f) => (pair && pair.length === 2 && pair[0] !== null ? `${f(pair[0])} to ${f(pair[1])}` : '');

function realtimeCell(m) {
  const r = m.realtime;
  if (!r) return h('span', { class: 'muted' }, 'not forecasting in real time');
  const text = `${skill(r.skill)} real time (${integer(r.dates)} dates)`;
  if (r.flag === true) {
    return h('span', { class: 'pill pill-warn', title: `Below its reforecast skill (${interval(r.reforecast_interval, skill)})` }, `Flag: ${text}`);
  }
  if (r.flag === false) return h('span', { class: 'pill pill-ok' }, text);
  return h('span', { class: 'muted' }, `${text}; too few dates to compare`);
}

function modelRow(m) {
  return h('tr', null,
    h('td', null, h('a', { href: `model.html#model=${encodeURIComponent(m.model_id)}` }, m.model_id),
      m.reference ? h('span', { class: 'muted small' }, ' reference') : null),
    h('td', null, pct(m.coverage)),
    h('td', { title: interval(m.crps_interval, (x) => num(x, 3)) }, num(m.crps, 3)),
    h('td', null, skill(m.skill), h('div', { class: 'small muted' }, interval(m.skill_interval, skill))),
    h('td', null, m.reference ? '' : realtimeCell(m)),
    h('td', { class: 'small' }, (m.last_submitted || '').slice(0, 10)));
}

function table(headers, rows) {
  return h('div', { class: 'table-wrap' }, h('table', { class: 'hub-table' },
    h('thead', null, h('tr', null, headers.map((x) => h('th', null, x)))),
    h('tbody', null, rows)));
}

// The leaderboard shown: one variable's (its coverage and scores are measured against that variable's
// cells only, so a model of one variable ranks fully on it), or all of the set's variables together.
function view(board, variable) {
  if (!board) return {};
  if (variable === 'all') return board;
  return (board.variables || []).find((v) => v.variable === variable) || {};
}

function setCards(set, board, variable, pickVariable) {
  const shown = view(board, variable);
  const models = shown.models || [];
  const files = Object.entries(set.files || {});
  const results = Object.entries(set.results || {});
  const first = set.reference_dates[0];
  const last = set.reference_dates[set.reference_dates.length - 1];
  const about = h('div', { class: 'card' },
    h('h2', { style: 'font-size:24px;margin:0 0 6px' }, set.title),
    h('p', { class: 'muted', style: 'margin:0 0 8px' },
      `${set.reference_dates.length} reference dates from ${first} to ${last}; ${set.variables.join(', ')}; `,
      `up to ${set.horizon} days ahead; training data cut by ${set.as_of}. `,
      `Skill is against ${(board && board.reference) || set.references[0]} run on the same data.`),
    h('div', { class: 'small' }, 'Files of each reference date: ',
      files.map(([kind, url], i) => [i ? ', ' : '', h('a', { href: safeUrl(url) }, kind)]),
      '. Or: ', h('code', null, `challenge reforecast get ${set.id} --reference-date ${first}`)),
    results.length ? h('div', { class: 'small' }, 'Submitted reforecasts (by model, then reference date): ',
      results.map(([kind, url], i) => [i ? ', ' : '', h('a', { href: safeUrl(url) }, kind)])) : null);
  const choices = ((board && board.variables) || []).map((v) => ({ value: v.variable, label: v.variable }));
  if (choices.length > 1) choices.push({ value: 'all', label: 'All variables' });
  const leaderboard = h('div', { class: 'card flush' },
    h('div', { class: 'card-head' }, h('h3', { style: 'margin:0' }, variable === 'all' ? 'Leaderboard: all variables' : `Leaderboard: ${variable}`),
      h('span', { class: 'small muted' }, 'each model’s latest submission for each reference date; complete entries first, then by mean CRPS')),
    choices.length > 1 ? h('div', { style: 'padding:0 16px 10px' }, chips(choices, variable, pickVariable)) : null,
    variable === 'all' ? h('p', { class: 'small muted', style: 'padding:0 16px;margin:0 0 8px' },
      'Coverage and scores over every variable of the set: a model of fewer variables has lower coverage here, and its scores mix fewer variables than the others’.') : null,
    models.length
      ? table(['Model', 'Coverage', 'CRPS', 'Skill', 'Real time', 'Last submitted'], models.map(modelRow))
      : h('p', { class: 'muted', style: 'padding:12px 16px' }, 'Nothing scored yet.'));
  const eventRows = (shown.events || []).map((e) => h('tr', null,
    h('td', null, e.event), h('td', null, e.model_id), h('td', null, num(e.crps, 3)), h('td', null, skill(e.skill))));
  const events = eventRows.length
    ? h('div', { class: 'card flush' }, h('div', { class: 'card-head' }, h('h3', { style: 'margin:0' }, 'Events')),
      table(['Event', 'Model', 'CRPS', 'Skill'], eventRows))
    : null;
  const note = h('p', { class: 'small muted' },
    'Reforecasts are a test bed. The challenge scores them, but it cannot verify how they were made: the observations they are scored on are public. ',
    'Real-time forecasts are the evaluation of record. The reforecast skill compared with real time is from each model’s ',
    'submissions made before its first real-time forecast, in the same months of the year.');
  return [about, leaderboard, events, note];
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
  boot(async (root) => {
    const index = await data.reforecasts();
    if (!index || !index.sets.length) {
      mount(root, empty('This challenge has no reforecast sets.'));
      return;
    }
    const saved = readState();
    const state = { set: index.sets.some((s) => s.id === saved.set) ? saved.set : index.sets[0].id,
      variable: saved.variable };
    const body = h('div', { class: 'stack' });
    const picker = h('div');

    async function draw() {
      writeState(state);
      if (index.sets.length > 1) {
        mount(picker, chips(index.sets.map((s) => ({ value: s.id, label: s.title })), state.set, (v) => { state.set = v; draw(); }));
      }
      const set = index.sets.find((s) => s.id === state.set);
      const board = await data.reforecast(set.id);
      // A variable of this set (the one chosen before, if it is), else the set's first.
      const known = ((board && board.variables) || []).map((v) => v.variable);
      if (state.variable !== 'all' && !known.includes(state.variable)) state.variable = known[0] || 'all';
      writeState(state);
      mount(body, ...setCards(set, board, state.variable, (v) => { state.variable = v; draw(); }));
    }

    mount(root,
      h('h1', null, 'Reforecasts'),
      h('p', { class: 'page-lead' }, 'Forecasts made now for past dates, using only the data and the weather forecasts that existed on each date. Develop a model here, then forecast in real time.'),
      about(), picker, body);
    await draw();
  });
}
