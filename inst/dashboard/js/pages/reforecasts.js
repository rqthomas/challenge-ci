// Reforecasts: forecasts made now for past dates, with only the data and weather forecasts that
// existed on each date. A test bed before real time. Per set: its files, the leaderboard (each
// model's latest submission for each origin), events, and the check against real time (a model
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

function setCards(set, board) {
  const models = (board && board.models) || [];
  const files = Object.entries(set.files || {});
  const first = set.origins[0];
  const last = set.origins[set.origins.length - 1];
  const about = h('div', { class: 'card' },
    h('h2', { style: 'font-size:24px;margin:0 0 6px' }, set.title),
    h('p', { class: 'muted', style: 'margin:0 0 8px' },
      `${set.origins.length} origins from ${first} to ${last}; ${set.variables.join(', ')}; `,
      `up to ${set.horizon} days ahead; training data cut by ${set.as_of}. `,
      `Skill is against ${(board && board.reference) || set.references[0]} run on the same data.`),
    h('div', { class: 'small' }, 'Files of each origin: ',
      files.map(([kind, url], i) => [i ? ', ' : '', h('a', { href: safeUrl(url) }, kind)]),
      '. Or: ', h('code', null, `challenge reforecast get ${set.id} --origin ${first}`)));
  const leaderboard = h('div', { class: 'card flush' },
    h('div', { class: 'card-head' }, h('h3', { style: 'margin:0' }, 'Leaderboard'),
      h('span', { class: 'small muted' }, 'each model’s latest submission for each origin; complete entries first, then by mean CRPS')),
    models.length
      ? table(['Model', 'Coverage', 'CRPS', 'Skill', 'Real time', 'Last submitted'], models.map(modelRow))
      : h('p', { class: 'muted', style: 'padding:12px 16px' }, 'Nothing scored yet.'));
  const eventRows = ((board && board.events) || []).map((e) => h('tr', null,
    h('td', null, e.event), h('td', null, e.model_id), h('td', null, num(e.crps, 3)), h('td', null, skill(e.skill))));
  const events = eventRows.length
    ? h('div', { class: 'card flush' }, h('div', { class: 'card-head' }, h('h3', { style: 'margin:0' }, 'Events')),
      table(['Event', 'Model', 'CRPS', 'Skill'], eventRows))
    : null;
  const note = h('p', { class: 'small muted' },
    'Reforecasts are a test bed: the observations they are scored on are public, so the results are self-reported. ',
    'Real-time forecasts are the evaluation of record. The reforecast skill compared with real time is from each model’s ',
    'submissions made before its first real-time forecast, in the same months of the year.');
  return [about, leaderboard, events, note];
}

export function init() {
  boot(async (root) => {
    const index = await data.reforecasts();
    if (!index || !index.sets.length) {
      mount(root, empty('This challenge has no reforecast sets.'));
      return;
    }
    const saved = readState();
    const state = { set: index.sets.some((s) => s.id === saved.set) ? saved.set : index.sets[0].id };
    const body = h('div', { class: 'stack' });
    const picker = h('div');

    async function draw() {
      writeState(state);
      if (index.sets.length > 1) {
        mount(picker, chips(index.sets.map((s) => ({ value: s.id, label: s.title })), state.set, (v) => { state.set = v; draw(); }));
      }
      const set = index.sets.find((s) => s.id === state.set);
      const board = await data.reforecast(set.id);
      mount(body, ...setCards(set, board));
    }

    mount(root,
      h('h1', null, 'Reforecasts'),
      h('p', { class: 'page-lead' }, 'Forecasts made now for past dates, using only the data and the weather forecasts that existed on each date. Develop a model here, then forecast in real time.'),
      picker, body);
    await draw();
  });
}
