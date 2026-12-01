// Targets page: the observations of a variable at the focal sites, drawn like
// the forecasts on the explorer (same chart, same observed dots), with the
// variable, a site and a range to choose. Fills every [data-targets-group]
// element the page has (one per target group, in its tab) with ONE card for the
// group, not one per variable, so the page does not grow with the number of
// targets: the variable is chosen in the card (buttons for a few, a list for
// many) and only that variable's file is loaded, when it is chosen. Also fills
// every [data-read-targets] element with the code that reads that group's target
// file: the same code as the Data page (a key from the environment only when the
// bucket is private).

import { h, mount } from '../dom.js';
import * as data from '../data.js';
import { boot, chips, empty, variableLabel, positionSelect } from '../common.js';
import { codeBlock } from '../snippets.js';
import { forecastChart } from '../chart.js';
import { dayYear, integer, MS_DAY } from '../fmt.js';

const RANGES = [
  { value: 'all', label: 'All', days: Infinity },
  { value: '1y', label: 'Last year', days: 365 },
  { value: '90d', label: 'Last 90 days', days: 90 },
];

// Up to this many variables are buttons; more are a list.
const MAX_BUTTONS = 6;

export function init() {
  const hosts = [...document.querySelectorAll('[data-targets-group]')];
  const readers = [...document.querySelectorAll('[data-read-targets]')];
  // #app only shows "Loading…", or what went wrong; the charts fill the tabs.
  boot(async (app, meta) => {
    const targets = meta.datasets?.find((d) => d.id === 'targets');
    for (const host of readers) {
      mount(host, codeBlock({
        id: 'targets', format: targets?.format || 'Parquet file', urls: [host.dataset.url],
        public: targets ? targets.public : meta.access.public_read,
      }));
    }
    for (const host of hosts) {
      const group = meta.groups.find((g) => g.name === host.dataset.targetsGroup);
      const variables = meta.variables.filter((v) => v.group === host.dataset.targetsGroup);
      mount(host, variables.length
        ? card(variables, group?.focal_sites || [])
        : empty('This group has no variables.'));
    }
    mount(app);
  });
}

// The choice of variable: buttons for a few, a list for many.
function variablePicker(variables, selected, onPick) {
  if (variables.length <= MAX_BUTTONS) {
    return chips(variables.map((v) => ({ value: v.id, label: variableLabel(v) })), selected, onPick);
  }
  return h('select', { class: 'select', 'aria-label': 'Target', onChange: (e) => onPick(e.target.value) },
    variables.map((v) => {
      const option = h('option', { value: v.id }, variableLabel(v));
      if (v.id === selected) option.selected = true;
      return option;
    }));
}

// One group: variable, site and range choices over the chart. The data of a
// variable are fetched when it is first chosen.
function card(variables, focal) {
  const state = { variable: variables[0].id, site: null, position: null, range: 'all' };
  const loaded = new Map();
  const head = h('div');
  const body = h('div');
  let latest = 0;

  async function fileOf(variable) {
    if (!loaded.has(variable.id)) loaded.set(variable.id, await data.targets(variable.id));
    return loaded.get(variable.id);
  }

  async function draw() {
    const mine = ++latest;
    const variable = variables.find((v) => v.id === state.variable);
    const file = await fileOf(variable);
    if (mine !== latest) return;            // another choice was made while this loaded
    const sites = focal.filter((s) => file?.sites?.[s]);
    if (!sites.includes(state.site)) state.site = sites[0];

    mount(head,
      h('div', { class: 'field-label' }, variables.length > 1 ? 'Target' : 'Variable'),
      variables.length > 1
        ? variablePicker(variables, state.variable, (id) => { state.variable = id; draw(); })
        : h('div', { style: 'font-weight:600;font-size:17px' }, variableLabel(variable)),
      variable.description ? h('div', { class: 'small muted', style: 'margin-top:6px' }, variable.description) : null,
      h('div', { style: 'display:flex;flex-wrap:wrap;gap:8px 24px;margin:10px 0 4px' },
        sites.length > 1 ? chips(sites.map((s) => ({ value: s, label: s })), state.site, (s) => { state.site = s; draw(); }, { round: true }) : null,
        chips(RANGES.map((r) => ({ value: r.value, label: r.label })), state.range, (r) => { state.range = r; draw(); }, { round: true })));
    if (!state.site) { mount(body, empty('No observations are available yet.')); return; }
    // With positions (depths, grid cells), each is its own series.
    const positions = file.sites[state.site].positions || [];
    if (positions.length && !positions.some((p) => p.key === state.position)) state.position = positions[0].key;
    const series = positions.length ? positions.find((p) => p.key === state.position) : file.sites[state.site];
    if (positions.length > 1) {
      head.append(positionSelect(positions, state.position, (key) => { state.position = key; draw(); },
        { id: `position-${variable.id}` }));
    }
    const times = series.t.map((t) => Date.parse(t));
    const last = times[times.length - 1];
    const days = RANGES.find((r) => r.value === state.range).days;
    const obs = times.map((t, i) => ({ x: (t - last) / MS_DAY, y: series.v[i] }))
      .filter((o) => o.x >= -days && Number.isFinite(o.y));
    const first = obs.length ? obs[0].x : -1;
    mount(body,
      h('div', { class: 'small muted' }, `${integer(series.v.length)} observations at ${state.site}${series.label ? `, ${series.label}` : ''}, the latest on ${dayYear(last)}`),
      obs.length
        ? forecastChart({
          series: [], obs, reference: last, referenceLine: false, xRange: [first, -first * 0.01],
          label: `Observations of ${variableLabel(variable)} at ${state.site}`,
        })
        : empty('No observations in this range.'),
      h('div', { class: 'legend' },
        h('span', null, h('span', { class: 'swatch', style: 'background:var(--ink);border-radius:50%;width:8px;height:8px' }), 'observed')));
  }
  draw();

  return h('div', { class: 'card', style: 'margin:0 0 20px' }, head, body);
}
