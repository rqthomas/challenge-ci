// Shared by the pages: start-up with an error box, the variable picker, the
// access banner, labels.

import { h, mount, icon, ICONS } from './dom.js';
import * as data from './data.js';

// Runs `render(root, meta)` into #app (or `target`), showing progress and failures.
export async function boot(render, target) {
  const root = target || document.getElementById('app');
  mount(root, h('div', { class: 'loading', role: 'status' }, 'Loading…'));
  try {
    const meta = await data.meta();
    await render(root, meta);
  } catch (error) {
    console.error(error);
    mount(root, h('div', { class: 'error-box', role: 'alert' },
      h('strong', null, 'This page could not load its data. '),
      String(error.message || error),
      h('div', { class: 'small' }, 'If you are the maintainer: the site data are built by the dashboard stage; see docs/dashboard-data.md.')));
  }
}

// The variables that have a leaderboard or plot, in the challenge's order.
export function variableLabel(v) {
  const duration = v.label && v.label !== v.long_name ? ` (${v.label.toLowerCase()})` : '';
  return `${v.long_name || v.variable}${duration}`;
}

// The variable menu. A short list is one <select>, the featured variables (the config's
// `priority_variables`) first, then the rest by theme. A list longer than
// `meta.menu_max_variables` is two steps: a <select> of "Featured", the themes and "All
// variables", and the variables of the one chosen, so a long list is never shown whole.
// `onChange(variableId)`.
export function variableSelect(meta, selectedId, onChange, { id = 'variable' } = {}) {
  return pickVariable(meta.variables, selectedId, onChange, { id, menuMax: meta.menu_max_variables || 20 });
}

let chosenGroup = null; // the theme last chosen in a two-step menu, kept across redraws

export function pickVariable(variables, selectedId, onChange, { id = 'variable', menuMax = 20 } = {}) {
  const featured = variables.filter((v) => v.priority).sort((a, b) => a.priority - b.priority);
  const option = (v) => {
    const opt = h('option', { value: v.id }, variableLabel(v));
    if (v.id === selectedId) opt.selected = true;
    return opt;
  };
  const byTheme = (list) => (list.some((v) => v.theme_title)
    ? [...new Set(list.map(themeTitle))].map((t) => ({ title: t, list: list.filter((v) => themeTitle(v) === t) }))
    : [{ title: 'All variables', list }]);

  if (variables.length <= menuMax) {
    const rest = variables.filter((v) => !v.priority);
    const groups = [...(featured.length ? [{ title: 'Featured', list: featured }] : []),
      ...(rest.some((v) => v.theme_title) || featured.length ? byTheme(rest) : [{ title: null, list: rest }])];
    return h('select', { class: 'select', id, 'aria-label': 'Variable', onChange: (e) => onChange(e.target.value) },
      groups.map((g) => (g.title ? h('optgroup', { label: g.title }, g.list.map(option)) : g.list.map(option))));
  }

  // Two steps: narrow by theme, then pick.
  const groups = [...(featured.length ? [{ key: 'featured', title: 'Featured', list: featured }] : []),
    ...byTheme(variables).map((g) => ({ key: `theme:${g.title}`, ...g })),
    { key: 'all', title: 'All variables', list: variables }];
  const selected = variables.find((v) => v.id === selectedId);
  const holds = (g) => g.list.some((v) => v.id === selectedId);
  const start = groups.find((g) => g.key === chosenGroup && holds(g))
    || (featured.some((v) => v.id === selectedId) ? groups[0] : null)
    || groups.find((g) => g.key === `theme:${selected ? themeTitle(selected) : ''}`)
    || groups[0];
  const variableMenu = h('select', { class: 'select', id, 'aria-label': 'Variable', style: 'margin-top:6px',
    onChange: (e) => onChange(e.target.value) });
  const fill = (g, current) => mount(variableMenu, g.list.map((v) => {
    const opt = h('option', { value: v.id }, variableLabel(v));
    if (v.id === current) opt.selected = true;
    return opt;
  }));
  fill(start, selectedId);
  const groupMenu = h('select', {
    class: 'select', id: `${id}-theme`, 'aria-label': 'Variable theme',
    onChange: (e) => {
      const g = groups.find((x) => x.key === e.target.value);
      chosenGroup = g.key;
      const keep = g.list.find((v) => v.id === selectedId) || g.list[0];
      fill(g, keep.id);
      if (keep.id !== selectedId) onChange(keep.id);
    },
  }, groups.map((g) => {
    const opt = h('option', { value: g.key }, `${g.title} (${g.list.length})`);
    if (g === start) opt.selected = true;
    return opt;
  }));
  return h('div', null, groupMenu, variableMenu);
}

// Themes are optional labels that organise variables (see docs/dashboard-data.md).
export function hasThemes(meta) {
  return meta.variables.some((v) => v.theme_title);
}

export function themeTitle(v) {
  return v.theme_title || 'Other';
}

// The variable of an id; the challenge's default (`dashboard$default_variable`, else the
// first featured one) or the first variable when there is none.
export function findVariable(meta, id) {
  return meta.variables.find((v) => v.id === id) || defaultVariable(meta);
}

export function defaultVariable(meta, among = meta.variables) {
  return among.find((v) => v.id === meta.default_variable)
    || [...among].filter((v) => v.priority).sort((a, b) => a.priority - b.priority)[0]
    || among[0];
}

// A row of toggle buttons (aria-pressed). `options`: [{ value, label }].
export function chips(options, selected, onPick, { round = false } = {}) {
  return h('div', { class: 'gap-sm', role: 'group' }, options.map((o) => h('button', {
    type: 'button', class: `chip${round ? ' chip-round' : ''}`, 'aria-pressed': String(o.value === selected),
    onClick: () => onPick(o.value),
  }, o.label)));
}

// The position chooser (a depth, a grid cell) for files that list `positions`: a labelled
// select, since a challenge can have many positions.
export function positionSelect(positions, selectedKey, onChange, { id = 'position' } = {}) {
  const select = h('select', { class: 'select', id, 'aria-label': 'Position', onChange: (e) => onChange(e.target.value) },
    positions.map((p) => {
      const opt = h('option', { value: p.key }, p.label);
      if (p.key === selectedKey) opt.selected = true;
      return opt;
    }));
  return h('div', null, h('label', { class: 'field-label', for: id, style: 'margin-top:18px;display:block' }, 'Position'), select);
}

export function typePill(type, baseline) {
  if (baseline) return h('span', { class: 'pill pill-base' }, 'Baseline');
  return h('span', { class: 'pill' }, type || 'Not described');
}

// Says whether the challenge's data can be read without a key.
export function accessBanner(meta, { long = true } = {}) {
  const open = meta.access.public_read;
  return h('div', { class: `banner ${open ? 'banner-public' : 'banner-private'}`, role: 'status' },
    icon(open ? ICONS.unlock : ICONS.lock, 22),
    h('div', null,
      h('strong', null, open ? 'Public bucket. ' : 'Private bucket. '),
      open
        ? 'The targets, forecasts and scores can be read by anyone, with no key.'
        : (long
          ? 'This site, the leaderboards and the results list are public. Reading the targets, forecasts and scores needs a read-only key, which you request below. Pushing a forecast needs no key.'
          : 'Reading the targets, forecasts and scores needs a read-only key.'),
    ));
}

export function empty(text) {
  return h('div', { class: 'empty' }, text);
}
