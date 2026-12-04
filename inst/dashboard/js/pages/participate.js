// Participate page: the steps, with how to read the data (a key, when the
// bucket is private) and how to register and submit, plus "Check my
// submissions", which reads the published outcome of every file.

import { h, mount } from '../dom.js';
import * as data from '../data.js';
import { boot, accessBanner, empty } from '../common.js';
import { remembered } from '../state.js';
import { snippet } from './datasets.js';
import { ago } from '../fmt.js';

const STATUS_CLASS = { processed: 'pill-ok', registered: 'pill-ok', invalid: 'pill-bad', registration_invalid: 'pill-bad', failed: 'pill-bad', unreadable: 'pill-bad', skipped: 'pill-warn' };

export function init() {
  boot(async (root, meta) => {
    const c = meta.challenge;
    const github = c.github_submissions;
    const open = meta.access.public_read;
    const targets = meta.datasets.find((d) => d.id === 'targets');
    const language = { value: 'Python' };
    const codeHost = h('div');
    const example = c.example_submission_repo;
    const exampleUrl = example ? `https://github.com/${example}` : null;
    // `HEAD` is the repository's default branch, whatever it is called.
    const exampleFile = (file) => `${exampleUrl}/blob/HEAD/${file}`;

    function drawCode() {
      const tabs = ['Python', 'R', 'With an assistant'];
      const code = {
        Python: example ? `git clone https://github.com/${example}\ncd ${example.split('/').pop()}\npip install -r requirements.txt\npython forecast.py\npython check_forecast.py forecasts/<new file>` : '',
        R: example ? `git clone https://github.com/${example}\ncd ${example.split('/').pop()}\nRscript forecast.R\npython check_forecast.py forecasts/<new file>` : '',
        'With an assistant': example ? '# Ask the assistant to read AGENTS.md first, then, for example:\n"Make a forecast, check it, and show me the summary. Do not push."' : '',
      };
      mount(codeHost,
        example ? [
          h('div', { class: 'gap-sm', style: 'margin-bottom:12px' }, tabs.map((t) => h('button', {
            type: 'button', class: 'chip', 'aria-pressed': String(t === language.value), onClick: () => { language.value = t; drawCode(); },
          }, t))),
          h('pre', null, h('code', null, code[language.value])),
          h('div', { class: 'small muted' }, 'The example repository includes an AGENTS.md that tells a coding assistant the format, and what it must not do: push without asking, or edit a file that has been pushed.'),
        ] : h('p', { class: 'muted', style: 'margin:0' }, 'The file format and an overview of how to build a forecast are in the ', h('a', { href: 'instructions.html' }, 'instructions'), '.'));
    }
    drawCode();

    const issueUrl = c.repo ? `https://github.com/${c.repo}/issues/new?template=register-forecast-repo.yml` : null;
    const keyRequest = c.key_request_url || (c.contact_email ? `mailto:${c.contact_email}?subject=${encodeURIComponent(`Read-only key for ${c.id}`)}` : null);

    // When a forecast shows on the "latest forecast" views. The dashboard is updated once a day, at
    // an hour that varies (GitHub's free scheduler can start a run hours late), so the deadline is a date.
    const settle = Number.isInteger(meta.settle_days) ? meta.settle_days : 2;
    const deadline = h('div', { class: 'callout', style: 'border:1px solid var(--line);border-radius:var(--radius);padding:12px 14px;background:var(--surface)' },
      h('div', { style: 'font-weight:600;margin-bottom:4px' }, 'When to submit'),
      h('div', { class: 'small' }, settle === 0
        ? 'A forecast is shown on the latest-forecast views at the next dashboard update after it is read.'
        : ['A forecast for reference date ', h('strong', null, 'D'), ` is shown on the latest-forecast views at the dashboard update on day D+${settle}. Commit it by the `,
          h('strong', null, `end of day D${settle > 1 ? `+${settle - 1}` : ''} (UTC)`), '. The dashboard updates once a day, at an hour that varies, so the deadline is a date, not a time of day.']),
      h('div', { class: 'small muted', style: 'margin-top:4px' }, 'A forecast that misses it is still read and scored; it just is not the one on those views.'));

    const steps = [
      {
        title: 'Read the targets', id: 'key',
        body: open ? [
          h('p', { class: 'muted', style: 'margin:0 0 10px' }, 'The observations are open. Read them straight from the link:'),
          h('pre', null, h('code', null, snippet({ ...targets, public: true }, 'R', { public_read: true }))),
        ] : [
          h('p', { class: 'muted', style: 'margin:0 0 10px' }, 'The bucket is private, so reading needs a ', h('strong', null, 'read-only key'), '. Keep it in an environment variable or a repository secret, never in your code.'),
          h('pre', null, h('code', null, 'export S3_KEY=<your read-only key>\nexport S3_SECRET=<your secret>')),
          keyRequest ? h('div', { class: 'gap-sm', style: 'align-items:center;gap:10px' },
            h('a', { class: 'btn btn-primary', href: keyRequest }, 'Request a read-only key'),
            h('span', { class: 'small muted' }, 'The organisers reply privately.')) : null,
          h('div', { class: 'small muted', style: 'margin-top:12px' }, 'The key can read the targets, forecasts and scores only. It cannot write, so a leaked key cannot change anyone’s forecasts.'),
        ],
      },
      {
        title: 'Make a forecast',
        body: [h('p', { class: 'muted', style: 'margin:0 0 12px' }, example
          ? ['Start from the ', h('a', { href: exampleUrl }, 'example submission'), ': a working model to copy, run and replace. It reads the targets and a weather forecast, makes an ensemble forecast and writes the file in the standard format.']
          : 'Build a model and write its forecast to a file in the standard format.'), codeHost,
          h('div', { style: 'margin-top:12px' }, h('a', { href: 'instructions.html', style: 'font-weight:500;text-decoration:none' }, 'The file format and full instructions →'))],
      },
      {
        title: github ? 'Register your model, once' : 'Register your model',
        body: github ? [
          h('p', { class: 'muted', style: 'margin:0 0 12px' }, 'Add a ', h('code', null, 'challenge-model.yaml'), ' to your public repository. It names the model and describes it; the leaderboard and model page are built from it.'),
          h('pre', null, h('code', null, `challenge: ${c.id}\nmodels:\n  - model_id: my_model\n    description: What the model does, in a sentence\n    model_type: statistical\n    path: forecasts`)),
          h('div', { class: 'gap-sm', style: 'align-items:center;gap:10px' },
            c.issue_registration && issueUrl ? h('a', { class: 'btn btn-primary', href: issueUrl }, 'Open the registration form') : null,
            h('span', { class: 'small muted' }, c.issue_registration ? 'Paste your repository address; a bot checks the file and replies.' : 'Then tell the organisers where your repository is.')),
        ] : [
          h('p', { class: 'muted', style: 'margin:0 0 12px' }, 'Describe your model once with the registration form. ', c.registration_form_url ? h('a', { href: c.registration_form_url }, 'Open the form') : null),
        ],
      },
      {
        title: github ? 'Push' : 'Submit',
        body: github ? [
          h('pre', null, h('code', null, 'git add forecasts/\ngit commit -m "forecast for 2026-01-01"\ngit push')),
          h('p', { class: 'muted small', style: 'margin:0 0 10px' }, 'A file is read once, the first time it is seen. To correct a mistake, make a new file for a new date.'),
          deadline,
        ] : [h('p', { class: 'muted', style: 'margin:0' }, 'Upload your forecast file as described in the ', h('a', { href: 'instructions.html' }, 'instructions'), '.')],
      },
    ];

    // Optional: reforecasts, for a challenge that has reforecast sets.
    const reforecasts = await data.reforecasts();
    const sets = (reforecasts && reforecasts.sets) || [];
    if (sets.length) {
      const first = sets[0];
      const list = sets.map((x, i) => [i ? ', ' : '', h('code', null, x.id)]);
      steps.push({
        title: 'Optional: try your model on past dates (reforecasts)', id: 'reforecasts',
        body: [
          h('p', { class: 'muted', style: 'margin:0 0 10px' },
            'Before, or while, forecasting in real time you can test your model on ', h('strong', null, 'reforecasts'),
            ': forecasts made now for past dates, using only the data and weather forecasts that existed on each date. ',
            'For each past date (a ', h('em', null, 'reference date'), ') the challenge publishes the targets known then, the NOAA GEFS forecast made then and the weather before it, ',
            'already cut so that nothing after the reference date is in them, and scores what you send against the observations that followed. Results appear within a day, ',
            'not after weeks of real-time forecasting. This is optional and does not count on the real-time leaderboard.'),
          h('p', { class: 'muted', style: 'margin:0 0 10px' }, `Reforecast set${sets.length > 1 ? 's' : ''}: `, list, '. ',
            h('a', { href: 'reforecasts.html' }, 'See the sets, their files and their leaderboard →')),
          h('pre', null, h('code', null, [
            `challenge reforecast tasks ${first.id}                     # the reference dates`,
            `challenge reforecast get ${first.id} --reference-date ${first.reference_dates[0]}   # one reference date's files`,
            '# train your model on that reference date\'s train and weather_history files only, forecast with its',
            '# weather_forecast, and write the file with reference_datetime = the reference date',
            `challenge reforecast score ${first.id} reforecasts/${first.id}/   # scored as the challenge will`,
            `challenge reforecast check reforecasts/${first.id}/*`,
            github ? 'git add reforecasts/ && git push' : `challenge submit FILE --reforecast ${first.id}`,
          ].join('\n'))),
          h('ul', { class: 'small', style: 'margin:0;padding-left:18px' },
            h('li', null, 'Put the files in ', h('code', null, 'reforecasts/<set id>/'), ' in your repository, never in ', h('code', null, 'forecasts/'),
              ', with a ', h('code', null, 'reforecast_id'), ' column naming the set in every row.'),
            h('li', null, 'Train each reference date\'s model on that reference date\'s files only. The real-time targets and the scored (eval) files contain the future: a model trained on them looks better on past dates than it can be.'),
            h('li', null, 'Send a set again after changing your model: the newest submission for each reference date is the one shown; earlier ones are kept.'),
            example ? h('li', null, 'The ', h('a', { href: exampleUrl }, 'example submission'), ' has a reforecast script and a workflow that runs it.') : null),
        ],
      });
    }

    const checkHost = h('div');
    if (meta.access.results_published) drawCheck(checkHost);

    mount(root,
      h('h1', { class: 'page-title' }, 'Participate'),
      h('p', { class: 'page-lead' }, github ? 'Your repository is the submission. Make a forecast file, push it, and the challenge reads it on its next run.' : 'Make a forecast file, submit it, and the challenge scores it as observations arrive.'),
      accessBanner(meta),
      h('div', { class: 'row', style: 'gap:28px' },
        h('ol', { class: 'numbered grow-3', style: 'flex:3 1 600px;min-width:0' },
          steps.map((s, i) => h('li', { id: s.id || null },
            h('h2', null, h('span', { class: 'step-n' }, i + 1), s.title), s.body))),
        h('aside', { class: 'stack', style: 'flex:2 1 380px;min-width:0' },
          checkHost,
          example ? h('section', { class: 'card' }, h('h3', null, 'Example submission'),
            h('p', { class: 'small muted', style: 'margin:0 0 8px' }, 'A complete, working repository for this challenge. Copy it, fork it or read it for the format.'),
            h('ul', { class: 'small', style: 'margin:0;padding-left:18px' },
              h('li', null, h('a', { href: exampleUrl }, example)),
              h('li', null, h('a', { href: exampleFile('forecast.py') }, 'forecast.py'), ' and ', h('a', { href: exampleFile('forecast.R') }, 'forecast.R'), ': the model, in Python and in R'),
              h('li', null, h('a', { href: exampleFile('challenge-model.yaml') }, 'challenge-model.yaml'), ': the registration file'),
              h('li', null, h('a', { href: exampleFile('check_forecast.py') }, 'check_forecast.py'), ': check a file before you push it'),
              h('li', null, h('a', { href: exampleFile('AGENTS.md') }, 'AGENTS.md'), ': for a coding assistant'),
              h('li', null, h('code', null, 'challenge score <file>'), ': score a forecast against the targets with the leaderboard\'s formulas'),
              h('li', null, h('a', { href: 'data/task.json' }, 'task.json'), ' and ', h('a', { href: 'llms.txt' }, 'llms.txt'), ': the task, for machines'))) : null,
          h('section', { class: 'card' }, h('h3', null, 'Questions?'),
            h('p', { class: 'small muted', style: 'margin:0' }, c.contact_email ? ['Email ', h('a', { href: `mailto:${c.contact_email}` }, c.contact_email), '.'] : 'See the instructions.')))));
  });
}

// A repository address in one form, so that what a person types (owner/name,
// https://host/owner/name(.git), host/owner/name) matches what the challenge
// published as the source (host/owner/name; older results: github:owner/name).
function repoKey(text) {
  let s = String(text || '').trim().toLowerCase().replace(/^https?:\/\//, '').replace(/\.git$/, '').replace(/\/+$/, '');
  if (s.startsWith('github:')) s = `github.com/${s.slice('github:'.length)}`;
  const parts = s.split('/');
  if (parts.length === 2 && !parts[0].includes('.')) s = `github.com/${s}`;
  return s;
}

// "Check my submissions": a model id or a repository, matched against the
// published results index.
function drawCheck(host) {
  const state = { query: remembered('my-model') || '', result: null, searched: false };
  const list = h('div');

  async function check() {
    const q = state.query.trim();
    remembered('my-model', q);
    state.searched = true;
    state.result = null;
    if (q) {
      const index = await data.resultsIndex();
      const entries = Object.entries(index?.results || {});
      const lower = q.toLowerCase();
      const repo = repoKey(q);
      const hit = entries.find(([name, e]) => name.toLowerCase() === lower || (e.models || []).some((m) => m.toLowerCase() === lower)
        || (e.sources || []).some((s) => repoKey(s) === repo));
      if (hit) state.result = { name: hit[0], file: await data.results(hit[0]), models: hit[1].models };
    }
    drawList();
  }

  function drawList() {
    if (!state.searched) { mount(list, h('div', { class: 'small muted', style: 'margin-top:12px' }, 'Enter a model id or your repository and press Check.')); return; }
    const r = state.result?.file;
    if (!r) { mount(list, h('div', { style: 'margin-top:12px' }, empty('Nothing has been read for that name yet. A new repository is read on the next run.'))); return; }
    const count = (s) => r.rows.filter((x) => s.includes(x.status)).length;
    mount(list, h('div', { style: 'margin-top:14px;border-top:1px solid var(--line);padding-top:14px' },
      h('div', { class: 'gap-sm', style: 'margin-bottom:10px' },
        h('span', { class: 'pill pill-ok' }, `${count(['processed', 'registered'])} processed`),
        h('span', { class: 'pill pill-bad' }, `${count(['invalid', 'registration_invalid', 'failed', 'unreadable'])} invalid`),
        h('span', { class: 'pill pill-warn' }, `${count(['skipped'])} skipped`)),
      r.rows.slice(0, 12).map((row) => h('div', { class: 'result-row' },
        h('div', { class: 'top' }, h('code', { title: row.file }, row.file), h('span', { class: `pill ${STATUS_CLASS[row.status] || 'pill-warn'}` }, row.status)),
        h('div', { class: 'small muted' }, ago(row.first_seen)),
        row.reason ? h('div', { class: 'small', style: 'margin-top:4px;color:var(--bad)' }, row.reason) : null,
        row.reason ? h('div', { class: 'small muted' }, 'Fix the code, then push a file for a new date.') : null))));
  }

  mount(host, h('section', { class: 'card', id: 'check' },
    h('h3', null, 'Check my submissions'),
    h('p', { class: 'small muted', style: 'margin:0 0 14px' }, 'See what the challenge did with each file you pushed, and why, if it refused one.'),
    h('label', { class: 'field-label', for: 'check-q' }, 'Model id or repository'),
    h('div', { style: 'display:flex;gap:8px' },
      h('input', { class: 'input mono', id: 'check-q', type: 'text', value: state.query, placeholder: 'my_model or owner/repo', style: 'flex:1 1 auto',
        onInput: (e) => { state.query = e.target.value; },
        onKeydown: (e) => { if (e.key === 'Enter') check(); } }),
      h('button', { type: 'button', class: 'btn btn-primary', onClick: check }, 'Check')),
    h('div', { class: 'small muted', style: 'margin-top:6px' }, 'The results are public: they list file names and reasons, never forecasts.'),
    list));
  drawList();
  if (state.query) check();
}
