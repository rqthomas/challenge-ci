# The dashboard's data contract

The dashboard is a Quarto site whose pages draw their charts and tables in the
browser from small JSON files. Those files are the **contract** between the
engine (R, which reads the buckets) and the pages (`inst/dashboard/js/`, which
never do). Everything below is written by `stage_dashboard_data()` into the
site's `data/` folder (`R/dashboard_data.R` builds each file).

Why it matters:

- **Private buckets work.** R reads the bucket with the challenge's key at build
  time and writes only the files below, which are public. No key is ever sent
  to a browser, and a test checks that none reaches `meta.json`.
- **The front end can change.** A different site (another static generator, a
  Node app) needs only these files. Keep the contract stable and the pages
  replaceable.

Every file has `"schema": 1`. The pages refuse a file with another version, so
a change that breaks a reader bumps `dashboard_data_schema` in
`R/dashboard_data.R` and `SCHEMA` in `inst/dashboard/js/data.js`. Adding a
field does not need a bump; readers ignore fields they do not know.

All times are UTC ISO 8601 (`2026-11-20T14:23:00Z`), dates `YYYY-MM-DD`. A
missing number is `null`. Arrays are always arrays, even with one element.
Names used in file names (`<id>`, `<site>`, `<model>`) are slugs: anything
outside `A-Za-z0-9_.-` becomes `_`.

## Files

| File | What |
|---|---|
| `meta.json` | The challenge, its variables, sites, groups, datasets and access. Entry point of every page. |
| `models.json` | Every registered or scored model, for labels and filters. |
| `leaderboard/<id>.json` | Scores of every model for one variable, by window, horizon and date. |
| `forecasts/<id>__<site>.json` | The latest forecast and a scored one at a plot site, with observations. |
| `activity.json` | The recent activity feed of the home page: newest submissions outcomes and the latest scored forecast date. |
| `targets/<id>.json` | The observations of one variable at every focal site, for the targets page. |
| `models/<model>.json` | One model's registration and the variables it has scores for. |
| `results/<name>.json`, `results/index.json` | What happened to each file a model submitted. Published unless `dashboard$publish_results: false`. |
| `reforecasts.json`, `reforecast/<id>.json` | Only for a challenge with `reforecasts`: the sets (reference dates, variables, the addresses of their files) and, per set, the leaderboard, by horizon and event, and the comparison with real time (see below). |
| `task.json`, `forecast.schema.json`, `croissant.json` | Machine-readable descriptions of the task, a forecast row and the targets, for ML pipelines and AI agents (see below). `llms.txt` is their map, at the site root. |
| `variables.csv`, `sites.csv` | Not part of the contract: inputs of the pages that build tables in R. |

`<id>` is a variable's dashboard id: `<variable>_<duration>`, for example
`temperature_P1D`.

### `meta.json`

```text
schema, updated
challenge   {id, name, url, repo, tagline, contact_email, registration_form_url,
             example_submission_repo, key_request_url, github_submissions,
             issue_registration, catalog_url, citation, citations[]}
access      {public_read, endpoint, results_published}
stats       {n_forecasts, n_models, n_active_models, n_variables, targets_start,
             targets_end, updated}
variables[] {id, variable, duration, group, theme, theme_title, priority, long_name,
             description, label, max_horizon, baseline, windows[3]}
sites[]     {site_id, site_name, latitude, longitude, groups[]}
groups[]    {name, theme, focal_sites[], plot_sites[]}
datasets[]  {id, name, about, format, urls[], public, columns[{name, type, text}]}
default_variable, menu_max_variables, leaderboard_max_horizon, min_forecasts, horizons
```

- `access.public_read` is false for a private bucket. A dataset's `public` says
  whether it can be read without a key (the results list always can: it is
  published on the site). `urls` are the HTTPS addresses in the bucket, so the
  pages can show how to read them; they carry no key.
- `variables[].baseline` is the model id skill is measured against; absent when
  the variable has none (see below). `windows` are the three leaderboard
  windows in days (7/30/90, or 90/180/365 for weekly and longer variables).
- `plot_sites` are the sites that have a `forecasts/` file.
- `variables[].priority` is the variable's place in `dashboard$priority_variables` (1 is first),
  absent for the others. `default_variable` is the id the pages open on (absent: the first
  variable). `menu_max_variables` is where the variable menu becomes two steps.

### `leaderboard/<id>.json`

```text
schema, variable, baseline?, windows[3], horizons[] (the toggle's lead times, days), updated
models   { <model_id>: {
   w {"<days>": {skill, crps, n, dates}}   one entry per window
   wh {"<horizon>": {"<days>": {...}}}     the same cells at one horizon alone, for each
                                           of `horizons`; absent when none is configured
   h {h[], skill[], crps[]}                by horizon (days), in the middle window
   t {d[], skill[], crps[]}                by forecast date, in the longest window
}}
```

- **Skill** is `1 - CRPS_forecast / CRPS_climatology`, where each CRPS is the
  mean over the forecasts (site, reference time and valid time) that both the
  model and the baseline made, so a model is compared with the baseline only
  where the baseline forecast too. (`climatology` stands for the variable's
  baseline: `weekly_climatology` for weekly variables, or
  `dashboard$skill_baseline`.) Zero is as good as the baseline, one is no error
  and a negative value is worse than the baseline. It is `null` when there is
  no baseline or no overlap. The baseline's own skill is 0.
- `crps` is the mean CRPS over all of the model's forecasts in the window, `n`
  the number of scores (site, reference time and lead time) and `dates` the
  number of distinct forecast dates (`min_forecasts` of them are needed to be
  ranked).
- The baseline is the group's `climatology` baseline for variables shorter
  than a week and its `weekly_climatology` for longer ones; set
  `dashboard$skill_baseline` to use one model for all. See `skill_baselines()`.
- `dashboard$excluded_models` removes models from the file.

### `forecasts/<id>__<site>.json`

```text
schema, variable, site_id, updated
obs   {t[], v[]}            observations at the site, the last 120 days, or as far back as the
                            earlier forecast and its horizon need (full ISO times)
sets[] {id, reference, days?, models {<model_id>: {d[], m[], l[], u[]}}}
positions[]? {key, label, position {<column>: value}, obs, sets}
```

`positions` is there only for a challenge with position columns (`key_columns`:
depths, grid cells). Each entry holds the observations and forecasts at one
position, in the same form as the top-level `obs` and `sets`, which repeat the
first entry's so a reader that knows nothing of positions still draws one.
`position` gives the values by column name (`{"z": 1.5, "z_ref": "depth_m"}`,
`{"lat": 45.1, "lon": -84.2}`), and is empty (`{}`) for a variable with no
position; `key` is stable (`z=1.5;z_ref=depth_m`, or `none`) for links and saved
choices, and `label` is for people (`1.5 m deep`). Entries are ordered by their
values, rows with no position last.

`id` is `latest` (the newest forecast made at least `settle_days` days ago,
two by default, so most models have submitted), `earlier` (the forecast every model
made exactly `days` days before the date of the update, `dashboard$earlier_forecast_days`, by
default the variable's `max_horizon`, so its whole horizon can be compared with what was
observed; left out when no forecast was made that day or it is the latest one; it replaces
`scored` when it is the same forecast) or `scored` (the newest one that is a lookback old
enough to have observations: 30 days, or a year for weekly variables). `d` is
days after `reference`, `m` the mean, and `l`, `u` the 95% interval. Long
forecasts are thinned to at most 400 points. Numbers are rounded to 4
significant digits.

### `targets/<id>.json`

```text
schema, variable, updated
sites { <site_id>: {t[], v[], positions[]?} }   every focal site of the variable's group
```

With position columns, a site also has `positions[]`, each `{key, label,
position, t[], v[]}` as for the forecast files; its own `t` and `v` are the
first position's.

All of a site's history, oldest first: `t` the times (`YYYY-MM-DD` when every
time is midnight UTC, as for daily and longer targets, otherwise full ISO
times) and `v` the observed values (4–5 significant digits). A series longer
than 4,000 points is thinned evenly, keeping its first and last points. Rows
with no observation are left out.

### `activity.json`

```text
schema, updated
events[] {type, time, ...}      newest first, at most 15
  type "submission": status, model_id?, file, reason?, source?
  type "scored":     date
```

What the home page's "Recent activity" shows. A `submission` event is one outcome
from the published submission results (see `results/`): `status` is `processed`,
`invalid`, `failed`, `unreadable`, `registered` (a repository joined) or
`registration_invalid`; `reason` is cut to 160 characters; `model_id` is missing for
a repository whose `challenge-model.yaml` cannot be read, and `source` then names it
(`github:owner/repo`). A file that was only skipped is not news and is left out, and
so are the challenge's own baseline models, which submit every day. The one `scored`
event carries the latest forecast date (`date`) that has scores. Without published
results (`dashboard$publish_results: false`) the feed has only that event; before
anything is scored it may be empty.

### `model_questions.json`

```text
schema
questions[] {key, question, answers[]?, strict, required, help?}
```

The questions of the model description, from the config's `model_questions` and the
EFI defaults: the key in `challenge-model.yaml`, the question, the valid answers
(absent for free text), whether a wrong answer is an error when a repository
registers (`strict`), whether a missing answer is reported (`required`) and how to
choose. A tool outside R, such as the example submission's `check_model.py`, reads
it to check a description against the challenge's own rules.

### `models/<model>.json` and `models.json`

A model's file has `model_id`, `registered`, `baseline`, `long_name`,
`description`, `model_type`, `code_url`, `contact_name` (only if the model
allows its contact to be public), `contact_username` and `contact_url` (for a model
described in a repository: the repository owner's user name and the address of
their page, which are public whatever the model allowed about its contact),
`labels` (the question text of the challenge's own questions in `answers`), `answers` (the registration's uncertainty
questions) and `variables` (ids it has scores for). `models.json` lists
`{model_id, long_name, model_type, baseline, variables[]}` for all of them. A
model with scores but no registration still gets a file, with `registered:
false`.

### `results/<name>.json`

`{schema, name, rows[{file, status, reason?, warnings?, first_seen, source?}]}`,
newest first, at most 50. `<name>` is a model id (or `github_<id>` for a
repository whose `challenge-model.yaml` cannot be read). `results/index.json`
maps each name to `{sources[], last, models[]}` so a visitor can look up their
repository (`github:owner/repo`) or a model id. These come from
`<forecasts_bucket>/submission_results/` (see `write_submission_results()`).
They list file names and reasons, never forecasts.

### `reforecasts.json` and `reforecast/<id>.json`

Written only when the config has `reforecasts` (`write_reforecast_data()`, `R/reforecast.R`).

```text
reforecasts.json   schema, updated,
                   sets[] {id, title, group, variables[], sites[], horizon, as_of, reference_dates[],
                           references[], events[{name, dates[]}],
                           files {train, eval, weather_forecast, weather_history, manifest},
                           results {forecasts, summaries, scores},
                           n_models}
reforecast/<id>.json
                   schema, id, title, updated, reference,
                   models[] {model_id, reference, n_reference_dates, coverage, crps, crps_interval[2], logs,
                             skill, skill_interval[2], last_submitted,
                             h {h[], crps[], skill[]},
                             realtime {skill, dates, reforecast_skill, reforecast_interval[2], flag, status, basis}},
                   events[] {event, model_id, crps, skill},
                   periods[] {period, months[], models[] (as above, without realtime)},
                   variables[] {variable, models[] (as above), events[], periods[],
                                positions[] {key, label, position, sites[], models[], events[], periods[]}},
                   explorer[] {variable, sites {<site_id>: [reference dates]}}

reforecast/<id>/<variable>__<site>__<reference date>.json    the plot of one reference date
                   id, variable, site_id, reference_date, updated,
                   obs {t[], v[]}, models {<model_id>: {d[], m[], l[], u[]}},
                   positions[] {key, label, position, obs, models}
```

- `files` are folder addresses: each kind is a dataset partitioned by `reference_date`.
- `results` are folder addresses of what models submitted: each a dataset partitioned by `model_id`,
  then `reference_date`, one file per submission.
- `models` are each model's latest forecast of each cell (reference date, site, position, time: a model
  submitted in several files, such as shards, keeps them all), complete entries (`coverage` 1, shown on the page as
  Completeness) first,
  then by `crps`. `variables` has the same leaderboard for each of the set's variables (coverage and scores
  against that variable's cells only, so a model of one variable ranks fully on it); the top-level
  `models` and `events` are over all of the set's variables together. The page shows a variable's
  leaderboard, the first by default, with "All variables" as a choice. Intervals are 95% bootstrap intervals over reference dates.
- `explorer` lists the plot files there are. Each holds every model's latest forecast of each cell
  of one reference date: `d` days after the reference date, `m` the median, `l` and `u` the 2.5% and
  97.5% quantiles (from the summaries), and the observations the forecasts were scored on (`obs`, from
  the scores) from 30 days before the reference date; per position when there are positions, as the
  forecast explorer's files. The page shows the leaderboard's variable and position.
- `positions` (a variable's, when its scores are at more than one position: depth, grid cell) are
  the same leaderboard on one position's rows; `key`, `label` and `position` as in the forecast files,
  the label ending with the sites the position is at (e.g. `1.6 m deep (fcre)`). The page offers them
  as a Position filter, with "All positions", once a variable is chosen.
- `periods` are the same leaderboard on the reference dates in one three-month block of the year
  (`Dec–Feb`, `Mar–May`, `Jun–Aug`, `Sep–Nov`, named by month so they read the same in either
  hemisphere), present when the set's reference dates fall in more than one block. The page's
  "Reference dates" filter, the counterpart of the real-time leaderboard's window; the real-time
  comparison stays on the whole set.
- `realtime` is present for a model that also forecasts in real time; `flag` is `true` when its
  real-time skill is below `reforecast_interval`, absent when there is no verdict. `status` says which:
  `compared`, `few_dates` (too few real-time dates yet) or `reforecast_after_live` (every reforecast of
  the model was submitted after its first real-time forecast, so none is compared; `reforecast_skill`
  is then absent). `basis` is which reforecast was compared: `before_live` (each reference date's latest
  submission before the model's first real-time forecast) or `first_submission` (each date's first: the
  model was forecasting in real time before the set was published).

### `task.json`, `forecast.schema.json`, `croissant.json` and `llms.txt`

Written from the configuration and `meta.json` by `write_machine_readable()` (`R/machine_readable.R`), so
they say what the pages say. They are for machines: a modelling pipeline or an AI agent should be able to
take part from these files and the tools alone.

- `task.json` (`kind: "forecasting-challenge-task"`): the challenge; the `forecast` format (required
  columns, file types, families with the `parameter` names each takes, the quantile rules (`quantiles`: fewest
  and required levels, how a quantile forecast is scored and summarised), the 500 member and rows-per-file
  limits, the deadline from `settle_days`, the submission routes, the example repository, the schema's
  address); the `variables` (duration, `max_horizon_days`, skill baseline, leaderboard windows); the `sites`;
  the `data` addresses (each group's targets as parquet and CSV, and its regular grid and dated snapshots
  when the challenge writes them; the forecasts and scores datasets; supporting data; the site list); the
  `scoring` (CRPS and log score, skill against the baseline); and the `tools` (install lines and commands).
- `forecast.schema.json`: a JSON Schema (2020-12) for one forecast row read as an object: the required
  columns, the variables, durations, sites and families the challenge accepts, a variable only with its
  own duration, the position columns with their ranges and allowed values, and the refused columns.
  Rules across rows (one model and family per file, no duplicates, the maximum horizon) are in the
  descriptions; `challenge check-forecast` is the full check.
- `croissant.json`: [Croissant](https://docs.mlcommons.org/croissant/) 1.0 metadata (CC0) for each group's
  targets file and the site list, with the columns and their types and the first citation. The forecasts and
  scores, which are partitioned datasets, are in `task.json`. It was validated with `mlcroissant` by hand, not in CI.
- `llms.txt` (site root, written by `render_dashboard()` from `meta.json`): the [llms.txt](https://llmstxt.org)
  map of the above, the data, the example submission and the tools.

## The aggregate score table

The leaderboards, and every number the pages show about scores, come from one
aggregation of the bundled scores (`leaderboard_rows()`): one row per scored
forecast row, with `variable`, `model_id`, `site_id`, the position columns when
the challenge has them, `reference_datetime`, `datetime`, `horizon` (days),
`date` (the forecast date), `crps`, and the baseline's `crps_base` at the same
site, position and times (`matched` says there was one). Means are taken from
sums of these rows, so every site and every position weighs the same.

This table is the interface between scoring and the pages: another way of
scoring (for example scoring gridded forecasts as rasters) that produced rows
of this shape would feed the leaderboards with no change after it.

## Changing the contract

1. Change the builder in `R/dashboard_data.R` and its test in
   `tests/testthat/test-dashboard_data.R`.
2. Change this page.
3. Change the readers in `inst/dashboard/js/` (`data.js` loads, `board.js`
   ranks).
4. Bump the schema only if an existing reader would break.

To try a front-end change without any bucket, build a folder with
`stage_dashboard_data()` once, then `render_dashboard(cfg, data_dir = ...)`
(see `docs/developing.md`).
