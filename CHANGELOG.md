# Changelog

Each release is tagged `vX.Y.Z` and builds the base image
`ghcr.io/eco4cast/challenge-ci:vX.Y.Z`. A challenge upgrades by changing the
version in its trigger workflows (and `ci$docker_image`, if it pins one).

Minor releases only add: new config keys are optional with defaults. A release
that needs challenges to change anything is a major release, and its section
says exactly what to change.

## Unreleased

- Reforecasts page: a plot of one reference date's reforecasts, as on the forecast explorer (each
  model's median and 95% interval with the observations), by site, reference date and position; one
  data file per variable, site and reference date (`data/reforecast/<id>/`). New
  `read_reforecast_summaries()`.
- Reforecasts: a model's latest forecast is taken per cell (reference date, site, position, time), not
  per file. A model submitted in several files for a reference date (shards) was counted on one of them
  only, which lowered its completeness and changed its scores; the real-time comparison's "first
  submission" is per cell too.

- Reforecasts page: a Position filter (depth, grid cell) for a variable whose reforecasts are at
  more than one position; `data/reforecast/<id>.json` gains `variables[].positions`.

- `dashboard$horizons` takes one to six lead times (it took exactly two), for the Horizon toggle of
  the leaderboard and the reforecast leaderboards.

- Reforecasts page: the Coverage column is now Completeness, explained in plain terms; the set's
  details (reference dates, variables, files and folders) are shortened and moved below the leaderboard,
  with the folder addresses folded away. The data file is unchanged (`coverage`).

- **A submissions run that is cancelled no longer loses its results, and a large burst no longer
  hits the job's time limit.** Submission results were published only when a run finished; a run
  stopped at GitHub's 60-minute limit (VERA, 1,267 reforecast files at once) had processed and
  deleted about 1,090 files with no result published, so models that check their results to skip
  work submitted them all again. Results are now published with each batch of the record (every 25
  files), and a run takes no new file after `submissions$time_budget_minutes` (new key, default 45):
  it ends cleanly and the next run goes on (bucket files stay; a repository with files left is not
  recorded as read). A challenge with reforecast sets should raise `submissions$results_max_rows`
  (default 200): a set is hundreds of files per model.
- **The reforecast leaderboard has the real-time leaderboard's options.** Filters for variable,
  reference dates (all, or one three-month block of the year: the counterpart of the real-time window;
  `periods` in `reforecast/<id>.json`), horizon (the challenge's `horizons`, at that lead time only),
  show (all models, participants, baselines) and "my model" (shared with the real-time page). The
  table is the real-time one: rank, type, a skill bar against the reference with its interval, CRPS,
  coverage, reference dates, skill by horizon (a sparkline, where real time has its trend), real time
  and last submitted. Ranking is the real-time rule: by skill on the cells shared with the reference,
  for models with at least `min_forecasts` reference dates (it was complete coverage first, which on
  VERA left all but one model unranked); coverage is a column.
- **Reforecasts page: "not forecasting in real time" only when true.** A model whose reforecasts were
  all submitted after its first real-time forecast had no row in `reforecast_flags()` and was shown
  as not forecasting in real time. It now has one with its real-time skill and
  `status: reforecast_after_live` ("its reforecasts were made after it went live, so not compared");
  the others have `compared` or `few_dates`. `status` is in `reforecast/<id>.json`.
- **A model live before a reforecast set was published is compared on its first reforecasts.** The
  check counted only reforecasts submitted before a model's first real-time forecast, so a model that
  was already live when a set came out (every VERA model for `vera-water-2024-v1`) could never be
  compared. For such a model each reference date's first submission now counts (a later resubmission,
  which could be tuned to the scores it had seen, does not). The set's publication time is when its
  reference baselines were first scored. `basis` (`before_live` or `first_submission`) is in
  `reforecast/<id>.json` and the page's tooltip.
- **Reforecasts page: working file links.** "Files of each reference date" linked to folder addresses,
  which an object store answers with an XML error (`NoSuchKey`). It now has a reference-date menu and
  links to that date's files (`<kind>/reference_date=<d>/part-0.parquet`, `manifest/reference_date=<d>.json`);
  the submitted forecasts, summaries and scores are shown as folder addresses to open as datasets.
- **Quantile forecasts** (`family: quantile`): one row per quantile level, the level (a number in (0, 1))
  in `parameter`. Scored and summarised by score4cast (needs a score4cast with `crps_quantile()`; until the
  image has one, quantile files are `invalid` with the reason "cannot score quantile forecasts yet"). The
  CRPS is approximated from the levels (twice the pinball loss at each level, weighted by its share of
  [0, 1]; Laio and Tamea 2007, Gneiting and Ranjan 2011); there is no log score. The summaries come from
  the quantile function, linear between levels with normal tails. A file is `invalid` when a level is not
  a number in (0, 1), a forecast repeats a level, has fewer than `submissions$quantiles$min_levels`
  (default 9) levels or lacks one of `submissions$quantiles$required_levels` (default `[0.5]`), or its
  values decrease as the level increases (`quantile_problems()`). Rows with `family = quantile` in the
  scores are the ones with an approximated CRPS; the leaderboard ranks them with the others, with an
  empty log score. `challenge check-forecast` applies the same rules, `challenge score` the same CRPS
  (shared cases in `tools/fixtures/score_cases.yaml`), and `task.json`, the forecast schema and the
  How-to-forecast page describe the family.
- **Reforecast summaries.** Each reforecast submission now also gets a summaries file (mean, median,
  sd and interval ends of every row, as real time's `summarize_submission()`), beside its forecast
  and scores files, in `<summaries_bucket>-reforecast/`, or `<forecasts_bucket>-reforecast-summaries/`
  when the summaries are in the forecasts bucket (the default), so they never land on the forecast
  files. The scores files keep only rows with an observation; the summaries have every row.
  `reforecasts.json` lists the three folders as `results {forecasts, summaries, scores}` and the
  Reforecasts page links them. Earlier submissions have none until summarised once (the VERA
  repository's `migrate-reforecast-paths.R` does it after the move).
- **Reforecasts say "reference date", not "origin"**, as the config (`reference_dates`) and the
  forecasts (`reference_datetime`) do. The published folders are `reference_date=<date>/` (were
  `origin=<date>/`) in the package, forecast and score trees; a manifest's date is `reference_date`;
  `reforecasts.json` has `reference_dates[]` per set and `n_reference_dates` per model; the CLI takes
  `challenge reforecast get ID --reference-date DATE`; R arguments and result columns are
  `reference_date(s)` (`build_reforecast()`, `refresh_reforecast_files()`, `reforecast_url()`,
  `reforecast_split()`, `reforecast_get()`). `--origin` and Python's `reforecast.origins()` still
  work. **A challenge with published reforecasts must move them** once, right after upgrading (a
  one-off script renames the folders and rewrites the manifests; see the VERA repository's
  `migrate-reforecast-paths.R`).
- **Reforecasts on the dashboard pages.** The Participate page has an optional step for a challenge with
  reforecast sets (what they are, the commands, the rules: `reforecasts/<id>/`, a `reforecast_id` column,
  train on an origin's files only), and the Reforecasts page opens with "About reforecasts": a test bed before
  real time, the same data a forecaster had then, scored by the challenge but not verified (so not the
  evaluation of record), and
  checked against real time.
- **Add a baseline to a reforecast set already built.** `rewrite: baselines` (stage `reforecast build <id>
  rebuild baselines`) runs the set's `references` again on each origin's frozen train file and scores them on
  its eval file, without rewriting the packages: add the baseline to `references` first.
- **Focal vertical positions in a reforecast set.** Optional `positions` in a `reforecasts` entry lists the
  positions it is about, each a `z` with its `z_ref`, optionally for one `site_id` or `variable` (VERA's focal
  depths: `{z: 1.6, z_ref: depth_m, site_id: fcre}`, `{z: 1.5, z_ref: depth_m, site_id: bvre}`). The train and
  eval files, the baselines, the scores and submissions keep only those rows (and rows with no position); the
  config check reports a wrong entry. `reforecast_at_positions()`; `challenge reforecast check` applies it too.
- **A reforecast's weather history is the whole past.** Each origin's `weather_history` file now holds the
  published GEFS analysis from the set's `train_from` (or the `weather` stage's `analysis_start`) up to the
  origin, not only the last year, so a model can train on every year of targets with matching weather.
  `weather_history_days` is now an optional cap. To apply it to a set already built without changing its
  train or eval files or any score, run the `reforecast` workflow with `rebuild` and `rewrite: weather_history`
  (new `refresh_reforecast_files()`; stage `reforecast build <id> rebuild weather_history`).
- **The dashboard's scripts have versioned addresses.** Each page's head has an import map giving every
  module of `js/` an address with a hash of its content (`js/data.js?v=…`), and `shell.js` its own, so a
  browser never runs a new page module with an old shared one from its cache (GitHub Pages lets browsers keep
  files ten minutes: after a release a page could fail with "data.reforecasts is not a function" until then).
  `version_scripts()`, run by `write_dashboard_shell()`. Nothing to change in a challenge.
- The Reforecasts tab comes right after Forecasts.
- **Reforecasts: a test bed before real time.** A new optional `reforecasts` block lists sets of past
  dates (origins). The new `reforecast` stage (manual workflow, trigger `inst/workflows/reforecast.yaml`)
  builds, for each origin, a frozen package in `<targets_bucket>-reforecast/`: `train` (targets known at
  the origin), `eval` (the observations scored), `weather_forecast` (the GEFS run initialised then, from
  the `weather` stage's datasets), `weather_history` and a manifest; and scores the set's reference
  baselines on it. The training cut is `latency` (new per-variable `group_vars$<v>$latency_days`),
  `snapshot` or `auto` (`reforecast_split()`). Teams submit files under `reforecasts/<id>/` in their
  repositories (`reforecast_path` in `challenge-model.yaml`), each row with a `reforecast_id` column naming
  the set (required, on both routes); the submissions stage keeps those apart from
  real time and scores them on arrival into `<forecasts_bucket>-reforecast/` and `<scores_bucket>-reforecast/`
  (results gain a `stream` column). The dashboard gets a Reforecasts page (only with the block): coverage,
  CRPS and skill with intervals, events, and a flag when a model's real-time skill falls below the skill
  of the reforecasts it submitted before going live (`summarize_reforecast()`, `reforecast_flags()`).
  Tools: `challenge reforecast tasks|get|score`, R `reforecast_get()`, `reforecast_score()`. `run_baseline()`
  takes a `reference_date`.
  Through the bucket too: a key under `reforecasts/<id>/` in the submissions bucket is a reforecast of
  that set (`reforecast_key()`), and `challenge submit FILE --reforecast <id>` (R: `submit_forecast(...,
  reforecast = )`) checks a file against the set and uploads it there. `challenge reforecast check FILES` checks reforecast
  files against their set (the folder `reforecasts/<id>/`), and the `_check-submission.yaml` workflow runs it on
  changed files under `reforecasts/` (new input `reforecasts_folder`).
- **Real-time lateness guard.** Optional `submissions$max_late_days` drops real-time rows whose reference
  date is that many days before they are published, so a back-dated forecast is not scored as real time;
  `challenge check-forecast` reports them. Not set: no change.

- **`columns: weather`** for a `supporting_data` entry: the Data page describes the `weather` stage's
  GEFS datasets with their own columns (`site_id, latitude, longitude, [reference_datetime,] datetime,
  family, parameter, variable, prediction`). `columns: forecasts` listed submission columns these files
  do not have.
- **`challenge check-model` refuses a key given twice** in one model (or block), as the registration
  does ("Duplicate map key"). It used to keep the last one silently, so a file passed the check and was
  then refused.
- **Local scoring and published results for modellers.** `score_forecast(forecast, targets, cfg)` scores a
  forecast in memory with the code the `score` stage runs (intake rules, maximum horizon, positions, then
  `score_rows()`), and `summarize_scores(scores, reference, by)` gives means and skill against a reference
  model with the leaderboard's formula. The submitting tools gain `challenge score FILE [--targets URL]
  [--reference MODEL_ID] [--by-horizon] [--out FILE]` (pure NumPy: sample/ensemble, normal, lognormal,
  uniform, logistic, exponential and bernoulli; matches score4cast to 1e-9 on the shared cases in
  `tools/fixtures/score_cases.yaml`, and reproduced published NEON scores to 1e-14) and
  `challenge read-results forecasts|scores` (also `challenge_tools.results.read_forecasts()` and
  `read_scores()`, and R's `read_forecasts()`, `read_scores()` and `score_forecast()`): the published
  datasets filtered by project, duration, variable, model, site and reference dates before download. New
  addresses `forecasts_url` and `scores_url` (`settings.url()`, `challenge_url()`), found from
  `forecasts_bucket` and `scores_bucket`.
- **ML model questions.** Six optional, non-strict questions in the default model description:
  `training_period`, `inputs`, `trained_on_forecast_sites`, `pretrained_model`, `weights_url` and
  `uses_other_forecasts`. They are accepted in `challenge-model.yaml`, shown on the model page, listed on the
  Instructions page and checked by `challenge check-model`. A challenge that words its registration form
  differently can set their text in `catalog_config$registration_columns`.
- **Machine-readable description of the challenge.** The dashboard build writes `data/task.json` (variables,
  horizons, sites, format, deadline, data addresses, scoring, tools), `data/forecast.schema.json` (a JSON
  Schema for one forecast row, from the configuration), `data/croissant.json` (Croissant 1.0 metadata for the
  targets, validated with `mlcroissant`) and `llms.txt` at the site root. New `task_json()`,
  `forecast_json_schema()`, `croissant_json()`, `llms_txt()`, `write_machine_readable()` and
  `forecast_families()`. Nothing to change in a challenge.

- `weather`: short gaps in the GEFS analysis (the dataset has some, e.g. no radiation or cloud cover at 03 and 06 UTC on three days of 2019) are filled by interpolating in time, up to the new `weather$fill_gap_hours` (default 12), and logged; longer gaps still fail. A variable the analysis lacks for a whole year (relative humidity before 2020) is left out with a warning instead of silently. Merging into a published year drops rows whose variable is no longer published under that name (files written before the renaming are cleaned up when their year is run again).
- `weather` files use FLARE's gefs4cast variable names and units (CF names; `air_temperature` in K, `relative_humidity` and the new `cloud_area_fraction` 0-1), so code written for the gefs4cast stage files reads them, but with the wind components the right way round (gefs4cast's stage files, and the engine's own NEON stage 2, label the northward wind `eastward_wind` and the reverse). The forecast now starts at hour 0 (841 hours a run, like stage 2), and `parameter` is a double as there. Tools: `--with-start` (`with_start = TRUE` in R) for the hourly forecast; cloud cover and radiation converted from GEFS's 6-hour windows are kept within their range (they overshot by a few percent).
- `weather` backfills run in parallel chunks: the workflow splits `from`–`to` into jobs of `chunk_months` months of forecast runs (default 6, 4 at a time) plus one analysis job, so a backfill of the whole archive stays inside GitHub's 6-hour job limit. New `kind` input (and `run_weather(kind =)`, stage `weather [forecast|analysis] [from to]`) runs one product. Triggers: copy the new `kind` and `chunk_months` inputs from `inst/workflows/weather.yaml`.
- New `weather` stage (`_weather.yaml`, trigger `inst/workflows/weather.yaml`): NOAA GEFS from dynamical.org at the sites in the config's new `weather` block, published hourly as two partitioned supporting datasets in the EFI long format: `gefs-forecast` (each 00 UTC run of the 35-day forecast, 31 members, partitioned by `reference_date`) and `gefs-analysis` (partitioned by `year`, updated daily with a 7-day overlap). It catches up missing runs and backfills with `from`/`to`. The engine image now includes the tools' Python package (`PYTHON=/opt/tools/bin/python`).
- Supporting data can be partitioned: `write_supporting_partitions()` and `read_supporting_partition()`, and `partition` and `columns` keys in `supporting_data` entries (the Data page shows the folder and how to open it).
- Tools: `challenge weather history|forecast --hourly` (and `hourly = TRUE` in R) give hourly values made from the native 3-/6-hourly steps: instant variables interpolated, averages kept over their step (radiation and cloud cover first turned from GEFS's alternating 3-/6-hour windows into step averages), short-wave shaped by the sun's angle. The daily values of radiation and cloud cover still average the windows as given; see the module's help.

- Parallel uploads no longer fail with "Error in the HTTP2 framing layer", "bad record mac" or "Broken pipe". `remote_put_dir()` forks upload workers after listing the remote folder, and curl's shared connection pool handed every worker the parent's open connection, so several processes wrote to one TLS socket. Forked workers now use their own connections (`options(curl_interrupt = FALSE)` in the child). Those TLS errors also count as transient, so a file that still hits one is retried instead of failing the submission.

- Docs: the registration issue form's label `register-repo` must exist in the challenge repository (GitHub adds a form's labels only if they exist); without it the registration workflow is skipped without a message.

- Instructions page: how to split a forecast over several files when it is too large (by variable, never within one variable).

- The workflows use Node 24 versions of the GitHub actions (`actions/checkout@v6`, `setup-python@v6`, `upload-artifact@v6`, `docker/login-action@v4`, `setup-buildx-action@v4`, `build-push-action@v7`), which ends the "Node.js 20 is deprecated" warning on every job. Challenge repositories get it by taking the release; their own copies of the example workflows (the example submission, the models repository) are updated too.

- Dashboard: `dashboard$default_variable` (the variable the pages open on, instead of the first in the list), `dashboard$priority_variables` (listed first under "Featured") and `dashboard$menu_max_variables`. With more than 20 variables (default) the variable menu is two steps, a theme and then a variable in it, the home page's "What to forecast" lists the featured variables or one line per theme, the Data page groups the variables by theme (collapsed), and a model page with many variables uses the menu and reads each leaderboard when its variable is chosen. Adds `priority`, `default_variable` and `menu_max_variables` to `meta.json`.

- The stages no longer print duckdb's "keeps downloaded extensions and secrets in a temporary directory" message (duckdb >= 2.0). The package chooses the per-session temporary directory itself when the session is non-interactive and `duckdb.home` and `DUCKDB_R_HOME` are unset.

- The dashboard no longer fails on a variable and site with no observations or forecasts yet (a new challenge, or a site that does not measure the variable): `forecast_json()` crashed with "subscript out of bounds".

- Docs: building your own challenge image (the Write role on the package, `packages: read` for jobs, rebuilding after an engine release).

- The register job (`_register.yaml`) and the dashboard, catalog, pipeline and register triggers ask for `packages: read` as well as `contents: write`. Setting `permissions:` removes every other default, so the job could not pull a challenge's own image from ghcr.io (403). Existing challenges add the line to those three triggers.

- Scoring works when the scratch folder is in the main bucket. `duckdb_connect()` no longer lets an anonymous secret share a scope with a credentialed one (duckdb used the anonymous one for the scratch write: "No credentials are provided").

- Baselines see only the observations before their reference date. A run for a past date (a
  backfill) used later ones: the random walk started from the newest observation, past the
  forecast's own dates.
- The dashboard workflow creates the `gh-pages` branch on its first publish (an orphan branch
  with `.nojekyll`); before, it failed until the branch was made by hand. GitHub Pages must still
  be turned on once in Settings → Pages; the run says so when it creates the branch.
- **Replace your trigger workflows** (copy them again from `inst/workflows/`, keeping your
  schedules): they now pass each secret by name instead of `secrets: inherit`, and the engine's
  reusable workflows declare the secrets they read. GitHub passes inherited secrets only within
  one organization, so a challenge in another organization than the engine got none, silently
  (every key empty). The update-engine workflow changes only the versions, so it cannot make
  this change; triggers that keep `secrets: inherit` still work for a challenge in the engine's
  own organization. Each value passed to the targets scripts through `ci$targets_secrets` is
  also masked in the logs.
- The secrets named in `ci$targets_secrets` reach the engine in the trigger's `CHALLENGE_SECRETS`,
  a JSON object built from each one (see "Running a challenge" in operations.md), for example
  `${{ format('{{"EDI_ACCESS_KEY":{0}}}', toJSON(secrets.EDI_ACCESS_KEY)) }}`. Passing all of a
  repository's secrets (`toJSON(secrets)`, as rc.4's triggers did) is held by GitHub for approval.
- `check_targets()` refuses targets of a day or longer that are not at 00:00 UTC: forecasts are dated
  at the start of the day, so such a target never matched (VERA's v1 `MOM_binary_sample` had a row
  per CTD cast). The `persistence_rw` and `mean` baselines average several rows on one day instead
  of stopping, which stopped the baseline for every variable of the group.
- A baseline in a group's `baselines` list without `schedule` runs daily, and without `method` uses
  the method named like its `model_id`, as in the `group_vars` form. Before, the check stopped with
  an R error and the baselines workflow skipped it.
- **A challenge's own secrets reach its targets scripts:** list their names in
  `ci$targets_secrets` (e.g. `[EDI_ACCESS_KEY]`), and the targets workflow makes each repository
  secret of that name an environment variable of the scripts (`export_secrets()`). The engine no
  longer needs a release for a new data source's key. `NEON_TOKEN` is still passed as before.
- The workflows' list of groups with daily baselines counts a baseline in a group's `baselines`
  list without `schedule` as daily.

**Breaking for the main store's key:** the secrets and environment variables that
held it are renamed from `OSN_KEY` and `OSN_SECRET` to the store-neutral
`S3_ACCESS_KEY_ID` and `S3_SECRET_ACCESS_KEY`. To upgrade a challenge, (1) add
repository secrets with the new names (the same values), (2) rename the same
variables in your `.Renviron`, and (3) if the config has its own `credentials:`
block naming the old variables, change it to the new names or delete it (the new
names are the defaults). The workflows no longer pass `OSN_KEY` or `OSN_SECRET`,
so a challenge that keeps the old secrets stops being able to reach the store.
The other stores' names (`EFI_NRP_*`, `AWS_*_SUBMISSIONS`) are unchanged.

This release is therefore a major one. Apart from the rename, every new key is
optional and the defaults keep today's behaviour.

- `rebuild_unit_record()` reads the bundled summaries as well as the not yet bundled ones;
  it read only `summaries/`, so after bundling it missed almost every unit. On NEON it
  finds 69,955 units in 71 s (a 2.4 MB file that loads in 0.2 s).
- **Ensemble summaries are computed in DuckDB**, with the same statistics as score4cast's
  (a test checks them to 1e-9): intake of a 5 million row ensemble forecast takes 19 s instead of
  200 s. Parametric families are summarised by score4cast as before.
- **Idle repositories are not cloned.** Before cloning a registered repository, the stages ask
  for its commit with `git ls-remote`; one whose files at that commit were all handled is read
  from a kept copy of its `challenge-model.yaml` instead (also by the catalog and dashboard). A
  repository that becomes private or is deleted keeps its model page from the copy, is warned
  about once, and is listed in the log after 14 days. No action is needed from a contributor who
  stops submitting. New record `<processed_submissions>_repos.csv` (`read_repo_state()`,
  `write_repo_state()`), rebuilt by cloning everything once if lost.
- **A bucket route for the organizers only.** `submissions$bucket$anonymous_access: false`
  reads and deletes bucket files with the submissions key (the default `true` keeps the
  anonymous reads and deletes that NRP's list-only key needs). `submissions$bucket$public: false`
  keeps the bucket off participants' pages (the Participate and Instructions pages describe
  repositories only) and makes the registration bot refuse `location: bucket`, so only registry
  rows a maintainer commits use it, for example the organizers' own models uploaded with
  `challenge submit`. The submissions key's environment variables may be the main store's.
- **The tools check positions and can upload to a bucket.** `challenge check-forecast` (and R's
  `check_forecast()`) applies each challenge's position rules, `rejected_columns` and
  `submissions$max_rows`, from a copy of the engine's rules file that a test keeps identical, and
  counts the position in its duplicate check; `tools/fixtures/position_cases.yaml` holds cases the
  engine and the tools must agree on. New `challenge submit FILE` (R: `submit_forecast()`) checks
  a forecast and uploads it to the challenge's submissions bucket, with the key from the
  environment variables the configuration names; it refuses a challenge that reads no bucket.
- **Breaking default: the `mean` baseline is untransformed unless told otherwise.** It always
  modelled `log(observation + 1)`; it now takes `transform` (`none`, the default, `log`, `log1p`
  or `sqrt`, one value or a mapping by variable) and `family` (`ensemble`, as before, or `normal`
  for `mu`/`sigma`), works on daily and weekly series and skips series with fewer than two
  observations. **To keep a challenge's mean baseline as it was, add `transform: log1p` to its
  `args`**: it then gives the same forecast draw for draw (a test checks this). `persistence_rw`
  also takes `transform` as one value, and both floor values outside a log's domain. In a
  challenge with position columns every baseline runs per site, variable and position.
- **Themes are optional.** A target group is the unit that makes a targets file (script, sites,
  baselines); a theme is only a label that organises variables on the dashboard and in the catalog.
  A variable can have its own `theme` (`group_vars$<v>$theme`); a group's `theme` is the default
  for its variables, and in a challenge that uses themes a group without one is its own (as
  before). New optional `themes` block for titles and thumbnails (`variable_themes()`), and
  `target_variables()` gains a `theme` column. A challenge with no themes lists its variables
  directly: the variable menus are flat and the catalog's variable collections sit directly
  under each kind. A challenge with one targets unit can list `variables:` at the top level with
  the group's settings beside them (read as the group `targets`), and needs no site column marking
  its sites. `challenge.yaml` no longer needs `theme`: the tools find the targets by `group`,
  `theme`, `variable`, or the only group (`find_target_group()`; the same rule in
  `tools/python` and `tools/r`, checked against the shared cases). A challenge whose groups are its
  themes (NEON, the template) keeps its labels: a group's own theme is titled with the group's name.
- **Supporting data: observations published but not forecast.** `write_supporting_data(data, cfg,
  name, duration)` publishes rows with the targets' columns and position rules (but variables that
  need not be configured), as parquet with a CSV copy, at
  `<supporting_data_bucket>/project_id=<id>/duration=<D>/<name>.parquet`
  (`supporting_data_url()`). List them in the new optional `supporting_data` (`{name, duration,
  description}`) and the Data page shows them. No stage reads them: they are not scored and get
  no baselines. For example a challenge's hourly profiles beside its daily targets.
- **Positions: forecasts and targets can say where they are.** New optional `key_columns` lists
  the standard position columns a challenge uses: `z`/`z_ref` (a depth or height), `lat`/`lon`,
  `x`/`y` (with a `crs`) or `i`/`j` (grid cells), with built-in rules in
  `inst/extdata/position_columns.yaml` (`builtin_position_rules()`, `position_rules()`).
  `key_column_rules` changes `digits`, `values` or `crs`; a group's `grid` describes a grid
  (GeoTIFF geotransform convention); `rejected_columns` refuses columns with a message (for
  example a v1 column). The config check reports wrong settings. Every stage carries the
  positions:
  - forecasts and targets are checked and rounded by the same rules (`apply_position_rules()`):
    pairs given together, `z_ref` required with `z` and empty without it, ranges, `lon` 0-360;
  - the targets have the position columns after `duration`, their duplicate check includes
    duration and position, and the regular grid and parquet order are per position;
  - summaries, scoring (joins match missing to missing), bundling and score merging keep each
    position apart; files written before a challenge had positions are read by column name;
  - the dashboard's forecast and targets files list `positions` (see `docs/dashboard-data.md`)
    and the Forecasts and Targets pages have a position selector; the Data and Instructions
    pages and the catalog describe the columns.
  A challenge without `key_columns` is unchanged. Also new: `submissions$max_rows` (default 5
  million, from measurements: about 6.6 GB at intake) refuses larger files. Config files now keep a bare `y` or `n` as text
  (R's YAML reader turned them into booleans, unlike Python's).
- **Bucket file names are free too.** A file in the submissions bucket no longer has to be
  named `<theme>-<YYYY-MM-DD>-<model_id>`: like a repository file, it is identified by its
  `model_id` and `reference_datetime` columns, and who may submit it (the registry's
  `location`) is checked from the `model_id` in it once it is read. A model that may not use
  the bucket is skipped and not recorded or archived, so registering it makes the file
  readable. The old name still works: it is checked before download (`min_reference_date`,
  registration), and only such a file can be in the old format (no `model_id`,
  `reference_datetime` or `duration` column) before `strict_from`.
  `submissions$known_themes_only` still needs the old name, since it chooses files by it.
- **A file is known by its name and its content.** The processed-submissions record now
  holds every file by key and SHA (a repository file's blob SHA, a bucket object's ETag,
  which the `sha` column of the record and of the published results now carries for the
  bucket). A file whose content changes under the same name, such as a `forecast.csv`
  uploaded every day, is read again; the first forecast stored for each model, reference
  date, variable and duration still wins, so only what is new is kept. Before, a processed
  or invalid file was never read again, and a bucket upload reusing a processed name was
  deleted unread. Record rows written before (no SHA) still hold their key.
  `plan_submissions()` gains `etags`.
- **A forecast can be a parquet file.** The submissions stage reads `.csv`, `.csv.gz` and
  `.parquet` forecasts, from a repository (any file name) and from the bucket
  (`<theme>-<YYYY-MM-DD>-<model_id>.parquet`). A parquet file keeps its column types; a
  `datetime` or `reference_datetime` written as text is read as in a CSV. It is read with
  DuckDB, so no new dependency. A file that cannot be read as its type (a damaged file, a
  CSV named `.parquet`) is `invalid`, with the reason, instead of stopping the file's
  processing. New `is_submission_file()`. `challenge check-forecast` and `challenge cleanup`
  read parquet forecasts too (with pyarrow, the `[parquet]` extra, which the check workflow
  installs), and the check workflow checks `.parquet` files. Date comparisons in
  `check-forecast` are now in UTC, so a typed date-time and a plain date compare. Copy the
  updated `inst/issue_forms/register-forecast-repo.yml` (it names the three types).
- Fixed: the baselines workflow failed with "Matrix vector 'group' does not contain any
  values" for a challenge that lists its baselines by variable in `group_vars` (the
  template does): the config job read only a group's own `baselines` list. It now reads
  them as `resolve_target_groups()` does (`schedule` defaults to `daily`). The baselines
  and targets jobs are skipped, not failed, when no group has anything to run (for
  example no weekly baselines on a Sunday).
- Fixed: a submissions run in which registered repositories had no new files warned
  "Could not publish the results for ...: Columns `rows_kept` and `rows_dropped` don't
  exist" and published nothing for them. Registration rows now carry the two columns
  (empty), and publishing fills in any column a row lacks.
- **`challenge-tools`: the helpers of a submitting repository are a package.** New `tools/python/` holds a
  Python package with the `challenge` command (`check-forecast`, `check-model`, `cleanup`, `settings`)
  and readers for the challenge's targets (`challenge_tools.s3.read_table`), moved out of the example
  submission, where each repository kept its own copy. They read the challenge's own rules, so one
  version serves every challenge; install a release with
  `pip install "challenge-tools[s3,parquet] @ git+https://github.com/rqthomas/challenge-ci@v0.2.0#subdirectory=tools/python"`.
  New reusable workflow `_check-submission.yaml` (the checks, on each push of a submitting repository),
  a Python tests workflow, and the release stamps the package version and the `@main` in the workflow.
  The private-bucket reader no longer fails for want of its key (the old copy did not read it).
  `challenge weather` (module `challenge_tools.weather`, the `[weather]` extra) is the example submission's
  NOAA GEFS reader from dynamical.org, moved here so every repository that uses GEFS weather shares one
  copy; its heavy dependencies (icechunk, xarray, zarr 3, pystac, Python 3.11) stay out of the base install.
- **`challengetools`: the R package of the same tools.** New `tools/r/` reads `challenge.yaml` and the
  challenge's addresses (`challenge_url()`, the same rule as the Python package) and its targets
  (`read_targets()`: parquet or CSV, public or private bucket), and runs the Python package's checks,
  clean-up and GEFS weather (`check_forecast()`, `check_model()`, `cleanup_forecasts()`,
  `weather_forecast()`), so R users do not keep copies of this code. The two packages and the engine are
  tested against the same cases (`tools/fixtures/settings_cases.yaml`); `r-tools-tests.yaml` checks it,
  and the release stamps its version. The packages sit in `tools/python/` and `tools/r/`.
- **The model description questions are the challenge's to adjust, and are checked.** New config
  `model_questions` changes the EFI questions (their text, valid `answers`, `strict`, `required`,
  `help`) or adds questions of the challenge's own (shown on the model page); the defaults are in
  `inst/extdata/model_questions.yaml` (`default_model_questions()`, `model_questions()`). A repository's
  answers are checked against them (`model_answer_problems()`): when it registers, a wrong answer to a
  strict question refuses the registration, naming the valid answers; everything else, and every
  problem when a registered repository is read, is a warning (in the model's published results), so
  existing models keep working. The dashboard publishes the questions as `data/model_questions.json`
  and the Instructions page shows them as a table (and no longer links a registration form the
  challenge does not have). `parse_challenge_model()` has a `strict` argument.
- **A model's public contact is the repository owner's user name.** For a model described in a
  git repository, the model page and the catalog name the owner's user name (`alice` for
  `github.com/alice/forecasts`, linked to `https://github.com/alice`), which the public repository
  shows anyway, whether or not the submitter allowed their own name and email to be listed
  (`public_contact`). The submitter's name (`contact_name`) is still shown only when `public_contact`
  is yes, then as well as the user name; without a `contact_name` the user name stands in for it.
  Models with no repository (registered through the form, baselines) are unchanged. The model file
  has `contact_username` and `contact_url`; the catalog item's producer is the name, else the user
  name, else the challenge. New `repo_username()` and `repo_profile_url()`.
- The example challenge (challenge-template) no longer sets `model_metadata_gsheet`,
  `example_model_id` or `dashboard$registration_form_url`: a challenge that reads git repositories
  needs none of them. They remain, optional, for challenges that take registrations through a form,
  and the docs say so.
- **Stricter model id checks at registration.** The registration bot also refuses an id that is one
  of the challenge's baselines, and one that only looks like another repository's (ids are compared
  without regard to case, `_`, `.` and `-`), naming the other; an id that already has forecasts
  published for the challenge (read from the dashboard's public `data/models.json` and
  `data/results/index.json`, so no key is needed) goes to `needs-review` like one in the registration
  form. When the registry is read, a repository cannot take a baseline's id either. Ids that were
  already registered are unaffected.
- `host_url` and `host_name`, the organisation hosting the challenge, are identity settings at the
  top of the config; the catalog takes them from there. `catalog_config$host_url` and `host_name` are
  still read when the top-level ones are not set, and the address check requests either.
- **Baselines are named by the variable.** A variable's `group_vars` entry can list its
  `baselines` as a mapping from `model_id` to settings (`method`, default the model_id; `schedule`,
  default `daily`; and the method's own, such as `transform: log`), and the group's `baselines` list is
  made from them: a model several variables list is made once for them, with the `transform`s by
  variable. A group's own `baselines` list is still read and is never replaced, so existing configs
  work unchanged. The config check reports an unknown method or schedule and variables that disagree
  about a shared baseline.
- **Citations are one list.** New top-level `citations`: one formatted reference per entry. The
  dashboard shows them (home page and Data page), the catalog takes the first one's DOI as its
  `sci:doi` and `cite-as` link and lists every citation with a DOI as a publication (before, only
  the challenge's own), and the address check requests the addresses in them. `catalog_config$citation_text`,
  `citation_doi`, `citation_doi_link` and `dashboard$citations` are still read, after `citations`, so existing
  configs work unchanged; the DOI is found in the citation, so none of the three catalog keys is needed. New
  `challenge_citations()`.
- The `check` stage (the `check` workflow, on every push and pull request) also checks that the
  addresses in the config lead to a page: new `check_challenge_urls()`. A page that is not there
  (404/410), a host that does not exist, or a Google Sheet that does not exist or is not shared is an
  error; an unreachable or robot-refusing site is a warning; a private store's addresses are skipped.
  `check offline` skips it.
- The catalog's links default to the challenge's own site: `catalog_config$about_string` and
  `documentation_url` to `challenge_url`, and `about_title` and `catalog_title` to
  `challenge_long_name`, so a config need not repeat them (and cannot point them at a page that does
  not exist). The collection folders (`forecast_path`, `scores_path`, `summaries_path`,
  `targets_path`, `site_path`) were already optional and default to `forecasts`, `scores`,
  `summaries`, `targets` and `sites`; the docs now say to leave them out, and that `catalog_path` is a
  local folder name, not a repository. `bbox` defaults to the extent of the sites.
- **A target group says each thing once.** `group_vars` can be the only place a group names its
  variables: with `duration` and `max_horizon` in each entry, the group's `variable`, `duration` and
  `max_horizon` lists can be left out and are made from `group_vars`, in its order. A group with a
  `targets_script`, one duration and neither `targets_file` nor `targets_parquet_file` gets both,
  named from the challenge: `https://<endpoint>/<targets_bucket>/project_id=<id>/duration=<D>/<theme>-targets.parquet`
  and the CSV in `<targets_bucket>-csv/` with the same name ending `.csv`. Nothing a config
  spells out is changed, so existing configs read exactly as before. New `resolve_target_groups()`
  (done by `read_config()`, `config_problems()` and `target_variables()`); a tool that reads the raw
  YAML, such as the example submission, follows the same two rules.
- **A challenge needs no Google Sheet for its variables.** `read_variable_metadata()` builds
  the variables' long names, descriptions and latencies from each variable's `group_vars` entry
  (`long_name`, `description`, `latency`; the horizon comes from `max_horizon`), and
  `target_metadata_gsheet` is optional: when it is set the sheet fills in what the config leaves
  out and the config wins. The Targets page's table shows the config's `latency`. The sheet's
  `Latency` and `Horizon` columns are now `latency` and `horizon` in the staged `variables.csv`
  (the Targets page reads either). The warning for a variable with no long name now says to set
  `long_name` in `group_vars`.
- The Targets page has one time-series card per target group, with the variable chosen in it
  (buttons for up to six variables, a list for more), instead of a card per variable, so the page
  does not grow with the number of targets. A variable's file is fetched when it is first chosen.
- The forecast explorer offers the forecast made some days ago besides the latest one, so a
  forecast can be compared with what was observed over its whole horizon. New key
  `dashboard$earlier_forecast_days` (default: each variable's `max_horizon`); a variable with no
  forecast from that day has only its other forecasts. The forecast files have an `earlier` set
  (with `days`), which replaces `scored` when it is the same forecast.
- (Superseded by the top-level `citations`.) New key `dashboard$citations`: a list of further references to cite, one string each. The home
  page's citation section and the Data page show them after `catalog_config$citation_text` (web
  addresses become links); `meta.json` has them as `challenge.citations` (`citation` is still
  the first). New `dashboard_citations()` and `citations_markdown()`. A challenge's own
  `_content/home-more.qmd` keeps whatever it has.
- The Participate page links the example submission (`dashboard$example_submission_repo`): in
  step 2 and in an "Example submission" card with links to its model files, registration file,
  checker and `AGENTS.md`.
- **Targets are parquet-native.** `write_targets()` now writes each group's targets as a
  parquet file (typed, sorted by variable, site and time, zstd, with the challenge, group and
  duration in the file metadata) and a CSV of the same rows. Every stage of the engine
  (baselines, scoring, dashboard, catalog, the targets check) reads the parquet, falling back to
  the CSV for a group whose parquet is not published yet. Each kind of file has a folder tree of
  its own, so that `arrow::open_dataset(folder)` and DuckDB globs never meet a file of another
  kind: the native parquet is at `targets_parquet_file` (new optional key; by default `targets_file`
  with `.parquet`, beside the CSV, which keeps every published name), the CSV at `targets_file` (set
  it to a `.csv` name, in a tree of its own, for a plain uncompressed CSV; a `.csv.gz` name is still
  written gzipped), and the optional extras in trees named from `targets_bucket`. New `targets`
  block, both options off by default: `regular_grid` also writes `<name>-grid.parquet` to
  `<targets_bucket>-grid/` (a row for each time step of each series between its first and last
  observation, the observation empty where missing), and `snapshots: {every: daily|weekly|monthly}`
  keeps dated copies of the parquet in `<targets_bucket>-snapshots/`, partitioned by `pub_date`
  (`.../duration=P1D/pub_date=2026-11-30/<name>.parquet`). The dashboard's Data and Targets pages
  and the STAC catalog link the parquet and the CSV. Run the targets stage once after upgrading.
- New key `submissions$repos$pub_datetime` (`processed`, the default, or `commit`): the
  `pub_datetime` of a forecast read from a git repository is the time it is processed, as for the
  bucket, or, with `commit`, the time of the commit that made its current content (the processing
  time if that cannot be found or is in the future, which the file's row in the results says).
  `commit` is an option because a committer can set a commit's date. Bundling now tells forecasts
  that share a reference and publication time apart by variable and duration.
- The submissions stage runs every four hours (`23 */4 * * *`, was every two hours at
  minute 0) even when `pipeline.yaml` is used, so a forecast's `pub_datetime` is close to when
  it was made. `inst/workflows/submissions.yaml` now uses the pipeline's concurrency group
  (`pipeline`), so the two never overlap. A challenge that has the pipeline keeps the schedule
  in its `submissions.yaml`; the other stage triggers have none.
- Submissions can also be read from contributors' public git repositories (any
  host: GitHub, GitLab, Bitbucket, Codeberg, Hugging Face, or others on
  `submissions$repos$allowed_hosts`), alongside the submissions bucket:
  `submissions$repos$registry` turns it on (`submissions$github` is read as the
  old name), and contributors describe their models in `challenge-model.yaml`.
  Repositories are read with anonymous, shallow, blob-less git clones. See
  "Submissions from git repositories" in `docs/operations.md`.
- Git LFS files (everything Hugging Face stores as `*.gz` or `*.parquet`, or over
  10 MB) are fetched through the host's public LFS API and checked against their
  pointer, so a `forecast.csv.gz` in a Hugging Face repository is read like any
  other file. `openssl` is now an import.
- Every model has a repository; the registry's `location` column (`repo` or
  `bucket`) says whether its forecasts come from the repository or the
  submissions bucket. A bucket file is processed only for a model registered for
  the bucket (or a baseline); models registered for a repository cannot use it.
  Until `submissions$bucket$strict_from`, unregistered models and old-format
  bucket files are still accepted, with a note. `draft_challenge_model()` and
  `unregistered_bucket_models()` help teams move.
- File names no longer carry the theme for repository submissions: a forecast is
  identified by its `model_id` and `reference_datetime` columns, one file can
  hold several variables, and the same file can serve several challenges. Each
  challenge keeps only its own rows (variable and duration of a target group, a
  site of that group, an optional `project_id` label) and reports the rows kept
  and dropped. `duration`, `model_id`, `reference_datetime` and `site_id` are
  required columns (old bucket files are exempt until `strict_from`).
- The first forecast stored for each (model, reference date, variable, duration)
  wins, file by file; the stored units are kept in
  `<processed_submissions>_units.csv` (`rebuild_unit_record()` rebuilds it).
- The processed-submissions record now has `key`, `sha` and `status` columns and
  is written every 25 files instead of after each file; bucket files are
  deleted only after the record that lists them is written
  (`submissions$bucket$delete_processed: false` for a shared bucket). A file with
  no rows for the challenge is recorded as skipped and looked at again if it is
  edited. The published results gain `rows_kept` and `rows_dropped`, and `source`
  is now `host/owner/name`.
- Uploads and other S3 calls survive a store that answers 503 for a while (Backblaze B2
  does, now and then; an overnight baselines run was lost to one). Calls that fail with an HTTP
  500, 502, 503, 504, 429 or 408, a throttling code or a dropped connection are tried again,
  4 attempts with pauses of 15, 30 and 45 s, on top of paws's own short retries; each part of
  a multipart upload is retried alone; refusals (400, 403, 404) are not. A baselines or
  bundling item that failed this way gets one more attempt after the rest. Options
  `challengeci.s3_retries`, `challengeci.s3_retry_wait`, `challengeci.stage_retry_wait`.
  New `is_transient_s3_error()`, and `with_retry()` takes `retry_if`.
- `inst/workflows/pipeline.yaml` runs the stages as one chain (targets, baselines,
  submissions, bundling, scoring, then dashboard and catalog) from one daily
  schedule, so their order holds however late GitHub starts the run. Free runners
  start scheduled workflows 4 to 12 hours late and drop some; with independent
  schedules a forecast could miss the bundling the dashboard needed, every day.
  Use it instead of the separate schedules. See "Timing" in `docs/operations.md`.
- New `dashboard$settle_days` (default 2, as before): how many days old a forecast
  must be to be the "latest forecast". A forecast for reference date D is shown at
  the first update on day D + `settle_days`; the Participate and Instructions pages
  state the submission deadline from it, and `meta.json` has `settle_days`.
- The Targets page shows the same code for reading a target file as the Data page (R,
  Python or command line): a direct read for a public bucket, and the key from
  `S3_KEY` and `S3_SECRET` only for a private one.
- A model described in a repository's `challenge-model.yaml` is kept in the registered
  models (catalog and dashboard) even when its id contains `example_model_id`; that rule
  now applies only to models registered through the form.
- The leaderboard has a *Horizon* toggle: "All horizons" plus two lead times, in
  days, set in `dashboard$horizons` (for example `[1, 7]`). The leaderboard
  files gain `horizons` and, per model, `wh` (the window cells at each horizon);
  `meta.json` gains `horizons`. Not set: no toggle.
- The registration issue form asks for the repository (any host) and where the
  forecasts go; copy the new `inst/issue_forms/register-forecast-repo.yml`.
- The `submissions` stage publishes what happened to each file, for the bucket
  and GitHub, to `<forecasts_bucket>/submission_results/<model_id>.csv`. This
  adds files to the forecasts bucket.
- `submissions$baselines_destination: forecasts_bucket` makes the baselines
  write straight to the forecasts bucket instead of the submissions bucket
  (default `submissions_bucket`). The baselines workflow now passes the main
  store's key to the job.
- Model metadata can come from `challenge-model.yaml`: `read_registered_models()`
  combines the registration sheet with the files in the registered repositories
  (the file wins per answer), so the `catalog` stage builds model records for
  GitHub models, and `model_metadata_gsheet` may be left out of a GitHub-only
  challenge. A model id belongs to the first repository in the registry that
  lists it.
- Optional registration by GitHub issue: the `register` stage, the
  `_register.yaml` workflow, a trigger (`inst/workflows/register.yaml`) and an
  issue form (`inst/issue_forms/register-forecast-repo.yml`). A bot checks the
  repository, commits its row to the registry file and answers on the issue.
- The challenge's baseline models are registered automatically (described from
  their `method`, or by optional `long_name`, `description` and `model_type` in
  the baseline entry) unless the model id is registered already. They now appear in
  the catalog, the model metadata and the dashboard's plot of model types, which
  was empty for a challenge with no registrations. `read_registered_models()`
  gains a `baseline` column. The plot says so when no model has described its
  approach yet.
- The dashboard's instructions follow the submission method: with GitHub
  submissions the overview step, the "Submitting a forecast" heading and the
  processing text say so, and `dashboard$example_submission_repo` links a working
  example.
- The catalog no longer fails for a kind with nothing bundled yet (the `scores`
  part stopped with "Path does not exist .../scores/bundled-parquet/" before the
  first scoring run): it writes an empty collection, and the columns appear once
  data exist.
- **The MinIO client is gone.** `mc` and `minioclient` are unsupported (the MinIO
  download answers HTTP 410), so every listing, download, upload, move and delete of
  S3 objects now goes through the [paws.storage](https://github.com/paws-r/paws) R
  package: nothing is downloaded at run time and no program is installed. New
  dependency: paws.storage (>= 0.11.0); removed: minioclient and openssl. Nothing to
  change in a challenge's config. Large files upload in parts and a repeated folder
  upload sends only what changed. Removed or renamed (a challenge's scripts must
  follow):
  - `ensure_mc()` is removed, and so is the `install-mc` action (the workflows no
    longer install anything). **Targets scripts: delete the line that calls
    `minioclient::install_mc()` or `install_mc()`.**
  - `mc_connect()` is now `remote_connect()`; `mc_to_s3()` is now `remote_to_s3()`;
    `bucket_uri(scheme = "mc")` is now `bucket_uri(scheme = "remote")`. A "remote
    path" is `<alias>/<bucket>/<key>` as before.
  - New: `remote_exists()` and `remote_download()`; `remote_files()` also returns
    each file's `etag`.
- `update-engine` workflow (`_update-engine.yaml`, trigger in
  `inst/workflows/update-engine.yaml`): moves every workflow of a challenge to a
  chosen engine release, or the latest, and opens a pull request. Needs the
  secret `WORKFLOW_TOKEN`; see "Upgrading the engine" in `docs/operations.md`.
- Scoring no longer fails on a new challenge: with no bundled scores yet it scores
  everything, and with no bundled forecasts yet it finds nothing to score (it
  stopped with "No files found that match the pattern .../scores/bundled-parquet").
- The launch guide's "Set up publishing" step now gives the exact commands and
  settings for creating the `gh-pages` branch and turning on GitHub Pages, with a
  troubleshooting table.
- `public_read: false` keeps the main store private: every read the engine does
  (bundling, scoring, catalog, dashboard, baselines, the targets check) uses the
  key, and targets files are downloaded with it instead of fetched by URL. The
  dashboard workflow now receives the key (used only in this mode). The default
  `true` changes nothing. See "A private bucket" in `docs/operations.md`.
- S3 requests are signed for a region: the config's new optional `region`, or for
  a Backblaze B2 endpoint (`s3.<region>.backblazeb2.com`) the region in the
  endpoint, else `us-east-1` as before. The catalog's participant access code
  names the region when it is not the default.
- `submissions$use_bucket: false` stops reading the bucket (default `true`).
- A file that fails to be recorded no longer counts as recorded for the rest of
  the run.
- New package dependency: httr2, now installed explicitly in the base image.
- **New dashboard.** The site is rebuilt as a participant-first dashboard:
  Overview, Targets, Leaderboard, Forecasts (an explorer), Data, Participate and
  a page per model. It works for private buckets: R reads the buckets with the
  key and writes small public JSON files (the contract in
  `docs/dashboard-data.md`); the pages, plain JavaScript modules with no build
  step, read only those. Leaderboards now show skill against the climatology
  baseline (summed CRPS on the forecasts both made) as well as CRPS, over 7, 30
  and 90 days (90, 180 and 365 for weekly variables). Participants can read how
  to access each dataset (with a key when the bucket is private) and check what
  happened to each file they submitted ("Check my submissions", from the
  published submission results).
  - What a challenge has to change: nothing is required. Content partials
    (`_content/*.qmd`, `targets/<group>.md`, `img/banner.jpg`) still work.
    `dashboard$extra_pages` now takes `{href, title}` (the Bootstrap `icon` is
    ignored). The pages no longer use Bootstrap, so a challenge page that relied
    on its components needs its own styles (`challenge.css` in the content
    folder, loaded after the template's).
  - The Targets page draws each variable's observations at the focal sites in
    the browser, with the same chart as the forecast explorer (from the new
    `targets/<variable>.json` files), and its map zooms to fit the sites.
  - **The catalog can live in a branch of the challenge repository** instead of a
    repository of its own: set `catalog_config$catalog_branch` (and leave out
    `catalog_repo`). The catalog workflow creates the branch empty on its first run
    and pushes with the built-in token, so there is no catalog repository to create
    and no `CATALOG_TOKEN`; the trigger workflow needs `permissions: contents:
    write` (`inst/workflows/catalog.yaml` has it). The item links and the
    dashboard's STAC Browser link use the branch. Existing challenges change nothing:
    without `catalog_branch` the catalog is committed to the default branch of
    `catalog_repo`, as before. A validation warning appears if the catalog would
    land on the code's default branch. A large, daily-committed catalog still
    belongs in a repository of its own.
  - The home page has a "Recent activity" card (newest submission outcomes, refused
    files with the reason, repositories joining, the latest scored forecast date),
    built from a new `activity.json` file.
  - New optional keys: `dashboard$tagline`, `key_request_url`, `min_forecasts`,
    `skill_baseline`, `publish_results`.
  - The old Performance and Catalog pages are gone (replaced by Leaderboard,
    Forecasts and Data); the staged `forecasts.parquet`, `analysis.parquet`,
    `leaderboard.parquet`, `stats.json` and `model_types.csv` are no longer
    written. `render_dashboard()` takes `data_dir` to build from an
    already-staged folder.

## v0.1.0

First release, from the generalized neon4cast-ci (branch `generalize-ci`):

- the `challengeci` package, with `run_stage()` as the single entry point
  (`Rscript -e 'challengeci::run_stage()' <stage>`);
- reusable workflows for every stage (`.github/workflows/_*.yaml`) and
  trigger workflows for challenge repos (`inst/workflows/`);
- the dashboard as a template (`inst/dashboard/`) plus each challenge's
  content (`render_dashboard()`);
- `check_challenge_repo()` to check a challenge repository, and a `check`
  workflow that runs it on pull requests;
- `submissions$known_themes_only`, so challenges can share a submissions
  bucket;
- dry runs read targets written by an earlier dry run, and scoring, the
  catalog and the dashboard run for a challenge with no data yet (scoring also
  no longer fails when everything is already scored);
- drivers stages write locally and upload with mc, like every other stage, so
  their dry runs write nothing to S3 and arrow never writes to OSN;
- the base image installs the current arrow release; the arrow 20.0.0 pin is
  dropped, because it cannot compile on R 4.6.
