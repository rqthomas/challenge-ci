# Challenge configuration reference

Every challenge-specific setting lives in
[`challenge_configuration.yaml`](../challenge_configuration.yaml) at the repository
root. Code reads it with `read_config()` from the `challengeci` package (see
[developing.md](developing.md)). To use a different file, for example in tests or
when trying out a new challenge, set the environment variable `CHALLENGE_CONFIG`
to its path. [launching-a-new-challenge.md](launching-a-new-challenge.md)
walks through setting up a new challenge from scratch.

`read_config()` checks the file with `validate_config()`:

- **Errors** stop the run: a required key is missing, a duration is malformed, or
  `variable`/`duration`/`max_horizon` have different lengths.
- **Warnings** flag copies of a setting that disagree, such as a `group_vars`
  entry with a different `max_horizon` from its group.

Run `challengeci::config_problems(challengeci::read_config(validate = FALSE))` to
list every problem at once.

> **Keep changes additive.** Tools outside this repository read this file
> straight from GitHub `main`. For example, `neon4cast::forecast_output_validator()`
> and `neon4cast::submit()` read it. Add new keys freely, but do not rename or
> change the meaning of existing ones without checking those tools first.

Column key: **Req.** means `validate_config()` requires the key. **Used by** names
the stages that read it today. A stage is one of the workflows (`submissions`,
`bundling`, `scoring`, `targets`, `baselines`, `catalog`, `dashboard`, `drivers`),
`workflows` for the workflow files themselves (read with `yq`), or `pkg` for the
`challengeci` package in general.

## Identity

| Key | Req. | Description | Used by |
|---|---|---|---|
| `project_id` | yes | Short challenge id, e.g. `neon4cast`. Forms the `project_id=` partition in buckets and appears in every forecast and score row. | submissions, scoring, catalog, dashboard |
| `challenge_long_name` | | Full name, shown in the catalog and on the dashboard (and its title, unless `dashboard$title` is set). | catalog, dashboard |
| `github_repo` | | `owner/repo` of this repository. The dashboard links to it; the catalog uses it when `catalog_config$catalog_repo` is not set. | catalog, dashboard |
| `citations` | | How to cite the challenge and what it is built on: a list, one formatted reference per entry (`- "Thomas, R.Q. and C. Boettiger. 2026. ... https://doi.org/10.1002/ecs2.70682."`). The dashboard shows them on the home page (a "Citations" section) and on the Data page, with web addresses as links. The catalog takes the DOI of the first (the first `doi.org` address in it) as the catalog's DOI and `cite-as` link, and lists every citation that has a DOI as a publication. The check of the config's addresses requests the addresses in them. This is the one place to give citations; the older `catalog_config$citation_text` and `dashboard$citations` are still read, after it. | catalog, dashboard |
| `host_url`, `host_name` | | The organisation hosting the challenge: its address and its name. The catalog lists it as the host of every model. (Before, `catalog_config$host_url` and `host_name`, which are still read.) | catalog |
| `challenge_url` | | Public dashboard URL. Quarto builds the sitemap from it; the catalog links to it for models registered without a code link. | catalog, dashboard |
| `model_questions` | | Adjusts the questions a model description answers (the keys of a model in `challenge-model.yaml` after `model_id` and `path`). The defaults are the EFI registration questions (`inst/extdata/model_questions.yaml`, `?challengeci::default_model_questions`): `model_type`, `dynamic`, `has_parameters`, the sources of uncertainty and the rest, with their valid answers and how to choose. Map a key to what to change: `question` (the text), `answers` (the valid answers, **quoted**, since YAML reads a bare `No` as false; omit for free text), `strict` (a wrong answer is an error when a repository registers, not only a warning; default true for a question with answers), `required` (a missing answer is reported and recorded as Unknown) and `help` (how to choose). A key that is not an EFI question is a question of the challenge's own, shown on the model's page. The metadata record is still built from the EFI answers. A wrong answer is an error only when a repository registers; when one is read later it is a warning in the model's published results, so a model registered with other wording keeps submitting. The Instructions page shows the questions as a table and the dashboard publishes them as `data/model_questions.json`, which the example submission's check reads. | catalog, dashboard, submissions |
| `example_model_id` | | Text that marks test models, default `example`. Models registered through the form whose id contains it get no catalog entry or metadata record. (A model described in a repository's `challenge-model.yaml` is always kept.) | catalog |

## Storage

Bucket keys hold a bucket name followed by an optional prefix, such as
`bio230014-bucket01/challenges/forecasts`. In package code, build paths inside a
bucket with `bucket_uri(cfg, "<key>", ...)`. Do not paste paths together by hand.

There are four stores. A store is an S3 endpoint plus its credentials:

| Store | Endpoint key | Holds |
|---|---|---|
| `main` | `endpoint` | forecasts, scores, summaries, targets, archive, metadata |
| `submissions` | `submissions_endpoint` | raw participant uploads |
| `noaa` | `noaa_endpoint` | NOAA driver forecasts (uses the `main` credentials) |
| `scratch` | `scratch$endpoint` | temporary files written while scoring |

| Key | Req. | Description | Used by |
|---|---|---|---|
| `endpoint` | yes | Host of the `main` store, without `https://`. | all |
| `submissions_endpoint` | | Host of the `submissions` store. | submissions |
| `noaa_endpoint` | | Host of the `noaa` store. Defaults to `endpoint`. | catalog, drivers |
| `public_read` | `true` | Whether the main store's buckets (forecasts, scores, targets, metadata) can be read without a key. The engine then reads them anonymously, which lets dry runs work without secrets. Set `false` for a private store: every read uses the key (`credentials`), and the targets files are downloaded with it instead of by URL. Does not apply to the NOAA driver store. See [operations.md](operations.md#a-private-bucket). | all |
| `region` | | Region to sign S3 requests for. Only needed when the store rejects `us-east-1`; read from a Backblaze B2 endpoint (`s3.<region>.backblazeb2.com`) automatically. | all |
| `forecasts_bucket` | yes | Forecasts: `parquet/` (new), `bundled-parquet/`, `archive-parquet/` (bundled), `raw/` (every submitted file). | submissions, bundling, scoring, catalog, dashboard |
| `summaries_bucket` | | Forecast summaries: `summaries/` (new) and `bundled-summaries/`. Defaults to `forecasts_bucket`. | submissions, bundling, catalog, dashboard |
| `scores_bucket` | yes | Scores: `parquet/` and `bundled-parquet/`. | scoring, catalog, dashboard |
| `targets_bucket` | yes | Target (observation) files. | targets, scoring, dashboard |
| `submissions_bucket` | | Bucket participants upload to. | submissions |
| `archive_bucket` | | Raw copies of every processed submission. | submissions |
| `noaa_forecast_bucket` | | NOAA GEFS driver forecasts, one folder per stage. | drivers, catalog |
| `model_metadata_bucket` | | One JSON file per registered model, named `<model_id>.json`. Challenges may share it, so a model registered without answers never replaces an existing file. | catalog |
| `supporting_data_bucket` | | Observations that are not targets, such as hourly lake temperature profiles. | targets |
| `supporting_data` | | Observations published for participants but not forecast or scored, e.g. hourly profiles beside daily targets: a list of `{name, duration, description}`. A targets script writes each with `write_supporting_data(data, cfg, name, duration)` (same columns and position rules as targets; the variables need not be configured) to `<supporting_data_bucket>/project_id=<id>/duration=<D>/<name>.parquet`, with a CSV copy; the Data page lists them. Needs `supporting_data_bucket`. An entry can also have `partition` (`reference_date` or `year`): a dataset that grows every day, written with `write_supporting_partitions()` (or the `weather` stage) one file per partition at `<name>/<partition>=<value>/part-0.parquet`, only the new partitions each run; and `columns` (`targets`, the default; `forecasts` for EFI-format forecasts; or `weather` for the `weather` stage's GEFS datasets), which the Data page describes. | targets, weather, dashboard |
| `weather` | | NOAA GEFS from dynamical.org at some sites, published hourly as two partitioned supporting datasets by the `weather` stage: `sites` (site ids, required), `variables` (GEFS names; default temperature_2m, relative_humidity_2m, pressure_surface, precipitation_surface, downward short- and long-wave radiation, total_cloud_cover_atmosphere, wind_u_10m, wind_v_10m), `forecast_name` (`gefs-forecast`: each 00 UTC run of the 35-day forecast, 31 members, partitioned by `reference_date`), `analysis_name` (`gefs-analysis`: the analysis, partitioned by `year`), `horizon` (35 days), `forecast_start` (2020-10-01) and `analysis_start` (2015-01-01) for backfills, `catch_up_days` (7: missing recent runs filled in) and `overlap_days` (7: recent analysis days read again) and `fill_gap_hours` (12: gaps in the analysis up to this many hours, which the dataset itself has, are filled by interpolating in time and logged; longer ones fail the run; 0 for none). The analysis has no relative humidity before 2020; those years are published without it (with a warning). EFI long format: `site_id, latitude, longitude, [reference_datetime,] datetime, family, parameter, variable, prediction`. Published in FLARE's gefs4cast names and units (`air_temperature` in K, `relative_humidity` and `cloud_area_fraction` 0-1, `air_pressure` Pa, `precipitation_flux` kg m-2 s-1, the two radiation fluxes W m-2, `eastward_wind` and `northward_wind` m s-1, the right way round); the forecast starts at hour 0 like gefs4cast's stage 2. See `?weather_settings`. List both datasets in `supporting_data` (with `partition` and `columns: weather`) so the Data page shows them. Needs `supporting_data_bucket`. See `?run_weather`. | weather |
| `processed_submissions` | | CSV recording which submissions have been processed. It stands in for deleting them; see the comment in the config file. | submissions |
| `scratch$endpoint` | | Host of the `scratch` store. | scoring |
| `scratch$bucket` | | Scratch bucket and prefix. The `score_me`, `forecasts`, `scores` and `targets` folders under it are deleted at the start of each scoring run. | scoring |
| `credentials$<store>$key_env` | | **Name** of the environment variable holding the store's access key. Defaults: `S3_ACCESS_KEY_ID`, `AWS_ACCESS_KEY_SUBMISSIONS`, `EFI_NRP_KEY`. | pkg |
| `credentials$<store>$secret_env` | | **Name** of the environment variable holding the store's secret key. Defaults: `S3_SECRET_ACCESS_KEY`, `AWS_SECRET_ACCESS_KEY_SUBMISSIONS`, `EFI_NRP_SECRET`. | pkg |

Never put the keys themselves in the config. They come from GitHub repository
secrets, which the workflows expose as the environment variables named above.

## Submissions

| Key | Req. | Description | Used by |
|---|---|---|---|
| `submissions$exclude_patterns` | | Regular expressions. Keys in the submissions bucket that match any of them are never downloaded or recorded. NEON uses `2023` and `usgsrc4cast`. | submissions |
| `submissions$known_themes_only` | `false` | If `true`, only files named `<theme>-<YYYY-MM-DD>-<model_id>` with one of the target groups' themes are processed; every other file, freely named ones included, is left in the bucket untouched. Set it when the submissions bucket is shared with another challenge. | submissions |
| `submissions$min_reference_date` | | Forecasts whose reference date is before this (`YYYY-MM-DD`) are not stored: bucket files named for an earlier date are archived without being processed, and rows with an earlier `reference_datetime` are dropped. | submissions |
| `submissions$max_late_days` | | Real-time rows whose reference date is more than this many days before they are published are dropped, with the reason "a forecast for a past date belongs under reforecasts/". Stops a back-dated forecast from being scored as real time against observations that are already public. Not set: no check. `challenge check-forecast` reports such rows too. With `submissions$repos$pub_datetime: commit` the commit time is compared, which a committer can set. | submissions |
| `submissions$use_bucket` | `true` | Read the submissions bucket. Set `false` to take submissions only from git repositories (see `submissions$repos`); the bucket's credentials are then not needed. | submissions |
| `submissions$bucket$strict_from` | | A date (`YYYY-MM-DD`). Before it, bucket files from models that are not registered are processed (with a note to register), and old-format files (no `duration`, `model_id`, `reference_datetime` or `site_id` column) are accepted and filled in. From it, unregistered models are skipped and old-format files are invalid. Unset means the lenient rules always apply. Repository submissions are strict from the start. See [operations.md](operations.md#submissions-from-git-repositories). | submissions |
| `submissions$bucket$delete_processed` | `true` | Delete a bucket file once it is processed and in the record. Set `false` when the bucket is shared with another challenge that reads the same files, or the first challenge would delete a file before the second sees it. | submissions |
| `submissions$bucket$anonymous_access` | `true` | `true` reads and deletes bucket files anonymously and lists them with the key (a workaround for a key that can only list, as NEON's on NRP). `false` does everything with the submissions key: for a store whose key can read and delete (anonymous deletes fail on OSN). | submissions |
| `submissions$bucket$public` | `true` | `false` keeps the bucket off participants' pages: the Participate and Instructions pages describe the repository route only, and the registration bot refuses `location: bucket`. Only rows a maintainer commits to the registry use the bucket, e.g. the organizers' own models uploaded with `challenge submit`. Remove the bucket choice from the challenge's copy of the issue form too. | submissions, register, dashboard |
| `submissions$baselines_destination` | `submissions_bucket` | Where baseline forecasts go. `submissions_bucket` uploads them for the submissions stage to process like any submission. `forecasts_bucket` processes them on the spot and writes parquet, summaries and the raw copy straight to the forecasts bucket, so the baselines need only the main store's key (`S3_ACCESS_KEY_ID`) and not the submissions key. | baselines |
| `submissions$repos$registry` | | Turns on submissions from contributors' public git repositories (GitHub, GitLab, Bitbucket, Codeberg, Hugging Face, ...), read alongside the bucket. A CSV (path in the challenge repository, or URL) with one row per repository: `repo` (`owner/name` for GitHub, or `https://host/owner/name`), `location` (`repo` to read forecasts from the repository, `bucket` when forecasts go to the submissions bucket and the repository only describes the model; `repo` when missing) and `registered` (a date). Every model needs a repository with a `challenge-model.yaml`. See [operations.md](operations.md#submissions-from-git-repositories). The old name, `submissions$github`, is still read. | submissions |
| `submissions$repos$issue_registration` | `false` | Set `true` when the challenge repository has the registration issue form and workflow (see [operations.md](operations.md#submissions-from-git-repositories)); the dashboard's instructions then link to the form instead of asking participants to email. | dashboard |
| `submissions$repos$allowed_hosts` | `github.com`, `gitlab.com`, `bitbucket.org`, `codeberg.org`, `huggingface.co` | Hosts a registered repository may be on. The registry comes from public issue text, so a host that is not listed is never contacted. Add a self-hosted server here. | submissions |
| `submissions$repos$pub_datetime` | `processed` | The `pub_datetime` of a forecast read from a git repository. `processed`: the time the submissions stage processes it, as for the bucket. `commit`: the time of the commit that made the file's current content, which is closer to when the forecast was made but is set by the submitter (a commit's date can be changed), so it is not proof of when the forecast was made. If the commit time cannot be found, or is in the future, the processing time is used and the file's row in the published results says so. | submissions |
| `submissions$repos$max_file_mb` | `100` | Largest forecast file read from a repository. A larger file is reported as invalid (its size is only known once it is fetched). | submissions |
| `submissions$repos$max_files_per_repo` | `100` | Most new files read from one repository in a run (by path); the rest follow in the next runs. | submissions |
| `submissions$max_rows` | `5000000` | Most rows a submitted file may have, from any source; a larger file is `invalid`, with its row count and the limit in the reason. Reading, checking and storing a file holds it in memory: measured (`dev/size_measurements.R`) at about 6.6 GB for 5 million rows and 10.7 GB for 10 million, so the default suits a 16 GB GitHub runner; raise it for a larger runner. | submissions |
| `submissions$quantiles$min_levels` | `9` | The fewest quantile levels a quantile forecast (`family: quantile`, the level in `parameter`) may have; a file with a forecast that has fewer is `invalid`. The CRPS of a quantile forecast is approximated from its levels: within about 0.25% of the exact CRPS with 21 or 23 levels from 0.01 to 0.99, about +5% with the nine levels 0.1 to 0.9 (the default's smallest set), about -10% with five. Raise it to keep sparse quantile forecasts off the leaderboard. | submissions |
| `submissions$quantiles$required_levels` | `[0.5]` | Quantile levels every quantile forecast must include; the median by default (it is the median summary, and every quantile model predicts it). | submissions |
| `submissions$time_budget_minutes` | `45` | Minutes after which a submissions run takes no new file: it finishes the one in hand, publishes its record and results, and ends, leaving the rest for the next run (files stay in the bucket; a repository with files left is not recorded as read). Keeps a large burst (a reforecast set, a backfill) inside the job's 60-minute limit, where a cancelled run would lose its published results. | submissions |
| `submissions$results_max_rows` | `200` | Rows kept in each model's published results file (`<forecasts_bucket>/submission_results/<model_id>.csv`), which says what happened to each submitted file. | submissions |

A submission file can have any name ending in `.csv`, `.csv.gz` or `.parquet`, in the
bucket as in a repository: the forecast is identified by its `model_id` and
`reference_datetime` columns. A bucket file may still be named
`<theme>-<YYYY-MM-DD>-<model_id>`: such a name is checked before the file is read
(`min_reference_date`, the model's registration), and only such a file can be in the old
format, without the `model_id`, `reference_datetime` or `duration` columns, until
`submissions$bucket$strict_from`. With `submissions$known_themes_only`, bucket files must
use that name. A file of another type is archived to `raw/` and recorded without being
processed. A file uploaded again under the same name with new content is read again,
and only the forecasts not stored yet are kept from it.
`?challengeci::validate_forecast` lists the format rules.

## Sites

| Key | Req. | Description | Used by |
|---|---|---|---|
| `sites$metadata_url` | | URL or path of the site metadata CSV. Falls back to `catalog_config$site_metadata_url`; one of the two is required. | pkg |
| `sites$columns` | | Maps standard column names (`site_id`, `site_name`, `latitude`, `longitude`) to the file's column names. Defaults to the NEON file's names. | pkg |

`read_sites(cfg, group)` returns only the sites in a target group. Group
membership is a column of 1s in the metadata file. By default that column is
named after the group in lower case; set the group's `sites_column` to use a
different column.

## Target groups

`target_groups` maps each group name, e.g. `Aquatics`, to its settings. In package
code, use `target_variables(cfg)` to get one tidy row per variable rather than
reading the parallel arrays directly.

| Key | Req. | Description | Used by |
|---|---|---|---|
| `variable` | | Variables forecast in this group. Leave it out (with `duration` and `max_horizon`) and name each variable once in `group_vars`: the three lists are then made from `group_vars`, in its order. | all |
| `duration` | | ISO 8601 time step for each variable, parallel to `variable`: `P1D`, `P1W`, `PT30M`, ... Or `group_vars$<variable>$duration`. | all |
| `max_horizon` | | Longest accepted horizon for each variable, **in days**, parallel to `variable`. Submitted rows further ahead are dropped. Or `group_vars$<variable>$max_horizon`. | submissions |
| `targets_script` | | Script the target-generation workflow runs for this group, relative to the challenge repository's root, e.g. `challenge/targets/aquatics_targets.R`. A group without one gets no targets job. | workflows |
| `targets_large_runner` | | `true` to run the group's targets job on `ci$large_runner`. Default `false`. | workflows |
| `targets_file` | made from the challenge (a group with a `targets_script` and one duration) | Public URL of the group's targets CSV, `https://<endpoint>/<targets_bucket>-csv/project_id=<project_id>/duration=<D>/<theme>-targets.csv` when not set, on the main store's `endpoint`, ending in `.csv` (a plain file a spreadsheet opens; `.csv.gz` is still written gzipped). It is the CSV *copy* of the native parquet, and the key that names the group. Put it in a folder tree of its own (the template uses `<targets_bucket>-csv`), not beside the parquet: a CSV in a folder that is opened as a parquet dataset (`arrow::open_dataset(folder)`) makes that call fail. The targets scripts upload it through `write_targets()`. | targets, scoring, baselines, catalog |
| `targets_parquet_file` | `https://<endpoint>/<targets_bucket>/project_id=<project_id>/duration=<D>/<theme>-targets.parquet` when neither this nor `targets_file` is set; otherwise `targets_file` with `.parquet` | Public URL of the group's native parquet targets, which every stage of the engine reads. Put it under `targets_bucket` (e.g. `.../targets/project_id=P/duration=D/lakes-targets.parquet`) with nothing else in that tree: the regular grid and the snapshots are written to sibling trees named from `targets_bucket`, and need it to be there. | targets, scoring, baselines, catalog |
| `targets$regular_grid` | `false` | `true` also writes `<name>-grid.parquet`, to the tree `<targets_bucket>-grid/` (the native file's place under `targets_bucket`, in a tree of its own): every series (site and variable) has a row for each time step (the group's duration; weeks, days, hours, minutes or seconds) from its first observation to its last, with the observation null where there was none. For time series libraries that need evenly spaced data. | targets |
| `targets$snapshots$every` | `none` | `daily`, `weekly` (weeks start Monday) or `monthly` keeps dated copies of the native parquet in the tree `<targets_bucket>-snapshots/`, as `project_id=P/duration=D/pub_date=<YYYY-MM-DD>/<name>.parquet` (UTC date of the run), so opening the tree as a dataset gives every snapshot with a `pub_date` column. The first run in each day, week or month writes one. Snapshots let a model be rebuilt on the targets it was given, since targets are revised. Nothing is deleted, and each is a full copy of the file, so choose the interval by storage. `none` writes none. | targets |
| `thumbnail_link` | | Image for the group's catalog page. | catalog |
| `thumbnail_title` | | Alt text for `thumbnail_link`. | catalog |
| `focal_sites` | | Suggested starting sites, listed on the dashboard. The dashboard plots forecasts at the first `dashboard$n_plot_sites` of them. | dashboard |
| `grid` | | The group's grid, for gridded variables: `crs`, `origin` (the outer corner of the first cell: `[west edge, north edge]`), `dx` and `dy` (cell width and height, both positive) and `nx` and `ny` (columns and rows), as in a GeoTIFF's geotransform. Positions are cell centres: `origin_x + (i + 0.5) * dx` and `origin_y - (j + 0.5) * dy`. See [Positions](#positions). | pkg |
| `sites_column` | | Site metadata column marking this group's sites. Defaults to the lower-case group name. | pkg |
| `theme` | | The theme of the group's variables (a variable's own `group_vars$<variable>$theme` wins), a label that organises the variables on the dashboard and in the catalog; see [Themes](#themes). Also the prefix of the group's bucket file names when `submissions$known_themes_only` is set, and of its default targets file names (defaulting to the lower-case group name). | baselines, dashboard, catalog |
| `baselines` | | The group's baseline models, a list. See [Baselines](#baselines). | baselines |
| `group_vars` | | Per-variable catalog details, keyed by variable name. | catalog |
| `group_vars$<variable>$duration` | | Must agree with the group's `duration` entry for the variable. | catalog |
| `group_vars$<variable>$max_horizon` | | Must agree with the group's `max_horizon` entry for the variable. | catalog |
| `group_vars$<variable>$long_name` | the variable's name | The variable's long name, what the dashboard calls it and the catalog names it (`Daily_<long_name>`), e.g. `Water_temperature`. Without it (and without a sheet row) the variable's own name is used, with a warning. | dashboard, catalog |
| `group_vars$<variable>$description` | | What the variable is, shown on the Targets page and in the catalog, e.g. `Surface Mean Daily Water Temperature (Celsius)`. | dashboard, catalog |
| `group_vars$<variable>$theme` | the group's `theme` | The variable's theme; see [Themes](#themes). | dashboard, catalog |
| `group_vars$<variable>$latency_days` | | A number: days between the end of an observation's period and its appearance in the targets. The machine-readable form of `latency`, used by reforecast sets in `latency` mode to cut each reference date's training data (a set fails the config check without it). | reforecast |
| `group_vars$<variable>$latency` | | A text for the time between an observation and its appearance in the targets, e.g. `~ 3 days`, shown in the Targets page's table. | dashboard |
| `group_vars$<variable>$baselines` | | The baseline (reference) forecasts made for this variable, as a mapping from `model_id` to its settings: `method` (one of `climatology`, `weekly_climatology`, `persistence_rw`, `mean`; default the model_id), `schedule` (`daily` or `weekly`; default `daily`), and the method's own settings, e.g. `transform: log` for the random walk of a positive variable. `climatology: {}` is the daily climatology; `persistenceRW: {method: persistence_rw, transform: log}` a random walk on the logarithm. A model that several variables list is made once, for those variables (its `transform`s by variable; its other settings must agree), and one that all of them list runs on all. The dashboard's skill is measured against the variable's `climatology` (or `weekly_climatology`). The group's `baselines` list is made from these; a group can instead list `baselines` itself (below). | baselines, dashboard |
| `baselines` | | A group's baselines as a list of `{model_id, method, schedule, args}` (`schedule` defaults to `daily` and `method` to the `model_id`), `args` with `variables` (default all of the group's), `horizon` and the method's settings (`transform: {<variable>: log}`). Leave it out and name the baselines in `group_vars$<variable>$baselines`, which this list is then made from; a group that lists `baselines` does not use those. | baselines, dashboard, submissions |
| `group_vars$<variable>$var_doi` | | DOI of the paper describing this variable's forecasts, or `"None"`. | catalog |
| `group_vars$<variable>$var_citation` | | Citation for that paper, or `"None"`. | catalog |

Each variable and duration pair must appear only once across all groups.
Otherwise the horizon for that pair would be ambiguous.

## Reforecasts

Forecasts made now for past dates, using only the data and weather forecasts that existed on each
date: a test bed for a model before it forecasts in real time. See
[operations.md](operations.md#reforecasts). The Reforecasts page appears on the dashboard only when
this block has a set.

| Key | Req. | Description | Used by |
|---|---|---|---|
| `reforecasts` | | A list of reforecast sets. Each has `id` (required; letters, digits, `_`, `.`, `-`; frozen once built, so a change makes a new id such as `-v2`), `title`, `group` (default the first target group), `variables` (default the group's), `sites` (default the group's), `reference_dates` (required: a list of dates, or `from`, `to` and `every`, e.g. `P7D`), `horizon` (days; default the variables' smallest `max_horizon`), `as_of` (`latency`, the default: training rows published `latency_days` after their period ended; `snapshot`: the latest targets snapshot before each reference date, exact, an error for a reference date with none; `auto`: a snapshot where there is one, else latency), `train_from` (first date of the training rows), `truth_as_of` (the date of the targets the eval files are cut from; default the build date; an earlier date needs a snapshot), `weather_history_days` (a cap on the GEFS analysis before each reference date, in days; default none: the whole published analysis from `train_from`, or from the `weather` stage's `analysis_start`, so a model can train on every year of targets with its weather), `references` (the group's baselines run on each reference date's data as the reference models; default all of them), `positions` (focal vertical positions: a list of `{z, z_ref}`, each optionally with the `site_id` and `variable` it is for, e.g. `{z: 1.6, z_ref: depth_m, site_id: fcre}`; the train and eval files, the baselines, the scores and the submissions keep only rows at one of them, and rows with no position; default every position; needs `key_columns: [z, z_ref]`) and `events` (named lists of reference dates, `{name, dates}`, reported separately). Packages go to `<targets_bucket>-reforecast/`, forecasts, their summaries and scores to `<forecasts_bucket>-reforecast/`, `<summaries_bucket>-reforecast/` (`<forecasts_bucket>-reforecast-summaries/` when it is the forecasts bucket) and `<scores_bucket>-reforecast/`, never mixed with real time. | reforecast, submissions, dashboard |

## Positions

A forecast row and a target row are identified by project, site, time, duration and
variable, and also by a **position** when the challenge has one: a depth in a lake,
or a place on a grid. The position columns are standard, with built-in meanings and
rules (`inst/extdata/position_columns.yaml`, `?challengeci::position_rules`):

| Columns | Meaning |
|---|---|
| `z`, `z_ref` | vertical position in metres and what it is measured from (`depth_m` from the surface, `height_m` from the bottom) |
| `lat`, `lon` | latitude and longitude in decimal degrees (WGS84) |
| `x`, `y` | easting and northing in the challenge's coordinate reference system |
| `i`, `j` | grid column (from the west) and row (from the north), counted from 0 |

Each pair is given together or left empty together; a variable with no position
leaves both empty. A challenge uses at most one horizontal system (`lat`/`lon`,
`x`/`y` or `i`/`j`). For a gridded variable, `lat`/`lon` and `x`/`y` are the
centre of a cell of the group's `grid`.

| Key | Req. | Description | Used by |
|---|---|---|---|
| `key_columns` | | The position columns the challenge uses, e.g. `[z, z_ref]` or `[lat, lon]`. Default none: rows are identified without a position. | pkg |
| `key_column_rules` | | Changes to the built-in rules, by column: `digits` (numeric columns are rounded to this many decimals when targets are written and forecasts are stored, so equal positions match; defaults `z` 3, `lat`/`lon` 4, `x`/`y` 1), `values` (the allowed `z_ref` values; default `[depth_m, height_m]`) and `crs` (required for `x`/`y`, given on `x`, e.g. `x: {crs: EPSG:32617}`). | pkg |
| `rejected_columns` | | Columns a submitted file must not have, each with the message shown when it does, e.g. `depth_m: "depth_m is the v1 column; use z and z_ref"`. | submissions |

## Themes

A **target group** is the unit that makes a targets file: its script, sites,
baselines and runner. A **theme** is only a label that organises variables for
people when there are many: the dashboard's variable menus and the catalog's
collections are arranged by theme. Themes are optional; a challenge without any
lists its variables directly.

A variable's theme is its own `group_vars$<variable>$theme`, else its group's
`theme`. A theme set by one group for its own variables is titled with the
group's name, so a challenge whose groups are its themes reads as before.

| Key | Req. | Description | Used by |
|---|---|---|---|
| `themes` | | Optional display settings by theme: `themes: {<theme>: {title, thumbnail_link, thumbnail_title}}`. Without it a theme's title is its group's name (for a group's own theme) or the theme itself. | dashboard, catalog |
| `variables` | | For a challenge with one targets unit: its variables in the `group_vars` form, at the top level, with the group's settings beside them (`targets_script`, `focal_sites`, `baselines`, ...), instead of `target_groups`. They are read as one group named `targets`. Such a challenge needs no column in the site metadata marking its sites: every site is its. | pkg |

## Baselines

Each target group lists the baseline (null) models run for it. Each entry has
these fields:

| Field | Description |
|---|---|
| `model_id` | Model id the forecasts are submitted under. |
| `method` | `climatology` (day-of-year mean and sd, normal), `weekly_climatology` (ISO-week mean and sd, log-normal ensemble), `persistence_rw` (random walk, bootstrapped ensemble) or `mean` (historical mean, daily or weekly: a bootstrapped ensemble, or with `family: normal` the mean and sd as `mu`/`sigma`; untransformed unless `transform` says otherwise; until v0.2.0 it always used log(x + 1), now `transform: log1p`). |
| `schedule` | When the baseline-forecasts workflow runs it: `daily` (its daily cron) or `weekly` (its Sunday cron). |
| `long_name`, `description`, `model_type` | Optional. How the baseline is described in the catalog, the model metadata and the dashboard's plot of model types. Defaults: a name and one-line description of the method, and `Empirical`. |
| `args` | Optional. `variables` (default: all of the group's), `horizon` in days (default: their `max_horizon`), and any argument of the method's function, e.g. `transform: {chla: log}` for `persistence_rw` or `exclude_current_year: true` for `climatology`. See `?challengeci::baseline_climatology` and the related help pages. |

`transform` (for `persistence_rw` and `mean`) is `none`, `log`, `log1p` or `sqrt`: one value
for every variable, or a mapping by variable (`{chla: log}`; unlisted variables are
untransformed). Values outside a log's domain are moved just inside it first.

In a challenge with position columns (`key_columns`), every method makes one series
per site, variable and position (each depth or grid cell), and its forecast rows carry
the position.

Daily baselines are issued for today. Weekly baselines are issued for the Monday
that starts the current ISO week. Forecasts go to the submissions bucket and are
processed like any participant's, or are written straight to the forecasts bucket
(`submissions$baselines_destination`). Baselines are also registered as models
automatically, unless the model id is registered already, so they appear in the
catalog and the dashboard.

```yaml
Aquatics:
  baselines:
    - {model_id: climatology, method: climatology, schedule: daily}
    - {model_id: persistenceRW, method: persistence_rw, schedule: daily, args: {transform: {chla: log}}}
```

## NOAA forecasts

| Key | Description | Used by |
|---|---|---|
| `noaa_forecasts$noaa_forecast_groups` | Display names of the driver stages, e.g. `Stage1`. | catalog |
| `noaa_forecasts$noaa_forecast_group_paths` | Folder for each stage under `noaa_forecast_bucket`, parallel to the names. | catalog, drivers |
| `noaa_forecasts$gefs_version` | GEFS version gefs4cast downloads, e.g. `v12`. Default `v12`. | drivers |
| `noaa_forecasts$start_date` | First reference date downloaded (`YYYY-MM-DD`). Missing days after it are filled in. Default `2020-09-24`. | drivers |
| `noaa_forecasts$stage1_site_list_url` | CSV of `site_id`, `latitude`, `longitude` for the stage 1 download. Defaults to the site metadata. NEON keeps a separate list because its coordinates differ slightly and would move one site to another GEFS grid cell. | drivers |

## Model and variable metadata

| Key | Description | Used by |
|---|---|---|
| `model_metadata_gsheet` | Optional: only for a challenge that takes registrations through a Google Form; a challenge that reads git repositories needs no sheet. Google Sheet of model registrations (form responses). Must be readable by anyone with the link; it is read as a CSV export. Only rows for this `project_id` are used, one per `model_id`. | catalog |
| `target_metadata_gsheet` | Optional. A Google Sheet of variable long names, descriptions, horizons and latencies, one row per variable and duration, read the same way. The config's `group_vars` (`long_name`, `description`, `latency`; the horizon is `max_horizon`) is enough on its own and wins where both say something; the sheet fills in what the config leaves out. | catalog |

## GitHub Actions (`ci`)

The workflows read these with `yq` in `.github/workflows/_config.yaml`. See
[operations.md](operations.md) for the workflows and secrets.

| Key | Description |
|---|---|
| `ci$docker_image` | Container image every job runs in: the challenge's own image (built from `challenge/Dockerfile` by the challenge-image workflow, also tagged with the build date), or by default the engine's base image of the release the workflows use. |
| `ci$large_runner` | Self-hosted runner label for heavy jobs: scoring, stage 3 drivers, and targets groups with `targets_large_runner`. Default `ubuntu-latest`. |
| `ci$targets_secrets` | Names of the repository secrets the targets scripts need beyond the store's keys, e.g. `[EDI_ACCESS_KEY]`: the targets workflow makes each one an environment variable of the scripts (`?export_secrets`). Names only; the values stay in the repository's secrets. |
| `ci$healthchecks` | healthchecks.io ping URLs keyed by job name (`targets`, `targets-<group>`, `baselines-daily`, `baselines-weekly`, `submissions`, `bundling`, `scoring`, `drivers-stage1-2`, `drivers-stage3`, `catalog`, `dashboard`, `docker`). A job without an entry is not monitored. |

## Dashboard (`dashboard`)

These settings drive the dashboard (`?render_dashboard`). All are optional.

| Key | Description |
|---|---|
| `dashboard$title` | Site title. Defaults to `challenge_long_name`. |
| `dashboard$tagline` | The sentence under the home page's heading. A generic one is used if unset. |
| `dashboard$contact_email` | Contact address shown on the home and participation pages. |
| `dashboard$registration_form_url` | Optional. Model registration form linked from the instructions, for a challenge that does not read git repositories; a challenge that does needs none. |
| `dashboard$citations` | Older name for further entries of `citations` (below), still read, after `citations`. Prefer `citations`. | dashboard |
| `dashboard$example_submission_repo` | A GitHub repository (`owner/name`) with a working example submission. The participation page shows how to start from it when the challenge reads GitHub repositories. |
| `dashboard$key_request_url` | Where a participant asks for a read-only key when `public_read` is `false`: an issue form, a web form or a `mailto:` link. Defaults to a mail to `contact_email`. |
| `dashboard$default_variable` | The variable the home page, the forecast explorer, the leaderboard and each group's targets chart open on: a variable's name (`Temp_C_mean`) or its id (`Temp_C_mean_P1D`). Without it, the first of `priority_variables`, else the first variable (not the first in the alphabet). A link with `#variable=...` still wins. |
| `dashboard$priority_variables` | Variables that the menus list first, under **Featured**, in this order (names or ids). Also what the home page's "What to forecast" lists when there are many variables. |
| `dashboard$menu_max_variables` | Default 20. With more variables than this, the variable menu is two steps: a theme (Featured, each theme, All variables) and then the variables in it, so a long list is never shown whole. Themes (see [Themes](#themes)) are what the first step splits by. |
| `dashboard$n_plot_sites` | Sites per target group in forecast plots, taken from the group's `focal_sites`. Default 2. |
| `dashboard$leaderboard_max_horizon` | Longest horizon, in days, in the leaderboards. Default 35. |
| `dashboard$min_forecasts` | Forecast days a model needs in a leaderboard window to be ranked. Default 5. |
| `dashboard$earlier_forecast_days` | The forecast explorer offers, besides the latest forecast, the forecast made this many days ago (the forecast whose reference date is that many days before the date of the dashboard update, from every model that made one then), so a forecast can be compared with what was observed over its whole horizon. A whole number of days. Default: each variable's `max_horizon`. A variable with no forecast from that day (a weekly variable whose forecast day does not fall then, a challenge that is newer than that) has only its other forecasts. | dashboard |
| `dashboard$settle_days` | Days a forecast must be old before it can be the "latest forecast" on the Overview and the forecast explorer. A forecast for reference date D is shown by the first dashboard update on day D + `settle_days`, so submitters have until the end of day D + `settle_days` − 1 (UTC). Default 2. Set it to the number of days after its reference date that your slowest regular submitter's forecast arrives (the example submission is dated the day it is made, so the template uses the default). The Participate and Instructions pages state the deadline from it. | dashboard |
| `dashboard$horizons` | One to six lead times, in days (for example `[1, 7, 14, 30]`), for the *Horizon* toggle of the leaderboard and the reforecast leaderboards, which offers "All horizons" and these (the reforecast page shows those within the set's horizon). Choosing one ranks models on the forecasts made exactly that many days ahead (a horizon a variable has no forecasts at gives an empty leaderboard for it). Not set: no toggle. |
| `dashboard$skill_baseline` | A model id to measure skill against for every variable. Default: the group's `climatology` baseline (`weekly_climatology` for weekly variables); a variable with no such baseline is ranked by CRPS. |
| `dashboard$excluded_models` | Model ids left out of the leaderboards and plots, keyed by variable, or `all` for every variable. |
| `dashboard$publish_results` | `true` (default): publish the outcome of each submitted file (file name, status, reason) on the site, which "Check my submissions" reads. `false` hides it. |
| `dashboard$content_dir` | The challenge's dashboard content: text partials, target group descriptions, banner, `challenge.css` and extra pages. Default `challenge/dashboard`. |
| `dashboard$extra_pages` | The challenge's own pages for the navigation, after the standard ones: a list of `{href: page.qmd, title: "Title"}` (the title defaults to the file name). |

The site title, URL (`challenge_url`, which also sets the sitemap) and
repository link (`github_repo`) reach Quarto through `_challenge.yml`, and the
navigation and footer through `_header.html` and `_footer.html`, which
`render_dashboard()` writes into the build. The pages read the data described
in [dashboard-data.md](dashboard-data.md); a private bucket's key is used only
while that data is staged.

## Catalog (`catalog_config`)

These settings drive the STAC catalog built by `run_stage("catalog")`
(`run_catalog()`).

| Key | Description |
|---|---|
| `catalog_title` | Title of the link to the challenge documentation in each collection. Default: `challenge_long_name`. |
| `catalog_path` | Name of a local folder, next to this repository on the machine that runs the stage, where the catalog is written (`../<catalog_path>`). The catalog workflow clones `catalog_repo` (on `catalog_branch`) into it. It is not a repository or an address, and its name does not matter. |
| `catalog_repo` | `owner/repo` the catalog is committed to. Each model item links to its raw JSON there. Defaults to `github_repo`. A catalog of its own repository needs `CATALOG_TOKEN`; see `catalog_branch`. |
| `catalog_branch` | Branch of `catalog_repo` the catalog is committed to. Default: `main`, which suits a repository of its own. To keep the catalog in the challenge's own repository, leave out `catalog_repo` (or set it to `github_repo`) and set a branch of its own, such as `catalog`: the first run creates it empty, apart from the code, and the built-in token can push it (no `CATALOG_TOKEN`). A small catalog suits a branch; a large one, committed daily, bloats every clone of the code repository, so give it a repository. The validation warns if the catalog would land on the code's default branch. |
| `parent_catalog_url` | Catalog that lists this one as a child. Optional; without it the root catalog has no parent link. |
| `site_columns_file` | CSV (`column`, `description`) describing the site metadata columns, for the sites collection. Optional. |
| `registration_columns` | Optional. Overrides the registration form questions the catalog reads, as `short_name: "Question text"`; see `?registration_columns` for the short names and defaults. |
| `variable_metadata_columns` | Optional. Overrides the column names read from `target_metadata_gsheet`, if one is set (`long_name`, `variable`, `description`, `duration`). |
| `duration_labels` | Optional. Readable names for durations in catalog folder names, e.g. `P1M: Monthly`. `P1D`, `PT1H`, `PT30M` and `P1W` have defaults. |
| `forecast_path`, `scores_path`, `summaries_path`, `targets_path`, `noaa_path`, `site_path` | Optional. The folder of each collection inside the catalog; the defaults, `forecasts`, `scores`, `summaries`, `targets`, `noaa_forecasts` and `sites`, are what nearly every challenge wants, so leave these out. (A value that starts with `<catalog_path>/`, as older configs wrote it, has that part dropped.) |
| `about_string`, `about_title` | Link to the challenge documentation, and its title. Default: `challenge_url` and `challenge_long_name`. |
| `documentation_url` | Challenge documentation site. Default: `challenge_url`. |
| `forecasts_thumbnail`, `scores_thumbnail`, `summaries_thumbnail`, `targets_thumbnail`, `noaa_thumbnail`, `site_thumbnail` | Image for each collection. |
| `forecasts_thumbnail_title`, `scores_thumbnail_title`, `summaries_thumbnail_title`, `targets_thumbnail_title`, `noaa_thumbnail_title`, `site_thumbnail_title` | Alt text for each image. |
| `host_url`, `host_name` | Older place for the organisation hosting the challenge, still read when the top-level `host_url` and `host_name` are not set. |
| `bbox` | Bounding box: `max_lat`, `min_lat`, `max_lon`, `min_lon`. Default: the extent of the sites in the site metadata. |
| `site_type` | GeoJSON geometry type for the sites, e.g. `MultiPoint`. |
| `site_metadata_url` | Site metadata CSV. Kept for the catalog and external tools; new code uses `sites$metadata_url`. |
| `citation_doi`, `citation_doi_link`, `citation_text` | Older settings for the challenge's citation, still read: `citation_text` is added to `citations` (after them), and `citation_doi` and `citation_doi_link` replace the DOI the catalog takes from the first citation. Prefer `citations`, which needs none of them. |

## Not in the config

GitHub reads cron schedules from the workflow files before any code runs, so they
cannot come from the config. Set them in `.github/workflows/*.yaml`; the
baselines workflow also uses its weekly cron string to tell the two schedules
apart. Secrets are GitHub repository secrets, listed in
[operations.md](operations.md).
