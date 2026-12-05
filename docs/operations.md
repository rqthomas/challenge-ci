# Running a challenge

A challenge repository runs each stage with a short trigger workflow, copied
from the engine's `inst/workflows/`, that calls the engine's reusable workflow
at a released version:

```yaml
jobs:
  run:
    uses: eco4cast/challenge-ci/.github/workflows/_scoring.yaml@v0.2.0
    with:
      dry_run: ${{ inputs.dry_run || false }}
    secrets:
      EFI_NRP_KEY: ${{ secrets.EFI_NRP_KEY }}
      EFI_NRP_SECRET: ${{ secrets.EFI_NRP_SECRET }}
      S3_ACCESS_KEY_ID: ${{ secrets.S3_ACCESS_KEY_ID }}
      S3_SECRET_ACCESS_KEY: ${{ secrets.S3_SECRET_ACCESS_KEY }}
```

The trigger names each secret the reusable workflow declares (`on.workflow_call.secrets`)
rather than using `secrets: inherit`: GitHub passes inherited secrets only to reusable
workflows of the caller's own organization or enterprise, so a challenge in another
organization than the engine (VERA's `LTREB-reservoirs` calling `eco4cast/challenge-ci`)
would get none, without an error. A secret the repository does not have arrives empty. The
secrets a challenge's targets scripts need (`ci$targets_secrets`) go in one more secret of the
targets trigger (and of the pipeline's targets job), `CHALLENGE_SECRETS`, a JSON object built
from each one:

```yaml
      CHALLENGE_SECRETS: ${{ format('{{"EDI_ACCESS_KEY":{0}}}', toJSON(secrets.EDI_ACCESS_KEY)) }}
```

(`toJSON()` quotes the value; two keys are `'{{"A":{0},"B":{1}}}'` with two arguments.) Passing
the whole `secrets` context instead, `toJSON(secrets)`, makes GitHub hold the run for a manual
approval when the engine is in another organization.

The reusable workflow reads the challenge's config with `yq` (`_config.yaml`):
the container image (`ci$docker_image`, default the engine's base image of
that release), the large runner (`ci$large_runner`) and the job matrices. Its
jobs check out the challenge repository and run
`Rscript -e 'challengeci::run_stage()' <stage>` (targets jobs run the
challenge's own `targets_script`s).

## Workflows

Times are the schedules in the engine's trigger templates (UTC); each
challenge sets its own. "Large" means the self-hosted runner named by
`ci$large_runner`.

| Trigger (reusable workflow) | Schedule | Runner | Runs | Healthcheck |
|---|---|---|---|---|
| `submissions.yaml` (`_submissions.yaml`) | every 4 h (minute 23) | GitHub | `run_stage() submissions` | `submissions` |
| `update-engine.yaml` (`_update-engine.yaml`) | by hand (optional weekly) | GitHub | opens a pull request moving the workflows to a new engine release | |
| `register.yaml` (`_register.yaml`) | when a registration issue is opened or edited | GitHub | `run_stage() register` | |
| `bundling.yaml` (`_bundling.yaml`) | every 6 h | GitHub | `run_stage() bundle forecasts`, `... summaries` | `bundling` |
| `scoring.yaml` (`_scoring.yaml`) | 10:00 | large | `run_stage() score [since]` | `scoring` |
| `targets.yaml` (`_targets.yaml`) | 07:00 | GitHub, or large for groups with `targets_large_runner` | each group's `targets_script` | `targets-<group>`, then `targets` when all succeed |
| `baselines.yaml` (`_baselines.yaml`) | 20:00 daily; 01:00 Sunday weekly | GitHub | `run_stage() baselines <schedule> <group>` per group | `baselines-daily` / `baselines-weekly` when all succeed |
| `drivers_stage1_2.yaml` (`_drivers_stage1_2.yaml`) | 05:00 | GitHub | `run_stage() drivers-stage1-2` | `drivers-stage1-2` |
| `drivers_stage3.yaml` (`_drivers_stage3.yaml`) | 23:00 | large | `run_stage() drivers-stage3 [rebuild]` | `drivers-stage3` |
| `catalog.yaml` (`_catalog.yaml`) | 23:00 | GitHub | `run_stage() catalog`, then commits to `catalog_config$catalog_repo` (on `catalog_config$catalog_branch`) | `catalog` |
| `dashboard.yaml` (`_dashboard.yaml`) | 08:00 | GitHub | `run_stage() dashboard`, publishes to the challenge's `gh-pages` | `dashboard` |
| `pipeline.yaml` (the stages above, chained) | 03:17 daily | as each stage | targets, baselines (weekly ones on Sunday), submissions, bundling, scoring, then dashboard and catalog, in that order (submissions also runs on its own, above) | each stage's own |
| `docker.yaml` (`_docker.yaml`) | Sunday 00:00 | GitHub | builds `challenge/Dockerfile` as `ci$docker_image` | `docker` |
| `check.yaml` (`_check.yaml`) | pull requests and pushes | GitHub | `run_stage() check`: the config, the files it names, and that the addresses in it lead to a page | — |

The engine repository runs its own: `package-tests.yaml` (tests and R CMD
check on pull requests), `docker.yaml` (the base image
`ghcr.io/<owner>/challenge-ci:main`, on changes to `main`),
`template-check.yaml` (every stage of `challenge-template` as a dry run with
the changed engine, on pull requests and nightly; repository variable
`TEMPLATE_REPO` and, while the template is private, secret `TEMPLATE_TOKEN`)
and `release.yaml` (see [developing.md](developing.md#releasing)).

Each trigger has a `concurrency` group, so a run waits for the previous one
instead of overlapping it. Each job has a `timeout-minutes` about three times
its longest recent run.

### Timing: one pipeline, and a deadline for submitters

On GitHub's free runners a scheduled workflow does not start when its cron says.
Measured on the example challenge over five days: the daily ones started 4 to 12
hours late, a workflow set to run every 6 hours ran about twice a day, one set
for every 2 hours three or four times, and some runs never happened. GitHub's
documentation says the same: scheduled runs can be delayed under load (the start
of every hour is a high-load time) and queued ones may be dropped. Each workflow
is late by a different amount, so independent schedules do not keep their order,
and the order matters here. The dashboard reads the *bundled* summaries and
scores, so a forecast reaches the "latest forecast" only after it has been
processed (submissions), bundled and then picked up by a dashboard run. If the
bundling that holds a forecast runs after the day's dashboard, the forecast
misses that dashboard, and the next day's dashboard has moved on to the next
reference date. That is how a model whose forecasts arrive a day or two after
their reference date was never shown.

`pipeline.yaml` (in `inst/workflows`) fixes the order instead of the clock. One
schedule (03:17 UTC, deliberately not on the hour) starts a single run whose jobs
wait for each other: targets, baselines (the daily ones, and on Sunday the
weekly ones), submissions, bundling, scoring, then the dashboard and the catalog.
However late the run starts, the dashboard is built from forecasts that were read
and bundled earlier in the same run. A stage that fails does not stop the ones
after it, which work with what exists; the run is marked failed. Use it instead
of the separate schedules: remove the `schedule:` from the stage triggers (they
stay for manual runs and dry runs), except `submissions.yaml`, which keeps its
own (below). A challenge with its own runners that keep time (the NEON
challenge) can keep the separate schedules.

**Submissions run every four hours as well.** A forecast's `pub_datetime` is the
time it was published. That is the time the stage processes the file, so the
stage runs on its own schedule (`23 */4 * * *`) as well as in the pipeline: a
file is stamped within about four hours of its upload or commit, instead of up
to a day. For a file in a git repository the challenge can choose the time of
its commit instead (`submissions$repos$pub_datetime: commit`, see below).
This does not disturb the order above, because reading forecasts only adds files;
bundling and the dashboard still wait for the pipeline's own submissions stage,
which usually finds nothing new. Both use the concurrency group `pipeline`, so
they never run at once (they update the same record of processed files). Two
limits: the gap is four hours on average, not exactly, because GitHub starts
scheduled runs late and drops some, so the stamp can be later than that. The
stage's healthcheck
is pinged every run, so set its period on the monitoring side to about six hours
(it was every 2 h).

**Commit time of a repository file (optional).** With
`submissions$repos$pub_datetime: commit` a repository file's `pub_datetime` is
the time it was committed, however late the stage reads it. It is off by default
because the committer sets that date: a commit can be dated any time, so it is
not proof of when a forecast was made (the processing time is the engine's own
clock). When it is on, the engine fetches a repository's history (commits and
folder listings, still no files) only when the repository has a new file, and
takes the committer date of the oldest commit in which the file's path has the
content it has now (a file edited before it was first read is dated by the
edit). If the history cannot be fetched, the commit is not found, or its date is
in the future, the processing time is used instead and the file's row in the
published results says so (`warnings`: "commit time not found ..."). Two files of
one model committed together then share a `pub_datetime`; bundling tells them
apart by variable and duration.

**The deadline for submitters is a date, not a time.** A forecast for reference
date D is shown as the latest at the first dashboard update on day
D + `dashboard$settle_days` (default 2), so it must be committed or uploaded by
the end of day D + `settle_days` − 1 (UTC). The pipeline starts after 03:17 on
that day whatever the delay, so everything committed before midnight is in it.
A forecast that misses the deadline is still stored and scored (the engine has no
lateness rule); it only is not the one on those views. The Participate and
Instructions pages state the deadline from the setting. Choose `settle_days`
as the number of days after its reference date that your slowest regular
submitter's forecast arrives: a submitter whose forecasts arrive 1 to 2 days
late needs 3. (The example submission is dated the day it is made, from the previous day's
weather run, so it needs only the default.)

**What submitters should do.** Time the forecast job by when its inputs are ready, not
by the clock, and run it twice a day at minutes that are not 0. GitHub starts a
scheduled run late, never early, so the first run only has to be later than the
inputs. Find when they are ready: the example submission reads a weather dataset
that is updated once a day at about 06:45 UTC (the history of its Icechunk
repository shows it: 06:39 to 06:47 over a week), and the update completes the
previous day's run, so it runs at 07:47 and 11:47 UTC. A delayed run still finishes
before the deadline, and the second covers a run GitHub dropped. The job must be
safe to repeat, and must end quietly, without failing, when its inputs are not
ready; a second run that writes the same file changes nothing, and a different
file for the same model, reference date, variable and duration is dropped (the
first wins).

### Healthchecks

The last step of a job pings the URL under its name in `ci$healthchecks`
(through `ping_healthcheck()`), so a ping means the job succeeded. A job with
no URL in the config is simply not monitored; add one to start monitoring it.

### The address check

The `check` workflow, on every push and pull request, also requests each address
in the config (`check_challenge_urls()`): `challenge_url`, the catalog's about,
documentation and host links, the DOI links and any address written in the
citations, the thumbnails, the registration form, the Google Sheets, the
repositories named in the config, and, when the store is public, the targets
files. Addresses on a private main store are skipped. A page that is not there
(404 or 410), a host that does not exist, or a Google Sheet that does not exist
or is not shared with anyone who has the link, is an **error** and fails the
run. A site that cannot be reached, refuses a robot (401, 403, 429) or has a
server error is a **warning**, so a third party's outage does not stop a push,
and a targets file that is not published yet (before the first targets run) is a
warning too. A DOI is checked at doi.org (a 302 means it is registered), not at
the publisher. With no network, one warning says nothing was checked. Run
`Rscript -e 'challengeci::run_stage()' check offline` to skip it.

## Tools for submitting repositories

A repository that submits forecasts needs a few helpers: check a forecast file before a push,
check the model description in `challenge-model.yaml`, delete forecast files the challenge has
processed, read the challenge's targets, and read the NOAA GEFS weather a model is driven by
(`challenge weather`, from dynamical.org, the `[weather]` extra: it needs Python 3.11 or newer and is kept out
of the base install). They are the same for every submitting repository and
every challenge, so they are a Python package here (`tools/python/`, `challenge-tools`), not scripts copied
into each repository. A repository installs it once and runs the `challenge` command from its top
folder, where `challenge.yaml` names the challenge:

```sh
pip install "challenge-tools[s3,parquet] @ git+https://github.com/rqthomas/challenge-ci@v0.2.0#subdirectory=tools/python"
challenge check-forecast forecasts/file.csv.gz    # the columns, the dates, the rows the challenge keeps
challenge check-model                             # against the challenge's own questions
challenge cleanup --dry-run                       # delete what the challenge has processed
challenge score forecasts/file.csv.gz             # CRPS and log score against the targets, as the leaderboard computes them
challenge read-results scores --variable V --model-id M --out scores.parquet   # published scores or forecasts, filtered
```

`challenge score` (and `challengetools::score_forecast()`, `challengeci::score_forecast()`) scores a forecast
with the formulas the `score` stage uses, so a participant, or a model's training loop, gets the leaderboard's
numbers before submitting: rows beyond the maximum horizon are dropped as at intake, and `--reference MODEL_ID`
adds skill against that model's forecast (given in the files too). The Python scorer is pure NumPy and covers the
families `sample`/`ensemble`, `normal`, `lognormal`, `uniform`, `logistic`, `exponential`, `bernoulli` and
`quantile` (the CRPS approximated from the levels as `score4cast::crps_quantile()` does; no log score); gamma
and poisson need the R function. `tools/fixtures/score_cases.yaml` holds the cases (computed with score4cast) that
the engine's and the Python tests check to 1e-9; against the real NEON store the Python scorer reproduced
465 published `climatology` scores (a `normal` forecast) and 30 `persistenceRW` scores (an ensemble, so the
kernel-density log score too) to 1e-14. `challenge read-results` reads `forecasts_url` and `scores_url` (the
bundled parquet datasets, found like `targets_url`) with the folder and row filters pushed down, anonymously or
with `S3_KEY` and `S3_SECRET`.

The tools read the challenge's own rules, found from its configuration (`challenge.yaml`'s `config`) and
its dashboard (`data/model_questions.json`), so one version serves every challenge. The
`_check-submission.yaml` reusable workflow runs the checks on every push and pull request of a
submitting repository (the example submission's `.github/workflows/check.yml` calls it), and fails the run
on a problem, not a warning. A release stamps the package version and rewrites `@main` in that workflow to the
release tag, as for the engine's other workflows. The package's tests (`pytest tools/python`) run in
`python-tests.yaml`; its default model questions are a copy of `inst/extdata/model_questions.yaml`, which the
R tests check.

R users have the same tools as an R package, `challengetools` (`tools/r/`):
`remotes::install_github("rqthomas/challenge-ci", subdir = "tools/r")`. It reads `challenge.yaml`, the
challenge's addresses and the targets itself, and runs the Python package for the checks, the clean-up and the
weather, so there is one copy of those rules. `tools/fixtures/settings_cases.yaml` holds cases that both
packages and the engine are tested against, so they find the same addresses; `r-tools-tests.yaml` runs
`R CMD check` on the package, and a release stamps its version.

## Upgrading the engine

A challenge pins the engine by the version after `@` in each of its trigger
workflows (`.../_scoring.yaml@v0.4.0`), and optionally in the `FROM` tag of
`challenge/Dockerfile` and in `ci.docker_image`. Read the release's
`CHANGELOG.md` section first: a minor release only adds, a major one says what
to change.

**With the `update-engine` workflow (recommended).** Copy
`inst/workflows/update-engine.yaml` to `.github/workflows/` of the challenge
repository. Run it from the Actions tab (*update-engine → Run workflow*) with a
version such as `0.4.0` (no leading `v`), or leave the version empty for the latest
stable release (tick *include prereleases* to take a release candidate). It
checks that the release exists, rewrites **every** engine reference in
`.github/workflows` and `.github/actions` (this workflow's own included) and the
engine image in `challenge/Dockerfile` and `challenge_configuration.yaml`, and
opens a pull request named `update-engine-v<version>`. The challenge's `check`
workflow runs on it; merge it to switch, then run the workflows you want to
confirm. If you are already on that version it says so and opens nothing.
Uncomment the `schedule:` in the trigger to check for a new stable release every
Monday.

It needs a repository secret, **`WORKFLOW_TOKEN`**, because GitHub does not let
the built-in token change files under `.github/workflows` or start the check on
a pull request it opened. Create it once:

1. On github.com open **Settings → Developer settings → Personal access tokens →
   Fine-grained tokens → Generate new token**.
2. *Resource owner*: the account or organization that owns the challenge
   repository. *Repository access*: **Only select repositories**, and choose the
   challenge repository. Set an expiry you can live with (and renew it then).
3. *Repository permissions*: **Contents**, **Pull requests** and **Workflows**,
   each *Read and write*. Generate the token and copy it.
4. Store it: `gh secret set WORKFLOW_TOKEN -R <owner>/<repo>` and paste it when
   asked (or Settings → Secrets and variables → Actions → New repository secret).

(An organization may need an owner to approve fine-grained tokens first.)

**By hand.** From the root of the challenge repository, with the new tag in `NEW`:

```sh
NEW=v0.4.0
grep -rl 'challenge-ci/.github' .github | xargs sed -i.bak -E "s#(challenge-ci/\.github/(workflows|actions)/[A-Za-z0-9_./-]+)@[A-Za-z0-9_.-]+#\1@$NEW#g"
find . -name '*.bak' -delete
```

Dependabot can also open these pull requests (add `.github/dependabot.yml` with the
`github-actions` ecosystem). That route has not been tried here; check that it
proposes release candidates if you pin one, and note that it leaves the Dockerfile
and `ci.docker_image` alone.

## Secrets

Set these as GitHub repository secrets of the challenge repository (how to create
each one is in [launching-a-new-challenge.md](launching-a-new-challenge.md#5-add-the-secrets-and-tokens)).
The config names the environment variables the code reads (`credentials`); the
reusable workflows map secrets onto them.

| Secret | Read as | Used by | For |
|---|---|---|---|
| `S3_ACCESS_KEY_ID`, `S3_SECRET_ACCESS_KEY` | same | most workflows | the main store (`endpoint`): reading and writing |
| `EFI_NRP_KEY`, `EFI_NRP_SECRET` | same | scoring, targets | the scratch store (`scratch`), unless `credentials.scratch` points at the main key |
| `AWS_ACCESS_KEY_SUBMISSIONS`, `AWS_SECRET_ACCESS_KEY_SUBMISSIONS` | same | submissions, baselines | the submissions bucket (only when it is used): listing and moving files, uploading baseline forecasts |
| `NEON_TOKEN` | same | targets | NEON API downloads (NEON-based challenges) |
| any name in `ci$targets_secrets` | same | targets | a data source's key the targets scripts need, e.g. VERA's `EDI_ACCESS_KEY` |
| `CATALOG_TOKEN` | same | catalog | pushing to a catalog repository of its own (not needed when the catalog is a branch of the challenge repository, `catalog_config$catalog_branch`: the built-in token is used) |
| `WORKFLOW_TOKEN` | — | update-engine | opening the pull request that changes the workflow files (see Upgrading the engine) |
| `DOCKERHUB_USERNAME`, `DOCKERHUB_TOKEN` | — | challenge-image | pushing the challenge image to Docker Hub (not needed for `ghcr.io`) |
| `PAT` | build secret `github_pat` | challenge-image | GitHub installs during the build, without rate limits (optional) |

In the engine repository itself: `RELEASE_TOKEN` (the `release` workflow),
`TEMPLATE_TOKEN` (`template-check`, while the template is private) and
`TEMPLATE_S3_ACCESS_KEY_ID` / `TEMPLATE_S3_SECRET_ACCESS_KEY` (`template-check`: a
read-only key for the template's private bucket; without it only the config check runs).

The built-in `GITHUB_TOKEN` covers the dashboard's push to `gh-pages` and the
registration workflow; the trigger workflows request the permissions they need.
For local runs, the same names go in `.Renviron` at the challenge repository's
root, which R reads at startup. `.Renviron` is never committed.

## The S3 client

Listings, downloads, uploads, moves and deletes of small objects and folders go
through [paws.storage](https://github.com/paws-r/paws), an R package: nothing
is downloaded at run time and no program has to be installed. (Large datasets are
read with duckdb and arrow, which do not use it.) `remote_connect()` makes a client
for a store from its config (endpoint, region, key) and files it under an alias;
the helpers `remote_files()`, `remote_exists()`, `remote_download()`,
`upload_file()`, `upload_dir()`, `move_remote()` and `remove_remote()` take remote
paths, `<alias>/<bucket>/<key>`, which `bucket_uri(scheme = "remote")` builds.

- Files over 64 MB are uploaded in parts of 32 MiB, and a failed upload is
  aborted so no parts are left behind (options `challengeci.multipart_threshold` and
  `challengeci.part_size`, in bytes). `upload_dir()` skips files already there with
  the same size and MD5 and, on Linux, sends four at a time
  (`challengeci.upload_workers`; two where `_R_CHECK_LIMIT_CORES_` is set, as it is
  during `R CMD check`, because the parallel package refuses more).
- **A store that answers 503.** S3-compatible stores, Backblaze B2 included, now and
  then answer `503 Service unavailable, please try again later` for longer than paws's
  own retries last (a few short waits, under a minute in all). Every S3 call also goes
  through `s3_retry()`: for an HTTP 408, 429, 500, 502, 503 or 504, a throttling code
  (`SlowDown`, ...) or a dropped connection (see `?is_transient_s3_error`) it tries
  again, 4 attempts with pauses of 15 s, then 30 s, then 45 s (options
  `challengeci.s3_retries` and `challengeci.s3_retry_wait`). A multipart upload retries
  each part, so one bad request does not restart the file. A refusal (400, 403, 404) is
  not retried. If a file still fails, the stage carries on with the others, and a
  baselines or bundling item that failed this way gets one more attempt when the rest are
  done (after `challengeci.stage_retry_wait`, 60 s). If the stage still fails, run it
  again by hand: baselines skip a forecast already written, and an upload replaces a file
  of the same name.
- paws signs requests for the store's region and addresses buckets path-style, so a
  custom endpoint such as Backblaze B2, OSN or Ceph works. It sends a checksum only
  where a request needs one, because some S3-compatible stores reject the extra
  checksum paws would otherwise add to every upload.
- A move is a server-side copy then a delete, so it only works within one store and
  for objects under 5 GB.

## Common tasks

- **Rerun a stage:** open the workflow in the Actions tab and choose *Run
  workflow*. Concurrency groups queue it behind any run in progress.
- **Try a change without writing data:** run the workflow manually with *dry
  run* ticked. It runs on the real runner, image and secrets and reads the
  real buckets, but sets `DRY_RUN=true`: nothing is written to S3, the catalog
  is not pushed, the dashboard is not published and no healthcheck is pinged.
  Targets, baselines, submissions, catalog and dashboard runs keep their output
  as a downloadable artifact for 7 days (bundling, scoring and drivers do not,
  because their output is large). A dry run of *challenge-image* builds the
  image without pushing it. Locally, run the stage with `DRY_RUN=true`
  (see [developing.md](developing.md)); writes go to `DRY_RUN_DIR`.
- **Rebuild stage 3 drivers from scratch:** run *drivers-stage3* manually with
  *rebuild* ticked. It can take many hours, so its timeout is 24 h.
- **Backfill the GEFS weather** (challenges with a `weather` block): run
  *weather* manually with `from` (and `to`, or empty for yesterday). The
  forecast runs are split into jobs of `chunk_months` months (default 6, about
  45 minutes each), 4 at a time, and the analysis is one more job. `kind`
  picks one product: `analysis` with `from` = `analysis_start` fills every
  year of the analysis in minutes. Runs already published are skipped, so a
  failed chunk is fixed by running the same range again. Dry runs keep each
  job's output as an artifact.
- **Run baselines by hand:** run *baseline-forecasts* manually and choose daily
  or weekly.
- **Roll back the image:** each build of a challenge image is also tagged
  with its date. Set `ci$docker_image` to e.g.
  `ghcr.io/eco4cast/neon4cast-challenge:2026-11-18` to pin every workflow to
  that build, and back to `:latest` to follow new builds. The image name must
  be the challenge's own: the workflow pushes to it.
- **Upgrade a package in the image:** engine packages are pinned in the
  engine's `Dockerfile` (they change with engine releases); a challenge's own
  packages are in its `challenge/Dockerfile`.

## Scoring older forecasts and rescoring

Each scoring run scores forecast rows from the last six months that have an
observation but no score yet. Rows already scored are never scored again.

- **Score older forecasts** (after a long outage, or when observations arrive
  late): run *scoring* manually with *since* set to a date, e.g. `2025-01-01`.
  Locally: `Rscript -e 'challengeci::run_stage()' score 2025-01-01`. A long window takes
  longer and uses more scratch space.
- **Rescore a model or variable** (after its observations were corrected):
  its existing scores must go first, because scored rows are skipped. Copy the
  model's folder under `<scores_bucket>/bundled-parquet/` aside (e.g. with
  `rclone copy` or the AWS CLI), delete it, then run *scoring* with *since* early enough
  to cover the model's forecasts.

## Recovering from failed bundling

Bundling moves each processed file through three folders of the forecasts
bucket (summaries use `summaries/`, `bundled-summaries/`, `archive-summaries/`):

```
parquet/<model path>/...   new, not yet bundled
bundled-parquet/<model path>/data_0.parquet   one file per model
archive-parquet/<model path>/...   bundled, kept as the raw record
```

- **A run fails:** usually nothing to do. A model that fails keeps its files
  in `parquet/`, the others still finish, and the next run retries it. If a
  run uploaded a bundle but failed before archiving the files, the next run
  recognises the rows (same `reference_datetime`, `pub_datetime`, `variable` and `duration`) and does
  not add them twice. The log names each model that failed and why.
- **A bundle is damaged:** rebuild it from the archive. Copy the bundle aside,
  move the model's files from `archive-parquet/<model path>/` back to
  `parquet/<model path>/`, delete `bundled-parquet/<model path>/`, and run
  *bundling*. It rebuilds the bundle from every archived file.
- **Check before changing anything:** `DRY_RUN=true VERBOSE=true Rscript -e
  'challengeci::run_stage()' bundle forecasts` reads the real buckets, writes
  the bundles locally, and counts the rows in every bundle before and after.

## Targets files and snapshots

The targets stage writes, for each group (all through `write_targets()`, so a
dry run catches them), into one folder tree per kind of file, so that opening a
folder as a dataset (`arrow::open_dataset(folder)`, a DuckDB `**/*.parquet`
glob, Hugging Face `datasets`) never meets a file of another kind: a CSV makes
that call fail, and a grid or a snapshot would count every row twice.

| Tree (under the store) | Always? | What |
|---|---|---|
| `targets/project_id=P/duration=D/<name>.parquet` | yes | The native file (`targets_parquet_file`; `targets_bucket` is the tree's root): typed, sorted, zstd, with file metadata. The engine's other stages read this one. Nothing else is in this tree. |
| wherever `targets_file` says, e.g. `targets-csv/...` | yes | The same rows as plain text, for spreadsheets and people. A `.csv.gz` name is written gzipped. |
| `targets-grid/project_id=P/duration=D/<name>-grid.parquet` | `targets$regular_grid: true` | Every series has a row for each time step between its first and last observation, the observation empty where there was none. |
| `targets-snapshots/project_id=P/duration=D/pub_date=<YYYY-MM-DD>/<name>.parquet` | `targets$snapshots$every` is `daily`, `weekly` or `monthly` | A dated copy of the native file. |

The grid and snapshot trees are named from `targets_bucket` (its value with
`-grid` or `-snapshots` added), so the native file must be under
`targets_bucket`; the CSV can be anywhere on the store.

**How snapshots work.** A snapshot is the native parquet as it was on one day,
for rebuilding or comparing a model on the targets it was given (targets are
revised as late data arrive). At the end of a targets run the engine lists the
group's series in `targets-snapshots/` and writes the file into
`pub_date=<date>/` (the run's UTC date) if no snapshot exists yet for the
current period: the day for `daily`, the week starting Monday for `weekly`, the
calendar month for `monthly`. The first run of a period writes it and the rest of
the period write none, so a repeated run adds no copies and a skipped run is made
up by the next. Because the date is a hive partition, opening the tree as a
dataset gives every snapshot with a `pub_date` column:
`arrow::open_dataset(".../targets-snapshots/")` then
`filter(pub_date == "2026-11-30")`. A snapshot is a copy of the native file as
just uploaded, and the grid is not copied (it can be rebuilt from the native
file). Nothing is ever deleted by the engine. Each is a full copy, so a year of
daily snapshots is 365 times the size of the parquet; choose the interval by
storage, or put a lifecycle rule on the `targets-snapshots` prefix of the bucket.
A snapshot is written after the targets are uploaded, so a failure of the
snapshot fails the run but leaves the new targets published.

**Upgrading a challenge that has CSV targets only.** The engine's readers use
the parquet and fall back to the CSV for a group whose parquet is not published
yet, so stages that run before the first targets run keep working. Run the
targets stage once to publish the parquet. Without `targets_parquet_file` the
parquet goes beside the CSV (same folder, same name, `.parquet`), which keeps
every published file name; but a folder with both is not safe for
`open_dataset(folder)`, so for a new challenge set `targets_parquet_file` and
put `targets_file` in a tree of its own. External readers of the CSV are not
affected as long as `targets_file` keeps its name.

## The submissions bucket workaround

Since 2026-09-08 the NRP submissions key can only list the submissions bucket:
reading and deleting with it fail with "Insufficient permissions". The
bucket's own policy lets anyone read and delete, so processing lists the
bucket with the key and reads and deletes anonymously. Deleting may still
fail, so processing also keeps its own record of every submission handled
(`processed_submissions`, on the main store) and skips those files. The two
two remote connections (aliases) are named at the top of the engine's
`R/submissions.R`; once NRP restores the key's permissions, drop the anonymous one
there.

## Submissions from git repositories

Optional, and used together with the submissions bucket: the `submissions`
stage reads both and keeps one processed-submissions record. It is on when the
config sets `submissions$repos$registry` (the older name `submissions$github` is
still read); set `submissions$use_bucket: false` to read only repositories.
Nothing is needed from contributors but a public repository: the CI never holds
a credential for them, and a model id can only be submitted for the repository
registered for it.

**Every model has a repository.** It holds `challenge-model.yaml`, which says who
the model is and describes it, whichever way its forecasts are submitted. The
registry (a CSV in the challenge repository) says where the *forecasts* go, in
its `location` column:

| `location` | forecasts come from | the repository is read for |
|---|---|---|
| `repo` (default) | the repository's forecast folder | model description and forecasts |
| `bucket` | the submissions bucket (any file name; see `docs/configuration.md`) | model description only |

**Any git host.** The repository can be on GitHub, GitLab, Bitbucket, Codeberg,
Hugging Face or any server on `submissions$repos$allowed_hosts`. Each repository is read with
plain git: an anonymous, shallow clone that fetches the file list and no files,
then each new file by its SHA (tested on all four hosts above). In the registry,
`owner/name` means GitHub; any other host is written as
`https://gitlab.com/group/name`. A private repository cannot be cloned
anonymously and is reported as unreachable.

**Hugging Face.** A Hub repository is a git repository, so a model or dataset
repository can be registered like any other: `https://huggingface.co/datasets/owner/name`
for a dataset, `https://huggingface.co/owner/name` for a model. Participants who
run their model on Hugging Face (a scheduled Space or job) commit forecast files
to such a repository. Hugging Face stores `*.gz`, `*.parquet` and any file over
10 MB through Git LFS (newer repositories through Xet, which keeps LFS
compatibility), so those files are small pointers in git. See the next
paragraph: the CI resolves them. Only public repositories are read; a private or
gated one is reported as unreachable.

**Git LFS.** A file stored with Git LFS (on any host) is a pointer in git. When
the CI fetches a file that is one, it asks the host's public Git LFS API for the
file, which needs no credential for a public repository, and checks the result
against the pointer's size and SHA-256. A file larger than `submissions$repos$max_file_mb`
is reported as too large without being downloaded. If the host will not serve the
file, the file is reported as invalid (the reason says it is an unresolved LFS
pointer). The download address the host returns must be https. Two consequences of using plain git:
a file's size is only known once it is fetched, so `max_file_mb` rejects a
too-large file after downloading it; and a repository is identified by its
address, so a renamed repository needs its registry row updated (the first-wins
rule below stops forecasts being stored twice meanwhile).

**What a contributor does**

1. Add `challenge-model.yaml` at the repository root. It names the challenge and
   its models, and carries the model metadata that the registration form asks
   for:

   ```yaml
   challenge: neon4cast            # the challenge's project_id
   models:
     - model_id: my_model
       path: forecasts/            # optional, this is the default
       long_name: My lake model
       description: A process model of lake temperature
       code_url: https://gitlab.com/alice/forecasts
       model_type: process-based
       dynamic: true
       ic_uncertainty: true
   ```

   The keys after `path` are the questions of the registration form, by the
   short names listed in `?challengeci::registration_columns`, answered as in
   the form (`true` and `false`, or `yes` and `no`, mean the form's "Yes" and
   "No"). Leave a question out to leave it unanswered. A repository for several
   challenges lists one block per challenge, as a YAML list.
2. Send forecasts. With `location: repo`, commit them to the default branch in
   the model's `path` as `.csv`, `.csv.gz` or `.parquet` files. **File names are free**: a
   forecast is identified by the `model_id` and `reference_datetime` columns in
   it, so one file can hold several variables, and one file can serve several
   challenges. With `location: bucket`, upload them to the submissions bucket,
   also under any name (a name `<theme>-<YYYY-MM-DD>-<model_id>` is still
   accepted, and its `model_id` column, if present, must agree with it).
3. Register the repository, by either route:
   - **an issue** (optional, set up below): open the challenge repository's
     "Register a forecast repository" form, give the repository's address and say
     where the forecasts go. A bot checks it, adds it to the registry, replies
     and closes the issue;
   - **by hand**: ask the operator to add a row to the registry.

**What a forecast file must contain.** `model_id`, `reference_datetime`,
`datetime`, `site_id`, `variable`, `duration`, `family`, `parameter` and
`prediction`. `project_id` is an optional label: a row labelled for another
challenge is dropped here, and an unlabelled row is kept. (The label is the way
to send different data under the same site id to two challenges.) Each challenge
keeps only the rows that belong to it: a row is kept when its variable and
duration are forecast by a target group and its site is one of that group's
sites. The rest are dropped, counted in the published results (`rows_kept`,
`rows_dropped`), and a file with nothing left is `skipped` with the reason.
Rows before the reference date or beyond a variable's `max_horizon` are dropped
as before.

**First wins, by unit.** A unit is a (model, reference date, variable, duration).
When a file holds a unit that is already stored, those rows are dropped and the
rest of the file is stored (a file whose units are all stored is `skipped`).
The units already stored are kept in `<processed_submissions>_units.csv` next to
the processed record, read once per run; `rebuild_unit_record()` rebuilds it
from the stored summaries if it is lost (it writes a local file for you to
upload).

**Model metadata.** `challenge-model.yaml` is also where the model metadata
comes from: the `catalog` stage's model metadata records are built from the
registration form's rows *and* the files in the registered repositories, for both
locations. For a model in both, the file's answers win and the form fills any
question the file leaves out; a model only in a file needs no form, so the
registration sheet (`model_metadata_gsheet`) may be left out of the config
altogether. Edits to the file reach the catalog at its next run.

**The answers are checked.** The keys after `model_id` and `path` answer the
challenge's model questions (`model_questions`, the EFI ones by default; the
Instructions page lists them and `data/model_questions.json` publishes them). When
a repository registers, a wrong answer to a strict question (`dynamic: maybe`, an
answer that is not one of the valid ones) refuses the registration with the valid
answers named; a model type outside the usual categories, a question left out
(recorded as Unknown) and answers that contradict each other (no parameters but
parameter uncertainty) are warnings. When a registered repository is read later,
every problem is a warning in the model's published results, so a model that
registered with other wording keeps submitting. The example submission's
`check_model.py` runs the same checks before a push, from the published rules.

**Who is named as the contact.** A submitter's own name and email are listed only when
the file says `public_contact: yes` (then `contact_name` is shown). The owner of a
public repository is public anyway, so a model described in a repository always
names the owner's user name, such as `alice` for `github.com/alice/forecasts`, linked
to their page: "Submitted by alice" on the model page, and as the producer of the
model's catalog item. If `public_contact` is yes and there is no `contact_name`, the
user name stands in for it. A model with no repository (registered through the form,
a baseline) is unchanged.

**A model id belongs to one repository.** If two registered repositories list the
same `model_id`, the first one in the registry keeps it (for submissions and for
metadata) and the other is told so in its published results. The challenge's own
baselines (`climatology`, ...) hold their ids too: a repository that lists one does
not get it, and is told so. A bucket file is
processed only when its model id (from the file name) is claimed by a repository
with `location: bucket`, or is one of the challenge's own baselines; one claimed
by a `location: repo` repository is skipped (its forecasts must come from the
repository). The bucket cannot show who uploaded a file, so a bucket file only
proves the model id is registered.

**Moving bucket teams to repositories.** Until `submissions$bucket$strict_from`
(a date you announce), bucket files from models that are not registered are
still processed, with a note in their published results, and old-format files
(no `duration`, `model_id`, `reference_datetime` or `site_id` column) are filled
in from the config and the file name as before. From that date unregistered
models are skipped and old-format files are invalid. Leave the date out and the
lenient rules stay. To help teams move: `draft_challenge_model(cfg, model_id)`
writes a starter `challenge-model.yaml` from the team's registration-form answers,
and `unregistered_bucket_models(cfg)` lists the published model ids that no
registered repository claims. A shared bucket (two challenges reading the same
files) needs `submissions$bucket$delete_processed: false`, or the first challenge
deletes a file before the second reads it.

**Registering by issue (optional).** Copy
`inst/issue_forms/register-forecast-repo.yml` to `.github/ISSUE_TEMPLATE/` and
`inst/workflows/register.yaml` to `.github/workflows/` in the challenge
repository, and **create the label `register-repo`** (Issues, Labels, New label; or
`gh label create register-repo`). The workflow runs when an issue with that label (the
form adds it) is opened or edited. GitHub adds a form's labels only if they already
exist in the repository, so without the label the form's issues have none and the
workflow is skipped without a message. It uses only the Actions token (it needs
`contents: write` and `issues: write`, and `packages: read` to pull a challenge's own image;
the trigger file grants them). It
registers the repository when
- it can be cloned anonymously, is on an allowed host, and has a valid
  `challenge-model.yaml` for this challenge, and
- none of its model ids belong to a repository already in the registry, or is a
  baseline's. Ids are compared without regard to case, `_`, `.` and `-`, so
  `My_Model` is refused when `my-model` is taken: two ids that look alike would be
  confused on the dashboard and in the scores.

**If a registration does nothing** (the issue is created, no reply):

| What you see | Cause and fix |
|---|---|
| No workflow run | The trigger is not on the default branch, or Actions is off. Edit the issue (the workflow runs on *opened* and *edited*, not when a label is added). |
| A run that is *skipped* | The issue has no `register-repo` label: it must exist in the repository for the form to add it (`gh label create register-repo`). Add it, then edit the issue. |
| A run that fails at "Initialize containers", `403` from ghcr.io | The job lacks `packages: read` (the engine's `_register.yaml` and the trigger both grant it from the release that has it; a `permissions:` block removes every default), or the image's package is private: give the repository Read under the package's *Manage Actions access*, or make it public. |
| A 403 when committing or replying | *Settings, Actions, General, Workflow permissions* is read-only. |

Then it commits a row to the registry, replies on the issue and closes it. A
model id that already has a registration through the form, or forecasts published
for the challenge, is not taken over automatically: the issue gets the
`needs-review` label and stays open until a maintainer has checked that the
repository belongs to the model's owner and added the row. The published ids are
read from the dashboard's public files (`data/models.json` and
`data/results/index.json`, at `challenge_url`), so the workflow still needs no
key; for a challenge whose dashboard is not up yet, or that does not publish its
results, only the registry and the form are checked. Any other problem is explained on the issue (label
`registration-failed`); the contributor edits the issue to try again. The registry
must be a file in the challenge repository (not a URL) for this to work. The
issue text is untrusted: it supplies only a repository address, matched against a
strict pattern and the host allowlist, and one of two locations; everything else
is read from the repository.

**What the operator does**

- To register by hand, add a row to the registry CSV named by
  `submissions$repos$registry` (`repo,location,registered`). For a model that
  already submits through the bucket, check the repository really belongs to that
  model's owner before listing it: the bucket accepts any `model_id`, so nothing
  else says who owns an id.
- Remove a repository by deleting its row. A contributor can also stop at any
  time by removing `challenge-model.yaml` or making the repository private.
- The jobs need `git` (it is on GitHub's runners and in the engine's image).
- To read repositories on another host, add it to `submissions$repos$allowed_hosts`.

**How files are found.** Each run clones every registered repository (shallow,
no files), then compares each file's path with the processed-submissions record
(key `<host>/<owner>/<name>/<path>`, with the file's blob SHA; a bucket file is
known by its key and ETag). File dates are never used. A file whose content
changes is read again, under the same name or a new one, but the first forecast
stored for each model, reference date, variable and duration wins, so only what
is new in it is kept. Record rows written before SHAs were kept still hold their
key whatever the content. A file's publication time is when
the CI first processed it, not its commit time. Only `.csv`, `.csv.gz` and `.parquet`
files in a registered folder are read, up to `submissions$repos$max_file_mb`, and a
repository's other files are ignored. A Git LFS pointer is reported as invalid.
The record is written every few files (and at the end), not after each file.

**Idle repositories cost almost nothing.** A contributor who stops submitting does nothing:
there is no form. Before cloning a repository, the stage asks for its default branch's commit
with `git ls-remote` (about 0.2 s). If every file at that commit has been handled already, it
uses the copy of `challenge-model.yaml` it kept and does not clone; so do the catalog and
dashboard stages. A repository that has become private or been deleted keeps its model page
from that copy; the warning is given once, and after 14 days it is listed in the submissions
log, so it can be removed from the registry (or left: it costs nothing). The record is
`<processed_submissions>_repos.csv` (repository, commit read, its `challenge-model.yaml`, when
it became unreadable); a commit counts as read only when no file at it is left for a later run
or failed. If the record is lost, every repository is cloned once and it is rebuilt.

**What submitters see.** `<forecasts_bucket>/submission_results/<model_id>.csv`
lists what happened to each file (`processed`, `invalid` with the reason,
`skipped`, ...), the rows kept and dropped, and the repository it came from
(`source`), for the bucket and repositories alike (see
`?challengeci::write_submission_results`). A repository whose
`challenge-model.yaml` is missing or invalid is reported in
`repo_<host>_<owner>_<name>.csv` until it is fixed.

## Reforecasts

A reforecast set (the config's `reforecasts` block) is a frozen list of past *reference dates*, for
which teams forecast using only what existed on each date: a test bed before real time. It is not a
leak-proof contest (the observations are public); the check is afterwards: a model whose real-time
skill falls below its reforecast skill is flagged on the Reforecasts page.

**Building a set.** Run the `reforecast` workflow by hand (trigger: `inst/workflows/reforecast.yaml`;
stage: `Rscript -e 'challengeci::run_stage()' reforecast build [id] [rebuild]`, `run_reforecast()`).
For each reference date not built yet it writes, under
`<targets_bucket>-reforecast/project_id=<p>/reforecast_id=<id>/`:

| Folder | What | Rule |
|---|---|---|
| `train/reference_date=<d>/` | targets known at the reference date | a row whose period `[datetime, datetime + duration)` ended and was published by the reference date: `datetime + duration <= reference_date - latency_days` (latency mode), or the latest snapshot before the reference date (snapshot mode) |
| `eval/reference_date=<d>/` | what a forecast from the reference date is scored on | `reference_date <= datetime <= reference_date + horizon`, from the targets as of `truth_as_of` |
| `weather_forecast/reference_date=<d>/` | the GEFS run initialised at the reference date | a copy of the `weather` stage's `gefs-forecast` partition (none for a challenge without `weather`, or before its backfill) |
| `weather_history/reference_date=<d>/` | the GEFS analysis before the reference date | `gefs-analysis` from `train_from` (or its `analysis_start`) up to the reference date, or the last `weather_history_days` when the set caps it |
| `manifest/reference_date=<d>.json` | how each file was cut | `as_of_method` (`latency` or `snapshot`, per reference date), rows, first and last `datetime`, MD5 |

With `positions`, a set keeps only rows at its focal vertical positions (each `z` with its `z_ref`, for a
site or variable if given; rows with no position are kept): in its train and eval files, and so in the
baselines and the scores, and in submissions, whose other rows are dropped with the reason.
Rows that straddle the reference date, or ended before it but were not published yet, are in neither file
(the split is `reforecast_split()`). Then the set's `references` (the group's baselines) are run on
each reference date's train file and scored on its eval file. A built reference date is never written again unless
the workflow is run with `rebuild`, which changes a published set: prefer a new id. To change only the weather files (for example
after changing `weather_history_days`), run it with `rebuild` and `rewrite: weather_history` (stage:
`reforecast build <id> rebuild weather_history`, `refresh_reforecast_files()`): the weather files and the
manifests are rewritten, and the train and eval files, the baselines and every score stay as they are.
To add a baseline to a set already built, add it to the set's `references` and run with `rebuild` and
`rewrite: baselines`: the references run again on each reference date's frozen train file and are scored on its
eval file, as a new submission of each; the packages are not rewritten.

**Submitting.** A team puts forecast files under `reforecasts/<id>/` in its repository
(`reforecast_path` in `challenge-model.yaml` changes the folder). The submissions stage splits each
repository's files into two streams before reading them: files under the reforecast folder are
reforecasts of the set named by the next folder, never real time, even when the real-time `path` is the
repository root; a real-time file carrying a `reforecast_id` column is refused. A reforecast must have a
`reforecast_id` column naming its set in every row (both routes), matching the folder. It keeps the
rows whose reference date is one of the set's and whose variable, duration and site are the set's, up to its
horizon, and is scored on the spot against the eval files (`store_reforecast()`): one forecast file, one
summaries file (mean, median, sd and interval ends of every row, as real time's) and one scores file (the
rows with an observation) per model, reference date and submission, in `<forecasts_bucket>-reforecast/`,
`<summaries_bucket>-reforecast/` (`<forecasts_bucket>-reforecast-summaries/` when the summaries are in the
forecasts bucket, as by default) and `<scores_bucket>-reforecast/`. Nothing is replaced: the summary uses each model's latest forecast of
each cell (reference date, site, position, time; a model submitted in several files, such as shards, keeps them
all), and every submission is kept. Reforecasts are not first-version-wins and use no units record. The
submission results have `stream: reforecast`.

Through the bucket (for models registered with `location: bucket`, such as the organizers' own): a key
under `reforecasts/<id>/` in the submissions bucket is a reforecast of set `<id>` (`reforecast_key()`);
`challenge submit FILE --reforecast <id>` checks the file against the set and uploads it there. The
bucket's ownership rules apply as for real time; `submissions$min_reference_date` does not (a
reforecast is for a past date by design), nor the old-format exemption.

**The summary** (`summarize_reforecast()`, the dashboard's `data/reforecast/<id>.json`): coverage (the
share of the cells the reference models scored that a model scored), mean CRPS and log score per reference date
and then across reference dates, skill against the first reference on the cells both scored, bootstrap intervals
over reference dates, by horizon and by event. **The flag** (`reforecast_flags()`): for a model also forecasting
in real time, the reforecast that counts is its latest forecast of each cell made *before its first
real-time forecast*, or, for a model already forecasting in real time when the set was published (its
reference baselines first scored), its *first* forecast of each cell; its real-time skill
against the same reference, in the months of the year of the reference dates, at the set's horizons, is
compared with the reforecast skill's interval once it has 30 real-time reference dates. A model whose
reforecasts all came after it went live, for a set published before that, is not compared
(`status: reforecast_after_live`); its real-time skill is still shown.

**Real-time lateness.** Set `submissions$max_late_days` so that a back-dated forecast pushed to the
real-time folder is dropped (and pointed at `reforecasts/`) instead of being scored as real time.

**Tools.** `challenge reforecast tasks ID`, `challenge reforecast get ID --reference-date DATE`,
`challenge reforecast score ID FILES`, `challenge reforecast check FILES` (also run by `_check-submission.yaml` on
changed files under `reforecasts/`); in R `reforecast_get()` and `reforecast_score()`.

## An organizers-only submissions bucket

Organizers who run many models of their own (statistical baselines, weather driver
models) can upload them to the submissions bucket instead of committing forecasts
to a repository. To keep that route to the organizers:

1. Set `submissions$bucket$public: false`. The Participate and Instructions pages
   then describe only the repository route, and the registration bot refuses
   `location: bucket`. Remove the bucket choice from the challenge's copy of the
   issue form too.
2. Create one repository for the organizers' models with a `challenge-model.yaml`
   listing every model id, and have a maintainer commit its registry row with
   `location: bucket`. Bucket files are accepted only for model ids claimed by such
   a row.
3. In that repository, add the submissions store's write key as repository secrets
   (named as in the config's `credentials: submissions:`; by default
   `AWS_ACCESS_KEY_SUBMISSIONS` and `AWS_SECRET_ACCESS_KEY_SUBMISSIONS`) and upload
   each forecast with `challenge submit <file>` (or `submit_forecast()` in the R
   tools). The file is checked first and uploaded under its own name; any name
   ending in `.csv`, `.csv.gz` or `.parquet` works.
4. Set `submissions$bucket$anonymous_access: false` when the key can read and delete
   (anonymous deletes fail on OSN).

The key can write to the whole bucket, so anyone with write access to that
repository can submit as any of its models. Keep the repository's collaborators to
the organizers, and rotate the key if one leaves.

## A private bucket

By default the engine assumes the main store is public: its stages read the
forecasts, scores and targets anonymously, and the catalog and dashboard link to
them. To keep the bucket private, set `public_read: false` in the config. Then:

- every read of the main store (bundling, scoring, the catalog, the dashboard,
  baselines and the targets check) uses the key named in `credentials`, and
  targets files are downloaded with it instead of fetched by URL. The workflows
  already pass the key to every job that needs it, including the dashboard;
- a dry run needs the key too, since nothing can be read without it
  (`S3_ACCESS_KEY_ID` and `S3_SECRET_ACCESS_KEY` in `.Renviron` or the environment);
- the NOAA driver store is unaffected (it is read as before).

What a private bucket cannot do is serve participants. These parts of the
engine's output assume the data can be read by anyone, and will not work for
people without a key:

- the catalog's access code (`arrow::open_dataset()` and the Python snippet on
  each model's page) and its links to the data, the metadata JSON and the targets;
- the dashboard's and the "How to forecast" page's links to the targets files;
- the published `submission_results/` files.

Participants of a private challenge need another way to get the targets (a public
copy of just that file, or a read-only key) and to see their results.
`public_read: false` is a good fit for a store that does not answer anonymous
*list* requests, such as Backblaze B2, where the engine's own reads must use the
key even though the bucket is public.
