# challenge-tools

Tools for a repository that submits forecasts to a forecasting challenge built on
[challenge-ci](https://github.com/rqthomas/challenge-ci). They are the same for every challenge: they
read the challenge's own rules (its configuration, and the questions and sites it publishes), so one
version works with any of them.

```sh
pip install "challenge-tools[s3,parquet] @ git+https://github.com/rqthomas/challenge-ci@main#subdirectory=tools/python"
# pin a release instead of main: ...challenge-ci@v0.2.0#subdirectory=tools/python
```

`[s3]` adds boto3, to read a private bucket with a key; `[parquet]` adds pyarrow, to read the targets
when they are a parquet file and to check a forecast saved as parquet; `[weather]` adds what the NOAA GEFS weather reader needs (icechunk, xarray,
zarr 3, pystac), which needs Python 3.11 or newer. The tools themselves run on Python 3.10 or newer.

R users: the R package [challengetools](../r/README.md) reads the settings and targets itself and runs these
commands for the checks, the clean-up and the weather.

Run from the repository's top folder, which has `challenge.yaml`:

| Command | What it does |
|---|---|
| `challenge check-forecast FILE` | Checks a forecast file before you push it: the columns the challenge needs, one model, dates, the family's parameters, duplicates, and (with the challenge's configuration) its position columns (`z`/`z_ref`, `lat`/`lon`, ...), the columns it refuses, its limit on rows per file, and the rows it would keep and drop. |
| `challenge check-model` | Checks the model description in `challenge-model.yaml` against the challenge's own questions and valid answers. `--questions` lists them. |
| `challenge score FILE [FILE ...]` | Scores a forecast against the challenge's targets with the same formulas as the leaderboard: CRPS and log score for every forecast row that has an observation (`sample`/`ensemble`, `normal`, `lognormal`, `uniform`, `logistic`, `exponential`, `bernoulli`), then a summary by variable and model. `--reference MODEL_ID` adds skill against that model's forecast (give its file too); `--by-horizon`, `--targets URL`, `--out FILE`. Rows beyond a variable's maximum horizon are dropped as the challenge drops them. |
| `challenge read-results forecasts` / `scores` | Downloads every model's published forecasts or scores, with filters (`--variable`, `--model-id`, `--site-id`, `--project-id`, `--duration`, `--start`, `--end`, `--columns`) applied before download. In Python: `challenge_tools.results.read_scores(...)` and `read_forecasts(...)`. A private bucket needs `S3_KEY` and `S3_SECRET`. Needs `[parquet]`. |
| `challenge cleanup` | Deletes forecast files from `forecasts/` once every challenge has processed them. `--dry-run` first. |
| `challenge submit FILE` | For a challenge's bucket route (such as organizers' models): checks the file and, with no problem, uploads it under its own name to the challenge's submissions bucket, with the key from the environment variables the challenge's configuration names. `--dry-run` uploads nothing. Needs `[s3]`. |
| `challenge settings` | Prints the targets, sites and results addresses found from `challenge.yaml`. |
| `challenge weather list` / `history` / `forecast` | Daily NOAA GEFS weather at your sites, any of its 27 variables, from [dynamical.org](https://dynamical.org) (needs `[weather]`). `history` is the weather the sites had (from the GEFS analysis); `forecast` is each of the 31 ensemble members; exit status 75 means the run asked for is not complete yet, so try again later. |

`challenge.yaml` names the challenge: its `project_id` and its configuration file (a path or an
address), and, for a challenge with several target groups, which one: `group`, `theme` or `variable`. Everything else is found from there; see the example submission
([challenge-template-example-submission](https://github.com/rqthomas/challenge-template-example-submission)).

In Python: `from challenge_tools import settings` (`settings.url("targets_url")`) and
`from challenge_tools.s3 import read_table` read the targets, by URL or with `S3_KEY` and `S3_SECRET`;
`from challenge_tools import weather` has `weather.history(...)` and `weather.forecast(...)`, which return data
frames. From R, run `python -m challenge_tools weather ...` and read the CSV it writes (as the example
submission's `forecast.R` does).

## Development

```sh
pip install -e "tools/python[test]"
pytest tools/python
```

`src/challenge_tools/data/model_questions.yaml` is a copy of the engine's `inst/extdata/model_questions.yaml`
(the defaults used when a challenge's own questions cannot be read); the engine's tests fail if the two differ.
