# challengetools

The R side of the tools for a repository that submits forecasts to a challenge built on
[challenge-ci](https://github.com/rqthomas/challenge-ci). It is the counterpart of the Python package
[challenge-tools](../python/README.md): the same `challenge.yaml`, the same rules, and the same answers.

```r
remotes::install_github("rqthomas/challenge-ci/tools/r")   # or, pinned: "rqthomas/challenge-ci@v0.2.0", subdir = "tools/r"
install.packages(c("nanoparquet", "paws.storage"))         # parquet targets; a private bucket
challengetools::install_tools()                            # the Python package, for the checks and the weather
```

Only the settings and the targets are R code. The checks, the clean-up and the NOAA GEFS weather are the Python
package, run for you (`challenge check-forecast`, ...), so there is one copy of the rules to keep right.

| Function | What it does |
|---|---|
| `challenge_settings()`, `challenge_url("targets_url")` | read `challenge.yaml` and find the challenge's addresses (targets, sites, results, the published forecasts and scores), from the environment, `challenge.yaml` or the challenge's configuration |
| `read_targets()` | the challenge's targets as a tibble: parquet or CSV, a public URL or a private bucket (`S3_KEY`, `S3_SECRET`) |
| `score_forecast(file)` | score a forecast against the targets with the challenge's own formulas (CRPS and log score; skill against a `reference` model) |
| `read_scores()`, `read_forecasts()` | every model's published scores or forecasts, filtered (model, variable, site, dates, columns) before download |
| `check_forecast(file)`, `check_model()` | check a forecast file or the model description before you push |
| `cleanup_forecasts(dry_run = TRUE)` | delete forecast files the challenge has processed |
| `weather_history()`, `weather_forecast()` | NOAA GEFS weather at your sites (dynamical.org); `weather_forecast()` signals `challengetools_not_ready` while the run is incomplete |

Run from the repository's top folder, which has `challenge.yaml`. The Python it uses is `PYTHON`, else `python3`.

## Development

```sh
Rscript -e 'devtools::document("tools/r")'   # after editing roxygen; commit man/ and NAMESPACE
Rscript -e 'devtools::test("tools/r")'
R CMD build tools/r && R CMD check challengetools_*.tar.gz
```

`tools/fixtures/settings_cases.yaml` holds cases that this package, the Python package and the engine all
test, so the three find the same addresses. The tests of the wrappers use a stand-in script for Python.
