"""Tools for a repository that submits forecasts to a forecasting challenge built on challenge-ci.

Command line: `challenge --help`. The modules: `settings` (where the challenge's targets, sites and
published results are, read from challenge.yaml), `s3` (read them), `check_forecast`, `check_model`,
`cleanup` and `weather` (NOAA GEFS weather from dynamical.org; the `[weather]` extra).
"""
__version__ = "0.1.0rc15"
