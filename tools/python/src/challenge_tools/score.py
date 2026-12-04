"""Score a forecast against the challenge's targets, as the challenge does.

Usage:  challenge score FILE [FILE ...] [--targets URL] [--reference MODEL_ID]
                              [--by-horizon] [--out SCORES.csv]

Each forecast file is a .csv, .csv.gz or .parquet forecast (as `challenge check-forecast` reads).
The targets are read from --targets (a file or an address), or the challenge's own from
challenge.yaml. For every forecast row that has an observation the continuous ranked probability
score (CRPS) and the log score are computed with the same formulas as the challenge's scoring
(the R packages scoringRules and score4cast), so the numbers match the leaderboard's:

  * `sample` (or `ensemble`): the CRPS of the ensemble as an empirical distribution; the log score
    of a kernel density with R's bw.nrd bandwidth (as scoringRules::logs_sample);
  * `normal` (mu, sigma), `lognormal` (mu, sigma), `uniform` (min, max), `logistic` (location,
    scale), `exponential` (rate) and `bernoulli` (prob);
  * `quantile` (one row per level, the level in `parameter`): twice the quantile (pinball) scores
    at the levels, each weighted by its share of [0, 1], an approximation of the CRPS
    (score4cast::crps_quantile); no log score (NaN). An invalid set of levels scores NaN.

The challenge's other families (gamma, poisson, beta) need the R tools. Rows beyond a variable's
maximum horizon, or before the reference date, are dropped as the challenge drops them (the
maximum horizons come from the challenge's configuration, named in challenge.yaml; without it
no row is dropped for its horizon).

With --reference, the skill of each model is printed: 1 minus the ratio of its mean CRPS to the
reference model's, over the forecasts both made. Give the reference model's forecast in a file as
well (for example one read with `challenge_tools.results.read_forecasts`).

Lower scores are better. Needs pandas and numpy.
"""
import argparse
import math
import sys

import numpy as np
import pandas as pd
import yaml

from .check_forecast import read_forecast, utc
from .positions import builtin_rules
from .s3 import read_table
from .settings import config_groups, load_text, settings, url

SQRT2 = math.sqrt(2.0)
SQRT_2PI = math.sqrt(2.0 * math.pi)
DEFAULT_MAX_HORIZON = 35        # the engine's: a variable not in the configuration

FAMILIES = {"sample": ("1",), "normal": ("mu", "sigma"), "lognormal": ("mu", "sigma"),
            "uniform": ("min", "max"), "logistic": ("location", "scale"),
            "exponential": ("rate",), "bernoulli": ("prob",)}


class Unsupported(ValueError):
    """A family this scorer does not compute."""


def _cdf(x):
    return 0.5 * (1.0 + math.erf(x / SQRT2))


def _pdf(x):
    return math.exp(-0.5 * x * x) / SQRT_2PI


def bw_nrd(x):
    """R's bw.nrd: Scott's normal reference bandwidth, with the IQR (the kernel density's)."""
    q75, q25 = np.percentile(x, [75, 25])
    spread = min(float(np.std(x, ddof=1)) if len(x) > 1 else float("nan"), (q75 - q25) / 1.34)
    return 1.06 * spread * len(x) ** -0.2


def crps_sample(y, x):
    """CRPS of the ensemble `x` as an empirical distribution (scoringRules::crps_sample, edf)."""
    x = np.sort(np.asarray(x, dtype=float))
    n = len(x)
    pairs = 2.0 * np.sum((2.0 * np.arange(1, n + 1) - n - 1.0) * x) / (n * n)   # mean |xi - xj|
    return float(np.mean(np.abs(x - y)) - 0.5 * pairs)


def logs_sample(y, x):
    """Log score of a Gaussian kernel density on the ensemble (scoringRules::logs_sample)."""
    x = np.asarray(x, dtype=float)
    bw = bw_nrd(x)
    if not bw > 0:
        return float("nan")
    z = -0.5 * ((y - x) / bw) ** 2
    top = z.max()
    return float(-(top + math.log(np.exp(z - top).sum()) - math.log(len(x)) - math.log(bw * SQRT_2PI)))


def crps_quantile(y, parameters):
    """CRPS of a forecast given as quantiles, {level: value} (score4cast::crps_quantile).

    Twice the quantile (pinball) score at each level, weighted by the level's share of [0, 1]
    (from the midpoint to its lower neighbour to the midpoint to its upper one, the outer levels
    out to 0 and 1). NaN for an invalid forecast: fewer than two levels, a level that is not a
    number in (0, 1), a level given twice, or values that decrease as the level increases."""
    try:
        pairs = [(float(level), float(value)) for level, value in parameters.items()]
    except (TypeError, ValueError):
        return float("nan")
    levels = np.array([p[0] for p in pairs])
    values = np.array([p[1] for p in pairs])
    if (len(levels) < 2 or np.isnan(levels).any() or np.isnan(values).any() or math.isnan(y)
            or ((levels <= 0) | (levels >= 1)).any() or len(np.unique(levels)) < len(levels)):
        return float("nan")
    order = np.argsort(levels)
    levels, values = levels[order], values[order]
    if (np.diff(values) < 0).any():
        return float("nan")
    edges = np.concatenate([[0.0], (levels[1:] + levels[:-1]) / 2, [1.0]])
    pinball = ((y < values).astype(float) - levels) * (values - y)
    return float(2 * np.sum(np.diff(edges) * pinball))


def crps_logs(family, parameters, y):
    """(crps, logs) of one forecast distribution at the observation `y`.

    `parameters` is {name: value} for a distribution, {level: value} for quantiles, and the list
    of members for a sample."""
    if family in ("sample", "ensemble"):
        return crps_sample(y, parameters), logs_sample(y, parameters)
    if family == "quantile":
        return crps_quantile(y, parameters), float("nan")
    if family == "normal":
        mu, s = parameters["mu"], parameters["sigma"]
        z = (y - mu) / s
        return (s * (z * (2 * _cdf(z) - 1) + 2 * _pdf(z) - 1 / math.sqrt(math.pi)),
                0.5 * math.log(2 * math.pi) + math.log(s) + 0.5 * z * z)
    if family == "lognormal":
        mu, s = parameters["mu"], parameters["sigma"]
        if y <= 0:
            return float("nan"), float("inf")
        z = (math.log(y) - mu) / s
        crps = (y * (2 * _cdf(z) - 1)
                - 2 * math.exp(mu + s * s / 2) * (_cdf(z - s) + _cdf(s / SQRT2) - 1))
        return crps, math.log(y * s * SQRT_2PI) + 0.5 * z * z
    if family == "uniform":
        a, b = parameters["min"], parameters["max"]
        width = b - a
        if a <= y <= b:
            return (((y - a) ** 3 + (b - y) ** 3) / (3 * width ** 2), math.log(width))
        distance = (a - y) if y < a else (y - b)
        return distance + width / 3, float("inf")
    if family == "logistic":
        mu, s = parameters["location"], parameters["scale"]
        z = (y - mu) / s
        return (s * (z - 2 * math.log(1 / (1 + math.exp(-z))) - 1),
                math.log(s) + z + 2 * math.log1p(math.exp(-z)))
    if family == "exponential":
        rate = parameters["rate"]
        if y < 0:
            return float("nan"), float("inf")
        return (y - 2 * (1 - math.exp(-rate * y)) / rate + 1 / (2 * rate), -math.log(rate) + rate * y)
    if family == "bernoulli":
        p = parameters["prob"]
        crps = (1 - p - (1.0 if y <= 0 else 0.0)) ** 2
        p_y = p if y == 1 else (1 - p if y == 0 else 0.0)
        return crps, (-math.log(p_y) if p_y > 0 else float("inf"))
    raise Unsupported(f"the family '{family}' is not supported by the Python scorer "
                      "(use the R tools: challengetools::score_forecast)")


def max_horizons(config):
    """{(variable, duration): largest max_horizon in days} of a challenge's configuration."""
    found = {}
    for group in config_groups(config).values():
        entries = group.get("group_vars") or {}
        variables = group.get("variable") or list(entries)
        for i, variable in enumerate(variables):
            entry = entries.get(variable) or {}
            durations, horizons = group.get("duration"), group.get("max_horizon")
            duration = (durations[i] if isinstance(durations, list) else durations) or entry.get("duration")
            horizon = (horizons[i] if isinstance(horizons, list) else horizons) or entry.get("max_horizon")
            if isinstance(duration, list):
                duration = duration[0]
            if isinstance(horizon, list):
                horizon = horizon[0]
            if duration and horizon:
                key = (variable, duration)
                found[key] = max(found.get(key, 0), horizon)
    return found


def position_columns(d):
    return [c for c in builtin_rules() if c in d.columns]


def _round_positions(d, columns):
    rules = builtin_rules()
    for column in columns:
        if rules[column]["type"] != "character":
            d[column] = pd.to_numeric(d[column], errors="coerce")
            if "digits" in rules[column]:
                d[column] = d[column].round(rules[column]["digits"])
    return d


def prepare_forecast(forecast, horizons=None):
    """Standardise a forecast as the challenge does: UTC times, `sample` for `ensemble`, rows
    before the reference date or beyond the maximum horizon dropped, rows without a prediction
    dropped. `horizons` is from max_horizons(); None applies no horizon limit."""
    d = forecast.copy()
    d["reference_datetime"] = utc(d["reference_datetime"])
    d["datetime"] = utc(d["datetime"])
    d["family"] = d["family"].astype(str).replace({"ensemble": "sample"})
    d["parameter"] = d["parameter"].astype(str)
    d["site_id"] = d["site_id"].astype(str)
    d["duration"] = d["duration"].astype(str)
    d = d[d["prediction"].notna() & d["model_id"].notna() & (d["datetime"] >= d["reference_datetime"])]
    if horizons is not None:
        days = (d["datetime"] - d["reference_datetime"]).dt.total_seconds() / 86400
        limit = pd.Series([horizons.get(pair, DEFAULT_MAX_HORIZON)
                           for pair in zip(d["variable"], d["duration"])], index=d.index)
        d = d[days <= limit]
    return _round_positions(d, position_columns(d))


def prepare_targets(targets, project_id=None):
    t = targets.copy()
    if project_id and "project_id" in t.columns:
        t = t[t["project_id"] == project_id]
    t = t[t["observation"].notna()].copy()
    t["datetime"] = utc(t["datetime"])
    t["site_id"] = t["site_id"].astype(str)
    if "duration" in t.columns:
        t["duration"] = t["duration"].astype(str)
    return _round_positions(t, position_columns(t))


def score_forecast(forecast, targets, config=None):
    """Score a forecast (a DataFrame of forecast rows) against targets: one row per forecast
    row with an observation, with `observation`, `crps` and `logs`. Needs the forecast's families
    to be supported (see the module's docstring)."""
    horizons = max_horizons(config) if config else None
    fc = prepare_forecast(forecast, horizons)
    t = prepare_targets(targets, (config or {}).get("project_id"))
    positions = [c for c in position_columns(fc) if c in t.columns]
    keys = ["site_id", "datetime", "variable", *(["duration"] if "duration" in t.columns else []),
            *positions]
    joined = fc.merge(t[[*keys, "observation"]].drop_duplicates(keys), on=keys, how="inner")
    if joined.empty:
        sys.exit("No forecast row has an observation in the targets (rows are matched on "
                 f"{', '.join(keys)}); check the dates and the sites.")
    group = ["model_id", "reference_datetime", "site_id", *positions, "datetime", "family",
             "variable", "duration"]
    rows = []
    for key, g in joined.groupby(group, sort=False, dropna=False):
        family = key[group.index("family")]
        if family == "sample":
            parameters = g["prediction"].to_numpy(float)
        else:
            parameters = dict(zip(g["parameter"], g["prediction"].astype(float)))
            missing = [p for p in FAMILIES.get(family, ()) if p not in parameters]
            if missing:
                raise Unsupported(f"a {family} forecast needs the parameters {', '.join(FAMILIES[family])}")
        crps, logs = crps_logs(family, parameters, float(g["observation"].iloc[0]))
        rows.append((*key, float(g["observation"].iloc[0]), crps, logs))
    out = pd.DataFrame(rows, columns=[*group, "observation", "crps", "logs"])
    return out


def summarize_scores(scores, reference=None, by=()):
    """Means by variable and model (and `by`: "horizon" or any column), with skill against the
    `reference` model: 1 - mean CRPS / the reference's, over the forecasts both made."""
    rows = scores[scores["crps"].notna()].copy()
    rows["horizon"] = ((rows["datetime"] - rows["reference_datetime"]).dt.total_seconds() / 86400).round(6)
    rows["date"] = rows["reference_datetime"].dt.date
    positions = position_columns(rows)
    keys = ["variable", "site_id", *positions, "reference_datetime", "datetime"]
    rows["crps_base"] = np.nan
    if reference is not None:
        base = rows[rows["model_id"] == reference][[*keys, "crps"]].drop_duplicates(keys)
        rows = rows.drop(columns="crps_base").merge(base.rename(columns={"crps": "crps_base"}),
                                                    on=keys, how="left")
    rows["matched"] = rows["crps_base"].notna()
    groups = ["variable", "model_id", *by]
    summary = rows.groupby(groups, dropna=False).agg(
        n=("crps", "size"), n_dates=("date", "nunique"), crps=("crps", "mean"),
        logs=("logs", lambda x: x.replace([np.inf, -np.inf], np.nan).mean()),
        n_matched=("matched", "sum")).reset_index()
    matched = rows[rows["matched"]].groupby(groups, dropna=False).agg(
        forecast=("crps", "mean"), baseline=("crps_base", "mean")).reset_index()
    summary = summary.merge(matched, on=groups, how="left")
    summary["skill"] = np.where(summary["baseline"] > 0, 1 - summary["forecast"] / summary["baseline"], np.nan)
    return (summary.drop(columns=["forecast", "baseline"])
            [[*groups, "n", "n_dates", "crps", "logs", "skill", "n_matched"]]
            .sort_values(["variable", "crps"]).reset_index(drop=True))


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge score", description=__doc__.split("\n")[0])
    parser.add_argument("files", nargs="+", help="forecast files (csv, csv.gz or parquet)")
    parser.add_argument("--targets", help="the targets: a file or an address "
                                          "(default: the challenge's, from challenge.yaml)")
    parser.add_argument("--reference", metavar="MODEL_ID",
                        help="the model skill is measured against (its forecast must be in FILES)")
    parser.add_argument("--by-horizon", action="store_true",
                        help="summarise by horizon in days as well")
    parser.add_argument("--out", help="write each scored forecast row to this .csv or .parquet file")
    args = parser.parse_args(argv)

    config = None
    source = settings().get("config")
    if source:
        config = yaml.safe_load(load_text(source)) or {}
    targets_url = args.targets or url("targets_url")
    targets = read_table(targets_url)
    forecast = pd.concat([read_forecast(f) for f in args.files], ignore_index=True)
    try:
        scores = score_forecast(forecast, targets, config)
    except Unsupported as problem:
        sys.exit(str(problem))
    if args.out:
        (scores.to_parquet if args.out.endswith(".parquet") else scores.to_csv)(args.out, index=False)
    shown = summarize_scores(scores, reference=args.reference,
                             by=["horizon"] if args.by_horizon else [])
    print(f"scored {len(scores)} forecast rows against {targets_url}")
    with pd.option_context("display.width", 140, "display.max_columns", 20,
                           "display.float_format", "{:.4f}".format):
        print(shown.to_string(index=False))
