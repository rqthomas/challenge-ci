"""Check a forecast file before you push it.

Usage:  challenge check-forecast forecasts/my_forecast.csv.gz [--challenge CONFIG ...]

A forecast is a .csv, .csv.gz or .parquet file (parquet needs pyarrow, the [parquet] extra).

Checks the things a challenge rejects a file for: the columns it needs, one model, dates
after each reference date, missing predictions, one family, the parameters of the family
and duplicate rows. For each challenge it also checks the challenge's position columns (z/z_ref,
lat/lon, x/y or i/j: types, ranges, pairs given together), the columns it refuses, and its limit
on rows per file. The file name does not matter: a challenge identifies a forecast by its
model_id and reference_datetime columns.

One file can go to several challenges, and each keeps only the rows that belong to it. Give
--challenge the challenge's challenge_configuration.yaml (a path or an https:// address),
once for each challenge you submit to, and the rows each challenge would keep and drop are
listed, with the reason. Without --challenge the challenge named in challenge.yaml is used. A row
is kept when its project_id label is empty or the challenge's, its variable and duration are
forecast by a target group, and its site is one of that group's sites.

Exit status 0 means no problem was found; 1 means there was one (printed). Needs pandas and
pyyaml.
"""
import argparse
import re
import sys

import pandas as pd
import yaml

from .positions import builtin_rules, check_positions
from .settings import config_groups, load_text, relative_to, settings

NEED = ["model_id", "reference_datetime", "datetime", "duration", "site_id", "variable",
        "family", "parameter", "prediction"]

# The engine's default for submissions$max_rows (rows per file).
DEFAULT_MAX_ROWS = 5_000_000

# The file types a challenge reads as forecasts (the engine's is_submission_file()).
FORECAST_FILE = re.compile(r"\.(csv|csv\.gz|parquet)$")


def read_forecast(path, columns=None):
    """Read a forecast file: parquet, or a CSV (.csv or .csv.gz), told by the name.

    Parquet needs pyarrow (the [parquet] extra)."""
    if str(path).endswith(".parquet"):
        try:
            return pd.read_parquet(path, columns=columns)
        except ImportError:
            sys.exit("Reading a parquet forecast needs pyarrow: "
                     "pip install \"challenge-tools[parquet] @ ...\" (or pip install pyarrow).")
    return pd.read_csv(path, usecols=columns)


def utc(column):
    """Dates and date-times as UTC; a value without a time zone is taken to be UTC."""
    return pd.to_datetime(column, utc=True)


def check(path):
    """Return (summary, problems, forecast) for one forecast file."""
    d = read_forecast(path)
    missing = [c for c in NEED if c not in d.columns]
    if missing:
        return "", [f"missing columns: {missing}"], d

    problems = []
    if d["model_id"].nunique() != 1:
        problems.append(f"one model_id per file, found {list(d['model_id'].unique())}")
    reference = utc(d["reference_datetime"])
    if (utc(d["datetime"]) <= reference).any():
        problems.append("datetime must be after its reference_datetime")
    if d["prediction"].isna().any():
        problems.append("prediction has missing values")
    if d["family"].nunique() != 1:
        problems.append("one family per file")
    elif d["family"].iloc[0] == "normal":
        if set(d["parameter"].astype(str)) != {"mu", "sigma"}:
            problems.append("a normal forecast needs the parameters mu and sigma")
    elif d["family"].iloc[0] in ("ensemble", "sample"):
        if d["parameter"].nunique() > 500:
            problems.append("more than 500 ensemble members")
    # A row is also identified by its position (z, lat, ...), when the file has one.
    positions = [c for c in builtin_rules() if c in d.columns]
    keys = ["reference_datetime", "site_id", *positions, "datetime", "variable", "duration",
            "parameter"]
    if "project_id" in d.columns:
        keys.append("project_id")
    if d.duplicated(keys).any():
        problems.append("duplicate rows (reference_datetime, site, datetime, variable, "
                        "duration, parameter)")

    summary = (f"{len(d)} rows, {d['site_id'].nunique()} sites, {d['variable'].nunique()} variables, "
               f"{d['parameter'].nunique()} parameters or members, "
               f"{reference.dt.date.nunique()} reference date(s)")
    return summary, problems, d


def challenge_rules(source):
    """(project_id, {(variable, duration): set of site ids}, min reference date) of a challenge."""
    config = yaml.safe_load(load_text(source))
    sites_cfg = config.get("sites") or {}
    sites_url = sites_cfg.get("metadata_url") or (config.get("catalog_config") or {}).get(
        "site_metadata_url")
    sites = pd.read_csv(relative_to(source, sites_url))
    id_column = (sites_cfg.get("columns") or {}).get("site_id", "field_site_id")
    allowed = {}
    groups = config_groups(config)
    for name, group in groups.items():
        column = group.get("sites_column") or name.lower()
        if column not in sites.columns and not group.get("sites_column") and len(groups) == 1:
            members = set(sites[id_column].astype(str))   # one group: every site (as the engine)
        else:
            members = set(sites.loc[sites[column].astype(str).isin(["1", "True", "true"]),
                                    id_column].astype(str))
        # A group names its variables in `variable` and `duration`, or once each in group_vars.
        vars_ = group.get("group_vars") or {}
        variables = group.get("variable") or list(vars_)
        durations = group.get("duration") or [v["duration"] for v in vars_.values()]
        for variable, duration in zip(variables, durations):
            allowed.setdefault((variable, duration), set()).update(members)
    minimum = (config.get("submissions") or {}).get("min_reference_date")
    return config["project_id"], allowed, (pd.Timestamp(minimum) if minimum else None)


def too_late(d, config, now=None):
    """Rows the challenge would refuse as real time: a reference date more than
    `submissions: max_late_days` before now (when it would be published). None when not set."""
    late = (config.get("submissions") or {}).get("max_late_days")
    if late is None:
        return None
    today = (now or pd.Timestamp.now(tz="UTC")).normalize().tz_localize(None)
    reference = pd.to_datetime(d["reference_datetime"], utc=True).dt.tz_localize(None).dt.normalize()
    return reference < today - pd.Timedelta(days=float(late))


def rows_kept(d, project_id, allowed, minimum):
    """Which rows of the forecast a challenge keeps, and why it drops the others."""
    reason = pd.Series("", index=d.index)
    if "project_id" in d.columns:
        other = d["project_id"].notna() & (d["project_id"] != project_id)
        reason[other & (reason == "")] = "labelled for another challenge"
    if minimum is not None:
        early = pd.to_datetime(d["reference_datetime"]).dt.tz_localize(None) < minimum
        reason[early & (reason == "")] = f"reference date before {minimum.date()}"
    pairs = list(zip(d["variable"], d["duration"]))
    known = pd.Series([pair in allowed for pair in pairs], index=d.index)
    reason[~known & (reason == "")] = "variable and duration are not forecast by this challenge"
    at_site = pd.Series([site in allowed.get(pair, ()) for site, pair
                         in zip(d["site_id"].astype(str), pairs)], index=d.index)
    reason[~at_site & (reason == "")] = "site is not one of this challenge's sites for the variable"
    return reason


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge check-forecast",
                                     description=__doc__.split("\n")[0])
    parser.add_argument("file")
    parser.add_argument("--challenge", action="append", default=[], metavar="CONFIG",
                        help="a challenge's challenge_configuration.yaml (path or https:// "
                             "address); repeat for each challenge")
    args = parser.parse_args(argv)

    summary, problems, d = check(args.file)
    if summary:
        print(summary)
    if not args.challenge and settings().get("config"):
        args.challenge = [settings()["config"]]
    for source in args.challenge:
        if problems and not summary:
            break
        project_id, allowed, minimum = challenge_rules(source)
        config = yaml.safe_load(load_text(source)) or {}
        # The challenge's position columns and refused columns (its key_columns, rejected_columns).
        errors, notes = check_positions(d, config)
        for note in notes:
            print(f"  note: {note}")
        problems += [f"{project_id}: {e}" for e in errors]
        max_rows = (config.get("submissions") or {}).get("max_rows", DEFAULT_MAX_ROWS)
        if len(d) > max_rows:
            problems.append(f"{project_id}: the file has {len(d):,} rows; the challenge reads at "
                            f"most {int(max_rows):,} per file (split it into several files)")
        reason = rows_kept(d, project_id, allowed, minimum)
        late = too_late(d, config)
        if late is not None:
            reason[late & (reason == "")] = (
                "reference date too long ago for real time (a forecast for a past date belongs "
                "under reforecasts/)")
        kept = int((reason == "").sum())
        print(f"{project_id}: keeps {kept} of {len(d)} rows")
        if kept == 0:
            problems.append(f"{project_id} would keep none of the rows")
        for why, n in reason[reason != ""].value_counts().items():
            print(f"  drops {n}: {why}")
    if problems:
        print("PROBLEMS:\n- " + "\n- ".join(problems))
        sys.exit(1)
    print("no problems found")

