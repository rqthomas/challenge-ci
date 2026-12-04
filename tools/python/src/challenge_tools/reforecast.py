"""Reforecasts: forecasts made now for past dates, with only the data that existed on each date.

Usage:
  challenge reforecast tasks ID                       the reference dates of a set and its files
  challenge reforecast get ID --reference-date DATE [--out DIR]
                                                      one reference date's train, eval and weather files
  challenge reforecast score ID FILE_OR_DIR [...] [--reference MODEL_ID] [--by-horizon]
                                                      score forecasts against the eval files
  challenge reforecast check FILE [...]               check reforecast files before pushing them
                                                      (the set is the folder: reforecasts/<ID>/...)

A challenge lists its reforecast sets in the `reforecasts` block of its configuration (named in
challenge.yaml). For each set and each of its reference dates (past dates) it publishes four files, already
cut so that nothing after the reference date is in them:

  train             the targets known at the reference date (what a forecaster then had)
  eval              the observations a forecast from the reference date is scored on
  weather_forecast  the NOAA GEFS run initialised at the reference date (31 members, hourly)
  weather_history   the GEFS analysis (hourly) for the whole past up to the reference date

and a manifest saying how each was cut. Train a model for a reference date on that reference date's train and
weather_history files only, forecast with its weather_forecast, and write a forecast file whose
reference_datetime is the reference date and with a `reforecast_id` column naming the set in every row
(required). Put the files under reforecasts/<ID>/ in your repository (not in
forecasts/) and push: the challenge scores them on the eval files, and shows them on its
Reforecasts page. `score` gives the same numbers locally first.

In Python: `reforecast.read(ID, "train", reference_date="2024-02-01")` returns a DataFrame. Needs pyarrow
(the [parquet] extra); a private bucket needs S3_KEY and S3_SECRET (and [s3]).
"""
import argparse
import json
import os
import sys
from datetime import date, timedelta
from pathlib import Path

import pandas as pd
import yaml

from .check_forecast import read_forecast
from .s3 import _private_object, _use_key, read_parquet
from .score import Unsupported, score_forecast, summarize_scores
from .settings import load_text, settings

KINDS = ("train", "eval", "weather_forecast", "weather_history")


def config():
    """The challenge's configuration, from challenge.yaml."""
    source = settings().get("config")
    if not source:
        sys.exit("challenge.yaml does not name the challenge's configuration (`config`).")
    return yaml.safe_load(load_text(source)) or {}


def _days(every):
    """Days in an ISO 8601 duration of whole days or weeks (P7D, P1W)."""
    import re
    m = re.fullmatch(r"P(?:(\d+)W)?(?:(\d+)D)?", str(every))
    if not m or not any(m.groups()):
        sys.exit(f"`every` must be whole days or weeks, such as P7D, not {every!r}")
    return int(m.group(1) or 0) * 7 + int(m.group(2) or 0)


def reference_dates(spec):
    """The reference dates of a set: its list of dates, or its `from`, `to` and `every` (as the engine)."""
    dates = spec.get("reference_dates")
    if isinstance(dates, dict):
        start, end = date.fromisoformat(str(dates["from"])), date.fromisoformat(str(dates["to"]))
        step = timedelta(days=_days(dates.get("every", "P7D")))
        out, day = [], start
        while day <= end:
            out.append(day)
            day += step
    else:
        out = [date.fromisoformat(str(d)) for d in (dates or [])]
    return sorted(set(out))


def find_set(cfg, set_id):
    for spec in cfg.get("reforecasts") or []:
        if spec.get("id") == set_id:
            return spec
    known = ", ".join(str(s.get("id")) for s in cfg.get("reforecasts") or []) or "none"
    sys.exit(f"The challenge has no reforecast set {set_id!r} (its sets: {known}).")


# The name before the rename to reference dates, kept so older scripts still run.
origins = reference_dates


def url(cfg, set_id, kind, reference_date):
    """The address of one file of a set (kind: train, eval, weather_forecast, weather_history or
    manifest), named as the engine names it from the challenge's targets_bucket."""
    bucket = str(cfg["targets_bucket"]).strip("/") + "-reforecast"
    base = (f"https://{cfg['endpoint']}/{bucket}/project_id={cfg['project_id']}/"
            f"reforecast_id={set_id}")
    if kind == "manifest":
        return f"{base}/manifest/reference_date={reference_date}.json"
    return f"{base}/{kind}/reference_date={reference_date}/part-0.parquet"


def read(set_id, kind, reference_date, cfg=None):
    """One file of one reference date as a DataFrame, or None when the set has no such file (a package
    without weather, or a reference date not built yet)."""
    cfg = cfg or config()
    address = url(cfg, set_id, kind, reference_date)
    try:
        return read_parquet(address)
    except Exception as problem:                      # a file that is not there
        if "404" in str(problem) or "Not Found" in str(problem) or "NoSuchKey" in str(problem):
            return None
        raise


def manifest(set_id, reference_date, cfg=None):
    cfg = cfg or config()
    address = url(cfg, set_id, "manifest", reference_date)
    if _use_key(address):
        body, _ = _private_object(address)
        return json.loads(body)
    return json.loads(load_text(address))


def at_positions(d, spec):
    """Rows at the set's focal positions (`positions`: z with z_ref, and optionally site_id and
    variable), as the challenge keeps them: a row with no z is always kept; without `positions`,
    every row is."""
    positions = spec.get("positions")
    if not positions or "z" not in d.columns:
        return pd.Series(True, index=d.index)
    z = pd.to_numeric(d["z"], errors="coerce").round(3)
    z_ref = d["z_ref"].astype("object") if "z_ref" in d.columns else pd.Series(None, index=d.index)
    keep = z.isna()
    for p in positions:
        match = z.notna() & (z == round(float(p["z"]), 3))
        if p.get("z_ref") is not None:
            match &= z_ref == p["z_ref"]
        for column in ("site_id", "variable"):
            if p.get(column) is not None:
                wanted = p[column] if isinstance(p[column], list) else [p[column]]
                match &= d[column].astype(str).isin([str(w) for w in wanted])
        keep |= match
    return keep


def check_reforecast(path, cfg, set_id):
    """The problems that would make the challenge refuse a reforecast file of a set: the format
    checks of `challenge check-forecast`, then the set's (reference dates that are the set's, the
    set's variables). Rows the set does not take are reported, not refused, as the challenge
    drops them; a file with none it takes is a problem."""
    from .check_forecast import check
    summary, problems, d = check(path)
    if summary:
        print(summary)
    if problems:
        return problems
    if "reforecast_id" not in d.columns or d["reforecast_id"].isna().any():
        return [f"a reforecast needs a reforecast_id column naming its set ({set_id}) in every row"]
    named = set(d["reforecast_id"].astype(str))
    if named != {set_id}:
        return [f"the reforecast_id in the file ({', '.join(sorted(named))}) is not {set_id}"]
    spec = find_set(cfg, set_id)
    allowed = {str(o) for o in reference_dates(spec)}
    reference = d["reference_datetime"].astype(str).str[:10]
    keep = reference.isin(allowed)
    if spec.get("variables"):
        keep &= d["variable"].isin(spec["variables"])
    if spec.get("sites"):
        keep &= d["site_id"].astype(str).isin([str(x) for x in spec["sites"]])
    keep &= at_positions(d, spec)
    print(f"{set_id}: keeps {int(keep.sum())} of {len(d)} rows")
    if (~keep).any():
        print(f"  drops {int((~keep).sum())}: reference date not one of the set's, or variable, site or "
              "position not the set's")
    return [] if keep.any() else [f"{set_id} would keep none of the rows"]


def cmd_tasks(args):
    cfg = config()
    spec = find_set(cfg, args.id)
    days = reference_dates(spec)
    print(f"{args.id}: {spec.get('title', args.id)}")
    print(f"  {len(days)} reference dates, {days[0]} to {days[-1]}; variables "
          f"{', '.join(spec.get('variables') or ['all of the group']) }; horizon "
          f"{spec.get('horizon', 'the variables` max_horizon')} days")
    for d in days:
        print(f"  {d}  {url(cfg, args.id, 'train', d)}")


def cmd_get(args):
    cfg = config()
    spec = find_set(cfg, args.id)
    reference_date = date.fromisoformat(args.reference_date)
    if reference_date not in reference_dates(spec):
        sys.exit(f"{args.reference_date} is not a reference date of {args.id} (see `challenge reforecast tasks {args.id}`).")
    out = Path(args.out) / args.id / str(reference_date)
    out.mkdir(parents=True, exist_ok=True)
    for kind in KINDS:
        data = read(args.id, kind, reference_date, cfg)
        if data is None:
            print(f"  {kind}: not published for this reference date")
            continue
        data.to_parquet(out / f"{kind}.parquet", index=False)
        print(f"  {kind}: {len(data):,} rows -> {out / (kind + '.parquet')}")
    try:
        (out / "manifest.json").write_text(json.dumps(manifest(args.id, reference_date, cfg), indent=2))
    except Exception:                                 # a reference date not built yet
        print("  manifest: not published for this reference date")


def forecast_files(paths):
    found = []
    for p in map(Path, paths):
        if p.is_dir():
            found += sorted(x for x in p.rglob("*") if x.name.endswith((".csv", ".csv.gz", ".parquet")))
        else:
            found.append(p)
    return found


def cmd_score(args):
    cfg = config()
    spec = find_set(cfg, args.id)
    files = forecast_files(args.files)
    if not files:
        sys.exit("No forecast files given.")
    forecast = pd.concat([read_forecast(f) for f in files], ignore_index=True)
    wanted = {date.fromisoformat(str(d)[:10]) for d in forecast["reference_datetime"].astype(str)}
    allowed = set(reference_dates(spec))
    bad = sorted(wanted - allowed)
    if bad:
        print(f"  ignored: reference dates that are not {args.id}'s: {', '.join(map(str, bad))}")
    evals = [read(args.id, "eval", d, cfg) for d in sorted(wanted & allowed)]
    evals = [e for e in evals if e is not None]
    if not evals:
        sys.exit("No eval file for these reference dates (is the set built?).")
    keep = forecast["reference_datetime"].astype(str).str[:10].isin({str(d) for d in allowed})
    try:
        scores = score_forecast(forecast[keep], pd.concat(evals, ignore_index=True), cfg)
    except Unsupported as problem:
        sys.exit(str(problem))
    if args.out:
        (scores.to_parquet if args.out.endswith(".parquet") else scores.to_csv)(args.out, index=False)
    table = summarize_scores(scores, reference=args.reference,
                             by=["horizon"] if args.by_horizon else [])
    print(f"scored {len(scores)} forecast rows of {len(wanted & allowed)} reference date(s) of {args.id}")
    with pd.option_context("display.width", 140, "display.max_columns", 20,
                           "display.float_format", "{:.4f}".format):
        print(table.to_string(index=False))


def set_of(path):
    """The set a file under reforecasts/<id>/ belongs to, or None."""
    parts = Path(path).parts
    for i, part in enumerate(parts[:-1]):
        if part == "reforecasts" and i + 1 < len(parts) - 1:
            return parts[i + 1]
    return None


def cmd_check(args):
    cfg = config()
    failed = False
    for file in args.files:
        set_id = args.id or set_of(file)
        if not set_id:
            print(f"{file}: not under reforecasts/<set id>/; give --id")
            failed = True
            continue
        problems = check_reforecast(file, cfg, set_id)
        if problems:
            print(f"{file}: PROBLEMS:\n- " + "\n- ".join(problems))
            failed = True
        else:
            print(f"{file}: no problems found")
    if failed:
        sys.exit(1)


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge reforecast", description=__doc__.split("\n")[0])
    sub = parser.add_subparsers(dest="command", required=True)
    tasks = sub.add_parser("tasks", help="the reference dates of a set and its files")
    tasks.add_argument("id")
    get = sub.add_parser("get", help="download one reference date's files")
    get.add_argument("id")
    get.add_argument("--reference-date", "--origin", dest="reference_date", required=True)
    get.add_argument("--out", default="reforecast-data")
    score = sub.add_parser("score", help="score forecast files against the eval files")
    score.add_argument("id")
    score.add_argument("files", nargs="+")
    score.add_argument("--reference", metavar="MODEL_ID")
    score.add_argument("--by-horizon", action="store_true")
    score.add_argument("--out")
    check = sub.add_parser("check", help="check reforecast files (the set is their folder)")
    check.add_argument("files", nargs="+")
    check.add_argument("--id", help="the set, when the files are not under reforecasts/<id>/")
    args = parser.parse_args(argv)
    {"tasks": cmd_tasks, "get": cmd_get, "score": cmd_score, "check": cmd_check}[args.command](args)
