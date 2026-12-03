"""Daily weather at points, from the NOAA GEFS datasets on dynamical.org: any variables you choose.

dynamical.org publishes weather datasets as Icechunk repositories (cloud-optimized Zarr)
that anyone can read over HTTPS, with no account. This reads two of its NCEP Global Ensemble
Forecast System (GEFS) datasets at the grid cell nearest each site:

  forecast  "NOAA GEFS forecast, 35 day": 31 ensemble members (0-30) initialized every day at
            00 UTC since 2020-10-01, 3-hourly steps for 10 days then 6-hourly, to 35 days.
            https://dynamical.org/catalog/noaa-gefs-forecast-35-day/
  analysis  "NOAA GEFS analysis": the model's best estimate of past weather, made by joining
            the first hours of each historical forecast into one 3-hourly series since 2000.
            It is the same model, so a relationship fitted to it carries over to the forecast.
            https://dynamical.org/catalog/noaa-gefs-analysis/

Data: NOAA NWS NCEP GEFS, processed by dynamical.org (CC BY 4.0).

Usage (every mode writes a CSV; --variables takes any of the names `list` prints):

  challenge weather list
      The 27 variables: name, units, how each step is defined, description.

  challenge weather history SITES OUT --date 2026-10-31 --days 365 \\
        --variables temperature_2m relative_humidity_2m
      The weather each day for the `days` days up to --date, from the analysis.
      Columns: site_id, date, then one column per variable.

  challenge weather forecast SITES OUT --date 2026-11-20 --horizon 30 \\
        --variables temperature_2m relative_humidity_2m
      The ensemble forecast, one row per member and day for the days after the run.
      Columns: site_id, init_date, ensemble_member, date, then one column per variable.
      If the run of --date is not complete yet, an earlier one is used (up to --max-back days
      before, default 3); with --max-back 0 only that run is used, and the command exits with
      status 75 ("try again later") when it is not complete.

  challenge weather history|forecast ... --hourly
      Hourly values instead of daily (see "Hourly values" below). Columns: site_id, latitude,
      longitude (of the grid cell used), [init_date, ensemble_member,] datetime, then one column per
      variable (plain names only). With --with-start (forecast), also the run's start time (hour 0):
      instant variables' values at the start, and averages (short-wave scaled by the sun's angle in
      the hour before the start) from the first step, as FLARE's gefs4cast stage files did.

SITES is a CSV with site_id, latitude and longitude columns.

Daily values: the 3-hourly (or 6-hourly) steps of each UTC day are averaged, except that a
variable whose steps are a maximum (maximum_temperature_2m) or minimum
(minimum_temperature_2m) over the step uses max or min. To choose, add a statistic to a
name: temperature_2m:max, temperature_2m:min, relative_humidity_2m:min (mean, min, max or
sum); the column is then named temperature_2m_max and so on. Values keep the dataset's
units (see `list`). Note that precipitation_surface is a rate in kg m-2 s-1, which is mm per
second: its daily mean times 86400 is the day's total in mm (summing the steps would not be).

Hourly values: the 3-hourly (6-hourly after 10 days of a forecast) steps are made hourly by the
kind of variable (its step type in `list`), as FLARE's gefs4cast stage files did:
  instant   (temperature, humidity, pressure, wind components): interpolated linearly in time; the
            value at a datetime is the value at that time.
  avg       (precipitation, radiation, cloud cover): the average over the step is kept for each of its
            hours, so totals are unchanged; the value at a datetime is the average over the hour that
            ends then. Radiation and cloud cover are first turned into averages over each step: in
            GEFS they are averages over the last 6 hours at 00, 06, 12 and 18 UTC and the last 3
            hours at 03, 09, 15 and 21 UTC (kept within 0 and, for percentages, 100, which the
            conversion can overshoot by rounding). Short-wave radiation is then spread over the step's hours
            with the sun's angle at the site (zero at night), keeping the step's average.
  min/max   (maximum_temperature_2m, minimum_temperature_2m): the step's value for each of its hours.
Only hours with a step on each side are given (and, with --with-start, the run's start time).

Only the grid cells you ask for are downloaded, a few megabytes. Needs Python 3.11 or newer
(zarr 3, icechunk) and the weather extra:
  pip install "challenge-tools[weather]"

In Python: `from challenge_tools import weather`, then `weather.history(...)` and
`weather.forecast(...)` (they return data frames).
"""
import argparse
import sys

import numpy as np
import pandas as pd

STAC_CATALOG = "https://stac.dynamical.org/catalog.json"
FORECAST = "noaa-gefs-forecast-35-day"   # init_time x ensemble_member x lead_time x lat x lon
NOT_READY = 75   # exit status of the command line when the run asked for is not complete
ANALYSIS = "noaa-gefs-analysis"          # time x lat x lon, 3-hourly
STATS = ("mean", "min", "max", "sum")
STEPS_PER_DAY_ANALYSIS = 8               # 3-hourly


def open_dataset(name):
    """Open a dynamical.org dataset lazily. Nothing is downloaded until values are loaded."""
    try:
        import icechunk
        import pystac
        import xarray as xr
    except ImportError as missing:
        raise SystemExit(f"{missing}. The weather reader needs Python 3.11 or newer and "
                         'pip install "challenge-tools[weather]".')
    catalog = pystac.Catalog.from_file(STAC_CATALOG)
    asset = catalog.get_child(name).assets["icechunk-https"]
    repo = icechunk.Repository.open(icechunk.http_storage(asset.href))
    session = repo.readonly_session("main")
    return xr.open_zarr(session.store, chunks=None)


def parse_variables(specs, ds):
    """Turn `name` or `name:stat` into (column, name, stat), checking the names exist."""
    parsed = []
    for spec in specs:
        name, _, stat = spec.partition(":")
        if name not in ds.data_vars:
            close = [v for v in ds.data_vars if name.split("_")[0] in v][:5]
            hint = f" Did you mean one of: {', '.join(close)}?" if close else ""
            sys.exit(f"'{name}' is not a GEFS variable.{hint} Run `challenge weather list` to see them all.")
        if stat and stat not in STATS:
            sys.exit(f"'{spec}': the statistic must be one of {', '.join(STATS)}.")
        step_type = ds[name].attrs.get("step_type")
        default = step_type if step_type in ("min", "max") else "mean"
        parsed.append((f"{name}_{stat}" if stat else name, name, stat or default))
    if len({column for column, _, _ in parsed}) != len(parsed):
        sys.exit("The same variable and statistic was given twice.")
    return parsed


def point(ds, site):
    """The series at the grid cell nearest a site (longitudes run -180 to 179.75)."""
    return ds.sel(latitude=site.latitude, longitude=site.longitude, method="nearest")


def daily(frame, key, parsed):
    """Aggregate steps to UTC days: `frame` has a `date` column, the variables and `key` columns."""
    # Named aggregation, so one variable can appear twice with different statistics.
    named = {column: pd.NamedAgg(column=name, aggfunc=stat) for column, name, stat in parsed}
    return frame.groupby(key + ["date"]).agg(**named)


def history(sites, end, days, parsed_specs):
    """Daily weather for the `days` days up to `end`, from the GEFS analysis."""
    analysis = open_dataset(ANALYSIS)
    parsed = parse_variables(parsed_specs, analysis)
    names = sorted({name for _, name, _ in parsed})
    start = end - pd.Timedelta(days=days - 1)
    rows = []
    for site in sites.itertuples():
        # Whole days only: the steps from 00 to 21 UTC of `start` .. `end`.
        data = point(analysis[names], site).sel(
            time=slice(start, end + pd.Timedelta(hours=21))).load()
        frame = data.to_dataframe()[names]
        frame["date"] = frame.index.normalize()
        full = frame.groupby("date").size() == STEPS_PER_DAY_ANALYSIS
        table = daily(frame, [], parsed)
        table = table[full.reindex(table.index).fillna(False).values].reset_index()
        table["date"] = table["date"].dt.strftime("%Y-%m-%d")
        table.insert(0, "site_id", site.site_id)
        rows.append(table)
    return pd.concat(rows, ignore_index=True)


class RunNotReady(Exception):
    """The GEFS run asked for is not complete in the dataset yet."""


def complete_run(ds, names, sites, init_date, max_back):
    """The newest complete run on or before `init_date`, going back at most `max_back` days."""
    first = sites.iloc[0]
    for back in range(max_back + 1):
        init = init_date - pd.Timedelta(days=back)
        if init not in ds["init_time"].values:
            continue
        last_step = point(ds[names[0]], first).sel(init_time=init).isel(lead_time=-1)
        if not np.isnan(last_step.load()).any():
            break
    else:
        if max_back == 0:
            raise RunNotReady(f"The GEFS run of {init_date.date()} is not complete yet.")
        raise RunNotReady(f"No complete GEFS run found on or before {init_date.date()}.")
    print(f"Using the GEFS run initialized {init} ({back} day(s) before {init_date.date()})",
          file=sys.stderr)
    return init


def forecast(sites, init_date, horizon, parsed_specs, max_back=3):
    """Daily weather for each ensemble member, for `horizon` days after the run.

    The dataset is updated once a day, at about 06:45 UTC. That update adds the first part of
    the same day's run (about 13 days) and completes the run of the day before, so a run
    is complete from about 06:45 UTC the next day. It is complete only when its last lead
    time has data. With the default `max_back` a run that is not
    complete is skipped for the one before it, up to `max_back` days earlier. With
    `max_back=0` only the run of `init_date` is used, and RunNotReady is raised if it is
    not complete (the caller can try again later).
    """
    ds = open_dataset(FORECAST)
    parsed = parse_variables(parsed_specs, ds)
    names = sorted({name for _, name, _ in parsed})
    init = complete_run(ds, names, sites, init_date, max_back)

    rows = []
    for site in sites.itertuples():
        run = point(ds[names], site).sel(init_time=init).load()
        frame = run.to_dataframe()[names].reset_index()
        # Each step's valid time is the run's start plus its lead time; group the steps by day.
        frame["date"] = (init + frame["lead_time"]).dt.normalize()
        table = daily(frame, ["ensemble_member"], parsed).reset_index()
        table = table[(table["date"] > init) & (table["date"] <= init + pd.Timedelta(days=horizon))]
        table["date"] = table["date"].dt.strftime("%Y-%m-%d")
        table.insert(0, "site_id", site.site_id)
        table.insert(1, "init_date", init.strftime("%Y-%m-%d"))
        rows.append(table.dropna())
    columns = ["site_id", "init_date", "ensemble_member", "date"] + [c for c, _, _ in parsed]
    return pd.concat(rows, ignore_index=True)[columns]


# Hourly values -------------------------------------------------------------------------------

SHORTWAVE = "downward_short_wave_radiation_flux_surface"


def windowed(ds, name):
    """True for an `avg` variable whose value is an average over the last 6 hours at 00/06/12/18
    UTC and the last 3 hours at 03/09/15/21 UTC (GRIB style), not over the last step."""
    return "last 6 hour period" in str(ds[name].attrs.get("comment", ""))


def interval_means(frame, names, ds, group):
    """Turn each `avg` variable into its average over the step ending at each row's `time`.

    `frame` is sorted by `group` and `time`. Precipitation already is ("since the previous forecast
    step"). For the GRIB-style windows, a 6-hour average at 06 UTC whose step is 3 hours (the 03 UTC
    value covering the first half) gives the 03-06 average as 2 * v(06) - v(03). The first row of
    each group has no step before it, so its averages are missing.
    """
    out = frame.copy()
    previous_time = out.groupby(group)["time"].shift(1) if group else out["time"].shift(1)
    out["step_hours"] = (out["time"] - previous_time).dt.total_seconds() / 3600
    for name in names:
        if ds[name].attrs.get("step_type") != "avg":
            continue
        value = out[name]
        if windowed(ds, name):
            previous = out.groupby(group)[name].shift(1) if group else value.shift(1)
            window = np.where(out["time"].dt.hour % 6 == 0, 6.0, 3.0)
            half = (window == 6) & (out["step_hours"] == 3)
            value = np.where(half, 2 * value - previous, value)
            # The difference can overshoot the variable's range a little (the stored values are rounded).
            upper = 100 if ds[name].attrs.get("units") == "percent" else None
            value = pd.Series(np.clip(value, 0, upper), index=out.index)
        out[name] = value.where(out["step_hours"].notna())
    return out


def cos_zenith(times, latitude, longitude):
    """Cosine of the solar zenith angle (0 when the sun is down) at UTC `times` (NOAA's approximation)."""
    times = pd.DatetimeIndex(times)
    day = times.day_of_year.values
    hour = times.hour.values + times.minute.values / 60
    gamma = 2 * np.pi / 365 * (day - 1 + (hour - 12) / 24)
    decl = (0.006918 - 0.399912 * np.cos(gamma) + 0.070257 * np.sin(gamma) - 0.006758 * np.cos(2 * gamma)
            + 0.000907 * np.sin(2 * gamma) - 0.002697 * np.cos(3 * gamma) + 0.00148 * np.sin(3 * gamma))
    eqtime = 229.18 * (0.000075 + 0.001868 * np.cos(gamma) - 0.032077 * np.sin(gamma)
                       - 0.014615 * np.cos(2 * gamma) - 0.040849 * np.sin(2 * gamma))
    solar_minutes = hour * 60 + eqtime + 4 * longitude
    hour_angle = np.radians(solar_minutes / 4 - 180)
    lat = np.radians(latitude)
    cz = np.sin(lat) * np.sin(decl) + np.cos(lat) * np.cos(decl) * np.cos(hour_angle)
    return np.clip(cz, 0, None)


def to_hourly(frame, names, ds, group, latitude, longitude, include_start=False):
    """Hourly values from native steps (see "Hourly values" in the module's help).

    `frame` has `group` columns, `time` and one column per variable, one row per step. Returns one row
    per group and hour strictly after the group's first step and up to its last, with `datetime`.
    With `include_start`, also the first step's time: instant variables' values there, averages
    from the first step (short-wave scaled by the sun's angle in the hour before it).
    """
    steps = interval_means(frame.sort_values(group + ["time"]), names, ds, group)
    pieces = []
    for key, part in (steps.groupby(group) if group else [((), steps)]):
        part = part.set_index("time")
        first = part.index[0] if include_start else part.index[0] + pd.Timedelta(hours=1)
        hours = pd.date_range(first, part.index[-1], freq="h")
        if len(hours) < 1 + include_start:
            continue
        out = pd.DataFrame(index=hours)
        # The step each hour falls in: the first step time at or after the hour (the start: the
        # first step after it).
        step_end = part.index[np.maximum(np.searchsorted(part.index.values, hours.values, side="left"), 1)]
        for name in names:
            kind = ds[name].attrs.get("step_type")
            if kind == "instant":
                series = part[name].dropna()
                out[name] = np.interp(hours.values.astype("int64"), series.index.values.astype("int64"),
                                      series.values) if len(series) > 1 else np.nan
                # Not across a missing step: an hour is missing if either step around it is.
                prev_ok = part[name].reindex(step_end).notna().values
                start = part.index[np.maximum(np.searchsorted(part.index.values, hours.values, side="left") - 1, 0)]
                out.loc[~(prev_ok & part[name].reindex(start).notna().values), name] = np.nan
            else:
                out[name] = part[name].reindex(step_end).values
        if SHORTWAVE in names:
            cz = cos_zenith(hours - pd.Timedelta(minutes=30), latitude, longitude)
            # Each step's mean sun angle over its own hours (not the start, which is outside it).
            inside = hours > part.index[0]
            weights = (pd.Series(cz[inside]).groupby(step_end[inside]).mean()
                       .reindex(step_end).values)
            factor = np.divide(cz, weights, out=np.zeros_like(cz), where=weights > 0)
            out[SHORTWAVE] = out[SHORTWAVE].values * factor
        out = out.rename_axis("datetime").reset_index()
        for column, value in zip(group, key if isinstance(key, tuple) else (key,)):
            out.insert(0, column, value)
        pieces.append(out)
    return pd.concat(pieces, ignore_index=True) if pieces else pd.DataFrame()


def plain_names(specs, ds):
    parsed = parse_variables(specs, ds)
    if any(column != name for column, name, _ in parsed):
        sys.exit("--hourly takes plain variable names (no :mean, :max, ...).")
    return [name for _, name, _ in parsed]


def history_hourly(sites, start, end, specs):
    """Hourly weather from `start` 00 UTC to `end` 23 UTC, from the GEFS analysis.

    Columns: site_id, latitude, longitude (of the grid cell), datetime, then the variables.
    """
    analysis = open_dataset(ANALYSIS)
    names = plain_names(specs, analysis)
    rows = []
    for site in sites.itertuples():
        # One step before the first hour, so that every hour has a step on each side.
        data = point(analysis[names], site).sel(
            time=slice(start - pd.Timedelta(hours=6), end + pd.Timedelta(hours=24))).load()
        frame = data.to_dataframe()[names].reset_index()[["time"] + names]
        table = to_hourly(frame, names, analysis, [], float(data.latitude), float(data.longitude))
        if table.empty:
            continue
        table = table[(table["datetime"] >= start) & (table["datetime"] < end + pd.Timedelta(days=1))]
        table.insert(0, "longitude", float(data.longitude))
        table.insert(0, "latitude", float(data.latitude))
        table.insert(0, "site_id", site.site_id)
        rows.append(table)
    return pd.concat(rows, ignore_index=True)


def forecast_hourly(sites, init_date, horizon, specs, max_back=0, include_start=False):
    """Hourly forecast of each ensemble member, for the hours after the run up to `horizon` days
    (and the run's start time with `include_start`; see to_hourly()).

    Columns: site_id, latitude, longitude, init_date, ensemble_member, datetime, then the variables.
    Raises RunNotReady like forecast().
    """
    ds = open_dataset(FORECAST)
    names = plain_names(specs, ds)
    init = complete_run(ds, names, sites, init_date, max_back)
    rows = []
    for site in sites.itertuples():
        run = point(ds[names], site).sel(init_time=init).load()
        frame = run.to_dataframe()[names].reset_index()
        frame["time"] = init + frame["lead_time"]
        frame = frame[["ensemble_member", "time"] + names]
        table = to_hourly(frame, names, ds, ["ensemble_member"], float(run.latitude), float(run.longitude),
                          include_start)
        table = table[table["datetime"] <= init + pd.Timedelta(days=horizon)]
        table.insert(0, "init_date", init.strftime("%Y-%m-%d"))
        table.insert(0, "longitude", float(run.longitude))
        table.insert(0, "latitude", float(run.latitude))
        table.insert(0, "site_id", site.site_id)
        rows.append(table)
    columns = ["site_id", "latitude", "longitude", "init_date", "ensemble_member", "datetime"] + names
    return pd.concat(rows, ignore_index=True)[columns]


def list_variables():
    """Print the variables, from the dataset's own metadata (no data is downloaded)."""
    ds = open_dataset(FORECAST)
    print(f"{'variable':45s} {'units':15s} {'step':8s} description")
    for name in sorted(ds.data_vars):
        a = ds[name].attrs
        print(f"{name:45s} {str(a.get('units')):15s} {str(a.get('step_type')):8s} {a.get('long_name')}")


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge weather", description=__doc__.split("\n")[0])
    parser.add_argument("mode", choices=["list", "history", "forecast"])
    parser.add_argument("sites", nargs="?", help="CSV with site_id, latitude and longitude columns")
    parser.add_argument("out", nargs="?", help="CSV to write")
    parser.add_argument("--date", help="last day (history) or run date (forecast), YYYY-MM-DD")
    parser.add_argument("--days", type=int, default=365, help="history: how many days back")
    parser.add_argument("--horizon", type=int, default=30, help="forecast: days ahead")
    parser.add_argument("--max-back", type=int, default=3,
                        help="forecast: use an earlier run, up to this many days before --date, "
                             "if the run of --date is not complete (0: only that run)")
    parser.add_argument("--hourly", action="store_true",
                        help="hourly values instead of daily (history: --days days up to --date)")
    parser.add_argument("--with-start", action="store_true",
                        help="forecast --hourly: also the run's start time (hour 0)")
    parser.add_argument("--variables", nargs="+", default=["temperature_2m"],
                        help="variable names from `list`, optionally with :mean/:min/:max/:sum")
    args = parser.parse_args(argv)

    if args.mode == "list":
        return list_variables()
    if not (args.sites and args.out and args.date):
        parser.error(f"{args.mode} needs SITES, OUT and --date")
    sites = pd.read_csv(args.sites)[["site_id", "latitude", "longitude"]]
    date = pd.Timestamp(args.date)
    if args.mode == "history":
        if args.hourly:
            result = history_hourly(sites, date - pd.Timedelta(days=args.days - 1), date, args.variables)
        else:
            result = history(sites, date, args.days, args.variables)
    else:
        try:
            if args.hourly:
                result = forecast_hourly(sites, date, args.horizon, args.variables, args.max_back,
                                         args.with_start)
            else:
                result = forecast(sites, date, args.horizon, args.variables, args.max_back)
        except RunNotReady as error:
            # 75 is "temporary failure, try again later" (sysexits.h); a caller (an R script) looks for it.
            print(error, file=sys.stderr)
            sys.exit(NOT_READY)
    if args.hourly:
        result["datetime"] = pd.to_datetime(result["datetime"]).dt.strftime("%Y-%m-%dT%H:%M:%SZ")
    result.to_csv(args.out, index=False)
    print(f"Wrote {len(result)} rows to {args.out}", file=sys.stderr)

