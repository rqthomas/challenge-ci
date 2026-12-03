"""Read the challenge's published forecasts and scores: every model's, filtered before download.

The challenge keeps every model's forecasts and scores as parquet datasets, one folder per
project, duration, variable and model (`.../bundled-parquet/project_id=../duration=../variable=../
model_id=../`). These readers open the dataset where it is stored and fetch only the folders and
row groups the filters ask for, so reading one model's scores for one variable is a small
download, not the whole archive. A public store is read anonymously; with S3_KEY and S3_SECRET set
the same address is read with the key (a private bucket). Needs pyarrow (`[parquet]`).

    from challenge_tools import results
    scores = results.read_scores(variable="temperature", model_id=["climatology", "my_model"],
                                 start="2026-01-01")
    forecasts = results.read_forecasts(model_id="climatology", variable="temperature",
                                       start="2026-11-01", site_id="BARC")

On the command line, `challenge read-results scores --variable temperature --out scores.parquet`.

Filters: `project_id`, `duration`, `variable`, `model_id` and `site_id` take one value or a list;
`start` and `end` bound the reference date (inclusive; a date or date-time). `columns` keeps
only those columns (forecast files are large: `columns=["model_id", "datetime", "site_id",
"parameter", "prediction"]`). Columns a challenge's older files lack (for example a position
column) are missing from the result when the first file the dataset reads lacks them.
"""
import argparse
import os
import re
import sys
from urllib.parse import urlparse

import pandas as pd

from .settings import url as settings_url

PARTITIONS = ("project_id", "duration", "variable", "model_id")


def _filesystem(url):
    """(filesystem, path) of a dataset address: an S3-compatible https address, or a local path."""
    from pyarrow import fs
    parts = urlparse(url)
    if parts.scheme not in ("http", "https"):
        return fs.LocalFileSystem(), url
    key, secret = os.environ.get("S3_KEY", ""), os.environ.get("S3_SECRET", "")
    region = os.environ.get("S3_REGION") or (
        (re.match(r"^s3[.-]([a-z0-9-]+)\.", parts.netloc) or [None, None])[1])
    options = dict(endpoint_override=parts.netloc, scheme=parts.scheme, region=region or "us-east-1")
    if key and secret:
        return fs.S3FileSystem(access_key=key, secret_key=secret, **options), parts.path.lstrip("/")
    return fs.S3FileSystem(anonymous=True, **options), parts.path.lstrip("/")


def _parquet_files(filesystem, path, wanted):
    """The parquet files under `path` whose hive folders (`variable=temperature/`) match `wanted`
    ({column: [values]}). Listing first, and keeping only real `.parquet` files, skips folders
    the filters exclude and stray objects (a store can hold a key that is not a file)."""
    from pyarrow import fs
    found = []
    for info in filesystem.get_file_info(fs.FileSelector(path, recursive=True, allow_not_found=True)):
        if info.type != fs.FileType.File or not info.path.endswith(".parquet"):
            continue
        folders = dict(part.split("=", 1) for part in info.path[len(path):].split("/") if "=" in part)
        if all(folders.get(name) in values for name, values in wanted.items()):
            found.append(info.path)
    return sorted(found)


def _is_in(field, values):
    import pyarrow.dataset as ds
    values = [values] if isinstance(values, (str, int, float)) else list(values)
    return ds.field(field).isin(values)


def _bound(field, value, upper):
    import pyarrow as pa
    import pyarrow.dataset as ds
    stamp = pd.Timestamp(value)
    stamp = stamp.tz_localize("UTC") if stamp.tzinfo is None else stamp.tz_convert("UTC")
    # Compare as timestamps with the column's unit and zone, whatever the files were written with.
    scalar = pa.scalar(stamp.to_pydatetime(), type=pa.timestamp("us", tz="UTC"))
    return (ds.field(field) <= scalar) if upper else (ds.field(field) >= scalar)


def read_dataset(url, *, project_id=None, duration=None, variable=None, model_id=None,
                 site_id=None, start=None, end=None, columns=None):
    """Read a bundled dataset (the forecasts or the scores) with the filters pushed down.

    Returns a pandas DataFrame. `url` is the dataset's address or a local folder."""
    try:
        import pyarrow.dataset as ds
    except ImportError:
        sys.exit("Reading results needs pyarrow: pip install \"challenge-tools[parquet]\" "
                 "(or pip install pyarrow).")
    import pyarrow as pa
    filesystem, path = _filesystem(url)
    wanted_parts = {name: ([value] if isinstance(value, str) else list(value))
                    for name, value in (("project_id", project_id), ("duration", duration),
                                        ("variable", variable), ("model_id", model_id))
                    if value is not None}
    files = _parquet_files(filesystem, path, wanted_parts)
    if not files:
        return pd.DataFrame()
    # Partition columns are text whatever they look like (a model id can be "2023").
    partitioning = ds.partitioning(pa.schema([(name, pa.string()) for name in PARTITIONS]),
                                   flavor="hive")
    dataset = ds.dataset(files, filesystem=filesystem, format="parquet", partitioning=partitioning,
                         partition_base_dir=path)
    expression = None

    def add(condition):
        nonlocal expression
        expression = condition if expression is None else expression & condition

    for name, value in (("project_id", project_id), ("duration", duration), ("variable", variable),
                        ("model_id", model_id), ("site_id", site_id)):
        if value is not None:
            add(_is_in(name, value))
    if start is not None:
        add(_bound("reference_datetime", start, upper=False))
    if end is not None:
        add(_bound("reference_datetime", end, upper=True))
    wanted = list(columns) if columns else None
    # The scanner reads the columns a filter needs even when they are not asked for.
    out = dataset.to_table(filter=expression, columns=wanted).to_pandas()
    return out[wanted] if wanted else out


def read_forecasts(url=None, **filters):
    """Every model's published forecasts, filtered (see the module's docstring). Rows are one
    parameter (a sample member, or a distribution's mu and sigma) each, as submitted."""
    return read_dataset(url or settings_url("forecasts_url"), **filters)


def read_scores(url=None, **filters):
    """Every model's published scores (one row per scored forecast row, with `observation`, `crps`,
    `logs` and the forecast's summary statistics), filtered (see the module's docstring)."""
    return read_dataset(url or settings_url("scores_url"), **filters)


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge read-results", description=__doc__.split("\n")[0])
    parser.add_argument("kind", choices=("forecasts", "scores"))
    parser.add_argument("--url", help="the dataset's address or folder (default: the challenge's)")
    for name in ("project_id", "duration", "variable", "model_id", "site_id"):
        parser.add_argument(f"--{name.replace('_', '-')}", action="append", dest=name, metavar="VALUE",
                            help="keep rows with this value (repeat for several)")
    parser.add_argument("--start", help="first reference date")
    parser.add_argument("--end", help="last reference date")
    parser.add_argument("--columns", nargs="+", help="columns to keep")
    parser.add_argument("--out", required=True, help="write the rows to this .parquet or .csv file")
    args = parser.parse_args(argv)
    filters = {k: v for k, v in vars(args).items()
               if k in PARTITIONS + ("site_id", "start", "end", "columns") and v}
    reader = read_forecasts if args.kind == "forecasts" else read_scores
    data = reader(args.url, **filters)
    (data.to_parquet if args.out.endswith(".parquet") else data.to_csv)(args.out, index=False)
    print(f"{len(data):,} rows written to {args.out}")
