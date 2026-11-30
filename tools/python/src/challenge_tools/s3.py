"""Read a file from the challenge's storage: by URL, or with a key for a private S3 bucket.

Used by a forecasting script (the targets, a parquet or CSV file) and by `challenge cleanup` (what
the challenge has processed, CSV files). A public bucket is read by its URL. With S3_KEY and
S3_SECRET set, the same address is read through the S3 API with the key, which also works when the
bucket is private (this needs boto3: `pip install "challenge-tools[s3]"`). The signing region is read from an endpoint named
s3.<region>.<domain> (AWS, Backblaze B2, Wasabi, ...), or set S3_REGION; otherwise it is
us-east-1, which stores that ignore the region accept.
"""
import io
import os
import re
from urllib.parse import urlparse

import pandas as pd


def _private_object(url):
    """The bytes of the object at `url`, read through the S3 API with the key (private bucket)."""
    import boto3                                    # only needed for a private bucket
    from botocore.config import Config

    key, secret = os.environ.get("S3_KEY", ""), os.environ.get("S3_SECRET", "")
    parts = urlparse(url)                           # https://<endpoint>/<bucket>/<object>
    bucket, _, name = parts.path.lstrip("/").partition("/")
    region = os.environ.get("S3_REGION") or (
        (re.match(r"^s3[.-]([a-z0-9-]+)\.", parts.netloc) or [None, None])[1])
    s3 = boto3.client(
        "s3", endpoint_url=f"{parts.scheme}://{parts.netloc}",
        aws_access_key_id=key, aws_secret_access_key=secret,
        region_name=region or "us-east-1",
        config=Config(s3={"addressing_style": "path"}),
    )
    return s3.get_object(Bucket=bucket, Key=name)["Body"].read(), name


def _use_key(url):
    key, secret = os.environ.get("S3_KEY", ""), os.environ.get("S3_SECRET", "")
    return url.startswith(("http://", "https://")) and bool(key and secret)


def read_csv(url):
    """Read a CSV (or CSV.GZ) from `url`, with the S3 key from the environment if set."""
    if not _use_key(url):
        return pd.read_csv(url)
    body, name = _private_object(url)
    return pd.read_csv(io.BytesIO(body), compression="gzip" if name.endswith(".gz") else None)


def read_parquet(url):
    """Read a parquet file from `url`, with the S3 key from the environment if set."""
    if not _use_key(url):
        return pd.read_parquet(url)                 # needs pyarrow
    body, _ = _private_object(url)
    return pd.read_parquet(io.BytesIO(body))


def read_table(url):
    """Read the targets from `url`: parquet, or a CSV (.csv or .csv.gz), told by the name."""
    return read_parquet(url) if url.split("?")[0].endswith(".parquet") else read_csv(url)
