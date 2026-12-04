"""Upload a forecast file to a challenge's submissions bucket.

Usage:  challenge submit forecasts/my_forecast.parquet [--challenge CONFIG] [--dry-run]
        challenge submit my_reforecast.parquet --reforecast SET_ID [--dry-run]

For the challenge's bucket route: the file is checked first (`challenge check-forecast`) and
uploaded only if no problem is found, under its own name, to the challenge's
`submissions_bucket` on `submissions_endpoint`. The key is read from the environment
variables the challenge's configuration names (`credentials: submissions: {key_env, secret_env}`;
by default AWS_ACCESS_KEY_SUBMISSIONS and AWS_SECRET_ACCESS_KEY_SUBMISSIONS). A challenge that
does not read a bucket (`submissions: use_bucket: false`) is refused. With --dry-run (or
DRY_RUN=true in the environment) the file is checked and nothing is uploaded.

With --reforecast SET_ID the file is a reforecast (a forecast for past dates, see
`challenge reforecast`): it is checked against the set (reference dates that are its origins, its
variables) instead of the real-time rules, and uploaded under reforecasts/SET_ID/ in the bucket,
which the challenge reads as that set's reforecasts.

The challenge's submissions stage then reads the file, as it reads every submission; what it did
with it is in its published results (`challenge cleanup` and the dashboard read them). Needs
boto3: pip install "challenge-tools[s3]".
"""
import argparse
import os
import re
import sys
from pathlib import Path

import yaml

from . import check_forecast
from .settings import load_text, settings

DEFAULT_ENV = {"key_env": "AWS_ACCESS_KEY_SUBMISSIONS",
               "secret_env": "AWS_SECRET_ACCESS_KEY_SUBMISSIONS"}


def destination(config, file, reforecast_id=None):
    """(endpoint, bucket, key) a file is uploaded to, from the challenge's configuration; a
    reforecast goes under reforecasts/<set id>/."""
    endpoint = config.get("submissions_endpoint")
    path = str(config.get("submissions_bucket") or "").strip("/")
    if not endpoint or not path:
        sys.exit("The challenge's configuration has no submissions_endpoint and "
                 "submissions_bucket: it does not take uploads.")
    bucket, _, prefix = path.partition("/")
    name = Path(file).name
    if reforecast_id:
        name = f"reforecasts/{reforecast_id}/{name}"
    return endpoint, bucket, f"{prefix}/{name}" if prefix else name


def credentials(config):
    """The key and secret, from the environment variables the configuration names."""
    names = dict(DEFAULT_ENV)
    names.update(((config.get("credentials") or {}).get("submissions") or {}))
    key, secret = os.environ.get(names["key_env"], ""), os.environ.get(names["secret_env"], "")
    if not (key and secret):
        sys.exit(f"Set {names['key_env']} and {names['secret_env']} in the environment: the "
                 "key that may write to the challenge's submissions bucket.")
    return key, secret


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge submit", description=__doc__.split("\n")[0])
    parser.add_argument("file")
    parser.add_argument("--challenge", metavar="CONFIG",
                        help="the challenge's challenge_configuration.yaml (path or https:// "
                             "address); default: the one in challenge.yaml")
    parser.add_argument("--dry-run", action="store_true", help="check, but upload nothing")
    parser.add_argument("--reforecast", metavar="SET_ID",
                        help="the file is a reforecast of this set: checked against it and "
                             "uploaded under reforecasts/SET_ID/")
    args = parser.parse_args(argv)
    source = args.challenge or settings().get("config")
    if not source:
        sys.exit("No challenge: give --challenge or set `config` in challenge.yaml.")
    config = yaml.safe_load(load_text(source)) or {}
    if (config.get("submissions") or {}).get("use_bucket") is False:
        sys.exit("This challenge does not read a submissions bucket: commit the file to your "
                 "registered repository instead.")
    endpoint, bucket, key = destination(config, args.file, args.reforecast)

    if args.reforecast:
        from .reforecast import check_reforecast
        problems = check_reforecast(args.file, config, args.reforecast)
        if problems:
            print("PROBLEMS:\n- " + "\n- ".join(problems))
            sys.exit(f"Not uploaded: {args.file} has problems (above).")
    else:
        try:
            check_forecast.main([args.file, "--challenge", source])
        except SystemExit as stop:
            if stop.code:
                sys.exit(f"Not uploaded: {args.file} has problems (above).")
    dry = args.dry_run or os.environ.get("DRY_RUN", "").lower() == "true"
    if dry:
        print(f"dry run: would upload {args.file} to https://{endpoint}/{bucket}/{key}")
        return

    import boto3                                      # the [s3] extra
    from botocore.config import Config
    access, secret = credentials(config)
    region = os.environ.get("S3_REGION") or (
        (re.match(r"^s3[.-]([a-z0-9-]+)\.", endpoint) or [None, None])[1])
    s3 = boto3.client("s3", endpoint_url=f"https://{endpoint}", aws_access_key_id=access,
                      aws_secret_access_key=secret, region_name=region or "us-east-1",
                      config=Config(s3={"addressing_style": "path"}))
    s3.upload_file(str(args.file), bucket, key)
    print(f"uploaded {args.file} to https://{endpoint}/{bucket}/{key}")
