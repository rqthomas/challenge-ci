"""Where a submitting repository finds its challenge: read from challenge.yaml, not written into code.

challenge.yaml (in the folder the tools are run from, or the file named by CHALLENGE_SETTINGS) names
the challenge's configuration file (a path or any https:// address). The addresses of the targets,
the site list and the challenge's published results are read from it, so they can be on any store
or host. Each can be overridden in challenge.yaml or in the environment (TARGETS_URL, SITES_URL,
RESULTS_URL; CHALLENGE_CONFIG for the configuration).

    challenge settings        # print what the tools will use
"""
import os
import sys
from pathlib import Path
from urllib.parse import urljoin

import yaml

URLS = ("targets_url", "sites_url", "results_url")
# The published forecasts and scores: the bundled parquet datasets (see challenge_tools.results).
DATA_URLS = ("forecasts_url", "scores_url")


def is_url(source):
    return str(source).startswith(("http://", "https://"))


def load_text(source):
    """The text of a file, from a path or an https:// address."""
    if is_url(source):
        import urllib.request
        with urllib.request.urlopen(source) as response:
            return response.read().decode()
    return Path(source).read_text()


def relative_to(source, name):
    """`name` as an address, when it is written relative to the file at `source`."""
    if is_url(name) or Path(name).is_absolute():
        return name
    if is_url(source):
        return urljoin(source, name)
    return str(Path(source).resolve().parent / name)


def settings_path():
    """challenge.yaml in the current folder, or the file CHALLENGE_SETTINGS names."""
    return Path(os.environ.get("CHALLENGE_SETTINGS") or Path.cwd() / "challenge.yaml")


def settings(path=None):
    """challenge.yaml, with the environment's CHALLENGE_CONFIG over its `config`."""
    path = Path(path) if path else settings_path()
    if not path.exists():
        sys.exit(f"{path} not found: run this from the repository's top folder, which has "
                 "challenge.yaml (project_id and the challenge's configuration file).")
    found = yaml.safe_load(path.read_text()) or {}
    if os.environ.get("CHALLENGE_CONFIG"):
        found["config"] = os.environ["CHALLENGE_CONFIG"]
    return found


def challenge_config(source):
    return yaml.safe_load(load_text(source)) or {}


# The group settings a configuration may give at the top level beside `variables` (one targets
# unit, read as the group `targets`), as the engine reads them.
IMPLICIT_GROUP_KEYS = ("targets_script", "targets_large_runner", "focal_sites", "sites_column",
                       "baselines", "targets_file", "targets_parquet_file", "thumbnail_link",
                       "thumbnail_title", "grid", "theme")


def config_groups(config):
    """The configuration's target groups: `target_groups`, or the one group `targets` of a
    configuration that lists its `variables` at the top level."""
    groups = config.get("target_groups") or {}
    if groups or not config.get("variables"):
        return groups
    group = {"group_vars": config["variables"]}
    group.update({k: config[k] for k in IMPLICIT_GROUP_KEYS if k in config})
    return {"targets": group}


def group_variables(group):
    """A group's variable names: its `variable` list, or its group_vars entries."""
    listed = group.get("variable")
    if listed:
        return [listed] if isinstance(listed, str) else list(listed)
    return list((group.get("group_vars") or {}).keys())


def target_group(config, found):
    """(name, settings) of the target group challenge.yaml means (the engine's
    find_target_group()): `group` (its name), else `theme`, else `variable` (the group with
    that variable), else the configuration's only group. Names are compared without case."""
    groups = config_groups(config)
    same = lambda a, b: str(a).lower() == str(b).lower()  # noqa: E731
    if found.get("group"):
        matches = [n for n in groups if same(n, found["group"])]
        what = f"the name '{found['group']}'"
    elif found.get("theme"):
        matches = [n for n, g in groups.items() if same(g.get("theme") or n.lower(), found["theme"])]
        what = f"the theme '{found['theme']}'"
    elif found.get("variable"):
        matches = [n for n, g in groups.items()
                   if any(same(v, found["variable"]) for v in group_variables(g))]
        what = f"the variable '{found['variable']}'"
    elif len(groups) == 1:
        matches = list(groups)
    else:
        sys.exit(f"The challenge has {len(groups)} target groups ({', '.join(groups)}): say which "
                 "in challenge.yaml with `group` (or `variable`).")
    if not matches:
        sys.exit(f"The challenge's configuration has no target group with {what}.")
    return matches[0], groups[matches[0]]


def group_durations(group):
    """The durations of a group's variables: its `duration` list, or its group_vars entries."""
    listed = group.get("duration")
    if listed:
        return [listed] if isinstance(listed, str) else list(listed)
    return [v.get("duration") for v in (group.get("group_vars") or {}).values()]


def derived_targets_url(config, name, group):
    """The group's native targets file when the configuration does not name it: the engine's
    rule, <endpoint>/<targets_bucket>/project_id=<id>/duration=<D>/<theme>-targets.parquet."""
    durations = set(group_durations(group))
    if len(durations) != 1 or None in durations or not all(
            config.get(k) for k in ("endpoint", "targets_bucket", "project_id")):
        sys.exit(f"The configuration does not name the targets of '{name}'; set `targets_url`.")
    theme = group.get("theme") or name.lower()
    bucket = config["targets_bucket"].strip("/")
    return (f"https://{config['endpoint']}/{bucket}/project_id={config['project_id']}/"
            f"duration={durations.pop()}/{theme}-targets.parquet")


def url(name, path=None):
    """One of targets_url, sites_url, results_url, forecasts_url or scores_url: from the
    environment, challenge.yaml, or the challenge's configuration file, in that order."""
    if name not in URLS + DATA_URLS:
        raise ValueError(name)
    chosen = os.environ.get(name.upper())
    found = settings(path)
    if chosen or found.get(name):
        return chosen or found[name]
    source = found.get("config")
    if not source:
        sys.exit(f"No {name}: set `config` (the challenge's configuration file) or `{name}` in "
                 f"challenge.yaml, or {name.upper()} in the environment.")
    config = challenge_config(source)
    if name == "targets_url":
        name, group = target_group(config, found)
        address = (group.get("targets_parquet_file") or group.get("targets_file")
                   or derived_targets_url(config, name, group))
    elif name == "sites_url":
        sites = config.get("sites") or {}
        address = sites.get("metadata_url") or (config.get("catalog_config") or {}).get(
            "site_metadata_url")
        address = address and relative_to(source, address)
    elif name in DATA_URLS:
        bucket = config.get("forecasts_bucket" if name == "forecasts_url" else "scores_bucket")
        address = bucket and (f"https://{config['endpoint']}/{bucket.strip('/')}/bundled-parquet")
    else:
        address = f"https://{config['endpoint']}/{config['forecasts_bucket'].strip('/')}" \
                  "/submission_results"
    if not address:
        sys.exit(f"The challenge's configuration does not give a {name}.")
    return address


def main(argv=None):
    """Print what the tools will use."""
    found = settings()
    for key in ("project_id", "group", "theme", "variable", "config"):
        if key in ("project_id", "config") or found.get(key):
            print(f"{key}: {found.get(key)}")
    for key in URLS:
        print(f"{key}: {url(key)}")
    for key in DATA_URLS:
        try:
            print(f"{key}: {url(key)}")
        except SystemExit:
            pass                    # the configuration does not name that bucket
