"""Position columns (z/z_ref, lat/lon, x/y, i/j): the same rules as the engine's
apply_position_rules(), from the same file (data/position_columns.yaml, a copy of the engine's
inst/extdata/position_columns.yaml that the engine's tests keep identical).

A challenge lists the columns it uses in `key_columns`; `key_column_rules` may change `digits`,
`values` and `crs`. A forecast's position columns are checked: types, ranges, pairs given
together (z_ref with z, and empty without it), allowed values, and `rejected_columns`."""
from importlib import resources

import pandas as pd
import yaml

OVERRIDES = ("digits", "values", "crs")


def builtin_rules():
    """The built-in rules of every standard position column, in the standard order."""
    text = resources.files("challenge_tools").joinpath("data/position_columns.yaml").read_text()
    return yaml.safe_load(text)


def challenge_rules(config):
    """{column: rule} for the position columns the challenge uses, with its overrides."""
    builtin = builtin_rules()
    wanted = [str(c) for c in (config.get("key_columns") or [])]
    columns = [c for c in builtin if c in wanted]
    overrides = config.get("key_column_rules") or {}
    rules = {}
    for column in columns:
        rule = dict(builtin[column])
        for field in OVERRIDES:
            if field in (overrides.get(column) or {}):
                rule[field] = overrides[column][field]
        rules[column] = rule
    return rules


def _rows(n):
    return f"{n} row{'' if n == 1 else 's'}"


def check_positions(d, config):
    """(errors, warnings) for a forecast's position columns under a challenge's rules."""
    errors, warnings = [], []
    rejected = config.get("rejected_columns") or {}
    for name in [c for c in d.columns if c in rejected]:
        errors.append(f"column `{name}`: {rejected[name]}")
    rules = challenge_rules(config)
    unused = [c for c in d.columns if c in builtin_rules() and c not in rules]
    if unused:
        warnings.append(f"position column{'s' if len(unused) > 1 else ''} {', '.join(unused)} "
                        "not used by this challenge; ignored")
    values = {}
    for column, rule in rules.items():
        value = d[column] if column in d.columns else pd.Series([None] * len(d), index=d.index)
        if rule["type"] == "character":
            value = value.where(value.notna(), None)
            allowed = rule.get("values")
            if allowed:
                bad = value.notna() & ~value.isin(allowed)
                if bad.any():
                    seen = ", ".join(map(str, pd.unique(value[bad])[:3]))
                    errors.append(f"`{column}` must be {' or '.join(allowed)} "
                                  f"({_rows(int(bad.sum()))} have {seen})")
        else:
            number = pd.to_numeric(value, errors="coerce")
            not_number = value.notna() & number.isna()
            if not_number.any():
                errors.append(f"`{column}` must be a number ({_rows(int(not_number.sum()))} are not)")
            if rule["type"] == "integer":
                fraction = number.notna() & (number != number.round())
                if fraction.any():
                    errors.append(f"`{column}` must be a whole number "
                                  f"({_rows(int(fraction.sum()))} are not)")
            low, high = (rule.get("range") or [None, None])
            if rule.get("wrap"):
                wrapped = number.notna() & (number > 180)
                if wrapped.any():
                    number = number.where(~wrapped, number - 360)
                    warnings.append(f"`{column}` above 180 read as west longitude "
                                    f"({_rows(int(wrapped.sum()))})")
                high = 180
            if low is not None:
                outside = number.notna() & ((number < low) | (number > high))
                if outside.any():
                    errors.append(f"`{column}` must be from {low:g} to {high:g} "
                                  f"({_rows(int(outside.sum()))} are not)")
            value = number
        values[column] = value
    done = set()
    for column, rule in rules.items():
        partner = rule["pair"]
        if column in done or partner not in rules:
            continue
        done.update({column, partner})
        first, second = values[column].notna(), values[partner].notna()
        if column == "z":
            if (first & ~second).any():
                errors.append("`z_ref` is required whenever `z` is given "
                              f"({_rows(int((first & ~second).sum()))} have `z` without `z_ref`)")
            if (~first & second).any():
                errors.append("leave `z_ref` empty when `z` is empty: a variable with no position "
                              f"has neither ({_rows(int((~first & second).sum()))} have `z_ref` alone)")
        elif (first ^ second).any():
            errors.append(f"`{column}` and `{partner}` are given together or left empty together "
                          f"({_rows(int((first ^ second).sum()))} have only one)")
    return errors, warnings
