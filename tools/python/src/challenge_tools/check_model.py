"""Check the model description in challenge-model.yaml before you push it.

Usage:  challenge check-model [challenge-model.yaml] [--challenge PROJECT_ID] [--offline]
        challenge check-model --questions        # list the questions and their valid answers

The questions, their valid answers and which are required are the challenge's own: they are read
from the challenge's dashboard (data/model_questions.json, found through challenge.yaml), so they
are what the challenge will check. If they cannot be read (no network, a dashboard not published
yet) the challenge's configuration is used, then the defaults that ship with this package (the
challenge engine's own); --offline uses those directly. The submitting repository's guide to the
questions says how to choose.

A wrong answer to a strict question is an ERROR: the challenge would refuse the registration. A
likely mistake, a question left out (it is recorded as Unknown), an answer outside a suggested list
(such as model_type) or answers that contradict each other are warnings. A file may hold one block
per challenge; every block is checked, or only PROJECT_ID's with --challenge.

Exit status 0 means no error was found; 1 means there was one. Needs pyyaml.
"""
import argparse
import difflib
import json
import os
import re
import sys
import urllib.request
from importlib import resources
from pathlib import Path

import yaml

DEFAULTS = resources.files("challenge_tools") / "data" / "model_questions.yaml"
# Besides the questions: the model's id and the folder its forecast files are in.
MODEL_KEYS = ["model_id", "path"]


# ---------------------------------------------------------------- the questions

def with_defaults(q):
    """A question with what the file may leave out: strict when it has answers, not required."""
    q = dict(q)
    q.setdefault("strict", bool(q.get("answers")))
    q.setdefault("required", False)
    return q


def default_questions():
    return {q["key"]: with_defaults(q) for q in (yaml.safe_load(DEFAULTS.read_text()) or [])}


def published_questions(config_source):
    """{key: question} from the challenge's dashboard, or None when it cannot be read."""
    from .settings import challenge_config, is_url
    url = os.environ.get("MODEL_QUESTIONS_URL")
    if not url:
        base = (challenge_config(config_source) or {}).get("challenge_url")
        if not base or not is_url(base):
            return None
        url = base.rstrip("/") + "/data/model_questions.json"
    try:
        with urllib.request.urlopen(url, timeout=20) as response:
            found = json.loads(response.read().decode())["questions"]
    except Exception:
        return None
    return {q["key"]: {"answers": q.get("answers"), "strict": bool(q.get("strict")),
                       "required": bool(q.get("required")), "help": q.get("help", ""),
                       "question": q.get("question", q["key"])} for q in found}


def configured_questions(config_source):
    """The defaults changed by the challenge's `model_questions`, or None without a configuration."""
    from .settings import challenge_config
    changes = (challenge_config(config_source) or {}).get("model_questions") or {}
    questions = default_questions()
    for key, change in changes.items():
        current = dict(questions.get(key) or {"key": key})
        for field in ("question", "answers", "strict", "required", "help"):
            if isinstance(change, dict) and field in change:
                current[field] = change[field]
        questions[key] = with_defaults(current)
    return questions


def load_questions(offline=False):
    """(questions, where they came from)."""
    if not offline:
        try:
            from .settings import settings
            source = settings().get("config")
        except Exception:
            source = None
        if source:
            try:
                found = published_questions(source)
                if found:
                    return found, "the challenge's dashboard (data/model_questions.json)"
                return configured_questions(source), "the challenge's configuration and the defaults"
            except Exception:
                pass
    return default_questions(), "the defaults that ship with challenge-tools"


def print_questions(questions, where):
    print(f"Questions from {where}:\n")
    for key, q in questions.items():
        answers = q.get("answers")
        print(f"{key}" + (f"   ({q['question']})" if q.get("question") and q["question"] != key else ""))
        print("    answers: " + (" | ".join(str(a) for a in answers) if answers else "text"))
        flags = [f for f, on in (("required", q.get("required")), ("strict", q.get("strict"))) if on]
        if flags:
            print("    " + ", ".join(flags))
        if q.get("help"):
            print("    " + re.sub(r"\s+", " ", q["help"]))


# ------------------------------------------------------------------ the checks

def text(value):
    """An answer as the challenge reads it: YAML true/false are Yes/No; spaces are collapsed."""
    if isinstance(value, bool):
        return "Yes" if value else "No"
    return re.sub(r"\s+", " ", str(value)).strip()


def answer_key(value, key=None):
    """Case, extra spaces and, for a model type, text in parentheses do not matter."""
    out = text(value).lower()
    return re.sub(r"\s*\(.*\)$", "", out).strip() if key == "model_type" else out


def check_model(entry, questions):
    """(errors, warnings) for one entry of `models`."""
    errors, warnings = [], []
    if not isinstance(entry, dict):
        return ["each model must be a mapping with a model_id"], warnings
    model_id = entry.get("model_id")
    if not isinstance(model_id, str) or not re.match(r"^[A-Za-z0-9][A-Za-z0-9_.-]*$", model_id):
        errors.append("`model_id` must be letters, digits, `_`, `.` or `-` and start with a letter "
                      f"or digit; got {model_id!r}")
    path = entry.get("path", "forecasts/")
    if not isinstance(path, str) or re.search(r"(^|/)\.\.(/|$)", path):
        errors.append("`path` must be a folder inside the repository")
    elif path.strip("/.") == "":
        warnings.append("`path` is the repository's top folder: every .csv in the repository "
                        "would be read as a forecast; use a folder such as `forecasts/`")

    known = list(questions) + MODEL_KEYS
    for key in entry:
        if key not in known:
            close = difflib.get_close_matches(str(key).lower(), known, n=1, cutoff=0.8)
            hint = f" (did you mean `{close[0]}`?)" if close else ""
            warnings.append(f"unknown key `{key}`{hint}: it is ignored")

    def given(key):
        value = entry.get(key)
        return None if value is None or text(value) == "" else text(value)

    for key, q in questions.items():
        value, answers = given(key), q.get("answers")
        if value is None or not answers:
            continue
        if answer_key(value, key) not in [answer_key(a, key) for a in answers]:
            listed = ", ".join(f"`{a}`" for a in answers)
            if q.get("strict"):
                errors.append(f"`{key}: {value}` is not one of the answers: {listed}")
            else:
                warnings.append(f"`{key}: {value}` is not one of the answers: {listed} "
                                "(it is recorded as given)")
    missing = [k for k, q in questions.items() if q.get("required") and given(k) is None]
    if missing:
        why = ("without `model_type` every uncertainty answer is Unknown" if "model_type" in missing
               else "shown as Unknown")
        warnings.append("no answer for " + ", ".join(f"`{k}`" for k in missing) + f" ({why})")

    # Answers that contradict each other (the EFI questions).
    def is_(key, answer):
        return given(key) is not None and answer_key(given(key)) == answer
    if is_("has_parameters", "no") and is_("parameter_uncertainty", "yes"):
        warnings.append("`has_parameters` is No but `parameter_uncertainty` is Yes")
    if is_("uses_drivers", "no") and given("driver_uncertainty") and not is_("driver_uncertainty", "no"):
        warnings.append("`uses_drivers` is No but `driver_uncertainty` is not No")
    if is_("assimilation", "no") and given("assimilation_method"):
        warnings.append("`assimilation_method` is given but `assimilation` is No")
    if given("assimilation") and not is_("assimilation", "no") and not given("assimilation_method"):
        warnings.append("`assimilation` is not No: say how in `assimilation_method`")
    if is_("public_contact", "yes") and not given("contact_name"):
        warnings.append("`public_contact` is Yes but there is no `contact_name` "
                        "(your user name is listed)")
    return errors, warnings


class StrictLoader(yaml.SafeLoader):
    """A safe loader that refuses a key given twice in one mapping, as the challenge does.

    PyYAML keeps the last one silently; the challenge's reader refuses the file ("Duplicate map key").
    """


def _strict_mapping(loader, node, deep=False):
    keys = set()
    for key_node, _ in node.value:
        key = loader.construct_object(key_node, deep=deep)
        if key in keys:
            raise yaml.constructor.ConstructorError(
                None, None, f"duplicate key {key!r}", key_node.start_mark)
        keys.add(key)
    return loader.construct_mapping(node, deep)


StrictLoader.add_constructor(yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _strict_mapping)


def check_file(path, questions, challenge=None):
    """Print the problems of every model in the file; return the number of errors."""
    try:
        parsed = yaml.load(Path(path).read_text(), Loader=StrictLoader)
    except (OSError, yaml.YAMLError) as problem:
        print(f"ERROR  cannot read {path}: {problem}")
        return 1
    blocks = [parsed] if isinstance(parsed, dict) else parsed
    if not isinstance(blocks, list) or not blocks or not all(isinstance(b, dict) for b in blocks):
        print(f"ERROR  {path} must be a mapping with `challenge` and `models`, or a list of them")
        return 1
    n_errors, seen = 0, False
    for block in blocks:
        name = block.get("challenge")
        if challenge and name != challenge:
            continue
        seen = True
        models = block.get("models")
        if not name:
            print("ERROR  a block has no `challenge` (the challenge's project_id)")
            n_errors += 1
        if not isinstance(models, list) or not models:
            print(f"ERROR  [{name}] `models` must be a list with at least one model")
            n_errors += 1
            continue
        ids = [m.get("model_id") for m in models if isinstance(m, dict)]
        for duplicate in sorted({i for i in ids if ids.count(i) > 1}, key=str):
            print(f"ERROR  [{name}] the same `model_id` is listed twice: {duplicate}")
            n_errors += 1
        for entry in models:
            errors, warnings = check_model(entry, questions)
            label = f"[{name}] {entry.get('model_id') if isinstance(entry, dict) else '?'}"
            for problem in errors:
                print(f"ERROR  {label}: {problem}")
            for problem in warnings:
                print(f"warning  {label}: {problem}")
            n_errors += len(errors)
    if challenge and not seen:
        print(f"ERROR  {path} has no block for the challenge '{challenge}'")
        return 1
    return n_errors


def main(argv=None):
    parser = argparse.ArgumentParser(prog="challenge check-model",
                                     description=__doc__.split("\n")[0])
    parser.add_argument("file", nargs="?", default="challenge-model.yaml")
    parser.add_argument("--challenge", help="check only this challenge's block (a project_id)")
    parser.add_argument("--offline", action="store_true",
                        help="use the default questions, without reading the challenge's")
    parser.add_argument("--questions", action="store_true",
                        help="list the questions and their valid answers, and stop")
    args = parser.parse_args(argv)
    questions, where = load_questions(args.offline)
    if args.questions:
        print_questions(questions, where)
        return
    print(f"Checking against the questions from {where}.")
    errors = check_file(args.file, questions, args.challenge)
    if errors:
        print(f"{errors} error(s) found. `challenge check-model --questions` lists the valid answers.")
        sys.exit(1)
    print("no errors found")

