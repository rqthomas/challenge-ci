import json
import textwrap

from challenge_tools import check_model

GOOD = textwrap.dedent("""\
    challenge: testcast
    models:
      - model_id: my_model
        path: forecasts/
        long_name: Mine
        description: How it works
        model_type: empirical
        dynamic: false
        ic_uncertainty: false
        has_parameters: Yes and at least one is estimated from data
        parameter_uncertainty: false
        assimilation: false
        uses_drivers: true
        driver_uncertainty: true
        process_uncertainty: Yes and estimated from data
        obs_uncertainty: false
        structural_uncertainty: false
        random_effects_uncertainty: false
    """)


def run(repo, capsys, text, *args):
    (repo / "challenge-model.yaml").write_text(text)
    try:
        check_model.main(["--offline", *args])
        code = 0
    except SystemExit as stop:
        code = stop.code
    return code, capsys.readouterr().out


def test_a_valid_description_has_no_problems(repo, capsys):
    code, out = run(repo, capsys, GOOD)
    assert code == 0 and "no errors found" in out and "warning" not in out


def test_an_answer_the_challenge_cannot_read_is_an_error(repo, capsys):
    code, out = run(repo, capsys, GOOD.replace("dynamic: false", "dynamic: Yes and estimated from data")
                    .replace("ic_uncertainty: false", "ic_uncertainty: maybe"))
    assert code == 1
    assert "`dynamic: Yes and estimated from data` is not one of the answers" in out
    assert "`ic_uncertainty: maybe`" in out


def test_case_and_yaml_booleans_are_read_as_the_challenge_reads_them(repo, capsys):
    text = (GOOD.replace("Yes and estimated from data", "yes AND estimated from data")
            .replace("model_type: empirical", "model_type: Empirical (a regression)"))
    assert run(repo, capsys, text) == (0, "Checking against the questions from the defaults that "
                                        "ship with challenge-tools.\nno errors found\n")


def test_a_model_type_outside_the_list_and_missing_answers_are_warnings(repo, capsys):
    text = GOOD.replace("model_type: empirical", "model_type: process based").replace(
        "    obs_uncertainty: false\n", "")
    code, out = run(repo, capsys, text)
    assert code == 0
    assert "`model_type: process based` is not one of the answers" in out and "warning" in out
    assert "no answer for `obs_uncertainty`" in out


def test_contradictions_and_unknown_keys_are_warnings(repo, capsys):
    text = GOOD.replace("has_parameters: Yes and at least one is estimated from data", "has_parameters: No") \
        .replace("parameter_uncertainty: false", "parameter_uncertainty: true") + "    obs_uncertainity: false\n"
    code, out = run(repo, capsys, text)
    assert code == 0
    assert "`has_parameters` is No but `parameter_uncertainty` is Yes" in out
    assert "unknown key `obs_uncertainity` (did you mean `obs_uncertainty`?)" in out


def test_a_bad_model_id_path_and_a_repeated_id_are_errors(repo, capsys):
    bad = GOOD.replace("model_id: my_model", "model_id: my model").replace("path: forecasts/", "path: ../x")
    code, out = run(repo, capsys, bad)
    assert code == 1 and "`model_id` must be letters" in out and "`path` must be a folder" in out
    twice = GOOD + GOOD.split("models:\n")[1]
    code, out = run(repo, capsys, twice)
    assert code == 1 and "listed twice: my_model" in out


def test_the_challenges_own_published_questions_are_used(repo, capsys, monkeypatch):
    questions = {"questions": [
        {"key": "model_type", "answers": ["statistical", "mechanistic"], "strict": True, "required": True},
        {"key": "lake_depth", "question": "Depth?", "answers": ["shallow", "deep"], "strict": True,
         "required": True}]}
    published = repo / "model_questions.json"
    published.write_text(json.dumps(questions))
    monkeypatch.setenv("MODEL_QUESTIONS_URL", published.as_uri())
    (repo / "challenge-model.yaml").write_text(GOOD)
    try:
        check_model.main([])
        code = 0
    except SystemExit as stop:
        code = stop.code
    out = capsys.readouterr().out
    assert code == 1
    assert "dashboard (data/model_questions.json)" in out
    assert "`model_type: empirical` is not one of the answers: `statistical`, `mechanistic`" in out
    assert "no answer for `lake_depth`" in out


def test_the_questions_can_be_listed(repo, capsys):
    check_model.main(["--offline", "--questions"])
    out = capsys.readouterr().out
    assert "has_parameters" in out and "Yes and none are estimated from data" in out
    assert "model_type" in out


def test_the_challenges_configuration_changes_the_defaults(repo, capsys):
    config = repo / "challenge_configuration.yaml"
    config.write_text(config.read_text() + textwrap.dedent("""\
        model_questions:
          dynamic: {required: false}
          lake_depth: {question: "Depth?", answers: ["shallow", "deep"]}
        """))
    (repo / "challenge-model.yaml").write_text(GOOD + "    lake_depth: muddy\n")
    try:
        check_model.main([])
        code = 0
    except SystemExit as stop:
        code = stop.code
    out = capsys.readouterr().out
    assert code == 1 and "`lake_depth: muddy` is not one of the answers: `shallow`, `deep`" in out
    assert "challenge's configuration and the defaults" in out


def test_duplicate_key_is_an_error(tmp_path, capsys):
    path = tmp_path / "challenge-model.yaml"
    path.write_text(
        "challenge: demo\n"
        "models:\n"
        "  - model_id: m1\n"
        "    assimilation_method: one\n"
        "    assimilation_method: two\n")
    assert check_model.check_file(path, check_model.default_questions()) == 1
    assert "duplicate key 'assimilation_method'" in capsys.readouterr().out
