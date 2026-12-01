"""Position columns, refused columns and the row limit in `challenge check-forecast`, and the
`challenge submit` upload."""
import pandas as pd
import pytest

from challenge_tools import check_forecast, positions, submit
from test_check_forecast import forecast


def add_to_config(repo, text):
    config = repo / "challenge_configuration.yaml"
    config.write_text(config.read_text() + text)


def run(repo, capsys, d, *args, name="f.csv"):
    path = repo / name
    d.to_csv(path, index=False)
    try:
        check_forecast.main([str(path), *args])
        code = 0
    except SystemExit as stop:
        code = stop.code
    return code, capsys.readouterr().out


def test_the_rules_file_matches_the_engines_columns():
    rules = positions.builtin_rules()
    assert list(rules) == ["z", "z_ref", "lat", "lon", "x", "y", "i", "j"]
    assert all(rules[rules[c]["pair"]]["pair"] == c for c in rules)
    assert rules["i"]["range"][1] == float("inf")


def test_depths_follow_the_z_and_z_ref_rules(repo, capsys):
    add_to_config(repo, "key_columns: [z, z_ref]\n"
                        "rejected_columns: {depth_m: 'depth_m is the v1 column; use z and z_ref'}\n")
    good = forecast(z=1.5, z_ref="depth_m")
    assert run(repo, capsys, good)[0] == 0
    none = forecast()                                   # no position columns: rows with no position
    assert run(repo, capsys, none)[0] == 0

    code, out = run(repo, capsys, forecast(z=1.5))
    assert code == 1 and "`z_ref` is required whenever `z` is given" in out
    code, out = run(repo, capsys, forecast(z_ref="depth_m"))
    assert code == 1 and "leave `z_ref` empty when `z` is empty" in out
    code, out = run(repo, capsys, forecast(z=1.5, z_ref="depth"))
    assert code == 1 and "must be depth_m or height_m" in out
    code, out = run(repo, capsys, forecast(depth_m=1.5))
    assert code == 1 and "column `depth_m`: depth_m is the v1 column" in out


def test_grid_positions_ranges_and_unused_columns(repo, capsys):
    add_to_config(repo, "key_columns: [lat, lon]\n")
    code, out = run(repo, capsys, forecast(lat=37.3, lon=280.2))
    assert code == 0 and "above 180 read as west longitude" in out
    code, out = run(repo, capsys, forecast(lat=95, lon=-80))
    assert code == 1 and "`lat` must be from -90 to 90" in out
    d = forecast(lat=37.3, lon=-80)
    d.loc[0, "lon"] = None
    code, out = run(repo, capsys, d)
    assert code == 1 and "given together or left empty together" in out
    code, out = run(repo, capsys, forecast(lat=37.3, lon=-80, z=1))
    assert code == 0 and "position column z not used by this challenge; ignored" in out


def test_duplicates_count_the_position(repo, capsys):
    add_to_config(repo, "key_columns: [z, z_ref]\n")
    two_depths = pd.concat([forecast(z=1, z_ref="depth_m"), forecast(z=5, z_ref="depth_m")])
    assert run(repo, capsys, two_depths)[0] == 0
    twice = pd.concat([forecast(z=1, z_ref="depth_m"), forecast(z=1, z_ref="depth_m")])
    code, out = run(repo, capsys, twice)
    assert code == 1 and "duplicate rows" in out


def test_a_file_over_the_row_limit_is_a_problem(repo, capsys):
    add_to_config(repo, "submissions: {max_rows: 5}\n")
    code, out = run(repo, capsys, forecast())
    assert code == 1 and "the file has 12 rows; the challenge reads at most 5 per file" in out


def test_submit_checks_first_and_uploads_nothing_in_a_dry_run(repo, capsys):
    add_to_config(repo, "submissions_endpoint: s3.example.org\n"
                        "submissions_bucket: store/challenge/submissions\n")
    path = repo / "forecast.csv"
    forecast().to_csv(path, index=False)
    submit.main([str(path), "--dry-run"])
    out = capsys.readouterr().out
    assert "no problems found" in out
    assert "would upload" in out and "https://s3.example.org/store/challenge/submissions/forecast.csv" in out

    forecast(datetime="2025-12-31").to_csv(path, index=False)
    with pytest.raises(SystemExit, match="Not uploaded"):
        submit.main([str(path), "--dry-run"])


def test_submit_refuses_a_challenge_without_a_bucket_and_names_the_key(repo, monkeypatch):
    add_to_config(repo, "submissions_endpoint: s3.example.org\nsubmissions_bucket: store/sub\n"
                        "credentials: {submissions: {key_env: S3_ACCESS_KEY_ID, "
                        "secret_env: S3_SECRET_ACCESS_KEY}}\n")
    monkeypatch.delenv("S3_ACCESS_KEY_ID", raising=False)
    with pytest.raises(SystemExit, match="Set S3_ACCESS_KEY_ID and S3_SECRET_ACCESS_KEY"):
        submit.credentials(submit.yaml.safe_load((repo / "challenge_configuration.yaml").read_text()))
    assert submit.destination({"submissions_endpoint": "e", "submissions_bucket": "b/p/q/"},
                              "x/f.parquet") == ("e", "b", "p/q/f.parquet")
    add_to_config(repo, "submissions: {use_bucket: false}\n")
    (repo / "f.csv").write_text("x\n")
    with pytest.raises(SystemExit, match="does not read a submissions bucket"):
        submit.main([str(repo / "f.csv")])


SHARED = __import__("pathlib").Path(__file__).parents[2] / "fixtures" / "position_cases.yaml"
CASES = __import__("yaml").safe_load(SHARED.read_text())


@pytest.mark.parametrize("case", CASES, ids=[c["name"] for c in CASES])
def test_the_tools_agree_with_the_engine_on_the_shared_position_cases(case):
    errors, warnings = positions.check_positions(pd.DataFrame(case["rows"]), case["config"])
    assert len(errors) == len(case.get("errors") or [])
    for text in case.get("errors") or []:
        assert any(text in e for e in errors), (text, errors)
    for text in case.get("warnings") or []:
        assert any(text in w for w in warnings), (text, warnings)
