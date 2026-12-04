import json
from datetime import date

import pandas as pd
import pytest

pytest.importorskip("pyarrow")

from challenge_tools import check_forecast, reforecast


def test_reference_dates_from_a_list_or_a_rule():
    assert reforecast.reference_dates({"reference_dates": ["2024-01-08", "2024-01-01"]}) == [
        date(2024, 1, 1), date(2024, 1, 8)]
    rule = {"reference_dates": {"from": "2024-01-01", "to": "2024-01-29", "every": "P14D"}}
    assert reforecast.reference_dates(rule) == [date(2024, 1, 1), date(2024, 1, 15), date(2024, 1, 29)]
    assert len(reforecast.reference_dates({"reference_dates": {"from": "2024-01-01", "to": "2024-12-31",
                                                       "every": "P1W"}})) == 53


def test_addresses_follow_the_engine():
    cfg = {"endpoint": "s3.example.org", "targets_bucket": "b/targets/", "project_id": "p"}
    assert reforecast.url(cfg, "s1", "eval", date(2024, 2, 1)) == (
        "https://s3.example.org/b/targets-reforecast/project_id=p/reforecast_id=s1/eval/"
        "reference_date=2024-02-01/part-0.parquet")
    assert reforecast.url(cfg, "s1", "manifest", date(2024, 2, 1)).endswith("manifest/reference_date=2024-02-01.json")


def package(tmp_path, monkeypatch, reference_date="2024-02-01"):
    """A set in the test challenge, with its files on disk standing in for the store."""
    cfg_file = tmp_path / "challenge_configuration.yaml"
    cfg_file.write_text(cfg_file.read_text() + (
        "reforecasts:\n  - id: s1\n    reference_dates: [2024-02-01, 2024-02-08]\n"
        "    variables: [temperature]\n    horizon: 5\n"))
    files = {}
    days = pd.date_range("2024-02-01", periods=6, tz="UTC")
    files["eval"] = pd.DataFrame({"project_id": "testcast", "site_id": "fcre", "datetime": days,
                                  "duration": "P1D", "variable": "temperature",
                                  "observation": [10.0, 11, 12, 11, 10, 9]})
    files["train"] = files["eval"].assign(datetime=days - pd.Timedelta(days=10))

    def fake_read(address):
        for kind, data in files.items():
            if f"/{kind}/reference_date={reference_date}/" in address:
                return data
        raise FileNotFoundError("404 Not Found")
    monkeypatch.setattr(reforecast, "read_parquet", fake_read)
    monkeypatch.setattr(reforecast, "manifest", lambda *a, **k: {"as_of_method": "latency"})
    return files


def test_get_writes_one_reference_dates_files(repo, tmp_path, monkeypatch, capsys):
    package(repo, monkeypatch)
    reforecast.main(["get", "s1", "--reference-date", "2024-02-01", "--out", str(tmp_path / "out")])
    out = capsys.readouterr().out
    folder = tmp_path / "out" / "s1" / "2024-02-01"
    assert (folder / "train.parquet").exists() and (folder / "eval.parquet").exists()
    assert "weather_forecast: not published" in out
    assert json.loads((folder / "manifest.json").read_text())["as_of_method"] == "latency"
    with pytest.raises(SystemExit, match="not a reference date"):
        reforecast.main(["get", "s1", "--reference-date", "2024-02-02"])


def test_score_matches_the_scorer_on_the_eval_files(repo, monkeypatch, capsys):
    package(repo, monkeypatch)
    rows = []
    for day in range(6):
        for parameter, value in (("mu", 10.5), ("sigma", 1.0)):
            rows.append(dict(model_id="m", reference_datetime="2024-02-01",
                             datetime=f"2024-02-0{1 + day}", duration="P1D", site_id="fcre",
                             variable="temperature", family="normal", parameter=parameter,
                             prediction=value))
    pd.DataFrame(rows).to_csv(repo / "f.csv", index=False)
    reforecast.main(["score", "s1", str(repo / "f.csv"), "--out", str(repo / "s.csv")])
    assert "scored 6 forecast rows of 1 reference date(s) of s1" in capsys.readouterr().out
    assert len(pd.read_csv(repo / "s.csv")) == 6


def test_check_forecast_reports_rows_too_late_for_real_time(repo):
    d = pd.DataFrame({"reference_datetime": ["2020-01-01", pd.Timestamp.now(tz="UTC").strftime("%Y-%m-%d")]})
    assert check_forecast.too_late(d, {}) is None
    late = check_forecast.too_late(d, {"submissions": {"max_late_days": 5}})
    assert late.tolist() == [True, False]


def test_a_reforecast_is_uploaded_under_its_set(repo, capsys):
    from challenge_tools import submit
    cfg = {"submissions_endpoint": "s.example.org", "submissions_bucket": "bucket/sub"}
    assert submit.destination(cfg, "x/f.parquet", "s1") == (
        "s.example.org", "bucket", "sub/reforecasts/s1/f.parquet")
    assert submit.destination(cfg, "x/f.parquet") == ("s.example.org", "bucket", "sub/f.parquet")


def test_a_reforecast_is_checked_against_its_set(repo, capsys):
    cfg_file = repo / "challenge_configuration.yaml"
    cfg_file.write_text(cfg_file.read_text() + (
        "reforecasts:\n  - id: s1\n    reference_dates: [2024-02-01]\n    variables: [temperature]\n"))
    import yaml
    cfg = yaml.safe_load(cfg_file.read_text())
    rows = pd.DataFrame(dict(model_id="m", reference_datetime="2024-02-01", datetime="2024-02-02",
                             duration="P1D", site_id="fcre", variable="temperature",
                             family="normal", parameter=["mu", "sigma"], prediction=[1.0, 0.5]))
    rows.to_csv(repo / "no-id.csv", index=False)
    assert "needs a reforecast_id column" in reforecast.check_reforecast(str(repo / "no-id.csv"), cfg, "s1")[0]
    rows.assign(reforecast_id="s2").to_csv(repo / "other.csv", index=False)
    assert "is not s1" in reforecast.check_reforecast(str(repo / "other.csv"), cfg, "s1")[0]
    rows = rows.assign(reforecast_id="s1")
    rows.to_csv(repo / "f.csv", index=False)
    assert reforecast.check_reforecast(str(repo / "f.csv"), cfg, "s1") == []
    rows.assign(reference_datetime="2024-03-01", datetime="2024-03-02").to_csv(repo / "g.csv", index=False)
    assert reforecast.check_reforecast(str(repo / "g.csv"), cfg, "s1") == ["s1 would keep none of the rows"]


def test_check_finds_the_set_from_the_folder(repo, capsys):
    cfg_file = repo / "challenge_configuration.yaml"
    cfg_file.write_text(cfg_file.read_text() + (
        "reforecasts:\n  - id: s1\n    reference_dates: [2024-02-01]\n"))
    folder = repo / "reforecasts" / "s1"
    folder.mkdir(parents=True)
    rows = pd.DataFrame(dict(model_id="m", reference_datetime="2024-02-01", datetime="2024-02-02",
                             duration="P1D", site_id="fcre", variable="temperature", family="normal",
                             parameter=["mu", "sigma"], prediction=[1.0, 0.5], reforecast_id="s1"))
    rows.to_csv(folder / "ok.csv", index=False)
    rows.drop(columns="reforecast_id").to_csv(folder / "bad.csv", index=False)
    assert reforecast.set_of("reforecasts/s1/a.csv") == "s1" and reforecast.set_of("forecasts/a.csv") is None
    reforecast.main(["check", str(folder / "ok.csv")])
    assert "no problems found" in capsys.readouterr().out
    with pytest.raises(SystemExit):
        reforecast.main(["check", str(folder / "bad.csv")])
    assert "needs a reforecast_id column" in capsys.readouterr().out


def test_only_the_sets_focal_positions_are_kept():
    spec = {"positions": [{"z": 1.6, "z_ref": "depth_m", "site_id": "fcre"},
                          {"z": 1.5, "z_ref": "depth_m", "site_id": "bvre"}]}
    d = pd.DataFrame({"site_id": ["fcre", "fcre", "bvre", "bvre", "fcre"],
                      "variable": "Temp_C_mean", "z": [1.6, 5.0, 1.5, 1.6, None],
                      "z_ref": ["depth_m", "depth_m", "depth_m", "depth_m", None]})
    assert reforecast.at_positions(d, spec).tolist() == [True, False, True, False, True]
    assert reforecast.at_positions(d, {}).all()
