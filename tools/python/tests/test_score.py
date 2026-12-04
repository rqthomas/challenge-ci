import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from challenge_tools import score

CASES = yaml.safe_load((Path(__file__).parents[2] / "fixtures" / "score_cases.yaml").read_text())


@pytest.mark.parametrize("case", CASES, ids=[c["name"] for c in CASES])
def test_the_scores_match_the_shared_cases(case):
    parameters = case["parameters"]
    crps, logs = score.crps_logs(case["family"], parameters, case["observation"])
    assert crps == pytest.approx(case["crps"], rel=1e-9, abs=1e-9)
    if case["logs"] is None:
        assert math.isnan(logs)
    elif math.isinf(case["logs"]):
        assert math.isinf(logs)
    else:
        assert logs == pytest.approx(case["logs"], rel=1e-9, abs=1e-9)


def forecast_rows(model="m", family="normal", sites=("fcre", "bvre"), mu=10.0, days=(1, 2)):
    rows = []
    for site in sites:
        for day in days:
            for parameter, value in ((("mu", mu), ("sigma", 1.0)) if family == "normal" else
                                     ((str(i), mu + i) for i in range(5))):
                rows.append(dict(model_id=model, reference_datetime="2026-01-01",
                                 datetime=f"2026-01-0{1 + day}", duration="P1D", site_id=site,
                                 variable="temperature", family=family, parameter=parameter,
                                 prediction=value))
    return pd.DataFrame(rows)


def targets(value=11.0):
    return pd.DataFrame(dict(project_id="testcast", site_id=["fcre", "bvre"], datetime="2026-01-02",
                             duration="P1D", variable="temperature", observation=value))


def test_a_forecast_is_scored_against_the_targets():
    scored = score.score_forecast(forecast_rows(), targets())
    assert len(scored) == 2                                  # only 2026-01-02 has an observation
    expected = score.crps_logs("normal", {"mu": 10.0, "sigma": 1.0}, 11.0)
    assert scored["crps"].tolist() == pytest.approx([expected[0]] * 2)
    assert scored["logs"].tolist() == pytest.approx([expected[1]] * 2)


def test_an_ensemble_is_scored_as_a_sample_and_missing_rows_are_ignored():
    d = forecast_rows(family="ensemble")
    scored = score.score_forecast(d, targets())
    assert set(scored["family"]) == {"sample"}
    assert scored["crps"].iloc[0] == pytest.approx(score.crps_sample(11.0, [10, 11, 12, 13, 14]))


def test_rows_beyond_the_maximum_horizon_are_dropped_with_a_configuration():
    config = {"project_id": "testcast", "target_groups": {"Lakes": {
        "group_vars": {"temperature": {"duration": "P1D", "max_horizon": 0.5}}}}}
    with pytest.raises(SystemExit, match="No forecast row has an observation"):
        score.score_forecast(forecast_rows(), targets(), config)


def test_the_targets_of_other_projects_are_ignored():
    other = targets().assign(project_id="other")
    with pytest.raises(SystemExit, match="No forecast row has an observation"):
        score.score_forecast(forecast_rows(), other, {"project_id": "testcast", "target_groups": {}})


def test_a_family_it_cannot_score_says_so():
    d = forecast_rows().assign(family="gamma")
    with pytest.raises(score.Unsupported, match="gamma"):
        score.score_forecast(d, targets())


def test_skill_is_measured_on_the_forecasts_both_models_made():
    good = score.score_forecast(forecast_rows("good", mu=11.0), targets())
    clim = score.score_forecast(forecast_rows("clim", mu=9.0), targets())
    lone = score.score_forecast(forecast_rows("lone", sites=("fcre",)), targets())
    table = score.summarize_scores(pd.concat([good, clim, lone]), reference="clim")
    skill = table.set_index("model_id")["skill"]
    assert skill["clim"] == 0
    assert skill["good"] > 0.5
    assert skill["lone"] == pytest.approx(1 - lone["crps"].mean() / clim[clim["site_id"] == "fcre"]["crps"].mean())
    assert table.set_index("model_id")["n_matched"]["lone"] == 1
    assert score.summarize_scores(good)["skill"].isna().all()
    by_horizon = score.summarize_scores(good, reference="good", by=["horizon"])
    assert by_horizon["horizon"].tolist() == [1.0]


def test_the_command_scores_a_file_against_local_targets(repo, capsys):
    forecast_rows().to_csv(repo / "f.csv", index=False)
    targets().to_csv(repo / "targets.csv", index=False)
    score.main([str(repo / "f.csv"), "--targets", str(repo / "targets.csv"), "--out", str(repo / "s.csv")])
    out = capsys.readouterr().out
    assert "scored 2 forecast rows" in out and "temperature" in out
    assert len(pd.read_csv(repo / "s.csv")) == 2


def test_a_quantile_forecast_is_scored_with_no_log_score():
    from statistics import NormalDist
    levels = [0.01, 0.025, *[round(0.05 * i, 2) for i in range(1, 20)], 0.975, 0.99]
    rows = [dict(model_id="q", reference_datetime="2026-01-01", datetime="2026-01-02", duration="P1D",
                 site_id=site, variable="temperature", family="quantile", parameter=str(level),
                 prediction=NormalDist(10, 1).inv_cdf(level))
            for site in ("fcre", "bvre") for level in levels]
    scores = score.score_forecast(pd.DataFrame(rows), targets(10.5))
    assert len(scores) == 2 and scores["logs"].isna().all()
    exact = score.crps_logs("normal", {"mu": 10, "sigma": 1}, 10.5)[0]
    assert scores["crps"].tolist() == pytest.approx([exact, exact], rel=0.01)
    summary = score.summarize_scores(scores)
    assert summary["crps"].iloc[0] == pytest.approx(exact, rel=0.01) and math.isnan(summary["logs"].iloc[0])


@pytest.mark.parametrize("parameters", [
    {"0.5": 1.0},                       # one level
    {"0": 1.0, "0.5": 2.0},             # level 0
    {"0.5": 1.0, "1": 2.0},             # level 1
    {"0.1": 1.0, "mu": 2.0},            # not a number
    {"0.1": 2.0, "0.9": 1.0},           # values decrease
])
def test_invalid_quantile_forecasts_score_nan(parameters):
    assert math.isnan(score.crps_quantile(1.0, parameters))
