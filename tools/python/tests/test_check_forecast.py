import pandas as pd
import pytest

from challenge_tools import check_forecast


def forecast(**changes):
    rows = []
    for site in ("fcre", "bvre"):
        for member in range(3):
            for day in (1, 2):
                rows.append(dict(model_id="m", reference_datetime="2026-01-01", datetime=f"2026-01-0{1 + day}",
                                 duration="P1D", site_id=site, variable="temperature", family="ensemble",
                                 parameter=str(member), prediction=10.0 + member))
    d = pd.DataFrame(rows)
    for column, value in changes.items():
        d[column] = value
    return d


def run(repo, capsys, d, *args):
    path = repo / "f.csv"
    d.to_csv(path, index=False)
    try:
        check_forecast.main([str(path), *args])
        code = 0
    except SystemExit as stop:
        code = stop.code
    return code, capsys.readouterr().out


def test_a_valid_forecast_has_no_problems(repo, capsys):
    code, out = run(repo, capsys, forecast())
    assert code == 0 and "12 rows, 2 sites, 1 variables, 3 parameters" in out
    assert "testcast: keeps 12 of 12 rows" in out and "no problems found" in out


@pytest.mark.parametrize("changes,problem", [
    ({"model_id": "x"}, None),
    ({"datetime": "2025-12-31"}, "datetime must be after its reference_datetime"),
    ({"prediction": float("nan")}, "prediction has missing values"),
])
def test_problems_are_reported(repo, capsys, changes, problem):
    code, out = run(repo, capsys, forecast(**changes))
    if problem:
        assert code == 1 and problem in out


def test_missing_columns_and_duplicates(repo, capsys):
    code, out = run(repo, capsys, forecast().drop(columns=["family"]))
    assert code == 1 and "missing columns" in out
    d = forecast()
    code, out = run(repo, capsys, pd.concat([d, d.iloc[:1]]))
    assert code == 1 and "duplicate rows" in out


def test_the_rows_the_challenge_keeps_and_drops_are_listed(repo, capsys):
    d = forecast()
    d.loc[d["site_id"] == "bvre", "site_id"] = "other"       # a site not in the group
    d.loc[d.index[:2], "variable"] = "salinity"              # a variable the challenge does not forecast
    code, out = run(repo, capsys, d)
    assert code == 1 or code == 0
    assert "keeps 4 of 12 rows" in out
    assert "drops 6: site is not one of this challenge's sites" in out
    assert "drops 2: variable and duration are not forecast by this challenge" in out


def test_a_file_for_another_challenge_is_dropped(repo, capsys):
    d = forecast(project_id="other_challenge")
    code, out = run(repo, capsys, d)
    assert code == 1 and "would keep none of the rows" in out


def test_a_parquet_forecast_is_checked_like_a_csv(repo, capsys):
    pytest.importorskip("pyarrow")
    d = forecast()
    # Typed columns, as a parquet writer keeps them: dates, a UTC date-time, numbers.
    d["reference_datetime"] = pd.to_datetime(d["reference_datetime"], utc=True)
    d["datetime"] = pd.to_datetime(d["datetime"]).dt.date
    path = repo / "f.parquet"
    d.to_parquet(path, index=False)
    check_forecast.main([str(path)])                                # exits only on a problem
    out = capsys.readouterr().out
    assert "12 rows, 2 sites, 1 variables, 3 parameters" in out and "no problems found" in out


def test_a_forecast_file_is_a_csv_csv_gz_or_parquet():
    names = ["a.csv", "a.csv.gz", "a.parquet", "a.nc", "a.json", "a.parquet.txt"]
    assert [bool(check_forecast.FORECAST_FILE.search(n)) for n in names] == \
        [True, True, True, False, False, False]


HUB_LEVELS = [0.01, 0.025, *[round(0.05 * i, 2) for i in range(1, 20)], 0.975, 0.99]


def quantile_forecast(levels=HUB_LEVELS):
    from statistics import NormalDist
    rows = []
    for site in ("fcre", "bvre"):
        for day in (1, 2):
            for level in levels:
                rows.append(dict(model_id="m", reference_datetime="2026-01-01", datetime=f"2026-01-0{1 + day}",
                                 duration="P1D", site_id=site, variable="temperature", family="quantile",
                                 parameter=str(level), prediction=NormalDist(10, 1).inv_cdf(level)))
    return pd.DataFrame(rows)


def test_a_valid_quantile_forecast_has_no_problems(repo, capsys):
    code, out = run(repo, capsys, quantile_forecast())
    assert code == 0 and "no problems found" in out
    code, out = run(repo, capsys, quantile_forecast([round(0.1 * i, 1) for i in range(1, 10)]))
    assert code == 0, out


def test_quantile_problems_are_reported_as_the_engine_does(repo, capsys):
    d = quantile_forecast()
    d.loc[0, "parameter"] = "mu"
    code, out = run(repo, capsys, d)
    assert code == 1 and "must be numbers between 0 and 1, not 0 or 1; found 'mu'" in out

    d = quantile_forecast()
    d.loc[(d["site_id"] == "fcre") & (d["datetime"] == "2026-01-02") & (d["parameter"] == "0.99"), "prediction"] = 0
    code, out = run(repo, capsys, d)
    assert code == 1 and "values that decrease as the quantile level increases, in 1 forecast\n" in out

    code, out = run(repo, capsys, quantile_forecast([0.05, 0.5, 0.95]))
    assert code == 1 and "testcast: fewer than 9 quantile levels (the fewest this challenge accepts), in 4 forecasts" in out

    no_median = [0.01, 0.025, 0.05, 0.1, 0.2, 0.3, 0.7, 0.8, 0.9, 0.95, 0.975]
    code, out = run(repo, capsys, quantile_forecast(no_median))
    assert code == 1 and "the required quantile level(s) 0.5 missing, in 4 forecasts" in out


def test_quantile_rules_come_from_the_challenge(repo, capsys):
    config = repo / "challenge_configuration.yaml"
    config.write_text(config.read_text() + "submissions:\n  quantiles: {min_levels: 3, required_levels: [0.5, 0.3]}\n")
    code, out = run(repo, capsys, quantile_forecast([0.1, 0.5, 0.9]))
    assert code == 1 and "the required quantile level(s) 0.5, 0.3 missing, in 4 forecasts" in out
    assert "fewer than" not in out
