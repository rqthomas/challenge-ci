"""The weather reader, on a small dataset built here (the real ones are read over the network)."""
import numpy as np
import pandas as pd
import pytest

xr = pytest.importorskip("xarray")

from challenge_tools import cli, weather  # noqa: E402


def dataset(complete=True, inits=("2026-11-27", "2026-11-28")):
    """A GEFS-like dataset: init_time x ensemble_member x lead_time x latitude x longitude."""
    init = pd.to_datetime(list(inits))
    lead = pd.to_timedelta(np.arange(0, 5 * 24, 3), unit="h")            # 3-hourly for 5 days
    lat, lon = [37.0, 37.5], [-80.0, -79.5]
    shape = (len(init), 2, len(lead), len(lat), len(lon))
    base = np.arange(len(lead), dtype=float)[None, None, :, None, None]
    member = np.array([0.0, 100.0])[None, :, None, None, None]
    values = np.broadcast_to(base + member, shape).copy()
    if not complete:
        values[-1, :, -1, :, :] = np.nan                                  # the newest run: last step missing
    ds = xr.Dataset(
        {"temperature_2m": (("init_time", "ensemble_member", "lead_time", "latitude", "longitude"), values,
                            {"units": "C", "step_type": "instant", "long_name": "2m temperature"}),
         "maximum_temperature_2m": (("init_time", "ensemble_member", "lead_time", "latitude", "longitude"),
                                    values + 5, {"units": "C", "step_type": "max", "long_name": "max"})},
        coords={"init_time": init, "ensemble_member": [0, 1], "lead_time": lead,
                "latitude": lat, "longitude": lon})
    return ds


SITES = pd.DataFrame({"site_id": ["a"], "latitude": [37.4], "longitude": [-79.6]})


def test_variables_name_a_statistic_or_take_the_datasets_default():
    ds = dataset()
    assert weather.parse_variables(["temperature_2m"], ds) == [("temperature_2m", "temperature_2m", "mean")]
    assert weather.parse_variables(["maximum_temperature_2m"], ds)[0][2] == "max"      # a max step is a max
    assert weather.parse_variables(["temperature_2m:min"], ds) == [("temperature_2m_min", "temperature_2m", "min")]
    with pytest.raises(SystemExit, match="not a GEFS variable"):
        weather.parse_variables(["temperature_3m"], ds)
    with pytest.raises(SystemExit, match="statistic must be one of"):
        weather.parse_variables(["temperature_2m:median"], ds)
    with pytest.raises(SystemExit, match="twice"):
        weather.parse_variables(["temperature_2m", "temperature_2m"], ds)


def test_steps_become_utc_days(monkeypatch):
    monkeypatch.setattr(weather, "open_dataset", lambda name: dataset())
    out = weather.forecast(SITES, pd.Timestamp("2026-11-28"), 3, ["temperature_2m", "temperature_2m:max"])
    assert list(out.columns) == ["site_id", "init_date", "ensemble_member", "date", "temperature_2m",
                                 "temperature_2m_max"]
    # Three days after the run, for each of the two members; the day of the run itself is left out.
    assert sorted(out["date"].unique()) == ["2026-11-29", "2026-11-30", "2026-12-01"]
    assert len(out) == 6
    first = out[(out["ensemble_member"] == 0) & (out["date"] == "2026-11-29")].iloc[0]
    assert first["temperature_2m"] == pytest.approx(np.arange(8, 16).mean())            # the 8 steps of a day
    assert first["temperature_2m_max"] == 15                                             # the largest step
    assert out.loc[out["ensemble_member"] == 1, "temperature_2m"].min() > 100             # members differ


def test_a_run_that_is_not_complete_is_skipped_for_the_one_before_it(monkeypatch, capsys):
    monkeypatch.setattr(weather, "open_dataset", lambda name: dataset(complete=False))
    out = weather.forecast(SITES, pd.Timestamp("2026-11-28"), 2, ["temperature_2m"])
    assert out["init_date"].unique().tolist() == ["2026-11-27"]
    assert "1 day(s) before 2026-11-28" in capsys.readouterr().err


def test_with_no_going_back_an_incomplete_run_is_not_ready(monkeypatch):
    monkeypatch.setattr(weather, "open_dataset", lambda name: dataset(complete=False))
    with pytest.raises(weather.RunNotReady, match="not complete yet"):
        weather.forecast(SITES, pd.Timestamp("2026-11-28"), 2, ["temperature_2m"], max_back=0)


def test_the_command_exits_75_when_the_run_is_not_ready(monkeypatch, tmp_path):
    monkeypatch.setattr(weather, "open_dataset", lambda name: dataset(complete=False))
    SITES.to_csv(tmp_path / "sites.csv", index=False)
    with pytest.raises(SystemExit) as stop:
        weather.main(["forecast", str(tmp_path / "sites.csv"), str(tmp_path / "out.csv"),
                      "--date", "2026-11-28", "--horizon", "2", "--max-back", "0"])
    assert stop.value.code == weather.NOT_READY == 75


def test_the_command_writes_a_csv_and_the_dispatcher_finds_it(monkeypatch, tmp_path, capsys):
    monkeypatch.setattr(weather, "open_dataset", lambda name: dataset())
    SITES.to_csv(tmp_path / "sites.csv", index=False)
    cli.main(["weather", "forecast", str(tmp_path / "sites.csv"), str(tmp_path / "out.csv"),
              "--date", "2026-11-28", "--horizon", "2", "--variables", "temperature_2m"])
    assert len(pd.read_csv(tmp_path / "out.csv")) == 4
    assert "Wrote 4 rows" in capsys.readouterr().err
    cli.main(["weather", "list"])
    assert "temperature_2m" in capsys.readouterr().out


def test_without_the_extra_it_says_what_to_install(monkeypatch):
    import builtins
    real = builtins.__import__

    def refuse(name, *args, **kw):
        if name in ("icechunk", "pystac"):
            raise ImportError(f"No module named '{name}'")
        return real(name, *args, **kw)

    monkeypatch.setattr(builtins, "__import__", refuse)
    with pytest.raises(SystemExit, match=r"challenge-tools\[weather\]"):
        weather.open_dataset("noaa-gefs-analysis")
