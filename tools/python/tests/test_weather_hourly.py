"""Hourly values from GEFS steps: interval averages, interpolation, short-wave by sun angle."""
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from challenge_tools import weather

WINDOW = "Average value in the last 6 hour period (00, 06, 12, 18 UTC) or 3 hour period (03, 09, 15, 21 UTC)."
SINCE = "Average precipitation rate since the previous forecast step."


def fake_ds():
    var = lambda step, comment="", units="": SimpleNamespace(attrs={"step_type": step, "comment": comment,
                                                                   "units": units})
    return {"temperature_2m": var("instant"),
            "precipitation_surface": var("avg", SINCE),
            "total_cloud_cover_atmosphere": var("avg", WINDOW, "percent"),
            weather.SHORTWAVE: var("avg", WINDOW)}


def steps(times, **values):
    return pd.DataFrame({"time": pd.to_datetime(times), **values})


def test_grib_windows_become_step_averages():
    # 03 UTC: average 00-03 is 10; 06 UTC: average 00-06 is 16, so 03-06 averaged 22.
    frame = steps(["2026-06-01 00:00", "2026-06-01 03:00", "2026-06-01 06:00"],
                  total_cloud_cover_atmosphere=[np.nan, 10.0, 16.0],
                  precipitation_surface=[np.nan, 1.0, 2.0])
    out = weather.interval_means(frame, ["total_cloud_cover_atmosphere", "precipitation_surface"], fake_ds(), [])
    assert out["total_cloud_cover_atmosphere"].tolist()[1:] == [10.0, 22.0]
    assert out["precipitation_surface"].tolist()[1:] == [1.0, 2.0]   # already per step
    assert np.isnan(out["total_cloud_cover_atmosphere"].iloc[0])


def test_six_hourly_steps_keep_their_six_hour_average():
    frame = steps(["2026-06-10 00:00", "2026-06-10 06:00", "2026-06-10 12:00"],
                  total_cloud_cover_atmosphere=[np.nan, 30.0, 50.0])
    out = weather.interval_means(frame, ["total_cloud_cover_atmosphere"], fake_ds(), [])
    assert out["total_cloud_cover_atmosphere"].tolist()[1:] == [30.0, 50.0]


def test_hourly_values_interpolate_instants_and_keep_averages():
    frame = steps(["2026-06-01 00:00", "2026-06-01 03:00", "2026-06-01 06:00"],
                  temperature_2m=[10.0, 13.0, 7.0], precipitation_surface=[np.nan, 1.0, 4.0])
    names = ["temperature_2m", "precipitation_surface"]
    out = weather.to_hourly(frame, names, fake_ds(), [], 37.3, -79.8)
    assert out["datetime"].tolist() == list(pd.date_range("2026-06-01 01:00", "2026-06-01 06:00", freq="h"))
    assert out["temperature_2m"].tolist() == pytest.approx([11, 12, 13, 11, 9, 7])
    assert out["precipitation_surface"].tolist() == [1, 1, 1, 4, 4, 4]   # totals kept


def test_short_wave_follows_the_sun_and_keeps_each_step_average():
    times = pd.date_range("2026-06-21 00:00", "2026-06-22 00:00", freq="3h")
    # A constant 300 W m-2 over each 3-hour step (written as GRIB windows: the 6-hour values average 300 too).
    frame = steps(times, **{weather.SHORTWAVE: [np.nan] + [300.0] * (len(times) - 1)})
    out = weather.to_hourly(frame, [weather.SHORTWAVE], fake_ds(), [], 37.3, -79.8)
    sw = out.set_index("datetime")[weather.SHORTWAVE]
    # Night at Falling Creek (UTC-4 in summer): the hour ending 06 UTC (01-02 local) is dark.
    assert sw[pd.Timestamp("2026-06-21 06:00")] == 0
    # Each step's average is kept where the sun is up in it.
    step = sw[pd.Timestamp("2026-06-21 16:00"):pd.Timestamp("2026-06-21 18:00")]
    assert step.mean() == pytest.approx(300)
    assert step.max() > step.min()   # shaped by the sun, not flat


def test_an_hour_next_to_a_missing_step_is_missing():
    frame = steps(["2026-06-01 00:00", "2026-06-01 03:00", "2026-06-01 06:00"], temperature_2m=[10.0, np.nan, 7.0])
    out = weather.to_hourly(frame, ["temperature_2m"], fake_ds(), [], 37.3, -79.8)
    assert out["temperature_2m"].isna().all()


def test_members_are_made_hourly_separately():
    frame = pd.concat([steps(["2026-06-01 00:00", "2026-06-01 03:00"], temperature_2m=[0.0, 3.0]).assign(ensemble_member=0),
                       steps(["2026-06-01 00:00", "2026-06-01 03:00"], temperature_2m=[10.0, 13.0]).assign(ensemble_member=1)])
    out = weather.to_hourly(frame, ["temperature_2m"], fake_ds(), ["ensemble_member"], 37.3, -79.8)
    assert out.groupby("ensemble_member")["temperature_2m"].apply(list).to_dict() == {0: [1, 2, 3], 1: [11, 12, 13]}


def test_cos_zenith_is_zero_at_night_and_highest_near_solar_noon():
    hours = pd.date_range("2026-06-21 00:00", periods=24, freq="h")
    cz = weather.cos_zenith(hours, 37.3, -79.8)
    assert cz[5] == 0                         # 01 local
    assert 15 <= int(np.argmax(cz)) <= 18     # solar noon about 17:20 UTC


def test_converted_windows_stay_in_range():
    # 2 * 99 - 95 = 103 % and 2 * 1 - 4 = -2 %: rounding in the stored values; kept within 0-100.
    frame = steps(["2026-06-01 00:00", "2026-06-01 03:00", "2026-06-01 06:00", "2026-06-01 09:00",
                   "2026-06-01 12:00"],
                  total_cloud_cover_atmosphere=[np.nan, 95.0, 99.0, 4.0, 1.0])
    out = weather.interval_means(frame, ["total_cloud_cover_atmosphere"], fake_ds(), [])
    assert out["total_cloud_cover_atmosphere"].tolist()[1:] == [95.0, 100.0, 4.0, 0.0]


def test_the_start_hour_is_added_on_request():
    frame = steps(["2026-06-01 00:00", "2026-06-01 03:00", "2026-06-01 06:00"],
                  temperature_2m=[10.0, 13.0, 7.0], precipitation_surface=[np.nan, 1.0, 4.0])
    names = ["temperature_2m", "precipitation_surface"]
    out = weather.to_hourly(frame, names, fake_ds(), [], 37.3, -79.8, include_start=True)
    assert out["datetime"].tolist() == list(pd.date_range("2026-06-01 00:00", "2026-06-01 06:00", freq="h"))
    assert out["temperature_2m"].tolist() == pytest.approx([10, 11, 12, 13, 11, 9, 7])
    assert out["precipitation_surface"].tolist() == [1, 1, 1, 1, 4, 4, 4]   # the first step's average


def test_the_start_hour_leaves_the_first_steps_short_wave_unchanged():
    times = pd.date_range("2026-06-21 00:00", "2026-06-21 12:00", freq="3h")
    frame = steps(times, **{weather.SHORTWAVE: [np.nan] + [300.0] * (len(times) - 1)})
    without = weather.to_hourly(frame, [weather.SHORTWAVE], fake_ds(), [], 37.3, -79.8)
    with_start = weather.to_hourly(frame, [weather.SHORTWAVE], fake_ds(), [], 37.3, -79.8, include_start=True)
    assert with_start.iloc[1:][weather.SHORTWAVE].tolist() == pytest.approx(without[weather.SHORTWAVE].tolist())
    # The hour before 00 UTC (19-20 local in June) still has some sun at Falling Creek.
    assert with_start[weather.SHORTWAVE].iloc[0] > 0
