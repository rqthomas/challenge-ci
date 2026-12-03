import pandas as pd
import pytest

pytest.importorskip("pyarrow")

from challenge_tools import results, settings


def write_dataset(root, models=("climatology", "my_model"), variables=("temperature", "oxygen")):
    """A bundled-parquet folder as the engine writes it: hive folders, partition columns not in the files."""
    for model in models:
        for variable in variables:
            folder = root / "project_id=testcast" / "duration=P1D" / f"variable={variable}" / f"model_id={model}"
            folder.mkdir(parents=True)
            rows = pd.DataFrame({
                "site_id": ["fcre", "bvre", "fcre"],
                "reference_datetime": pd.to_datetime(["2026-01-01", "2026-01-01", "2026-02-01"], utc=True),
                "datetime": pd.to_datetime(["2026-01-02", "2026-01-02", "2026-02-02"], utc=True),
                "crps": [1.0, 2.0, 3.0],
            })
            rows.to_parquet(folder / "data_0.parquet", index=False)


def test_partition_filters_and_row_filters_are_applied(tmp_path):
    write_dataset(tmp_path)
    everything = results.read_dataset(str(tmp_path))
    assert len(everything) == 12 and {"model_id", "variable", "duration", "project_id"} <= set(everything.columns)
    one = results.read_dataset(str(tmp_path), model_id="my_model", variable="oxygen")
    assert len(one) == 3 and set(one["model_id"]) == {"my_model"}
    several = results.read_dataset(str(tmp_path), model_id=["my_model", "climatology"], variable="oxygen", site_id="fcre")
    assert len(several) == 4 and set(several["site_id"]) == {"fcre"}
    late = results.read_dataset(str(tmp_path), start="2026-01-15")
    assert len(late) == 4 and set(late["reference_datetime"].dt.date.astype(str)) == {"2026-02-01"}
    early = results.read_dataset(str(tmp_path), end="2026-01-01")
    assert len(early) == 8
    window = results.read_dataset(str(tmp_path), start="2026-01-01", end="2026-01-31", model_id="climatology")
    assert len(window) == 4


def test_only_the_columns_asked_for_are_returned(tmp_path):
    write_dataset(tmp_path)
    out = results.read_dataset(str(tmp_path), model_id="climatology", site_id="bvre", columns=["model_id", "crps"])
    assert list(out.columns) == ["model_id", "crps"] and len(out) == 2


def test_the_published_datasets_are_found_from_the_challenge(repo):
    base = "https://s3.us-east-005.example.org/bucket"
    # The test challenge names no scores bucket: that address is not available, the forecasts' is.
    assert settings.url("forecasts_url") == f"{base}/forecasts/bundled-parquet"
    with pytest.raises(SystemExit, match="does not give a scores_url"):
        settings.url("scores_url")
    (repo / "challenge_configuration.yaml").write_text(
        (repo / "challenge_configuration.yaml").read_text() + "scores_bucket: bucket/scores/\n")
    assert settings.url("scores_url") == f"{base}/scores/bundled-parquet"


def test_the_command_writes_the_rows_to_a_file(tmp_path, capsys):
    write_dataset(tmp_path / "scores")
    results.main(["scores", "--url", str(tmp_path / "scores"), "--model-id", "my_model", "--variable", "oxygen",
                  "--out", str(tmp_path / "out.csv")])
    assert "3 rows written" in capsys.readouterr().out
    assert len(pd.read_csv(tmp_path / "out.csv")) == 3
