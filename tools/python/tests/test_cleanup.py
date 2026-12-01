import subprocess

import pandas as pd

from challenge_tools import cleanup


def git(repo, *args):
    return subprocess.run(["git", "-C", str(repo), "-c", "user.name=t", "-c", "user.email=t@t", *args],
                          capture_output=True, text=True, check=True).stdout.strip()


def test_a_file_is_deleted_only_when_the_challenge_has_processed_exactly_that_file(repo, capsys):
    git(repo, "init", "-q")
    (repo / "forecasts").mkdir()
    done, changed, new = (repo / "forecasts" / n for n in ("done.csv", "changed.csv", "new.csv"))
    for path in (done, changed, new):
        path.write_text("model_id,reference_datetime\nm,2026-01-01\n")
    (repo / "challenge-model.yaml").write_text(
        "challenge: testcast\nmodels:\n  - model_id: m\n    path: forecasts/\n")
    results = repo / "results"
    results.mkdir()
    pd.DataFrame({
        "file": ["forecasts/done.csv", "forecasts/changed.csv"],
        "sha": [git(repo, "hash-object", "forecasts/done.csv"), "0" * 40],     # changed.csv differs
        "status": ["processed", "processed"]}).to_csv(results / "m.csv", index=False)

    cleanup.main(["--dry-run", "--challenge", f"testcast={results}"])
    out = capsys.readouterr().out
    assert "would delete: forecasts/done.csv" in out
    assert "keeping: forecasts/changed.csv (testcast: changed since the challenge handled it)" in out
    assert "keeping: forecasts/new.csv (testcast: not handled by the challenge yet)" in out
    assert done.exists()                                           # a dry run deletes nothing

    cleanup.main(["--challenge", f"testcast={results}"])
    assert not done.exists() and changed.exists() and new.exists()


def test_the_challenge_in_challenge_yaml_needs_no_flag(repo, capsys, monkeypatch):
    git(repo, "init", "-q")
    (repo / "forecasts").mkdir()
    (repo / "challenge-model.yaml").write_text(
        "challenge: testcast\nmodels:\n  - model_id: m\n    path: forecasts/\n")
    results = repo / "results"
    results.mkdir()
    pd.DataFrame({"file": [], "sha": [], "status": []}).to_csv(results / "m.csv", index=False)
    monkeypatch.setenv("RESULTS_URL", str(results))
    cleanup.main(["--dry-run"])
    assert "0 file(s) to delete" in capsys.readouterr().out


def test_parquet_forecasts_are_listed_and_dated(repo):
    import pytest
    pytest.importorskip("pyarrow")
    (repo / "forecasts").mkdir()
    pd.DataFrame({"model_id": ["m"], "reference_datetime": pd.to_datetime(["2026-01-03"], utc=True)}) \
        .to_parquet(repo / "forecasts" / "b.parquet", index=False)
    (repo / "forecasts" / "a.csv").write_text("model_id,reference_datetime\nm,2026-01-01\n")
    (repo / "forecasts" / "notes.txt").write_text("not a forecast")
    files = cleanup.forecast_files(repo / "forecasts")
    assert [p.name for p in files] == ["a.csv", "b.parquet"]
    assert str(cleanup.reference_date(files[1])) == "2026-01-03"
