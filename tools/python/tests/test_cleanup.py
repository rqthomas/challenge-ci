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
