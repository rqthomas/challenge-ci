"""The cases the Python, R and engine implementations must agree on (tools/fixtures)."""
from pathlib import Path

import pytest
import yaml

from challenge_tools import settings

CASES = yaml.safe_load((Path(__file__).parents[2] / "fixtures" / "settings_cases.yaml").read_text())


@pytest.mark.parametrize("case", CASES, ids=[c["name"] for c in CASES])
def test_the_addresses_match_the_shared_cases(case, tmp_path, monkeypatch):
    (tmp_path / "challenge_configuration.yaml").write_text(case["config"])
    (tmp_path / "sites.csv").write_text("site_id\na\n")
    (tmp_path / "challenge.yaml").write_text(yaml.safe_dump(
        {**case["settings"], "config": str(tmp_path / "challenge_configuration.yaml")}))
    monkeypatch.chdir(tmp_path)
    for name in ("TARGETS_URL", "SITES_URL", "RESULTS_URL", "CHALLENGE_CONFIG", "CHALLENGE_SETTINGS"):
        monkeypatch.delenv(name, raising=False)
    for name, expected in case["expect"].items():
        assert settings.url(name) == expected.replace("{dir}", str(tmp_path)), name
