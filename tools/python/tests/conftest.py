import textwrap

import pytest


@pytest.fixture
def repo(tmp_path, monkeypatch):
    """A submitting repository: challenge.yaml, the challenge's configuration and its sites, locally."""
    (tmp_path / "sites.csv").write_text("site_id,site_name,latitude,longitude,lakes\n"
                                        "fcre,Falling Creek,37.3,-79.8,1\nbvre,Beaverdam,37.31,-79.81,1\n"
                                        "other,Elsewhere,1,1,0\n")
    (tmp_path / "challenge_configuration.yaml").write_text(textwrap.dedent("""\
        project_id: testcast
        challenge_url: https://example.org/challenge/
        endpoint: s3.us-east-005.example.org
        forecasts_bucket: bucket/forecasts
        targets_bucket: bucket/targets
        sites: {metadata_url: sites.csv, columns: {site_id: site_id}}
        target_groups:
          Lakes:
            theme: lakes
            targets_script: x.R
            group_vars:
              temperature: {duration: P1D, max_horizon: 30}
              chla: {duration: P1D, max_horizon: 30}
        """))
    (tmp_path / "challenge.yaml").write_text("project_id: testcast\ntheme: lakes\n"
                                             f"config: {tmp_path / 'challenge_configuration.yaml'}\n")
    monkeypatch.chdir(tmp_path)
    monkeypatch.delenv("CHALLENGE_CONFIG", raising=False)
    for name in ("TARGETS_URL", "SITES_URL", "RESULTS_URL", "MODEL_QUESTIONS_URL", "CHALLENGE_SETTINGS"):
        monkeypatch.delenv(name, raising=False)
    return tmp_path
