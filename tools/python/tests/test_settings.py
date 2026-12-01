import pytest

from challenge_tools import settings


def test_the_addresses_are_found_from_the_challenges_configuration(repo):
    # The targets are named by the engine's rule (a group with one duration, no addresses given).
    assert settings.url("targets_url") == (
        "https://s3.us-east-005.example.org/bucket/targets/project_id=testcast/duration=P1D/"
        "lakes-targets.parquet")
    assert settings.url("sites_url") == str(repo / "sites.csv")          # relative to the configuration
    assert settings.url("results_url") == "https://s3.us-east-005.example.org/bucket/forecasts/submission_results"


def test_the_addresses_can_be_named_in_challenge_yaml_or_the_environment(repo, monkeypatch):
    (repo / "challenge.yaml").write_text((repo / "challenge.yaml").read_text() + "targets_url: https://x/t.csv\n")
    assert settings.url("targets_url") == "https://x/t.csv"
    monkeypatch.setenv("TARGETS_URL", "https://env/t.parquet")           # the environment wins
    assert settings.url("targets_url") == "https://env/t.parquet"


def test_the_addresses_in_the_configuration_are_used_as_written(repo):
    config = repo / "challenge_configuration.yaml"
    config.write_text(config.read_text().replace(
        "targets_script: x.R",
        "targets_script: x.R\n    targets_parquet_file: https://store.example/lakes.parquet"))
    assert settings.url("targets_url") == "https://store.example/lakes.parquet"


def test_without_a_configuration_it_says_what_to_set(repo):
    (repo / "challenge.yaml").write_text("project_id: testcast\ntheme: lakes\n")
    with pytest.raises(SystemExit, match="No targets_url"):
        settings.url("targets_url")


def test_without_challenge_yaml_it_says_where_to_run_from(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    with pytest.raises(SystemExit, match="challenge.yaml"):
        settings.settings()


def test_the_settings_file_can_be_named(tmp_path, monkeypatch):
    (tmp_path / "elsewhere.yaml").write_text("project_id: p\ntheme: t\n")
    monkeypatch.setenv("CHALLENGE_SETTINGS", str(tmp_path / "elsewhere.yaml"))
    assert settings.settings()["project_id"] == "p"


def test_with_several_groups_and_no_choice_it_says_what_to_set():
    config = {"target_groups": {"Insitu": {"group_vars": {"a": {}}}, "Met": {"group_vars": {"b": {}}}}}
    with pytest.raises(SystemExit, match="2 target groups .*`group`"):
        settings.target_group(config, {})
    assert settings.target_group(config, {"variable": "B"})[0] == "Met"
    assert settings.target_group(config, {"group": "insitu"})[0] == "Insitu"
