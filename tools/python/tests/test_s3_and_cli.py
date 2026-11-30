import sys
import types

import pandas as pd
import pytest

from challenge_tools import cli, s3


def test_a_public_file_is_read_by_its_address(tmp_path, monkeypatch):
    monkeypatch.delenv("S3_KEY", raising=False)
    path = tmp_path / "t.csv"
    pd.DataFrame({"a": [1, 2]}).to_csv(path, index=False)
    assert s3.read_table(str(path)).a.tolist() == [1, 2]


def test_a_private_file_is_read_with_the_key_and_the_region_of_its_endpoint(monkeypatch):
    seen = {}

    class Body:
        def read(self):
            return b"a\n1\n"

    class Client:
        def get_object(self, **kw):
            seen["object"] = kw
            return {"Body": Body()}

    def client(service, **kw):
        seen["client"] = kw
        return Client()

    fake = types.SimpleNamespace(client=client)
    monkeypatch.setitem(sys.modules, "boto3", fake)
    monkeypatch.setitem(sys.modules, "botocore", types.SimpleNamespace())
    monkeypatch.setitem(sys.modules, "botocore.config", types.SimpleNamespace(Config=lambda **kw: kw))
    monkeypatch.setenv("S3_KEY", "id")
    monkeypatch.setenv("S3_SECRET", "secret")
    monkeypatch.delenv("S3_REGION", raising=False)
    table = s3.read_table("https://s3.us-east-005.example.org/bucket/path/t.csv")
    assert table.a.tolist() == [1]
    assert seen["client"]["aws_access_key_id"] == "id"
    assert seen["client"]["aws_secret_access_key"] == "secret"
    assert seen["client"]["region_name"] == "us-east-005"
    assert seen["client"]["endpoint_url"] == "https://s3.us-east-005.example.org"
    assert seen["object"] == {"Bucket": "bucket", "Key": "path/t.csv"}
    monkeypatch.setenv("S3_REGION", "eu-1")
    s3.read_table("https://elsewhere.example/bucket/t.csv")
    assert seen["client"]["region_name"] == "eu-1"


def test_the_command_dispatches_and_explains(capsys):
    with pytest.raises(SystemExit) as stop:
        cli.main(["nonsense"])
    assert "unknown command 'nonsense'" in str(stop.value)
    cli.main([])
    out = capsys.readouterr().out
    assert all(name in out for name in ("check-forecast", "check-model", "cleanup", "settings"))
    cli.main(["--version"])
    assert capsys.readouterr().out.strip()
