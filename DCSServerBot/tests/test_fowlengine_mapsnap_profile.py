"""
The status-map snapshot's browser profile directory. The bot passes its
relative `config` dir; Edge relaunches itself from its own folder, so a
relative --user-data-dir stopped every capture on a modal "couldn't create
the data directory" box. The profile must be an absolute path.
"""
import importlib.util
import os
from pathlib import Path

PLUGIN = Path(__file__).resolve().parent.parent / "plugins" / "fowlengine"


def _mapsnap():
    spec = importlib.util.spec_from_file_location("fe_mapsnap", PLUGIN / "mapsnap.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_fresh_profile_is_absolute(tmp_path, monkeypatch):
    mod = _mapsnap()
    monkeypatch.chdir(tmp_path)
    rel = os.path.join("config", "fowlengine_mapsnap", "_VS_server")
    path = mod._fresh_profile(rel)
    assert os.path.isabs(path)
    assert os.path.isdir(path)
    assert Path(path).parent == (tmp_path / rel).resolve()
    assert Path(path).name.startswith("run-")


def test_fresh_profile_clears_old_runs(tmp_path):
    mod = _mapsnap()
    old = tmp_path / "run-1-1"
    old.mkdir()
    keep = tmp_path / "notes"
    keep.mkdir()
    path = mod._fresh_profile(str(tmp_path))
    assert not old.exists()
    assert keep.exists()
    assert os.path.isdir(path)
