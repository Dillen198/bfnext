"""
The BFWeather extension's time settings (random_time and friends) turned into
bftools arguments. Loads the real extension file against a fake `core`.
"""
import importlib.util
import logging
import sys
import types
from pathlib import Path

import pytest

EXT = Path(__file__).resolve().parent.parent / "extensions" / "bfweather" / "extension.py"


@pytest.fixture
def ext_mod(monkeypatch):
    class Extension:
        def __init__(self, server, config):
            self.server = server
            self.config = config
            self.name = "BFWeather"
            self.log = logging.getLogger("bfweather-test")

    core = types.ModuleType("core")
    core.Extension = Extension
    core.MizFile = object
    core.Server = object
    core.utils = types.SimpleNamespace()
    monkeypatch.setitem(sys.modules, "core", core)
    te = types.ModuleType("typing_extensions")
    te.override = lambda f: f
    monkeypatch.setitem(sys.modules, "typing_extensions", te)
    spec = importlib.util.spec_from_file_location("bfweather_ext", EXT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def args(mod, **cfg):
    return mod.BFWeather(None, cfg)._time_args()


def test_no_time_settings(ext_mod):
    assert args(ext_mod) == []
    assert args(ext_mod, live_time=True) == ['--live-time']


def test_random_time(ext_mod):
    assert args(ext_mod, random_time=True) == ['--random-time']
    assert args(ext_mod, random_time=True, night_chance=0.5, day_hours='6-15',
                night_hours='22:30 - 4') == [
        '--random-time', '--night-chance', '0.5', '--day-hours', '6-15',
        '--night-hours', '22:30-4']


def test_random_time_wins_over_live_time(ext_mod, caplog):
    assert args(ext_mod, random_time=True, live_time=True) == ['--random-time']
    assert 'using random_time' in caplog.text


@pytest.mark.parametrize('cfg', [
    {'night_chance': 1.5}, {'night_chance': 'lots'}, {'day_hours': '7'},
    {'day_hours': '25-3'}, {'night_hours': '21-21'}, {'night_hours': 1290},
])
def test_bad_values_are_dropped(ext_mod, cfg, caplog):
    assert args(ext_mod, random_time=True, **cfg) == ['--random-time']
    assert 'using the default' in caplog.text


def test_window_parser(ext_mod):
    p = ext_mod.parse_hour_window
    assert p('7-14') == '7-14'
    assert p('21:30-03:00') == '21:30-03:00'
    assert p('14-24') == '14-24'
    for bad in ('', '7', '7-7', '24:30-3', '7:60-9', 'a-b', '7-14-20'):
        assert p(bad) is None, bad


# The bot hook that rebuilds the mission: DCSServerBot 3.0.5 calls
# modify_mission() on its own temp copy, older bots call beforeMissionLoad().
def _fake_rebuild(ext_mod, monkeypatch, tmp_path):
    ext = ext_mod.BFWeather(None, {})
    monkeypatch.setattr(ext, 'is_available', lambda: True)

    def run(output):
        with open(output, 'wb') as f:
            f.write(b'rebuilt')
    monkeypatch.setattr(ext, '_run_bftools', run)
    monkeypatch.setattr(ext_mod, 'MizFile', lambda _f: None)
    writable = tmp_path / 'LEVANT_modified.miz'
    monkeypatch.setattr(ext_mod.utils, 'create_writable_mission',
                        lambda _f: str(writable), raising=False)
    mission = tmp_path / 'LEVANT.miz'
    mission.write_bytes(b'template')
    return ext, mission, writable


def test_modify_mission_rewrites_the_bots_copy(ext_mod, monkeypatch, tmp_path):
    import asyncio
    ext, mission, writable = _fake_rebuild(ext_mod, monkeypatch, tmp_path)
    assert asyncio.run(ext.modify_mission(str(mission), preset=None)) == (str(mission), True)
    assert mission.read_bytes() == b'rebuilt'
    assert not writable.exists()


def test_before_mission_load_for_older_bots(ext_mod, monkeypatch, tmp_path):
    import asyncio
    ext, mission, writable = _fake_rebuild(ext_mod, monkeypatch, tmp_path)
    assert asyncio.run(ext.beforeMissionLoad(str(mission))) == (str(writable), True)
    assert writable.read_bytes() == b'rebuilt'
    assert mission.read_bytes() == b'template'


def test_failed_rebuild_keeps_the_mission(ext_mod, monkeypatch, tmp_path):
    import asyncio
    ext, mission, _ = _fake_rebuild(ext_mod, monkeypatch, tmp_path)

    def boom(_output):
        raise ext_mod.BFWeatherException('no METAR')
    monkeypatch.setattr(ext, '_run_bftools', boom)
    assert asyncio.run(ext.modify_mission(str(mission))) == (str(mission), False)
    assert mission.read_bytes() == b'template'
