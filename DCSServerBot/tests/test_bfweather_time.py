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
