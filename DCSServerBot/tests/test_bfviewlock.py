"""
The BFViewLock extension: the camera locks and the competitive gameplay
preset it writes into the server's options.lua. Loads the real extension file
against a fake `core`.
"""
import asyncio
import importlib.util
import logging
import sys
import types
from pathlib import Path

import pytest

EXT = Path(__file__).resolve().parent.parent / "extensions" / "bfviewlock" / "extension.py"


@pytest.fixture
def mod(monkeypatch):
    class Extension:
        def __init__(self, server, config):
            self.server = server
            self.config = config
            self.name = "BFViewLock"
            self.version = "1.0"
            self.log = logging.getLogger("bfviewlock-test")

    core = types.ModuleType("core")
    core.Extension = Extension
    core.Server = object
    monkeypatch.setitem(sys.modules, "core", core)
    te = types.ModuleType("typing_extensions")
    te.override = lambda f: f
    monkeypatch.setitem(sys.modules, "typing_extensions", te)
    spec = importlib.util.spec_from_file_location("bfviewlock_ext", EXT)
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m


class Options(dict):
    """Like Server.options: only a top-level assignment reaches the disk."""
    def __init__(self, *a):
        super().__init__(*a)
        self.writes = []

    def __setitem__(self, k, v):
        self.writes.append(k)
        super().__setitem__(k, v)


def run(mod, cfg, options):
    ext = mod.BFViewLock(types.SimpleNamespace(options=options), cfg)
    assert asyncio.run(ext.prepare()) is True
    return ext


def test_the_camera_locks_by_default(mod):
    opts = Options({"miscellaneous": {"f5_nearest_ac": True, "headmove": True}, "difficulty": {"labels": 1}})
    run(mod, {}, opts)
    assert opts["miscellaneous"] == {"f5_nearest_ac": False, "f11_free_camera": False, "headmove": True}
    assert opts["difficulty"] == {"labels": 1, "spectatorExternalViews": False}     # no preset: labels kept


def test_the_competitive_preset(mod):
    opts = Options({"difficulty": {"labels": 1, "padlock": True, "externalViews": True, "geffect": "none",
                                   "easyCommunication": True, "units": "imperial"}})
    ext = run(mod, {"preset": "Competitive", "difficulty": {"easyCommunication": False}}, opts)
    d = opts["difficulty"]
    assert d["labels"] == 0 and d["padlock"] is False and d["externalViews"] is False
    assert d["geffect"] == "realistic" and d["wakeTurbulence"] is False and d["RBDAI"] is False
    assert d["cockpitVisualRM"] is False and d["unrestrictedSATNAV"] is False and d["radio"] is False
    assert d["fuel"] is False and d["weapons"] is False and d["miniHUD"] is False and d["easyFlight"] is False
    assert d["easyCommunication"] is False          # the config's own difficulty: wins over the preset
    assert d["units"] == "imperial"                 # the rest kept
    assert asyncio.run(ext.render())["value"].startswith("competitive")
    # applied again: nothing left to change, nothing written
    opts.writes.clear()
    run(mod, {"preset": "competitive", "difficulty": {"easyCommunication": False}}, opts)
    assert opts.writes == []


def test_named_switches_win_over_the_preset(mod):
    opts = Options({"difficulty": {}})
    ext = run(mod, {"preset": "competitive", "battle_damage_assessment": True, "external_views": True}, opts)
    assert opts["difficulty"]["RBDAI"] is True and opts["difficulty"]["externalViews"] is True
    assert opts["difficulty"]["labels"] == 0                         # the rest of the preset stands
    assert "BDA on" in asyncio.run(ext.render())["value"]
    run(mod, {"preset": "competitive", "battle_damage_assessment": False}, opts)
    assert opts["difficulty"]["RBDAI"] is False


def test_easy_comms_is_the_players_unless_asked(mod):
    opts = Options({"difficulty": {"easyCommunication": True}})
    run(mod, {"preset": "competitive"}, opts)
    assert opts["difficulty"]["easyCommunication"] is True


def test_an_unknown_preset_changes_nothing_but_the_locks(mod, caplog):
    opts = Options({"difficulty": {"labels": 1}})
    run(mod, {"preset": "hardcore"}, opts)
    assert opts["difficulty"] == {"labels": 1, "spectatorExternalViews": False}
    assert "unknown preset" in caplog.text


def test_a_failure_never_blocks_the_start(mod):
    class Broken(dict):
        def get(self, *a):
            raise OSError("options.lua is locked")
    run(mod, {"preset": "competitive"}, Broken())
