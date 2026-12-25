"""
Offline tests for dcskills.py: which of DCS's `kill` game events go to bfdb,
and what the queue keeps while bfdb can't be reached.

    python -m pytest DCSServerBot/tests -q
"""
import importlib.util
from pathlib import Path
from types import SimpleNamespace

import pytest

PLUGIN = Path(__file__).resolve().parent.parent / "plugins" / "fowlengine"
PILOT = SimpleNamespace(ucid="0123456789abcdef0123456789abcdef", name="Shamansky")
VICTIM = SimpleNamespace(ucid="fedcba9876543210fedcba9876543210", name="Ivan")


@pytest.fixture(scope="module")
def dk():
    spec = importlib.util.spec_from_file_location("fe_dcskills", PLUGIN / "dcskills.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def players(pid):
    return {7: PILOT, 9: VICTIM}.get(pid)


def ev(**kw):
    e = {"eventName": "kill", "arg1": 7, "arg2": "FA-18C_hornet", "arg3": 2, "arg4": -1,
         "arg5": "SA-11 Buk LN 9A310M1", "arg6": 1, "arg7": "AGM-154A", "victimCategory": "Air Defence"}
    e.update(kw)
    return e


def test_a_player_jsow_kill_is_sent_with_its_weapon(dk):
    r = dk.kill_record(ev(), players, now=1_760_000_000)
    assert r == {
        "t": 1_760_000_000_000,
        "killer_ucid": PILOT.ucid, "killer_name": "Shamansky",
        "killer_type": "FA-18C_hornet", "killer_side": "Blue",
        "victim_ucid": None, "victim_type": "SA-11 Buk LN 9A310M1", "victim_side": "Red",
        "victim_category": "Air Defence", "weapon": "AGM-154A",
    }


def test_a_player_victim_is_named(dk):
    r = dk.kill_record(ev(arg4=9, arg5="Su-27", victimCategory="Planes"), players)
    assert r["victim_ucid"] == VICTIM.ucid


@pytest.mark.parametrize("change", [
    {"eventName": "crash"},       # not a kill
    {"arg1": -1},                 # AI killer: the engine has it already
    {"arg1": 42},                 # a player the bot doesn't know
    {"arg4": 7},                  # killed himself
    {"arg5": ""},                 # no victim type to match on
])
def test_what_is_not_sent(dk, change):
    assert dk.kill_record(ev(**change), players) is None


def test_no_weapon_is_none_not_blank(dk):
    assert dk.kill_record(ev(arg7=""), players)["weapon"] is None


def test_the_queue_keeps_the_newest_and_retries_in_order(dk):
    q = dk.KillQueue(cap=3)
    for i in range(5):
        q.add("vs1", {"n": i})
    assert q.pending("vs1") == 3
    batch = q.take("vs1", 2)
    assert [r["n"] for r in batch] == [2, 3]
    q.add("vs1", {"n": 5})
    q.put_back("vs1", batch)
    assert [r["n"] for r in q.take("vs1")] == [3, 4, 5]
    assert q.pending("vs2") == 0 and q.take("vs2") == []
