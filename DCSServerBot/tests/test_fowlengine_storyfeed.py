"""
Offline tests for the turning points -> Discord posts (storyfeed.py). No bot,
no Discord, no bfdb: `/api/stats`'s `story` is a fixture.

    python -m pytest DCSServerBot/tests -q
"""
import importlib.util
from pathlib import Path

PLUGIN = Path(__file__).resolve().parent.parent / "plugins" / "fowlengine"

_spec = importlib.util.spec_from_file_location("fe_storyfeed", PLUGIN / "storyfeed.py")
sf = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(sf)


def ev(title, time, side="Red", effects=()):
    return {"id": title.lower(), "time": time, "title": title, "text": f"{title} happened.",
            "caused_by": [], "side": side, "effects": list(effects)}


A = ev("Gate", "2026-12-28T10:00:00+00:00")
B = ev("Strait", "2026-12-28T11:00:00.123456789+00:00")
C = ev("Khasab", "2026-12-28T12:00:00Z", side="Blue")


def test_each_event_is_new_once():
    fresh, cur = sf.new_events([A], None)
    assert fresh == [A]
    assert sf.new_events([A], cur) == ([], cur)
    fresh, cur = sf.new_events([C, A], cur)
    assert fresh == [C]
    assert sf.new_events([A, C], cur) == ([], cur)


def test_an_empty_or_missing_list_moves_nothing():
    assert sf.new_events(None, None) == ([], None)
    _, cur = sf.new_events([A], None)
    # a new round starts with an empty story
    assert sf.new_events([], cur) == ([], cur)
    assert sf.new_events([C], cur)[0] == [C]


def test_events_without_a_readable_time_are_left_out():
    assert sf.new_events([{"title": "x"}, {**A, "time": "soon"}, {**A, "time": None}], None) == ([], None)


def test_nanoseconds_from_rust_are_read():
    fresh, cur = sf.new_events([A, B], sf.new_events([A], None)[1])
    assert fresh == [B] and cur.hour == 11


def test_embed_says_what_happened_and_links_the_dashboard():
    d = sf.build_embed({**A, "effects": ["RSII will −2", "100 points to the pilots credited"]},
                       "https://example.test/", "vs1", "Server 1")
    assert d["title"] == "Gate"
    assert d["description"] == "Gate happened.\n\n- RSII will −2\n- 100 points to the pilots credited"
    assert d["url"] == "https://example.test/?instance=vs1"
    assert d["footer"] == "Server 1"
    assert d["color"] == sf._BLUE and sf.build_embed(C, None, None, "")["color"] == sf._RED
    assert "url" not in sf.build_embed(C, None, None, "")
    assert len(sf.build_embed({**A, "title": "x" * 999, "text": "y" * 9999}, None, None, "")["description"]) == 4096
