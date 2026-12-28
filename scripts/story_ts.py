#!/usr/bin/env python3
"""Turn a campaign's story events into the TypeScript the site and the wiki show.

    python scripts/story_ts.py STORY_JSON OUT_TS --const NAME --blue NATO --red Pact

STORY_JSON is a story block as the campaign config carries it (a file with a
top-level "story", or the block itself). Each event becomes a StoryEvent
(shared/servers/types.ts): who it happens to, its headline, what sets it off
in words, the announcement and its effects in words. An event's "_when"
(ignored by the engine) overrides the generated trigger wording, for the
triggers a sentence cannot be built from (kill counts by unit type).

Regenerate rather than edit the output.
"""

import argparse
import json
import sys
from pathlib import Path

MINUS = "−"


def num(n: float) -> str:
    return str(int(n)) if float(n).is_integer() else f"{n:g}"


def signed(n: float) -> str:
    return f"{MINUS}{num(-n)}" if n < 0 else f"+{num(n)}"


class Words:
    def __init__(self, blue: str, red: str):
        self.labels = {"Blue": blue, "Red": red}

    def side(self, s) -> str:
        return self.labels.get(s, s or "Both sides")

    def window(self, minutes: int) -> str:
        if minutes == 60:
            return "an hour"
        if minutes % 60 == 0:
            return f"{minutes // 60} hours"
        return f"{minutes} minutes"

    def when(self, ev: dict) -> str:
        if ev.get("_when"):
            return ev["_when"]
        (kind, t), = ev["trigger"].items()
        if kind == "ObjectiveDestroyed":
            owner = t.get("owner")
            return f"{t['objective']} destroyed" + (f" while {self.side(owner)} holds it" if owner else "")
        if kind == "ObjectiveCaptured":
            by = t.get("by")
            return f"{self.side(by)} captures {t['objective']}" if by else f"{t['objective']} changes hands"
        if kind == "ObjectiveHeld":
            return f"{self.side(t.get('side'))} holds {t['objective']} for {num(t.get('hours', 0))} hours"
        if kind == "ObjectiveHealthBelow":
            return f"{t['objective']} below {num(t['pct'])}% health"
        if kind == "Kills":
            return f"{t['count']} {self.side(t.get('side'))} units killed in {self.window(t.get('window_minutes', 60))}"
        if kind == "SupplyRoutesDestroyed":
            return f"{t['count']} {self.side(t.get('side'))} supply routes cut in {self.window(t.get('window_minutes', 60))}"
        if kind == "FuelBelow":
            return f"{self.side(t['side'])} fuel below {num(t['pct'])}%"
        if kind in ("WillBelow", "WillAbove"):
            rel = "below" if kind == "WillBelow" else "above"
            return f"{self.side(t['side'])} will {rel} {num(t['value'] if 'value' in t else t.get('will', 0))}"
        if kind == "ObjectivesHeldBelow":
            return f"{self.side(t['side'])} holds fewer than {t['count']} objectives"
        if kind == "StockBelow":
            return f"{self.side(t['side'])} {t.get('type', t.get('item', 'stock'))} stock below {num(t['count'] if 'count' in t else t.get('value', 0))}"
        if kind == "EventFired":
            return f"After “{t.get('id', t.get('event', ''))}”"
        return kind

    def effect(self, f: dict) -> str | None:
        (kind, e), = f.items()
        side = self.side(e.get("side")) if isinstance(e, dict) else ""
        if kind == "Will":
            return f"{side} will {signed(e['delta'])}"
        if kind == "Production":
            parts = [
                f"{name} {signed(e[key])}%"
                for key, name in (("fuel_pct", "fuel"), ("equipment_pct", "equipment"), ("ammo_pct", "ammunition"))
                if e.get(key)
            ]
            return f"{side} production: {', '.join(parts)}" if parts else None
        if kind == "Stock":
            item = {"fuel": "fuel", "equipment": "equipment"}.get(e.get("item", "fuel"), e.get("item"))
            pct = num(abs(e["pct"]))
            if e.get("objective"):
                return f"{e['objective']} loses {pct}% of its {item}"
            return f"{side} hubs lose {pct}% of their {item}"
        if kind == "Hq":
            intent = (e.get("intent") or "").rstrip(".")
            if e.get("posture") == "defensive":
                return f"{side} HQ goes on the defensive" + (f": {intent}" if intent else "")
            return f"{side} HQ: {intent or 'new orders'}"
        if kind in ("UnlockAction",):
            return f"{side} gains “{e['action']}”"
        if kind in ("LockAction",):
            return f"{side} loses “{e['action']}”"
        if kind == "RevealIntel":
            return f"{side} sees the defences round {e['objective']}"
        if kind == "ReinforceAirframes":
            return f"{e['count']} {e['type']} land at {e['objective']}"
        if kind == "Points":
            return f"{num(e['points'])} points to the pilots credited"
        if kind == "EndRound":
            return f"{self.side(e['winner'])} wins the round"
        if kind == "NuclearStrike":
            return "A nuclear strike"
        return None  # Message, PriceAction and the like: not worth a line


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("story")
    ap.add_argument("out")
    ap.add_argument("--const", required=True, help="the exported array's name, e.g. GERMANY91_STORY")
    ap.add_argument("--blue", required=True, help="Blue's name, e.g. NATO")
    ap.add_argument("--red", required=True, help="Red's name, e.g. Pact")
    a = ap.parse_args()

    src = Path(a.story)
    data = json.loads(src.read_text(encoding="utf-8"))
    story = data.get("story", data)
    w = Words(a.blue, a.red)
    events = []
    for ev in story["events"]:
        events.append({
            "side": ev["side"],
            "title": ev["title"],
            "when": w.when(ev),
            "text": ev["text"],
            "effects": [s for s in (w.effect(f) for f in ev.get("effects", [])) if s],
        })

    rel = src.resolve().as_posix()
    root = Path(__file__).resolve().parent.parent.as_posix()
    if rel.startswith(root + "/"):
        rel = rel[len(root) + 1:]
    head = (
        f"// Generated from {rel} by scripts/story_ts.py. Regenerate rather than\n"
        "// edit. {by} stands for the pilots the engine credits.\n\n"
        "import type { StoryEvent } from './types'\n\n"
    )
    body = f"export const {a.const}: StoryEvent[] = " + json.dumps(events, indent=2, ensure_ascii=False) + "\n"
    Path(a.out).write_text(head + body, encoding="utf-8", newline="\n")
    print(f"{len(events)} events -> {a.out}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
