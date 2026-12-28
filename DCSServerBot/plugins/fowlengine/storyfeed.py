# Copyright (c) 2026 Dillen Weerasinghe. All rights reserved.
# Proprietary and confidential. No license is granted to use, copy, modify, or
# distribute this file. See DCSServerBot/plugins/fowlengine/LICENSE and the repository NOTICE file.
"""
Turning points -> Discord, pure logic only (no discord / aiohttp imports, like
roundresult.py). cog_events.py does the HTTP and the sends.

The engine announces a story event in the game (an island taken, a command
centre destroyed) and, on a map with a blockaded strait, when that strait opens
or closes. bfdb lists the round's in `/api/stats` as `story`, oldest first:
  {"id", "time", "title", "text", "caused_by": [names], "side", "effects": [..]}
Each new one is posted once to the server's `story_channel`. The first look at
a server only records where the list stands, so a bot restart reposts nothing
(and an event from while the bot was down is not posted).
"""
from __future__ import annotations

from datetime import datetime, timezone
from typing import Optional

__all__ = ["new_events", "build_embed"]

_TITLE_MAX = 256
_DESC_MAX = 4096
_BLUE = 0x3B82F6
_RED = 0xEF4444
_GREY = 0x9CA3AF


def _time(e: dict) -> Optional[datetime]:
    try:
        t = datetime.fromisoformat(str(e["time"]).replace("Z", "+00:00"))
        return t if t.tzinfo else t.replace(tzinfo=timezone.utc)
    except (KeyError, TypeError, ValueError):
        return None


def new_events(story, cursor: Optional[datetime]) -> tuple[list[dict], Optional[datetime]]:
    """The events after `cursor`, oldest first, and where the cursor moves to."""
    timed = sorted((t, i) for i, e in enumerate(story or []) if (t := _time(e)) is not None)
    fresh = [(t, story[i]) for t, i in timed if cursor is None or t > cursor]
    return [e for _, e in fresh], fresh[-1][0] if fresh else cursor


def build_embed(e: dict, dashboard_url: Optional[str], instance: Optional[str], server_label: str) -> dict:
    """One event as an embed dict. `side` is the side it happens to, so the
    colour is the other one's: the side it is good news for."""
    lines = [str(e.get("text") or "").strip()]
    effects = [str(x) for x in e.get("effects") or [] if x]
    if effects:
        lines.append("\n".join(f"- {x}" for x in effects))
    d = {
        "title": str(e.get("title") or "Turning point")[:_TITLE_MAX],
        "description": "\n\n".join(x for x in lines if x)[:_DESC_MAX],
        "color": {"Blue": _RED, "Red": _BLUE}.get(str(e.get("side")), _GREY),
        "footer": server_label,
    }
    if dashboard_url:
        d["url"] = dashboard_url.rstrip("/") + (f"/?instance={instance}" if instance else "/")
    return d
