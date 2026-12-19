"""DCS's own kill events, passed on to bfdb for the kill feed.

The engine (bflib) builds the kill feed from the mission's hit and kill
events, which can name no shooter at all: a JSOW-A's bomblets, CBUs. DCS's
multiplayer `onGameEvent('kill', ...)` hook always names the killing player
and the weapon; it is what DCSServerBot's own kill statistics count. The
listener (listener.py) turns each one into a record here and posts them to
bfdb's POST /api/admin/dcs-kills in batches, and bfdb lays them over the feed
(bfdb/src/dcs_kills.rs).

Only kills by players are sent: an AI shooter is always on the engine's own
events. No DCSServerBot imports here, so the tests can load it on its own.
"""
import time

# How long kills gather before one post. Short enough that the feed and the
# streak poller see them on their next pass.
FLUSH_SECS = 5.0
# The most a server keeps waiting while bfdb can't be reached; the oldest go.
MAX_QUEUE = 500
# The most one post carries (bfdb refuses more).
MAX_PER_POST = 200

_SIDES = {1: "Red", 2: "Blue"}


def side_name(side) -> str:
    """DCS's coalition number as the feed spells it."""
    try:
        return _SIDES.get(int(side), "Neutral")
    except (TypeError, ValueError):
        return "Neutral"


def kill_record(data: dict, player_by_id, now: float | None = None) -> dict | None:
    """The record for one onGameEvent, or None when it isn't one to send.

    `data` is the event as DCSServerBot delivers it: arg1 killer player id,
    arg2 killer unit type, arg3 killer side, arg4 victim player id (-1 for
    AI), arg5 victim unit type, arg6 victim side, arg7 weapon name, plus the
    mission plugin's victimCategory. `player_by_id(id)` gives the player
    (with .ucid and .name) or None.
    """
    if data.get("eventName") != "kill":
        return None
    killer_id, victim_id = data.get("arg1"), data.get("arg4")
    if killer_id in (None, -1) or killer_id == victim_id:
        return None
    killer = player_by_id(killer_id)
    if killer is None or not getattr(killer, "ucid", None):
        return None
    victim = player_by_id(victim_id) if victim_id not in (None, -1) else None
    victim_type = str(data.get("arg5") or "")
    if not victim_type:
        return None
    return {
        "t": int((time.time() if now is None else now) * 1000),
        "killer_ucid": killer.ucid,
        "killer_name": getattr(killer, "name", "") or "",
        "killer_type": str(data.get("arg2") or ""),
        "killer_side": side_name(data.get("arg3")),
        "victim_ucid": getattr(victim, "ucid", None) if victim else None,
        "victim_type": victim_type,
        "victim_side": side_name(data.get("arg6")),
        "victim_category": data.get("victimCategory") or None,
        "weapon": str(data.get("arg7") or "") or None,
    }


class KillQueue:
    """Kills waiting to be posted, per DCS server."""

    def __init__(self, cap: int = MAX_QUEUE):
        self.cap = cap
        self._q: dict[str, list[dict]] = {}

    def add(self, server: str, rec: dict) -> None:
        q = self._q.setdefault(server, [])
        q.append(rec)
        if len(q) > self.cap:
            del q[: len(q) - self.cap]

    def take(self, server: str, n: int = MAX_PER_POST) -> list[dict]:
        q = self._q.get(server) or []
        batch, self._q[server] = q[:n], q[n:]
        return batch

    def put_back(self, server: str, batch: list[dict]) -> None:
        """A batch that failed to post goes back in front, to try again."""
        q = batch + (self._q.get(server) or [])
        self._q[server] = q[-self.cap:]

    def pending(self, server: str) -> int:
        return len(self._q.get(server) or [])
