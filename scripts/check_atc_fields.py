#!/usr/bin/env python3
"""Sanity-check the airfield files the spoken ATC reads (bfdb/data/atc/*.json,
built by scripts/atc_field_from_osm.py).

For every file: the runways are there and each end has its partner (the other
end of the same strip, pointing the other way, a runway length away); every
runway end has a hold-short point Ground can send a departure to; there are
ramps; and the taxi network joins the ramps to those holds, the way
`Airport::route_to_runway` walks it (from the node nearest the ramp, within
1 km, to the end's holds within 700 m of its threshold, failing that to the
end's farther holds, failing that to any hold along the strip). It also flags two files that would answer to the same campaign field
name (`Airport::is_named` matches either way round).

    python scripts/check_atc_fields.py [DIR]

Prints a table and exits non-zero if any file FAILs. WARN is for a file that
works but has gaps (a runway end no hold serves, a ramp off the network).
"""

import json
import math
import os
import sys
from collections import deque

HERE = os.path.dirname(os.path.abspath(__file__))
DEFAULT_DIR = os.path.join(HERE, "..", "bfdb", "data", "atc")


def local(lat0, lon0):
    k_lat = 111_132.0
    k_lon = 111_320.0 * math.cos(math.radians(lat0))
    return lambda lat, lon: ((lat - lat0) * k_lat, (lon - lon0) * k_lon)


def angdiff(a, b):
    return (a - b + 540.0) % 360.0 - 180.0


def is_named(f, name):
    """`Airport::is_named`."""
    a, b = f["dcsName"].lower(), name.lower()
    return a == b or a in b or b in a or f["callsign"].lower() in b


def check(f):
    """(problems that break it, gaps, stats)."""
    fail, warn = [], []
    rws = f.get("runways") or []
    if not rws:
        return ["no runways"], [], {}
    xy = local(rws[0]["thrLat"], rws[0]["thrLon"])
    nodes = [xy(la, lo) for la, lo in f.get("nodes") or []]
    edges = f.get("edges") or []
    holds = f.get("holds") or []
    ramps = f.get("ramps") or []

    # ── runways: every end has its partner ──────────────────────────────
    by_pair = {}
    for r in rws:
        by_pair.setdefault(r["pair"], []).append(r)
    for pair, ends in by_pair.items():
        names = pair.split("/")
        if len(ends) != 2 or len(names) != 2 or sorted(names) != sorted(e["name"] for e in ends):
            fail.append(f"runway {pair}: ends {[e['name'] for e in ends]} do not pair")
            continue
        a, b = ends
        if abs(angdiff(a["hdgTrue"], b["hdgTrue"] + 180)) > 5:
            fail.append(f"runway {pair}: headings {a['hdgTrue']}/{b['hdgTrue']} not opposite")
        d = math.dist(xy(a["thrLat"], a["thrLon"]), xy(b["thrLat"], b["thrLon"]))
        if abs(d - a["lengthM"]) > max(50, 0.05 * a["lengthM"]):
            fail.append(f"runway {pair}: thresholds {d:.0f} m apart, length {a['lengthM']}")
        # the designator should be the heading, give or take the magnetic
        # variation and a little
        for e in ends:
            num = int("".join(c for c in e["name"] if c.isdigit()) or 0) * 10
            if abs(angdiff(num, e["hdgTrue"])) > 20:
                warn.append(f"runway {e['name']} heads {e['hdgTrue']:.0f} true")

    # ── network ─────────────────────────────────────────────────────────
    adj = [[] for _ in nodes]
    for e in edges:
        if e["a"] >= len(nodes) or e["b"] >= len(nodes):
            fail.append(f"edge {e['a']}-{e['b']} refers to a missing node")
            continue
        adj[e["a"]].append(e["b"])
        adj[e["b"]].append(e["a"])
    for h in holds:
        if h["node"] >= len(nodes):
            fail.append(f"hold on missing node {h['node']}")
    holds = [h for h in holds if h["node"] < len(nodes)]

    def reach(p):
        best = min(
            ((math.dist(p, q), i) for i, q in enumerate(nodes) if adj[i]),
            default=None,
        )
        if best is None or best[0] > 1000:
            return set()
        seen = {best[1]}
        todo = deque([best[1]])
        while todo:
            u = todo.popleft()
            for v in adj[u]:
                if v not in seen:
                    seen.add(v)
                    todo.append(v)
        return seen

    # ── holds: every runway end can be departed from ────────────────────
    if not holds:
        fail.append("no hold-short points")
    # The holds Ground can send a departure from each end to, the way
    # `route_to_runway` tries them: those within 700 m of the threshold, then
    # the end's farther ones, then any along the strip (Tower then has it
    # backtrack). The nearest tier it reaches is the one it uses, so an end is
    # reachable when any of its strip's holds is.
    own = {}
    for h in holds:
        own.setdefault((h["runway"], h["nearEnd"]), []).append(h)
    ends_served = {}
    for r in rws:
        k = (r["pair"], r["name"])
        if k not in own:
            warn.append(f"no hold serves {r['name']}")
        strip = [h["node"] for h in holds if h["runway"] == r["pair"]]
        if strip:
            ends_served[k] = strip

    # ── ramps, and the ramps joined to the holds ────────────────────────
    if not ramps:
        fail.append("no ramps")
    reachable_ends = set()
    for i, rp in enumerate(ramps):
        seen = reach(xy(rp["lat"], rp["lon"]))
        ends = {k for k, ns in ends_served.items() if any(n in seen for n in ns)}
        if i == 0 and not ends:
            fail.append(f"first ramp ({rp['name']}) reaches no hold")
        elif not ends:
            warn.append(f"ramp {rp['name']} reaches no hold")
        reachable_ends |= ends
    for k in ends_served:
        if ramps and k not in reachable_ends:
            warn.append(f"{k[1]}'s holds reach no ramp")

    stats = {
        "ends": len(rws),
        "nodes": len(nodes),
        "holds": len(holds),
        "ramps": len(ramps),
        "positions": len(f.get("positions") or {}),
    }
    return fail, warn, stats


def main():
    d = sys.argv[1] if len(sys.argv) > 1 else DEFAULT_DIR
    files = sorted(p for p in os.listdir(d) if p.endswith(".json"))
    loaded = {}
    rows = []
    bad = 0
    for p in files:
        try:
            with open(os.path.join(d, p), encoding="utf-8") as fh:
                f = json.load(fh)
        except (OSError, ValueError) as e:
            rows.append((p, "", "", "FAIL", {}, [f"unreadable: {e}"], []))
            bad += 1
            continue
        loaded[p] = f
        fail, warn, stats = check(f)
        status = "FAIL" if fail else "WARN" if warn else "ok"
        bad += status == "FAIL"
        rows.append((p, f.get("icao", ""), f.get("callsign", ""), status, stats, fail, warn))

    # two files answering to the same name: the campaign takes the first
    clash = {}
    for p, f in loaded.items():
        for q, g in loaded.items():
            if p != q and (is_named(f, g["callsign"]) or is_named(f, g["dcsName"])):
                clash.setdefault(q, []).append(p)

    w = max([len(r[0]) for r in rows] + [4])
    print(f"{'file':<{w}}  {'icao':<5} {'callsign':<24} {'ends':>4} {'nodes':>5} {'holds':>5} {'ramps':>5} {'freqs':>5}  status")
    for p, icao, cs, status, s, fail, warn in rows:
        print(
            f"{p:<{w}}  {icao:<5} {cs:<24} {s.get('ends', 0):>4} {s.get('nodes', 0):>5} "
            f"{s.get('holds', 0):>5} {s.get('ramps', 0):>5} {s.get('positions', 0):>5}  {status}"
        )
        for m in fail:
            print(f"{'':<{w}}    FAIL {m}")
        for m in warn:
            print(f"{'':<{w}}    warn {m}")
        if p in clash:
            print(f"{'':<{w}}    warn its name also matches {', '.join(clash[p])}")
    print(f"\n{len(rows)} files, {bad} failing")
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
