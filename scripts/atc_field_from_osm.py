#!/usr/bin/env python3
"""Build an airfield file for the range's spoken ATC (bfdb/src/milatc) from
OpenStreetMap.

DCS exposes runways (`Airbase:getRunways()`) and parking, but not the taxiway
network, so the taxi routes, taxiway names and hold-short points that Ground and
Tower speak from come from OSM instead. DCS's newer terrains (Marianas
included) are built from real survey data, so the two line up to within a few
tens of metres. bfdb measures the remaining offset against the DCS runway
thresholds when it starts and shifts the network to match.

    python scripts/atc_field_from_osm.py --icao PGUA --name "Andersen AFB" \
        --callsign Andersen --bbox 13.550,144.880,13.610,144.965 \
        --out bfdb/data/atc/andersen.json

Pass --osm FILE to build from a saved Overpass reply instead of fetching one
(--save-osm keeps the reply of a fetch). The output is meant to be committed
and then hand-tuned: ramp names and the default frequencies are guesses, so
check them.

A campaign field (bfdb/data/atc/README.md has the list and each one's flags):

    python scripts/atc_field_from_osm.py --name Ercan --callsign Ercan \\
        --bbox 35.1314,33.4815,35.1679,33.5435 --out bfdb/data/atc/ercan.json \\
        --campaign --prune --snap 15 --elev-ft 380 \\
        --runways 11R/29L --rename 11R=11,29L=29

--campaign writes the departure/arrival altitudes off the field elevation and
the campaign's clearance limit, and no frequencies (the campaign assigns its
own). --runways/--rename/--ref make the runways match the DCS map's (a strip
the map lacks left out, a renumbered one called what DCS calls it, an OSM
runway with no ref given one). --prune drops taxiways that reach no runway and
ramps off the network, --snap joins taxiway ends OSM left a few metres short.
Where OSM has no apron or stand, --ramp adds ramps (from DCS's parking spots,
say). Then run scripts/check_atc_fields.py.
"""

import argparse
import json
import math
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request

OVERPASS = "https://overpass-api.de/api/interpreter"

# How far a hold-short line sits from the runway centreline. 250 ft (76 m) is
# the usual figure for a runway that takes heavy jets.
HOLD_M = 76.0


def fetch(bbox: str, server: str = OVERPASS) -> dict:
    s, w, n, e = bbox.split(",")
    box = f"({s},{w},{n},{e})"
    # The aerodrome itself comes back with its tags only (name, ICAO code,
    # elevation); build() leaves it out of the geometry.
    q = (
        "[out:json][timeout:60];("
        f'way["aeroway"~"^(taxiway|taxilane|runway|apron)$"]{box};'
        f'node["aeroway"~"^(holding_position|parking_position)$"]{box};'
        ");out body geom;"
        f'nwr["aeroway"="aerodrome"]{box};out tags center;'
    )
    req = urllib.request.Request(
        server + "?data=" + urllib.parse.quote(q),
        headers={"User-Agent": "bfnext-atc-field-builder/1.0"},
    )
    # Overpass sheds load with 429, 502 and 504: back off and try again.
    for attempt in range(6):
        try:
            with urllib.request.urlopen(req, timeout=120) as r:
                return json.load(r)
        except urllib.error.HTTPError as err:
            if err.code not in (429, 502, 503, 504) or attempt == 5:
                raise
            wait = 15 * 2**attempt
            print(f"Overpass {err.code}, retrying in {wait} s", file=sys.stderr)
            time.sleep(wait)
    raise RuntimeError("unreachable")


def aerodrome(osm: dict) -> dict:
    """The tags of the aerodrome in the reply (the largest-named one when the
    box holds more than one): name, icao, ele."""
    best = {}
    for e in osm["elements"]:
        t = e.get("tags", {})
        if t.get("aeroway") == "aerodrome" and (t.get("icao") or not best.get("icao")):
            best = t
    return best


class Local:
    """Flat-earth metres around a reference point: x north, y east."""

    def __init__(self, lat0: float, lon0: float):
        self.lat0, self.lon0 = lat0, lon0
        self.k_lat = 111_132.0
        self.k_lon = 111_320.0 * math.cos(math.radians(lat0))

    def xy(self, lat, lon):
        return ((lat - self.lat0) * self.k_lat, (lon - self.lon0) * self.k_lon)

    def ll(self, x, y):
        return (self.lat0 + x / self.k_lat, self.lon0 + y / self.k_lon)


def norm_rwy(r: str) -> str:
    """'6R' -> '06R'."""
    num = "".join(c for c in r if c.isdigit())
    suf = "".join(c for c in r if c.isalpha()).upper()
    return f"{int(num):02d}{suf}"


def runway_ends(ref: str):
    """'06R/24L' -> ['06R', '24L'] (and 'RWY 6R/24L', 'Runway 06R/24L');
    None unless it names two ends 01-36."""
    parts = ref.split("/")
    if len(parts) != 2:
        return None
    out = []
    for x in parts:
        m = re.fullmatch(r"\s*(?:RWY|RUNWAY)?\s*(\d{1,2})\s*([LRC]?)\s*", x, re.I)
        if not m or not 1 <= int(m.group(1)) <= 36:
            return None
        out.append(norm_rwy(m.group(1) + m.group(2)))
    return out


def heading(ax, ay, bx, by) -> float:
    return math.degrees(math.atan2(by - ay, bx - ax)) % 360.0


def build(
    osm: dict,
    icao: str,
    name: str,
    callsign: str,
    keep: set | None = None,
    rename: dict | None = None,
    refs: dict | None = None,
    extra_ramps: list | None = None,
    prune: bool = False,
    snap: float = 0.0,
) -> dict:
    """`keep`: the OSM runways ("05/23") to use, when DCS lacks some of
    them; `rename`: runway ends to call by DCS's designators ({"05R": "05"}),
    where the real field has been renumbered since the map was built;
    `refs`: a ref for an OSM runway way by its id ({123: "09/27"}), for the
    runways OSM has no (usable) ref for; `extra_ramps`: (name, lat, lon)
    ramps to add, for a field whose aprons OSM does not have; `prune`: leave
    out taxiways that join no runway; `snap`: join loose taxiway ends to
    a taxiway this close (metres)."""
    els = [e for e in osm["elements"] if e.get("tags", {}).get("aeroway") != "aerodrome"]
    lats = [p["lat"] for e in els for p in (e.get("geometry") or [])]
    lons = [p["lon"] for e in els for p in (e.get("geometry") or [])]
    if not lats:
        sys.exit("no aeroway geometry in the OSM data")
    loc = Local(sum(lats) / len(lats), sum(lons) / len(lons))

    # ── runways ──────────────────────────────────────────────────────────
    runways = []  # (pair name, end names, a xy, b xy, width)
    # A strip is often mapped as several ways with the same ref (split where
    # a taxiway joins, or the paved overrun), and sometimes as a closed
    # outline too: join each ref's ways and take its two furthest points as
    # the ends, preferring centreline ways over outlines.
    strips = {}  # pair -> (ends, [(closed, points, width)])
    for e in els:
        t = e.get("tags", {})
        if e["type"] != "way" or t.get("aeroway") != "runway":
            continue
        ends = runway_ends((refs or {}).get(e["id"]) or t.get("ref", ""))
        if not ends or (keep is not None and "/".join(ends) not in keep):
            continue
        ends = [(rename or {}).get(x, x) for x in ends]
        pts = [loc.xy(p["lat"], p["lon"]) for p in e["geometry"]]
        closed = len(pts) > 2 and pts[0] == pts[-1]
        width = float(t.get("width", "45").split()[0]) if t.get("width") else 45.0
        strips.setdefault("/".join(ends), (ends, []))[1].append((closed, pts, width))
    for pair, (ends, ways) in strips.items():
        use = [w for w in ways if not w[0]] or ways
        pts = [p for w in use for p in w[1]]
        width = max(w[2] for w in use)
        a, b = max(
            ((p, q) for i, p in enumerate(pts) for q in pts[i + 1 :]),
            key=lambda pq: math.dist(*pq),
        )
        if math.dist(a, b) < 100:
            continue
        # Which end is which: the end you land on heading H is the one you
        # approach from, so "06" is the threshold at the *west* end of an
        # 060/240 strip. Match by heading.
        h_ab = heading(*a, *b)
        n0 = int("".join(c for c in ends[0] if c.isdigit())) * 10
        d = abs(((h_ab - n0) + 540) % 360 - 180)
        if d > 90:  # ends[0] lands the other way: swap the geometry
            a, b = b, a
        runways.append((pair, ends, a, b, width))

    out_rwys = []
    for pair, ends, a, b, width in runways:
        length = math.dist(a, b)
        for end, thr, far in ((ends[0], a, b), (ends[1], b, a)):
            lat, lon = loc.ll(*thr)
            out_rwys.append(
                {
                    "name": end,
                    "pair": pair,
                    "thrLat": round(lat, 7),
                    "thrLon": round(lon, 7),
                    "hdgTrue": round(heading(*thr, *far), 1),
                    "lengthM": round(length),
                    "widthM": round(width),
                }
            )

    def rwy_frame(xy):
        """Nearest runway to a point: (pair, along from ends[0], cross-track)."""
        best = None
        for pair, _ends, a, b, _w in runways:
            ux, uy = b[0] - a[0], b[1] - a[1]
            L = math.hypot(ux, uy)
            ux, uy = ux / L, uy / L
            dx, dy = xy[0] - a[0], xy[1] - a[1]
            along = dx * ux + dy * uy
            cross = -dx * uy + dy * ux
            if -150 <= along <= L + 150:
                if best is None or abs(cross) < abs(best[2]):
                    best = (pair, along, cross, L)
        return best

    # ── taxi network ─────────────────────────────────────────────────────
    nodes = {}  # osm id -> xy
    edges = []  # (a, b, name)
    for e in els:
        t = e.get("tags", {})
        if e["type"] != "way" or t.get("aeroway") not in ("taxiway", "taxilane"):
            continue
        ids = e.get("nodes") or []
        geom = e.get("geometry") or []
        if len(ids) != len(geom) or len(ids) < 2:
            continue
        ref = (t.get("ref") or "").strip().upper()
        for nid, p in zip(ids, geom):
            nodes[nid] = loc.xy(p["lat"], p["lon"])
        for x, y in zip(ids, ids[1:]):
            if x != y:
                edges.append((x, y, ref))

    if snap > 0:
        # OSM often leaves a taxiway ending a few metres short of the one it
        # meets (or of the apron's taxilane) without sharing a node: join each
        # loose end to the nearest other taxiway within `snap` metres.
        deg = {}
        for a, b, _ in edges:
            deg[a] = deg.get(a, 0) + 1
            deg[b] = deg.get(b, 0) + 1
        new_id = -(10**9)
        for n in [n for n, d in deg.items() if d == 1]:
            own = next(e for e in edges if n in e[:2])
            m = own[1] if own[0] == n else own[0]
            p = nodes[n]
            best = None
            for i, (a, b, ref) in enumerate(edges):
                if n in (a, b) or m in (a, b):
                    continue
                pa, pb = nodes[a], nodes[b]
                dx, dy = pb[0] - pa[0], pb[1] - pa[1]
                l2 = dx * dx + dy * dy
                t = 0.0 if l2 == 0 else max(0.0, min(1.0, ((p[0] - pa[0]) * dx + (p[1] - pa[1]) * dy) / l2))
                q = (pa[0] + t * dx, pa[1] + t * dy)
                d = math.dist(p, q)
                if d < snap and (best is None or d < best[0]):
                    best = (d, i, t, q)
            if best is None:
                continue
            _, i, t, q = best
            a, b, ref = edges[i]
            L = math.dist(nodes[a], nodes[b])
            if t * L < 2:
                to = a
            elif (1 - t) * L < 2:
                to = b
            else:
                to = new_id
                new_id += 1
                nodes[to] = q
                edges[i : i + 1] = [(a, to, ref), (to, b, ref)]
            edges.append((n, to, ""))

    # Split every edge that crosses a hold line and record the hold point.
    # An edge crossing the line twice (straight across a runway) gets both.
    next_id = -1
    holds = []
    split_edges = []
    for a, b, ref in edges:
        pa, pb = nodes[a], nodes[b]
        fa, fb = rwy_frame(pa), rwy_frame(pb)
        cuts = []
        for f0, f1 in ((fa, fb),):
            if not f0 and not f1:
                continue
            pair = (f0 or f1)[0]
            if f0 and f1 and f0[0] != f1[0]:
                continue
            c0 = f0[2] if f0 else 1e9
            c1 = f1[2] if f1 else 1e9
            for line in (HOLD_M, -HOLD_M):
                if (c0 - line) * (c1 - line) < 0 and abs(c0) < 1e8 and abs(c1) < 1e8:
                    s = (line - c0) / (c1 - c0)
                    cuts.append((s, pair, line))
        if not cuts:
            split_edges.append((a, b, ref))
            continue
        cuts.sort()
        prev = a
        for s, pair, line in cuts:
            nid = next_id
            next_id -= 1
            nodes[nid] = (pa[0] + (pb[0] - pa[0]) * s, pa[1] + (pb[1] - pa[1]) * s)
            split_edges.append((prev, nid, ref))
            f = rwy_frame(nodes[nid])
            holds.append({"node": nid, "runway": pair, "taxiway": ref, "along": f[1], "len": f[3]})
            prev = nid
        split_edges.append((prev, b, ref))

    # Mark edges on or across a runway, so the router can avoid crossings and
    # Ground can say "cross runway ...".
    def on_rwy(xy):
        f = rwy_frame(xy)
        return f[0] if f and abs(f[2]) < HOLD_M - 1 else None

    if prune:
        # Drop the pieces of taxiway no hold-short point is on: they do not
        # reach a runway, and a ramp whose nearest node is on one could not
        # be routed from.
        adj = {}
        for a, b, _ in split_edges:
            adj.setdefault(a, []).append(b)
            adj.setdefault(b, []).append(a)
        keep_nodes = set()
        todo = [h["node"] for h in holds]
        while todo:
            n = todo.pop()
            if n not in keep_nodes:
                keep_nodes.add(n)
                todo.extend(adj.get(n, []))
        split_edges = [e for e in split_edges if e[0] in keep_nodes]

    # Compact ids, drop nodes no edge uses.
    used = sorted({n for a, b, _ in split_edges for n in (a, b)}, key=lambda n: (n < 0, abs(n)))
    idx = {n: i for i, n in enumerate(used)}
    out_nodes = []
    for n in used:
        lat, lon = loc.ll(*nodes[n])
        out_nodes.append([round(lat, 7), round(lon, 7)])
    out_edges = []
    for a, b, ref in split_edges:
        mid = ((nodes[a][0] + nodes[b][0]) / 2, (nodes[a][1] + nodes[b][1]) / 2)
        r = on_rwy(mid)
        e = {"a": idx[a], "b": idx[b], "name": ref}
        if r:
            e["runway"] = r
        out_edges.append(e)

    # Name each hold by the threshold it is nearest, so a departure from 06R
    # can ask for "the holds serving 06R".
    out_holds = []
    for h in holds:
        pair = h["runway"]
        ends = pair.split("/")
        near_end = ends[0] if h["along"] < h["len"] / 2 else ends[1]
        dist_thr = h["along"] if near_end == ends[0] else h["len"] - h["along"]
        out_holds.append(
            {
                "node": idx[h["node"]],
                "runway": pair,
                "taxiway": h["taxiway"],
                "nearEnd": near_end,
                "fromThrM": round(dist_thr),
            }
        )
    # A runway end no taxiway meets in its own half (a strip with one
    # turn-off, say) is departed from the holds there are, with a backtrack:
    # serve it from its strip's other holds.
    for pair, ends, _a, _b, _w in runways:
        for i, end in enumerate(ends):
            if any(o["runway"] == pair and o["nearEnd"] == end for o in out_holds):
                continue
            for h, o in zip(holds, list(out_holds)):
                if o["runway"] == pair:
                    d = h["along"] if i == 0 else h["len"] - h["along"]
                    out_holds.append(dict(o, nearEnd=end, fromThrM=round(d)))

    # ── ramps ────────────────────────────────────────────────────────────
    cx = sum(p[0] for p in nodes.values()) / len(nodes)
    cy = sum(p[1] for p in nodes.values()) / len(nodes)
    compass = ["north", "northeast", "east", "southeast", "south", "southwest", "west", "northwest"]

    def ramp(name, mx, my, **size):
        b = heading(cx, cy, mx, my)
        lat, lon = loc.ll(mx, my)
        return {
            "name": name or f"{compass[int((b + 22.5) // 45) % 8]} ramp",
            "lat": round(lat, 7),
            "lon": round(lon, 7),
            **size,
        }

    ramps = []
    for e in els:
        t = e.get("tags", {})
        if e["type"] != "way" or t.get("aeroway") != "apron":
            continue
        g = e["geometry"]
        pts = [loc.xy(p["lat"], p["lon"]) for p in g]
        mx = sum(p[0] for p in pts) / len(pts)
        my = sum(p[1] for p in pts) / len(pts)
        area = 0.0
        for (x0, y0), (x1, y1) in zip(pts, pts[1:] + pts[:1]):
            area += x0 * y1 - x1 * y0
        area = abs(area) / 2
        if area < 4000:  # a pad, not a ramp
            continue
        ramps.append(ramp(t.get("name"), mx, my, areaM2=round(area)))

    def on_network(r):
        # bfdb routes from the taxi node nearest a ramp, if it is within 1 km
        p = loc.xy(r["lat"], r["lon"])
        return any(math.dist(p, nodes[n]) < 1000 for n in used)

    if prune:
        ramps = [r for r in ramps if on_network(r)]
    if not ramps:
        # No apron mapped (common at military fields): the parking stands
        # OSM has, in groups 150 m apart, are the ramps.
        stands = [
            loc.xy(e["lat"], e["lon"])
            for e in els
            if e["type"] == "node" and e.get("tags", {}).get("aeroway") == "parking_position"
        ]
        groups = []
        for p in stands:
            near = [g for g in groups if any(math.dist(p, q) < 150 for q in g)]
            for g in near:
                groups.remove(g)
            groups.append(sum(near, []) + [p])
        for g in groups:
            if len(g) >= 2:
                mx = sum(p[0] for p in g) / len(g)
                my = sum(p[1] for p in g) / len(g)
                ramps.append(ramp(None, mx, my, stands=len(g)))
        if prune:
            ramps = [r for r in ramps if on_network(r)]
    for r in extra_ramps or []:
        ramps.append(ramp(r[0], *loc.xy(r[1], r[2]), stands=r[3] if len(r) > 3 else 0))
    ramps.sort(key=lambda r: -r.get("areaM2", 0) - r.get("stands", 0))
    seen = {}
    for r in ramps:
        k = r["name"]
        seen[k] = seen.get(k, 0) + 1
        if seen[k] > 1:
            r["name"] = f"{k} {seen[k]}"

    return {
        "icao": icao,
        "dcsName": name,
        "callsign": callsign,
        "source": "OpenStreetMap contributors (ODbL), aeroway=taxiway/runway/apron",
        "runways": out_rwys,
        "nodes": out_nodes,
        "edges": out_edges,
        "holds": out_holds,
        "ramps": ramps,
    }


def procedures(elev_ft: float) -> dict:
    """Departure and arrival altitudes off the field elevation, the way bfdb
    sets them for a campaign field with no file (`Airport::from_runways`):
    initial climb 3,000 ft above the field, pattern 1,500, approach 2,500,
    rounded up."""

    def up(ft, to):
        return int(-(-ft // to) * to)

    e = max(0, round(elev_ft))
    return {
        "elevFt": e,
        "departure": {"clearanceLimit": "the operating area", "initialAltFt": up(e + 3000, 1000)},
        "arrival": {"patternAltFt": up(e + 1500, 100), "approachAltFt": up(e + 2500, 500)},
    }


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--icao", help="the ICAO code (default: the OSM aerodrome's icao tag)")
    ap.add_argument("--name", required=True, help="the airbase name as DCS has it")
    ap.add_argument("--callsign", required=True, help='what controllers call themselves ("Andersen")')
    ap.add_argument("--bbox", help="south,west,north,east")
    ap.add_argument("--osm", help="a saved Overpass JSON reply")
    ap.add_argument("--out", required=True)
    ap.add_argument(
        "--runways",
        help='only these OSM runways, comma-separated ("05/23,09/27"): leave out strips '
        "the DCS map does not have",
    )
    ap.add_argument(
        "--rename",
        help='call runway ends by the DCS designators: "05R=05,23L=23" (after --runways)',
    )
    ap.add_argument(
        "--ref",
        help='refs for OSM runway ways that have none, by way id: "123456=09/27,123457=04/22"',
    )
    ap.add_argument(
        "--ramp",
        action="append",
        default=[],
        help='a ramp to add, "LAT,LON" or "NAME=LAT,LON" (repeat it), for a field whose '
        "aprons OSM does not have; unnamed ones are named by compass",
    )
    ap.add_argument(
        "--prune",
        action="store_true",
        help="leave out the pieces of taxiway that join no runway (no hold-short point on them)",
    )
    ap.add_argument(
        "--snap",
        type=float,
        default=0.0,
        help="join a taxiway's loose end to another taxiway within this many metres "
        "(OSM often leaves them unjoined)",
    )
    ap.add_argument("--overpass", default=OVERPASS, help="the Overpass API endpoint")
    ap.add_argument("--save-osm", help="also save the Overpass reply here")
    ap.add_argument(
        "--elev-ft",
        type=float,
        help="field elevation, feet: writes departure/arrival altitudes off it, as bfdb "
        "does for a field with no file (default: the OSM aerodrome's ele tag, if --campaign)",
    )
    ap.add_argument(
        "--campaign",
        action="store_true",
        help="a campaign field: write the departure/arrival sections from the elevation, "
        "with the campaign's clearance limit (the operating area), and no frequencies",
    )
    a = ap.parse_args()
    if a.osm:
        with open(a.osm, encoding="utf-8") as f:
            osm = json.load(f)
    elif a.bbox:
        osm = fetch(a.bbox, a.overpass)
    else:
        sys.exit("give --bbox or --osm")
    if a.save_osm:
        with open(a.save_osm, "w", encoding="utf-8") as f:
            json.dump(osm, f)
    ad = aerodrome(osm)
    icao = a.icao or ad.get("icao", "")
    if not icao:
        print("no ICAO code given and the OSM aerodrome has none", file=sys.stderr)
    keep = {x.strip() for x in a.runways.split(",")} if a.runways else None
    rename = dict(x.split("=") for x in a.rename.split(",")) if a.rename else None
    refs = {int(k): v for k, v in (x.split("=") for x in a.ref.split(","))} if a.ref else None
    extra = []
    for r in a.ramp:
        nm, _, ll = r.rpartition("=")
        la, lo = (float(x) for x in ll.split(","))
        extra.append((nm or None, la, lo))
    field = build(osm, icao, a.name, a.callsign, keep, rename, refs, extra, a.prune, a.snap)
    elev = a.elev_ft
    if elev is None and a.campaign and ad.get("ele"):
        try:
            elev = float(ad["ele"].split()[0]) / 0.3048
        except ValueError:
            pass
    if a.campaign:
        field.update(procedures(elev or 0.0))
    # Keep any hand-tuned sections of an existing file.
    try:
        with open(a.out, encoding="utf-8") as f:
            old = json.load(f)
        for k in ("positions", "runwayUse", "departure", "arrival", "ramps"):
            if k in old:
                field[k] = old[k]
    except (OSError, ValueError):
        pass
    with open(a.out, "w", encoding="utf-8") as f:
        json.dump(field, f, indent=1)
        f.write("\n")
    print(
        f"{a.out}: {len(field['runways'])} runway ends, {len(field['nodes'])} nodes, "
        f"{len(field['edges'])} edges, {len(field['holds'])} hold points, {len(field['ramps'])} ramps"
    )


if __name__ == "__main__":
    main()
