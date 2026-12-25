"""Build bfdb/data/atc_navaids.json: each campaign airfield's TACAN, VOR and
ILS from DCS's own terrain data, for the campaign ATC's instrument procedures.

DCS gives every airfield's beacons ids "airfield<dcs id>_<n>" in the terrain's
Beacons.lua; the ILS ones are tied to a runway end in the terrain's airdrome
data. Two public dumps of that carry what we need:

  - pydcs's terrain tables (github.com/pydcs/dcs, dcs/terrain/<t>/airports.py):
    which beacon serves which runway end;
  - DCS Retribution's beacon dumps (github.com/dcs-retribution/dcs-retribution,
    resources/dcs/beacons/<t>.json): each beacon's type, ident, frequency and
    TACAN channel.

Neither ties every localizer to its runway end, and a VOR/DME's channel is
no TACAN, so DimOn's in-game-checked kneeboard
(data/atc_frequencies/sources/dimon_navaids.json) decides which navaids a
field it lists has, and which end each ILS serves; DCS's beacons still give
the idents. Neither dump is kept in the repo. Fetch them and run:

  python scripts/atc_navaids.py \
      --fields data/atc_frequencies/frequencies.json \
      --pydcs syria=airports_syria.py --pydcs caucasus=airports_caucasus.py \
      --beacons syria=syria.json --beacons caucasus=caucasus.json \
      --kneeboard data/atc_frequencies/sources/dimon_navaids.json \
      --out bfdb/data/atc_navaids.json \
      --md bfdb/seed_wiki/reference/airfield-navaids.md

The campaign field list, and each field's terrain and DCS airdrome id, come
from the frequency database (scripts/atc_freqdb.py).
"""
from __future__ import annotations

import argparse
import json
import re
import sys

# DCS BeaconType values
TACAN = 4
VORTAC = 5
VOR = 1
VOR_DME = 3
ILS_LOCALIZER = 16640

RUNWAY_BEACON = re.compile(
    r"RunwayBeacon\(id='(airfield\d+_\d+)',[^)]*runway_side='([0-9LRC]+)'\)"
)
CLASS = re.compile(r"^class \w+\(Airport\):\s*$")
AIRPORT_ID = re.compile(r"^\s+id = (\d+)\s*$")


def runway_sides(path: str) -> dict[str, str]:
    """beacon id -> the runway end it serves, from a pydcs airports.py."""
    out: dict[str, str] = {}
    with open(path, encoding="utf-8") as f:
        for line in f:
            for bid, side in RUNWAY_BEACON.findall(line):
                out[bid] = side
    return out


def mhz(hz: float | None) -> float | None:
    return None if hz is None else round(hz / 1e6, 3)


def field_navaids(dcs_id: int, beacons: dict, sides: dict[str, str]) -> dict:
    prefix = f"airfield{dcs_id}_"
    mine = sorted(
        ((k, b) for k, b in beacons.items() if k.startswith(prefix)),
        key=lambda kb: int(kb[0][len(prefix):]),
    )
    nav: dict = {}
    for bid, b in mine:
        t = b["beacon_type"]
        ident = (b.get("callsign") or "").strip()
        if t in (TACAN, VORTAC) and b.get("channel") and "tacan" not in nav:
            nav["tacan"] = {"channel": int(b["channel"]), "band": "X", "ident": ident}
        if t in (VOR, VOR_DME, VORTAC) and b.get("hertz") and "vor" not in nav:
            nav["vor"] = {"mhz": mhz(b["hertz"]), "ident": ident}
        if t == ILS_LOCALIZER and b.get("hertz"):
            side = sides.get(bid)
            f = mhz(b["hertz"])
            # a localizer is VHF 108-112; the UHF ones are something else
            if side and f is not None and 108.0 <= f <= 112.0:
                nav.setdefault("ils", {}).setdefault(side, {"mhz": f, "ident": ident})
    return nav


def ident_for(beacons: dict, mine: str, kind: str, want: float,
              taken: frozenset = frozenset()) -> str:
    """The ident DCS gives the beacon on `want` (MHz, or a TACAN channel),
    the field's own beacons first, then any on the map; an ident in `taken`
    only if there is no other (two runway ends on one frequency)."""
    types = {"tacan": (TACAN, VORTAC), "vor": (VOR, VOR_DME, VORTAC),
             "ils": (ILS_LOCALIZER,)}[kind]
    found = []
    for own in (True, False):
        for k, b in beacons.items():
            if k.startswith(mine) != own or b.get("beacon_type") not in types:
                continue
            got = b.get("channel") if kind == "tacan" else mhz(b.get("hertz"))
            if got is not None and abs(float(got) - want) < 0.001:
                found.append((b.get("callsign") or "").strip())
        if found:
            break
    fresh = [i for i in found if i not in taken]
    return (fresh or found or [""])[0]


def from_kneeboard(kb: dict, dcs_id: int, beacons: dict) -> dict:
    mine = f"airfield{dcs_id}_"
    nav: dict = {}
    if "tacan" in kb:
        ch = int(kb["tacan"])
        nav["tacan"] = {"channel": ch, "band": "X", "ident": ident_for(beacons, mine, "tacan", ch)}
    if "vor" in kb:
        f = float(kb["vor"])
        nav["vor"] = {"mhz": f, "ident": ident_for(beacons, mine, "vor", f)}
    for side, f in sorted(kb.get("ils", {}).items()):
        taken = frozenset(i["ident"] for i in nav.get("ils", {}).values())
        nav.setdefault("ils", {})[side] = {
            "mhz": float(f), "ident": ident_for(beacons, mine, "ils", float(f), taken)}
    return nav


MD_HEAD = """# Airfield Navaids

Every campaign airfield's TACAN, VOR and ILS, as DCS has them. These are what
the airfields' **Approach** controllers work with: they offer an ILS only on a
runway with a localizer here, a TACAN approach only at a field with a TACAN,
and hold arrivals at the field's TACAN or VOR. PAR and ASR (radar) and visual
approaches are available at every field. See
[Military ATC](../gameplay/atc.md#instrument-approaches-and-holding).

A dash means the field has none. TACAN channels are X band. A VOR/DME's
DME is not listed as a TACAN: it gives range, not bearing. The table comes
from DCS's terrain data, checked against DimOn's in-game "Aerodrome Data and
Frequencies" kneeboard (February 2026).

| Field | TACAN | VOR | ILS |
|---|---|---|---|
"""


def fmt(m: float) -> str:
    """117.0, 109.75."""
    s = f"{m:.3f}".rstrip("0")
    return s + "0" if s.endswith(".") else s


def write_md(path: str, fields: dict) -> None:
    rows = []
    for name, nav in fields.items():
        t = nav.get("tacan")
        v = nav.get("vor")
        ils = nav.get("ils", {})
        tacan = f"{t['channel']}{t['band']} {t['ident']}".strip() if t else "-"
        vor = f"{fmt(v['mhz'])} {v['ident']}".strip() if v else "-"
        il = ", ".join(
            f"{rwy}: {fmt(i['mhz'])} {i['ident']}".strip() for rwy, i in sorted(ils.items())
        ) or "-"
        rows.append(f"| {name} | {tacan} | {vor} | {il} |")
    with open(path, "w", encoding="utf-8", newline="\n") as f:
        f.write(MD_HEAD + "\n".join(rows) + "\n")


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--fields", required=True, help="data/atc_frequencies/frequencies.json")
    ap.add_argument("--pydcs", action="append", default=[], help="terrain=airports.py")
    ap.add_argument("--beacons", action="append", default=[], help="terrain=beacons.json")
    ap.add_argument("--kneeboard", help="data/atc_frequencies/sources/dimon_navaids.json")
    ap.add_argument("--out", required=True)
    ap.add_argument("--md", help="the wiki's Airfield Navaids page")
    a = ap.parse_args()

    sides: dict[str, dict[str, str]] = {}
    for spec in a.pydcs:
        t, p = spec.split("=", 1)
        sides[t] = runway_sides(p)
    beacons: dict[str, dict] = {}
    for spec in a.beacons:
        t, p = spec.split("=", 1)
        with open(p, encoding="utf-8") as f:
            beacons[t] = json.load(f)

    kb: dict = {}
    if a.kneeboard:
        with open(a.kneeboard, encoding="utf-8") as f:
            kb = {t: v for t, v in json.load(f).items() if not t.startswith("_")}
    with open(a.fields, encoding="utf-8") as f:
        db = json.load(f)
    out: dict[str, dict] = {}
    missing = []
    changed: list[str] = []
    for fld in db["fields"]:
        t = fld.get("terrain")
        dcs = fld.get("dcs") or {}
        if t not in beacons or "dcs_id" not in dcs:
            missing.append(fld["name"])
            continue
        nav = field_navaids(int(dcs["dcs_id"]), beacons[t], sides.get(t, {}))
        k = kb.get(t, {}).get(fld["name"])
        if k is not None:
            fixed = from_kneeboard(k, int(dcs["dcs_id"]), beacons[t])
            if fixed != nav:
                changed.append(fld["name"])
            nav = fixed
        out[fld["name"]] = nav
    doc = {
        "_about": "Each campaign airfield's TACAN, VOR and ILS (by runway end) "
        "from DCS's terrain data, built by scripts/atc_navaids.py. A field "
        "listed with nothing has no navaid in DCS; a field not listed is "
        "unknown and its controllers do not check approach requests.",
        "fields": dict(sorted(out.items())),
    }
    with open(a.out, "w", encoding="utf-8", newline="\n") as f:
        json.dump(doc, f, indent=1, ensure_ascii=False)
        f.write("\n")
    if a.md:
        write_md(a.md, doc["fields"])
    n_t = sum(1 for v in out.values() if "tacan" in v)
    n_i = sum(len(v.get("ils", {})) for v in out.values())
    print(f"{len(out)} fields: {n_t} with a TACAN, {n_i} ILS runway ends; not found: {missing}")
    if changed:
        print(f"kneeboard changed {len(changed)}: {', '.join(changed)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
