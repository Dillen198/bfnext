#!/usr/bin/env python3
"""Build data/atc_frequencies/frequencies.json: every campaign airfield's radio
frequencies from every source we have, side by side, with where each came from.

Sources:
  - DCS: the terrain's own airfield radios (Tower on UHF / VHF hi / VHF lo / HF),
    read from pydcs's generated terrain tables (dcs/terrain/<t>/airports.py),
    which are dumped from the game's Radio.lua / Beacons.lua.
  - OurAirports (public domain): published frequencies by airport
    (airports.csv + airport-frequencies.csv from davidmegginson/ourairports-data).
  - ATLAS: the stock channel plan of the ATLAS DCS AI-ATC product
    (flyatlas.aero/frequencies), as {map: [{name, code, ch: {Tower: [mhz..]}}]}.
    A simulator plan, not real-world: on the Syria map its Tower is DCS's own
    tower UHF and the other positions are invented channels beside it; at real
    civil airports it uses the published frequencies. Kept for comparison.
  - research: hand-collected real-world frequencies (AIP, military charts),
    one JSON file per region of {field: [{type, mhz, desc, source, as_of,
    confidence}], _notes: {field: why}}, in data/atc_frequencies/sources/.

The database itself is not read at runtime. `--engine-out` distils from it the
table campaign ATC embeds (bfdb/data/atc_realfreqs.json). It lives outside
bfdb/data/atc on purpose: the ATC loads every .json in that folder as an
airfield file.

The pydcs tables and the OurAirports CSVs are not kept in the repo (fetch them
from github.com/pydcs/dcs and davidmegginson/ourairports-data):

  cd data/atc_frequencies
  python ../../scripts/atc_freqdb.py --fields sources/fields.txt \
      --pydcs syria=airports_syria.py --pydcs caucasus=airports_caucasus.py \
      --oa-airports airports.csv --oa-freqs airport-frequencies.csv \
      --atlas sources/atlas.json --research sources/research_israel.json ... \
      --out frequencies.json --md README.md
"""
from __future__ import annotations

import argparse
import csv
import glob
import json
import os
import re
import unicodedata
from datetime import date

# Ship groups get Marshal/Approach from the ship, not a field frequency.
CARRIERS = {"blue strike group", "red strike group", "cvbg", "tarawa arg", "black sea fleet"}


def norm(s: str) -> str:
    s = unicodedata.normalize("NFKD", s).encode("ascii", "ignore").decode()
    return re.sub(r"[^a-z0-9]+", " ", s.lower()).strip()


def parse_pydcs(path: str, terrain: str) -> dict[str, dict]:
    """name -> {dcs_id, terrain, uhf, vhf_hi, vhf_lo, hf} (MHz). pydcs carries no
    airfield TACANs, so those are not here."""
    text = open(path, encoding="utf-8").read()
    out = {}
    for block in re.split(r"\nclass ", text)[1:]:
        name = re.search(r'\n\s+name = "([^"]+)"', block)
        if not name:
            continue
        ident = re.search(r"\n\s+id = (\d+)", block)
        radio = re.search(
            r"AtcRadio\(hf_hz=(\d+), vhf_low_hz=(\d+), vhf_high_hz=(\d+), uhf_hz=(\d+)\)", block)
        rec = {
            "terrain": terrain,
            "dcs_id": int(ident.group(1)) if ident else None,
        }
        if radio:
            hf, vlo, vhi, uhf = (int(x) / 1e6 for x in radio.groups())
            rec.update(uhf=round(uhf, 3), vhf_hi=round(vhi, 3), vhf_lo=round(vlo, 3), hf=round(hf, 3))
        out[name.group(1)] = rec
    return out


def load_oa(airports_csv: str, freqs_csv: str):
    """(ident -> airport row, airport id -> [freq rows], norm name -> [airport rows])"""
    by_ident, by_name = {}, {}
    countries = {"IL", "JO", "LB", "SY", "TR", "CY", "IQ", "GE", "RU"}
    with open(airports_csv, encoding="utf-8") as f:
        for row in csv.DictReader(f):
            if row["iso_country"] not in countries:
                continue
            for k in ("ident", "icao_code", "gps_code"):
                if row.get(k):
                    by_ident.setdefault(row[k].upper(), row)
            by_name.setdefault(norm(row["name"]), []).append(row)
    freqs = {}
    with open(freqs_csv, encoding="utf-8") as f:
        for row in csv.DictReader(f):
            freqs.setdefault(row["airport_ref"], []).append(row)
    return by_ident, freqs, by_name


def field_files(atc_dir: str) -> dict[str, dict]:
    out = {}
    for p in glob.glob(os.path.join(atc_dir, "*.json")):
        if os.path.basename(p) == "frequencies.json":
            continue
        d = json.load(open(p, encoding="utf-8"))
        name = d.get("callsign") or os.path.splitext(os.path.basename(p))[0]
        out[name] = {"file": os.path.basename(p), "icao": d.get("icao") or None}
    return out


def match_pydcs(field: str, tables: dict[str, dict]) -> tuple[str, dict] | None:
    n = norm(field)
    exact = [(k, v) for k, v in tables.items() if norm(k) == n]
    if exact:
        return exact[0]
    part = [(k, v) for k, v in tables.items() if n in norm(k) or norm(k) in n]
    return min(part, key=lambda kv: abs(len(kv[0]) - len(field))) if part else None


def match_oa(field: str, icao: str | None, by_ident, by_name):
    if icao and icao.upper() in by_ident:
        return by_ident[icao.upper()], "icao"
    n = norm(field)
    for k, rows in by_name.items():
        if n and (n == k or (len(n) > 4 and n in k)):
            return rows[0], "name"
    return None, None


def match_atlas(field: str, icao: str | None, atlas: list[dict]) -> dict | None:
    n = norm(field)
    for e in atlas:
        if norm(e["name"]) == n or (icao and e.get("code", "").upper() == icao.upper()):
            return e
    return None


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--fields", required=True, help="one campaign field name per line")
    ap.add_argument("--pydcs", action="append", default=[], help="terrain=path/to/airports.py")
    ap.add_argument("--oa-airports", required=True)
    ap.add_argument("--oa-freqs", required=True)
    ap.add_argument("--research", action="append", default=[],
                    help="JSON {field: [{type, mhz, desc, source, as_of, confidence}], _notes: {field: str}}")
    ap.add_argument("--atlas", help="ATLAS channel plan JSON {map: [{name, code, ch}]}")
    ap.add_argument("--md", help="also write a readable table here")
    ap.add_argument("--atc-dir", default=os.path.join(os.path.dirname(__file__), "..", "bfdb", "data", "atc"))
    ap.add_argument("--out", required=True)
    ap.add_argument("--engine-out", help="also write the table campaign ATC embeds "
                    "(bfdb/data/atc_realfreqs.json)")
    a = ap.parse_args()

    tables: dict[str, dict] = {}
    for spec in a.pydcs:
        terrain, path = spec.split("=", 1)
        tables.update(parse_pydcs(path, terrain))
    by_ident, oa_freqs, by_name = load_oa(a.oa_airports, a.oa_freqs)
    files = field_files(a.atc_dir)
    research: dict[str, list] = {}
    notes: dict[str, str] = {}
    for path in a.research:
        r = json.load(open(path, encoding="utf-8"))
        notes.update(r.pop("_notes", {}) or {})
        for k, v in r.items():
            research.setdefault(k, []).extend(dict(e, source=e.get("source") or "research") for e in v)

    atlas: list[dict] = []
    if a.atlas:
        for entries in json.load(open(a.atlas, encoding="utf-8")).values():
            atlas.extend(entries)

    names = [l.strip() for l in open(a.fields, encoding="utf-8") if l.strip()]
    names = sorted({n for n in names + list(files) if norm(n) not in CARRIERS and n != "Andersen"})

    fields = []
    for name in names:
        f = files.get(name, {})
        rec: dict = {"name": name, "file": f.get("file"), "icao": f.get("icao")}
        m = match_pydcs(name, tables)
        if m:
            dcs_name, d = m
            rec["terrain"] = d["terrain"]
            rec["dcs"] = {"name": dcs_name, **{k: v for k, v in d.items() if k != "terrain"}}
        oa, how = match_oa(name, rec["icao"], by_ident, by_name)
        if oa:
            rec["icao"] = rec["icao"] or oa.get("icao_code") or oa.get("gps_code") or oa["ident"]
            rec["ourairports"] = {
                "ident": oa["ident"], "name": oa["name"], "country": oa["iso_country"],
                "type": oa["type"], "matched_by": how,
                "lat": float(oa["latitude_deg"]), "lon": float(oa["longitude_deg"]),
            }
            rec["published"] = [
                {"type": r["type"], "desc": r["description"], "mhz": float(r["frequency_mhz"]),
                 "source": "ourairports"}
                for r in sorted(oa_freqs.get(oa["id"], []), key=lambda r: (r["type"], float(r["frequency_mhz"] or 0)))
                if r["frequency_mhz"]
            ]
        else:
            rec["published"] = []
        at = match_atlas(name, rec.get("icao"), atlas)
        if at:
            rec["atlas"] = {"name": at["name"], "code": at["code"], "channels": at["ch"]}
        rec["research"] = research.get(name, [])
        if name in notes:
            rec["notes"] = notes[name]
        fields.append(rec)

    out = {
        "_about": "Every campaign airfield's radio frequencies by source. Built by "
                  "scripts/atc_freqdb.py; DCS = the terrain's own airfield radio "
                  "(via pydcs), published = OurAirports (public domain), research = hand "
                  "research. Campaign ATC uses only what --engine-out distils from it.",
        "_built": date.today().isoformat(),
        "fields": fields,
    }
    with open(a.out, "w", encoding="utf-8", newline="\n") as fh:
        json.dump(out, fh, indent=1, ensure_ascii=False)
        fh.write("\n")

    have_dcs = sum(1 for r in fields if r.get("dcs", {}).get("uhf"))
    have_pub = sum(1 for r in fields if r["published"])
    have_res = sum(1 for r in fields if r["research"])
    have_atlas = sum(1 for r in fields if r.get("atlas"))
    print(f"{len(fields)} fields: {have_dcs} with DCS radios, {have_pub} with OurAirports "
          f"frequencies, {have_res} with researched ones, {have_atlas} in the ATLAS plan")
    table, dropped = engine_table(fields)
    if a.engine_out:
        with open(a.engine_out, "w", encoding="utf-8", newline="\n") as fh:
            json.dump({
                "_about": "Real-world VHF frequencies campaign ATC puts first on each "
                          "position. Generated from data/atc_frequencies by "
                          "scripts/atc_freqdb.py --engine-out; do not edit by hand.",
                "_built": date.today().isoformat(),
                "fields": table,
            }, fh, indent=1, ensure_ascii=False, sort_keys=True)
            fh.write("\n")
        print(f"engine table: {len(table)} fields, "
              f"{sum(len(v) for p in table.values() for v in p.values())} frequencies")
    if a.md:
        write_md(a.md, fields, table, dropped)


# What the engine takes from the research: a position per type, VHF airband
# only, medium confidence or better.
ENGINE_POS = {
    "TWR": "tower", "GND": "ground", "DEL": "clearance", "ATIS": "atis",
    "APP": "approach", "RADAR": "approach", "DEP": "departure",
    "PAR": "final", "GCA": "final",
}
# A frequency a field lists for two positions goes to the first of these.
POS_ORDER = ["tower", "ground", "clearance", "approach", "departure", "final", "atis"]
CONF_RANK = {"high": 2, "medium": 1}


def engine_table(fields: list) -> tuple[dict, list[str]]:
    """{field: {position: [mhz]}} for the engine, and why anything was left out.

    UHF is left out: the campaign's own UHF plan (comms card, flight channels,
    the ATC's 300-399 blocks) owns that band, and every position keeps its
    plan frequency anyway. A frequency two fields on the same map both list
    stays with the one whose claim is clearly better (being its position's
    first frequency, then confidence) and is dropped from both on a tie: on SRS
    a frequency is heard map-wide. Clashes with GCI, Control and the comms
    plan are the engine's to check, since they come from the live config.
    """
    claims: list[dict] = []
    for r in fields:
        seen: dict[float, str] = {}
        firsts: set[str] = set()
        for e in sorted(r["research"],
                        key=lambda e: POS_ORDER.index(ENGINE_POS.get(e["type"], "atis"))):
            pos = ENGINE_POS.get(e["type"])
            mhz = round(float(e["mhz"]), 3)
            if pos is None or e.get("confidence") not in CONF_RANK:
                continue
            if not 118.0 <= mhz <= 136.975 or mhz == 121.5:
                continue
            if mhz in seen:
                continue
            seen[mhz] = pos
            first = pos not in firsts
            firsts.add(pos)
            claims.append({"field": r["name"], "terrain": r.get("terrain"), "pos": pos,
                           "mhz": mhz, "rank": (int(first), CONF_RANK[e["confidence"]])})
    table: dict[str, dict[str, list[float]]] = {}
    dropped: list[str] = []
    by_freq: dict[tuple, list[dict]] = {}
    for c in claims:
        by_freq.setdefault((c["terrain"], c["mhz"]), []).append(c)
    for (terrain, mhz), cs in sorted(by_freq.items(), key=lambda kv: (str(kv[0][0]), kv[0][1])):
        cs.sort(key=lambda c: c["rank"], reverse=True)
        if len(cs) > 1 and cs[0]["rank"] == cs[1]["rank"]:
            dropped.append(f"{mhz:g} ({terrain}): listed by " + ", ".join(
                f'{c["field"]} ({c["pos"]})' for c in cs) + "; dropped from all")
            continue
        keep = cs[0]
        if len(cs) > 1:
            dropped.append(f"{mhz:g} ({terrain}): kept for {keep['field']} ({keep['pos']}), dropped from "
                           + ", ".join(f'{c["field"]} ({c["pos"]})' for c in cs[1:]))
        table.setdefault(keep["field"], {}).setdefault(keep["pos"], []).append(mhz)
    # keep each position's research order (primary first), not numeric order
    for r in fields:
        if r["name"] not in table:
            continue
        order = [round(float(e["mhz"]), 3) for e in r["research"]]
        for v in table[r["name"]].values():
            v.sort(key=order.index)
    return table, dropped


def fmt(entries: list) -> str:
    return "<br>".join(
        f'{e["type"]} {e["mhz"]:g}' + (f' ({e["confidence"]})' if e.get("confidence") else "")
        for e in entries) or "-"


def atlas_brief(at: dict | None) -> str:
    if not at:
        return "-"
    ch = at["channels"]
    return " / ".join(f'{ch[k][0]:g}' if ch.get(k) else "-" for k in ("Tower", "Ground", "ATIS"))


OWN_CHANNELS = {
    251.0: "blue GCI (UHF)", 119.0: "blue GCI (VHF)",
    228.0: "red GCI (UHF)", 124.0: "red GCI (VHF)",
    299.0: "blue Control (Sentry)", 298.0: "red Control (Bastion)",
}


def write_md(path: str, fields: list, table: dict, dropped: list[str]) -> None:
    lines = [
        "# Campaign airfield frequencies",
        "",
        "Generated by `scripts/atc_freqdb.py` from `frequencies.json`. DCS = the terrain's own",
        "tower radio (UHF / VHF). OurAirports = its public frequency list. Researched = AIPs and",
        "charts found by hand, with confidence. ATLAS = another DCS ATC product's own channel plan",
        "(simulator channels, not real-world; for comparison).",
        "",
        "## Coverage",
        "",
        f"{len(fields)} fields. {sum(1 for r in fields if r.get('dcs'))} have DCS tower radios, "
        f"{sum(1 for r in fields if r['published'])} have OurAirports entries, "
        f"{sum(1 for r in fields if r['research'])} have researched real-world frequencies.",
        "",
        "No real-world frequency was found for: "
        + ", ".join(r["name"] for r in fields if not r["research"]) + ".",
        "",
        "## Clashes with our own channels",
        "",
        "Researched frequencies that are also one of the campaign's own channels "
        "(GCI, Control), as set in fowlengine.yaml on 2026-12-13:",
        "",
    ]
    clashes = [
        f'- {r["name"]}: {e["type"]} {e["mhz"]:g} is {OWN_CHANNELS[e["mhz"]]}'
        for r in fields for e in r["research"] if e["mhz"] in OWN_CHANNELS
    ]
    lines += (clashes or ["- none"]) + [
        "",
        "## What campaign ATC uses",
        "",
        f"Campaign ATC puts a real-world VHF frequency first on {len(table)} fields "
        "(`bfdb/data/atc_realfreqs.json`, built with `--engine-out`): medium or high "
        "confidence, 118-137 MHz, not guard. Every position keeps its UHF plan frequency "
        "too. At startup the engine also drops any that are a GCI, Control or comms-plan "
        "channel. Frequencies two fields on one map both list:",
        "",
    ]
    lines += [f"- {d}" for d in dropped] or ["- none"]
    lines += [
        "",
        "## Fields",
        "",
        "| Field | Map | ICAO | DCS UHF | DCS VHF | OurAirports | Researched | ATLAS (TWR / GND / ATIS) | Notes |",
        "|---|---|---|---|---|---|---|---|---|",
    ]
    for r in fields:
        d = r.get("dcs", {})
        note = (r.get("notes") or "").replace("|", "/").replace("\n", " ")
        lines.append(
            f'| {r["name"]} | {r.get("terrain") or "-"} | {r.get("icao") or "-"} | '
            f'{d.get("uhf") or "-"} | {d.get("vhf_hi") or "-"} | {fmt(r["published"])} | '
            f'{fmt(r["research"])} | {atlas_brief(r.get("atlas"))} | {note} |')
    with open(path, "w", encoding="utf-8", newline="\n") as fh:
        fh.write("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
