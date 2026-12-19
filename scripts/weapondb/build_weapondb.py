"""Build data/weapondb-baseline.json: every DCS weapon, every store (pylon
load, by CLSID) and every aircraft with the stores it can carry.

Source: Quaggles/dcs-lua-datamine (the DCS Lua tables dumped from a running
game), which publishes a release per DCS release. Its files are parsed as
data (luadump.py), never run.

    python scripts/weapondb/build_weapondb.py --fetch <cache dir>     latest release
    python scripts/weapondb/build_weapondb.py --fetch <dir> --tag 2.9.32.30490
    python scripts/weapondb/build_weapondb.py <existing checkout>

Then `era_bans.py` turns it and `data/weapon_service.json` into an era's
banned-weapon list. See data/README.md.
"""
from __future__ import annotations

import argparse
import datetime as dt
import glob
import json
import os
import re
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from luadump import parse_file  # noqa: E402

REPO = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
OUT = os.path.join(REPO, "data", "weapondb-baseline.json")

# Launcher `category` numbers as DCS uses them.
STORE_KIND = {1: "bomb", 2: "missile", 3: "rocket", 4: "aam", 5: "fuel_tank",
              6: "pod", 11: "torpedo"}

# Flyable modules the datamine does not flag with HumanCockpit (their cockpits
# are plugins). Kept by hand; `--player` adds more.
EXTRA_PLAYER = {
    "A-4E-C", "AH-64D", "AJS37", "AV8BNA", "Bf-109K-4", "C-101CC", "C-101EB",
    "C-130J-30", "CH-47Fbl1", "Christen Eagle II", "F-15ESE", "F-16C_50",
    "F-86F Sabre", "F4U-1D", "F4U-1D_CW", "FW-190A8", "FW-190D9", "Hawk",
    "I-16", "J-11A", "JF-17", "Ka-50_3", "L-39C", "L-39ZA", "La-7", "M-2000C",
    "MB-339A", "MB-339APAN", "MiG-15bis", "MiG-19P", "Mi-24P", "Mirage-F1BE",
    "Mirage-F1CE", "Mirage-F1EE", "MosquitoFBMkVI", "OH58D", "SA342L",
    "SA342M", "SA342Minigun", "SA342Mistral", "SpitfireLFMkIX",
    "SpitfireLFMkIXCW", "TF-51D", "Yak-52",
}


def load(path):
    with open(path, encoding="utf-8", errors="replace") as f:
        return parse_file(f.read())[1]


def text(v):
    return v if isinstance(v, str) else None


def as_list(v):
    if isinstance(v, list):
        return v
    if isinstance(v, dict):
        return [v[k] for k in sorted(k for k in v if isinstance(k, int))]
    return []


def weapons(root):
    """type name -> record, from the old API (rockets, bombs, torpedoes) and
    the new one (weapons_table.weapons)."""
    out = {}
    srcs = [("rockets", "missile"), ("bombs", "bomb"), ("torpedoes", "torpedo")]
    for sub, kind in srcs:
        for f in glob.glob(os.path.join(root, sub, "*.lua")):
            add_weapon(out, load(f), kind)
    wt = os.path.join(root, "weapons_table", "weapons")
    for sub, kind in [("missiles", "missile"), ("bombs", "bomb"), ("nurs", "rocket"),
                      ("torpedoes", "torpedo")]:
        for f in glob.glob(os.path.join(wt, sub, "*.lua")):
            add_weapon(out, load(f), kind)
    return out


def add_weapon(out, v, kind):
    name = text(v.get("name"))
    if not name:
        return
    client = v.get("client") if isinstance(v.get("client"), dict) else {}
    rec = {
        "display_name": text(v.get("display_name")) or text(v.get("user_name"))
        or text(client.get("displayName")) or name,
        "short_name": text(v.get("display_name_short")),
        "kind": kind,
        "resource": text(v.get("_unique_resource_name")),
        "model": text(v.get("model")),
        "origin": text(v.get("_origin")) or text(client.get("_origin")),
    }
    head = v.get("Head_Type", client.get("Head_Type"))
    if isinstance(head, int):
        rec["head_type"] = head
    rng = v.get("Range_max", client.get("Range_max"))
    if isinstance(rng, (int, float)) and rng > 0:
        rec["range_max_m"] = rng
    # Two definitions of one name (old and new API): keep the richer one.
    old = out.get(name)
    if old is None or sum(x is not None for x in rec.values()) > sum(
            x is not None for x in old.values()):
        out[name] = rec


def norm(s):
    return re.sub(r"[^a-z0-9]+", "", s.lower())


def stores(root, wpn):
    raw = {}
    for f in glob.glob(os.path.join(root, "launcher", "*.lua")):
        v = load(f)
        clsid = text(v.get("CLSID"))
        if clsid:
            raw[clsid] = v
    # A store's element shapes name its weapon's 3D model. New-API weapons
    # say which model they use; old-API ones don't, but their model is
    # usually named like the weapon ("SAMP-250LD" for SAMP250LD).
    by_shape = {}
    for t, w in wpn.items():
        for key in {w["model"], t, w["display_name"], w["short_name"]}:
            if key and len(norm(key)) >= 3:
                by_shape.setdefault(norm(key), []).append(t)
    # A name is mentioned in a store's name only as whole words ("AIM-120C"
    # in "2 x AIM-120C AMRAAM"), so "250-2" (a WWII bomb) is not found in
    # "UPK-23-250 - 2 x 23mm".
    def tok(s):
        return " " + " ".join(re.findall(r"[a-z0-9]+", (s or "").lower())) + " "

    def weapon_names(t):
        w = wpn[t]
        return [tok(n) for n in (w["display_name"], w["short_name"], t)
                if n and len(norm(n)) >= 3]

    # Names to look for, longest first, so "AIM-120C" wins over "AIM-120".
    # A name of numbers only ("250-2") is too easily part of something else.
    names = sorted({(n, t) for t in wpn for n in weapon_names(t)
                    if len(n.strip()) >= 4 and re.search(r"[a-z]", n)},
                   key=lambda x: -len(x[0]))
    # Which weapon kinds a store of each kind may carry, for name matches.
    fits = {"bomb": {"bomb"}, "missile": {"missile"}, "aam": {"missile"},
            "rocket": {"rocket", "missile"}, "torpedo": {"torpedo"},
            "pod": set(), "fuel_tank": set()}

    def mentions(t, dn):
        return max((len(n) for n in weapon_names(t) if n in dn), default=0)

    def narrow(cands, v):
        """Several weapons share one 3D model (CBU-87/97/103/105): keep the
        ones the store's own name mentions, the most specific mention first
        ("CBU-97" over a bare "CBU"). None mentioned: keep them all."""
        dn = tok(text(v.get("displayName")))
        hits = {t: mentions(t, dn) for t in cands}
        top = max(hits.values(), default=0)
        if not top:
            return cands
        return [t for t in cands if hits[t] == top]

    def mentioned(cands, v):
        dn = tok(text(v.get("displayName")))
        return any(mentions(t, dn) for t in cands)

    def name_match(v):
        dn = tok(text(v.get("displayName")))
        ok = fits.get(STORE_KIND.get(v.get("category"), "other"))
        for n, t in names:
            if n in dn and (ok is None or wpn[t]["kind"] in ok):
                return [t]
        return []

    memo = {}

    def carried(clsid, depth=0):
        """(weapon types, how) for a store, following racks' payload_CLSID."""
        if clsid in memo:
            return memo[clsid]
        v = raw.get(clsid)
        if v is None or depth > 6:
            return [], None
        found, how = [], None
        for e in as_list(v.get("Elements")):
            if not isinstance(e, dict) or e.get("IsAdapter"):
                continue
            child = text(e.get("payload_CLSID"))
            if child:
                for t in carried(child, depth + 1)[0]:
                    if t not in found:
                        found.append(t)
                how = how or "rack"
                continue
            cands = by_shape.get(norm(text(e.get("ShapeName")) or ""), [])
            if cands:
                cands = narrow(cands, v)
                # A model shared across weapons (the Vikhr pod draws the
                # Ataka): if the store's name names none of the candidates
                # but names another weapon, the name wins.
                if not mentioned(cands, v):
                    by_name = name_match(v)
                    if by_name:
                        cands = by_name
            for t in cands:
                if t not in found:
                    found.append(t)
                how = "model"
        if not found:
            found = name_match(v)
            how = "name" if found else None
        memo[clsid] = (found, how if found else None)
        return memo[clsid]

    out = {}
    for clsid, v in raw.items():
        found, how = carried(clsid)
        # Pods and tanks carry no weapon getAmmo would report; one that
        # borrows a missile's model (the smoke pods draw a PL-5EII) is not
        # carrying it.
        if STORE_KIND.get(v.get("category")) in ("pod", "fuel_tank"):
            found, how = [], None
        cat = v.get("category")
        kind = STORE_KIND.get(cat, "other")
        out[clsid] = {
            "display_name": text(v.get("displayName")) or clsid,
            "kind": kind,
            "count": v.get("Count") if isinstance(v.get("Count"), int) else None,
            "weight_kg": v.get("Weight") if isinstance(v.get("Weight"), (int, float)) else None,
            "weapons": found,
            "linked_by": how,
            "origin": text(v.get("_origin")),
        }
    return out


def aircraft(root, extra_player):
    out = {}
    for kind, sub in [("plane", "Planes/Plane"), ("helicopter", "Helicopters/Helicopter")]:
        for f in glob.glob(os.path.join(root, "db", "Units", *sub.split("/"), "*.lua")):
            v = load(f)
            typ = text(v.get("type"))
            if not typ:
                continue
            clsids = []
            for p in as_list(v.get("Pylons")):
                for l in as_list(p.get("Launchers") if isinstance(p, dict) else None):
                    c = text(l.get("CLSID")) if isinstance(l, dict) else None
                    if c and c not in clsids:
                        clsids.append(c)
            out[typ] = {
                "display_name": text(v.get("DisplayName")) or typ,
                "kind": kind,
                "player": bool(v.get("HumanCockpit")) or typ in extra_player,
                "origin": text(v.get("_origin")),
                "stores": clsids,
            }
    return out


DATAMINE = "https://github.com/Quaggles/dcs-lua-datamine"


def latest_release() -> str:
    """The newest datamine release's tag: one per DCS release, named after
    the DCS version ("2.9.32.30490")."""
    import urllib.request
    req = urllib.request.Request(
        "https://api.github.com/repos/Quaggles/dcs-lua-datamine/releases/latest",
        headers={"Accept": "application/vnd.github+json", "User-Agent": "weapondb-builder"})
    with urllib.request.urlopen(req, timeout=30) as r:
        return json.load(r)["tag_name"]


def fetch(dest: str, tag: str | None) -> str:
    """Shallow-clone the datamine at `tag` (default: the latest release) into
    `dest/<tag>`, unless it is already there. Returns the checkout."""
    tag = tag or latest_release()
    if not re.fullmatch(r"[0-9A-Za-z._-]+", tag):
        sys.exit(f"odd release tag {tag!r}")
    path = os.path.join(dest, tag)
    if not os.path.isdir(os.path.join(path, "_G")):
        os.makedirs(dest, exist_ok=True)
        print(f"fetching datamine release {tag} ...")
        subprocess.run(["git", "clone", "-q", "--depth", "1", "--branch", tag, DATAMINE + ".git",
                        path], check=True)
    return path


def git_info(root):
    try:
        top = subprocess.run(["git", "-C", root, "log", "-1", "--format=%H%n%s%n%cI"],
                             capture_output=True, text=True, check=True).stdout.split("\n")
        info = {"commit": top[0], "dcs_version": top[1].strip(), "committed": top[2].strip()}
        tags = subprocess.run(["git", "-C", root, "tag", "--points-at", "HEAD"],
                              capture_output=True, text=True).stdout.split()
        if tags:
            info["release"] = tags[0]
        else:
            br = subprocess.run(["git", "-C", root, "describe", "--tags", "--exact-match"],
                                capture_output=True, text=True).stdout.strip()
            if br:
                info["release"] = br
        return info
    except Exception:
        return {}


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    src = ap.add_mutually_exclusive_group(required=True)
    src.add_argument("datamine", nargs="?", help="a checkout of Quaggles/dcs-lua-datamine")
    src.add_argument("--fetch", metavar="DIR",
                     help="clone the datamine's latest release (or --tag) into DIR/<tag> and use it")
    ap.add_argument("--tag", help="with --fetch: this release instead of the latest")
    ap.add_argument("--out", default=OUT)
    ap.add_argument("--player", action="append", default=[],
                    help="another flyable aircraft type (repeatable)")
    a = ap.parse_args()
    if a.fetch:
        a.datamine = fetch(a.fetch, a.tag)
    root = os.path.join(a.datamine, "_G") if os.path.isdir(os.path.join(a.datamine, "_G")) else a.datamine
    wpn = weapons(root)
    sto = stores(root, wpn)
    air = aircraft(root, EXTRA_PLAYER | set(a.player))
    for w in wpn.values():
        w.pop("model", None)
    used = {t for s in sto.values() for t in s["weapons"]}
    for t, w in wpn.items():
        w["on_stores"] = t in used
    db = {
        "_note": "Generated by scripts/weapondb/build_weapondb.py from Quaggles/dcs-lua-datamine. "
                 "Do not edit by hand. weapons: DCS weapon type name (Weapon.getTypeName) -> "
                 "record; stores: pylon load CLSID -> record with the weapon types it carries; "
                 "aircraft: DCS type -> record with the CLSIDs its pylons take.",
        "source": {"repo": DATAMINE, **git_info(a.datamine),
                   "built": dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")},
        "weapons": dict(sorted(wpn.items())),
        "stores": dict(sorted(sto.items())),
        "aircraft": dict(sorted(air.items())),
    }
    with open(a.out, "w", encoding="utf-8", newline="\n") as f:
        json.dump(db, f, indent=1, ensure_ascii=False, sort_keys=False)
        f.write("\n")
    armed = [s for s in sto.values() if s["kind"] in ("bomb", "missile", "rocket", "aam", "torpedo")]
    unlinked = [s["display_name"] for s in armed if not s["weapons"]]
    print(f"{len(wpn)} weapons, {len(sto)} stores, {len(air)} aircraft "
          f"({sum(x['player'] for x in air.values())} flyable)")
    print(f"weapon stores linked to a weapon: {len(armed) - len(unlinked)}/{len(armed)}")
    if unlinked:
        print("unlinked (first 25):", "; ".join(sorted(unlinked)[:25]))
    print("wrote", os.path.relpath(a.out, REPO))


if __name__ == "__main__":
    main()
