"""Regenerate shared/web/unitNames.json: DCS's own name for every unit type.

The kill feed, pilot pages and the rest record units by the type name DCS
scripts see (`S-200_Launcher`, `Kub 2P25 ln`); players know them by the names
DCS shows in its editor (`SAM SA-5 S-200 "Gammon" LN`). bfdb harvests those
from the running DCS install, mods included, at /api/unitdb. This keeps a
copy for the dashboards, trimmed for a table cell (shortName), and only for
the types whose name differs.

Run after a DCS update or a new unit mod on the servers:

    python bfweb/scripts/gen-unit-names.py                    # from the live bfdb
    python bfweb/scripts/gen-unit-names.py path/to/unitdb.json   # from a file

data/unitdb-baseline.json works as the file too, but is older and has no mods.
"""

import json
import re
import sys
import urllib.request
from pathlib import Path

LIVE = "https://api.vectorstrike.org/api/unitdb"
OUT = Path(__file__).resolve().parents[2] / "shared" / "web" / "unitNames.json"


def short_name(display: str) -> str:
    """DCS's display name, trimmed for a table cell.

    `SAM ` goes (the NATO number already says it), as does a mod's tag
    (`[CH]`, Currenthill's): the name is the same unit either way.
    """
    s = display.strip()
    s = re.sub(r"^SAM\s+", "", s)
    s = re.sub(r"\s*\[[A-Za-z0-9]{1,6}\]$", "", s)
    return re.sub(r"\s+", " ", s)


def main() -> None:
    if len(sys.argv) > 1:
        db = json.loads(Path(sys.argv[1]).read_text(encoding="utf-8"))
    else:
        req = urllib.request.Request(LIVE, headers={"User-Agent": "bfweb-gen-unit-names"})
        with urllib.request.urlopen(req, timeout=60) as r:
            db = json.load(r)
    names = {}
    for typ, unit in db["by_type"].items():
        display = unit.get("display_name")
        if not display:
            continue
        name = short_name(display)
        if name and name != typ:
            names[typ] = name
    OUT.write_text(json.dumps(dict(sorted(names.items())), indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
    print(f"{len(names)} names from DCS {db.get('dcs_version', '?')} -> {OUT}")


if __name__ == "__main__":
    main()
