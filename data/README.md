# data/

## unitdb-baseline.json

A snapshot of DCS's unit range database — engagement (`ThreatRange` /
`ThreatRangeMin`) and detection (`DetectionRange`) ranges per unit type, keyed by
the DCS type name that `Unit.getTypeName()` returns.

**This is a fallback, not the source of truth.** The engine harvests the *running*
DCS install at startup (`bflib/src/unitdb.rs`, reading `_G.db.Units` from the hooks
Lua state), so anything running against a live server should use that — it matches
the installed build and includes mods, which a committed file never can.

This file exists for the consumers that have no DCS to ask: `bftools`, the wiki
range tables, and anything building without a server.

### Refreshing it

From a live server, whose snapshot is authoritative for that install:

```bash
curl -s http://<bfdb-host>/api/unitdb > data/unitdb-baseline.json
```

Or copy `<DCS saved games>/Logs/unitdb.json`, which the engine writes on every
harvest.

### Provenance of the current file

Parsed from [Quaggles/dcs-lua-datamine](https://github.com/Quaggles/dcs-lua-datamine)
at DCS **2.9.29.27278** (its 2026-08-27 export), which includes the Currenthill and
China asset packs but not every mod we run. 881 unit types.

`max_target_detection_range_m` is `null` throughout: it lives nested under each
unit's `WS` table and isn't recoverable from that text dump. The live harvest
fills it in.

## atc_frequencies/

Every campaign airfield's radio frequencies, side by side from four sources: the
DCS terrain's own tower radios, OurAirports, hand-researched real-world AIP and
chart values (each with source and confidence) and the ATLAS AI-ATC channel plan
for comparison. `README.md` there is the readable table, with coverage and
clashes against our GCI and Control channels; `frequencies.json` is the data;
`sources/` holds the research and ATLAS inputs. Built by
`scripts/atc_freqdb.py`, whose `--engine-out` distils from it
`bfdb/data/atc_realfreqs.json`: each field's Tower on DCS's own tower radio
(VHF and UHF), the real-world VHF frequencies campaign ATC puts ahead of the UHF
block on its other positions, and which positions the research lists (Ground and
Clearance are staffed only there; `freqPlan.realWorld`). Rebuild both after
changing the research; `--db frequencies.json` rebuilds the engine table and the
README from the database alone.

`scripts/atc_navaids.py` builds `bfdb/data/atc_navaids.json` from the same
field list: each field's TACAN, VOR and ILS (by runway end) from DCS's terrain
data, which Approach checks requests against and holds arrivals at. It also
writes the wiki's Airfield Navaids page. Its inputs (pydcs's airport tables and
DCS Retribution's beacon dumps) are not kept; the script says where to get
them. `sources/dimon_navaids.json` is DimOn's in-game-checked "Aerodrome Data
and Frequencies" kneeboard (February 2026) for the Syria and Caucasus fields it
covers: it decides which navaids those fields have and which runway end each
ILS serves, which the dumps leave out for a dozen fields. The same kneeboard
agrees with every DCS tower frequency in `frequencies.json`.
