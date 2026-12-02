# Airfield files for the spoken ATC

Each `*.json` here describes one airfield for the military ATC in
`bfdb/src/milatc` (`airport.rs`, `FieldFile`). A file holds:

- `runways`: one entry per runway end (`name`, `pair`, threshold lat/lon,
  true heading, length, width).
- `nodes` and `edges`: the taxi network. An edge carries its taxiway name, or
  `runway` if it lies on a runway.
- `holds`: hold-short points. Each has the node it sits on, the runway pair,
  the taxiway, the nearer end and its distance from that end's threshold.
- `ramps`: the places a pilot calls from (apron centres, or groups of stands).
- Optional `positions` (frequencies), `runwayUse`, `departure` and `arrival`.

Serde ignores keys it does not know, so `source` and `elevFt` are only notes.

`andersen.json` is the training range's field. Every other file is a campaign
airfield (Levant Ablaze and Red Storm Rising). The campaign picks a file with
`Airport::is_named`, which matches the DCS airbase name or the objective name
either way round (equal, or one contains the other). It overrides the file's
callsign and frequencies with its own, so campaign files carry no `positions`.

`departure` and `arrival` come from the file. If a file leaves them out, the
range's defaults apply ("the range complex", a 2,100 ft pattern). The generated
files set their own from the field elevation:

- clearance limit: "the operating area"
- initial altitude: elevation + 3,000 ft, rounded up to 1,000
- pattern: elevation + 1,500 ft, rounded up to 100
- approach: elevation + 2,500 ft, rounded up to 500

The data is © OpenStreetMap contributors (ODbL), fetched from the Overpass
API. Ramps marked as such in the tables below come from DCS's own parking
spots instead.

## Regenerating a file

```
python scripts/atc_field_from_osm.py --name "<DCS airbase>" --callsign "<objective>" \
    --bbox S,W,N,E --out bfdb/data/atc/<file>.json --campaign --prune --snap 15 \
    --elev-ft <DCS elevation> --runways 05/23 [--icao XXXX] [--rename 03=04,21=22] \
    [--ref <way id>=06/24] [--ramp NAME=LAT,LON ...]
```

The flags:

- `--campaign`: writes no frequencies and adds the elevation-based
  departure/arrival.
- `--prune`: keeps only the parts of the taxi network that reach a hold.
- `--snap 15`: joins dead-end taxiway nodes to an edge within 15 m, which
  bridges OSM's small gaps.
- `--runways`: keeps only the strips DCS has.
- `--rename`: gives the ends DCS's names.
- `--ref`: names an OSM runway way that has no `ref` tag.
- `--ramp`: adds a ramp. Use it where OSM has no apron.
- `--icao`: defaults to the OSM aerodrome's `icao` tag.
- `--save-osm`: keeps the raw Overpass reply.

Rebuilding over an existing file keeps its `positions`, `runwayUse`,
`departure`, `arrival` and `ramps`, so hand edits to those survive. Delete the
file first to get a fresh build.

Then check the result:

```
python scripts/check_atc_fields.py          # table; exits 1 on a FAIL
cargo test -p bfdb --locked airport         # every_airfield_file_loads_and_routes
```

The checker fails a file if any of these hold:

- a runway end lacks its partner
- the headings are not opposite, or the length does not match
- there are no holds
- there are no ramps
- the first ramp cannot taxi to any hold that `route_to_runway` would use

It warns for runway ends no hold serves, ramps off the network, and two files
answering to the same name. The Rust test loads every file and routes from the
first ramp to some runway.

The exact inputs used for each file are in the last table.

## Fields

"(ident)" marks an OurAirports or DCS identifier that is not a real ICAO code
(Syria's OS##, Jordan's OJ38, Lebanon's Z19O). "(DCS)" marks a code taken from
the DCS chart. "Runways" lists only the strips DCS has, named as DCS names
them.

### Levant Ablaze (Syria)

| Field (callsign) | DCS airbase | ICAO | File | Runways | Holds | Ramps | Caveats |
|---|---|---|---|---|---|---|---|
| Adana Sakirpasa | Adana Sakirpasa | LTAF | `adana_sakirpasa.json` | 05/23 | 6 | 7 | - |
| Akrotiri | Akrotiri | LCRA | `akrotiri.json` | 10/28 | 5 | 14 | - |
| Ben Gurion | Ben Gurion | LLBG | `ben_gurion.json` | 03/21, 08/26, 12/30 | 37 | 17 | - |
| Chukurova | Chukurova | LTDB | `chukurova.json` | 03L/21R, 03R/21L | 12 | 2 | - |
| Diyarbakir | Diyarbakir | LTCC | `diyarbakir.json` | 16L/34R, 16R/34L | 14 | 6 | - |
| Ercan | Ercan | LCEN | `ercan.json` | 11/29 | 9 | 3 | OSM 11R/29L called 11/29 as DCS has it; OSM runway 16/34 at 164° not in DCS: left out; OSM runway 11L/29R at 112° not in DCS: left out |
| Gaziantep | Gaziantep | LTAJ | `gaziantep.json` | 10/28 | 6 | 2 | - |
| Gazipasa | Gazipasa | LTFG | `gazipasa.json` | 08/26 | 4 | 1 | DCS parking spots a median 109 m from the network (it covers part of the field) |
| Gecitkale | Gecitkale | LCGK | `gecitkale.json` | 09/27 | 6 | 1 | - |
| Haifa | Haifa | LLHA | `haifa.json` | 16/34 | 7 | 7 | - |
| Hatay | Hatay | LTDA | `hatay.json` | 04/22 | 4 | 1 | - |
| Hatzor | Hatzor | LLHS | `hatzor.json` | 05/23, 11L/29R, 11R/29L | 22 | 12 | OSM has no apron or stand: ramps are DCS's parking spots, grouped |
| Kahramanmaras | Kahramanmaras | LTCN | `kahramanmaras.json` | 07/25 | 4 | 2 | - |
| King Abdullah II | King Abdullah II | OJKA | `king_abdullah_ii.json` | 13/31 | 8 | 9 | - |
| King Hussein Air College | King Hussein Air College | OJMF | `king_hussein_air_college.json` | 13/31 | 14 | 3 | - |
| Kiryat Shmona | Kiryat Shmona | LLKS | `kiryat_shmona.json` | 03/21 | 4 | 1 | - |
| Konya | Konya | LTAN | `konya.json` | 01L/19R, 01R/19L | 21 | 12 | - |
| Larnaca | Larnaca | LCLK | `larnaca.json` | 04/22 | 8 | 8 | - |
| Marka | Marka | OJAM | `marka.json` | 06/24 | 8 | 7 | - |
| Megiddo | Megiddo | LLMG | `megiddo.json` | 09/27 | 5 | 4 | OSM has no apron or stand: ramps are DCS's parking spots, grouped |
| Muwaffaq Salti | Muwaffaq Salti | OJMS | `muwaffaq_salti.json` | 08/26, 13/31 | 31 | 10 | - |
| Nevatim | Nevatim | LLNV | `nevatim.json` | 07/25, 08L/26R, 08R/26L | 13 | 15 | OSM runway (no ref) at 77° not in DCS: left out |
| Nicosia | Nicosia | LCNC | `nicosia.json` | 08/26, 14/32 | 14 | 3 | OSM runway with no ref called 08/26 (from its heading) |
| Palmachim | Palmachim | LL59 | `palmachim.json` | 03L/21R, 03R/21L | 15 | 2 | OSM runway 13/31 at 128° not in DCS: left out |
| Paphos | Paphos | LCPH | `paphos.json` | 11/29 | 8 | 4 | - |
| Prince Hassan | Prince Hassan | OJPH | `prince_hassan.json` | 13/31 | 12 | 8 | - |
| Ramat David | Ramat David | LLRD | `ramat_david.json` | 09/27, 11/29, 15/33 | 16 | 1 | - |
| Rosh Pina | Rosh Pina | LLIB | `rosh_pina.json` | 15/33 | 2 | 2 | DCS parking spots a median 167 m from the network (it covers part of the field) |
| Ruwayshid | Ruwayshid | none | `ruwayshid.json` | 09/27 | 10 | 1 | OSM runway with no ref called 09/27 (DCS) |
| Sanliurfa | Sanliurfa | LTCS | `sanliurfa.json` | 04/22 | 3 | 1 | DCS parking spots a median 170 m from the network (it covers part of the field) |
| Tel Nof | Tel Nof | LLEK | `tel_nof.json` | 15L/33R, 15R/33L, 18/36 | 19 | 15 | OSM has no apron or stand: ramps are DCS's parking spots, grouped |
| Teyman | Teyman | LLBS | `teyman.json` | 14/32 | 3 | 1 | DCS parking spots a median 145 m from the network (it covers part of the field) |
| Zarqa | Zarqa | OJ38 (ident) | `zarqa.json` | 10/28 | 3 | 2 | OSM 10L/28R called 10/28 as DCS has it |
| Al Dumayr | Al-Dumayr | OS61 (ident) | `al_dumayr.json` | 06/24 | 10 | 7 | OSM runway with no ref called 06/24 (DCS); OSM runway (no ref) at 64° not in DCS: left out |
| Al Qusayr | Al Qusayr | OS70 | `al_qusayr.json` | 10/28 | 11 | 3 | - |
| An Nasiriyah | An Nasiriyah | OS64 (ident) | `an_nasiriyah.json` | 04/22 | 8 | 1 | OSM runway with no ref called 04/22 (DCS) |
| Bassel Al Assad | Bassel Al-Assad | OSLK | `bassel_al_assad.json` | 17L/35R, 17R/35L | 11 | 5 | - |
| Beirut-Rafic Hariri | Beirut-Rafic Hariri | OLBA | `beirut_rafic_hariri.json` | 03/21, 16/34, 17/35 | 28 | 2 | runway thresholds 312 m off DCS's |
| Deir ez-Zor | Deir ez-Zor | OSDZ | `deir_ez_zor.json` | 10/28 | 4 | 3 | - |
| Hama | Hama | OS58 (ident) | `hama.json` | 09/27 | 6 | 3 | OSM runway with no ref called 09/27 (DCS) |
| H3 | H3 | | `h3.json` | 06/24, 11/29 | 22 | 10 | OSM runways with no ref called 11/29 (DCS) and 06/24 (from its heading); a 7° strip DCS lacks left out |
| H3 Northwest | H3 Northwest | | `h3_northwest.json` | 12/30 | 20 | 1 | OSM runway with no ref called 12/30 (DCS) |
| Jirah | Jirah | OS62 | `jirah.json` | 10/28 | 11 | 2 | OSM runway with no ref called 10/28 (DCS) |
| Khalkhalah | Khalkhalah | OS69 (ident) | `khalkhalah.json` | 07/25, 15/33 | 15 | 21 | OSM runway with no ref called 15/33 (DCS); OSM runway with no ref called 07/25 (from its heading) |
| Kuweires | Kuweires | OS66 (ident) | `kuweires.json` | 10/28 | 13 | 5 | OSM runway with no ref called 10/28 (DCS); OSM has no apron or stand: ramps are DCS's parking spots, grouped |
| Marj Ruhayyil | Marj Ruhayyil | OS63 (ident) | `marj_ruhayyil.json` | 06/24 | 10 | 3 | OSM runway with no ref called 06/24 (DCS); OSM runway (no ref) at 63° not in DCS: left out; DCS parking spots a median 180 m from the network (it covers part of the field) |
| Mezzeh | Mezzeh | OS67 | `mezzeh.json` | 06/24 | 14 | 4 | - |
| Palmyra | Palmyra | OSPR | `palmyra.json` | 08/26 | 5 | 4 | - |
| Qabr as Sitt | Qabr as Sitt | none | `qabr_as_sitt.json` | 05/23 | 11 | 1 | OSM runway with no ref called 05/23 (DCS); OSM has no apron or stand: ramps are DCS's parking spots, grouped |
| Rayak | Rayak | OLRA | `rayak.json` | 04/22 | 7 | 1 | OSM runway with no ref called 04/22 (DCS) |
| Rene Mouawad | Rene Mouawad | OLKA | `rene_mouawad.json` | 06/24 | 5 | 1 | - |
| Shayrat | Shayrat | OS65 (ident) | `shayrat.json` | 11/29 | 11 | 12 | - |
| Taftanaz | Taftanaz | none | `taftanaz.json` | 10/28 | 12 | 2 | OSM runway with no ref called 10/28 (DCS); OSM runway (no ref) at 40° not in DCS: left out; OSM has no apron or stand: ramps are DCS's parking spots, grouped |
| Tiyas | Tiyas | OS72 (ident) | `tiyas.json` | 09/27 | 8 | 7 | OSM runway with no ref called 09/27 (DCS) |
| Wujah Al Hajar | Wujah Al Hajar | Z19O | `wujah_al_hajar.json` | 02/20 | 2 | 1 | OSM runway with no ref called 02/20 (DCS); OSM runway (no ref) at 27° not in DCS: left out |

### Red Storm Rising: Southern Flank (Caucasus)

| Field (callsign) | DCS airbase | ICAO | File | Runways | Holds | Ramps | Caveats |
|---|---|---|---|---|---|---|---|
| Batumi | Batumi | UGSB | `batumi.json` | 12/30 | 4 | 1 | - |
| Kutaisi | Kutaisi | UGKO | `kutaisi.json` | 07/25 | 6 | 2 | - |
| Anapa-Vityazevo | Anapa-Vityazevo | URKA | `anapa_vityazevo.json` | 04/22 | 3 | 1 | OSM 03/21 called 04/22 as DCS has it; runway thresholds 317 m off DCS's |
| Beslan | Beslan | URMO | `beslan.json` | 09/27 | 2 | 1 | - |
| Mineralnye Vody | Mineralnye Vody | URMM | `mineralnye_vody.json` | 11/29 | 10 | 5 | OSM 12/30 called 11/29 as DCS has it; runway thresholds 188 m off DCS's |
| Mozdok | Mozdok | XRMF (DCS) | `mozdok.json` | 08/26 | 2 | 1 | OSM 08L/26R called 08/26 as DCS has it; OSM runway 08R/26L at 90° not in DCS: left out; runway thresholds 296 m off DCS's |
| Nalchik | Nalchik | URMN | `nalchik.json` | 05/23 | 4 | 1 | OSM 06/24 called 05/23 as DCS has it |
| Sochi-Adler | Sochi-Adler | URSS | `sochi_adler.json` | 02/20, 06/24 | 26 | 5 | - |
| Tbilisi-Lochini | Tbilisi-Lochini | UGTB | `tbilisi_lochini.json` | 12R/30L | 4 | 4 | OSM 13R/31L called 12R/30L as DCS has it; OSM runway 14/32 at 140° not in DCS: left out; runway thresholds 199 m off DCS's |

### Gaps the checker warns about

All of these pass, but OSM's taxi network leaves some parts of the field
unjoined:

| File | Gap |
|---|---|
| `bassel_al_assad.json` | holds for 17L/35L reach no ramp |
| `chukurova.json` | holds for 03L/21L reach no ramp |
| `ercan.json` | holds for 29 reach no ramp |
| `gazipasa.json` | holds for 26 reach no ramp |
| `konya.json` | the north and northwest ramps reach no hold |
| `marj_ruhayyil.json` | holds for 06 reach no ramp |
| `marka.json` | Golf Apron reaches no hold; holds for 24 reach no ramp |
| `mezzeh.json` | the southwest ramp reaches no hold |
| `nevatim.json` | no hold serves 08L/26R |
| `nicosia.json` | holds for 08 reach no ramp |
| `palmachim.json` | holds for 03R, 21R and 03L reach no ramp |
| `palmyra.json` | the southwest ramp reaches no hold |
| `sanliurfa.json` | holds for 22 reach no ramp |
| `taftanaz.json` | holds for 28 reach no ramp |
| `tel_nof.json` | no hold serves 15L/33R |

When a ramp cannot reach the holds of the end in use, `route_to_runway` finds
no route and Ground cannot give a taxi route to that end.

## Campaign airfields with no file

All runway fields of both campaigns were tried. FARPs, helipads and carriers
were skipped.

OSM has no usable data for these:

| Field | Campaign | Why |
|---|---|---|
| Eyn Shemer | Levant | OSM has the runway but no taxiways |
| H3 Southwest | Levant | nothing in OSM |
| T2 | Levant | two runways, no taxiways |
| Tabqa | Levant | taxiways but no runway |
| Tha'lah | Levant | taxiways but no runway |
| Kobuleti | RSR | the runway but no taxiways |

These were built and then dropped:

| Field | Campaign | Why |
|---|---|---|
| Aleppo | Levant | Its network joins up only across an OSM runway DCS lacks (09L/27R). Without that runway, the holds near the thresholds cannot be reached, so the Rust route fails. |
| Herzliya | Levant | no holds (no taxiway meets the runway) |
| KingsField | Levant | no holds |
| H4 Emergency | Levant | 4 nodes; DCS parking is 585 m from them |
| Sayqal | Levant | The network covers little of the field; DCS parking is a median 1.8 km away. |
| Minakh | Levant | The network is off the field DCS draws (parking a median 414 m away). |
| Kedem | Levant | The network is off the field DCS draws (parking a median 398 m away). |
| Gudauta | RSR | OSM's runway is 1.4 km from DCS's and has no usable ref. |
| Gelendzhik | RSR | OSM has the rebuilt 01/19, not DCS's 04/22. |
| Senaki-Kolkhi | RSR | no apron, and the runway is 6° off DCS's |
| Vaziani | RSR | no apron, and the thresholds are 371 m off DCS's |
| Sukhumi-Babushara | RSR | thresholds 444 m off DCS's |
| Krasnodar-Center | RSR | thresholds 463 m off DCS's |
| Krasnodar-Pashkovsky | RSR | thresholds 409 m off DCS's |
| Krymsk | RSR | thresholds 646 m off DCS's |
| Maykop-Khanskaya | RSR | OSM's runway is 7° off DCS's, so it is a different strip |

The over-400 m cases are from the Caucasus map's projection: DCS's Caucasus
does not line up with the real world everywhere.

To add one of these, fix OSM or hand-edit a file. Then run the checker and the
test.

## General caveats

- **Runway names are DCS's, not OSM's.** Where they differ, the file uses
  DCS's name (`--rename`). Some differ because the real field was renumbered
  for magnetic drift, for example Anapa 03/21 is 04/22 in DCS and Tbilisi
  13R/31L is 12R/30L. OSM runways with no ref took DCS's name, or a name from
  their heading where DCS's did not fit (Nicosia 08/26, Khalkhalah 07/25).
- **Strips DCS lacks were left out**, such as Ercan 16/34 and 11L/29R, and
  Palmachim 13/31.
- **DCS's own runway names do not always match.** `getRunways` gives one name
  per strip with no L/R (Chukurova "3" and "21"). At some multi-runway Syria
  fields the name is not the strip's designator: Ben Gurion's 29° strip is
  called "30". The files use the designators. The bflib side (`atis.rs`) works
  from DCS's names, so at multi-runway fields it can name an end differently
  from these files.
- **Threshold offsets.** OSM and DCS thresholds differ by up to 317 m at
  Anapa, 312 m at Beirut, 296 m at Mozdok, 199 m at Tbilisi and 188 m at
  Mineralnye Vody. The campaign does not call `Airport::align` for these
  files. The taxi graph is still right against DCS's parking at all of these
  (Beirut's parking is within 15 m).
- **Hold fallback.** When OSM puts no hold near one end, that end gets copies
  of the strip's other holds, measured from its own threshold. Ground then
  sends departures to the far end of a parallel taxiway rather than nowhere.
- **Ramps from DCS parking.** Hatzor, Kuweires, Megiddo, Qabr as Sitt,
  Taftanaz and Tel Nof have no apron in OSM. Their ramps are DCS parking spots
  grouped within 150 m, and named by compass bearing from the field.
- **Unnamed aprons** are named by bearing ("northwest ramp").
- **Idents are not ICAO codes.** OS##, OJ38 and Z19O are identifiers, not
  ICAO codes. Ruwayshid, Qabr as Sitt and Taftanaz have no code at all
  (`icao` is empty).
- **Name matching.** A field takes the file whose `dcsName` is exactly its
  name, and only failing that a loose "contains" match (`is_named`), so H3
  and H3 Northwest each get their own.

## Build inputs per file

Each file was built with `--out bfdb/data/atc/<file>` and these arguments. "(+ its ramps)" means `--ramp` entries taken from DCS parking spots were added too; they are now in the file and are kept on a rebuild.

| File | `--name` | `--callsign` | `--bbox` | other flags |
|---|---|---|---|---|
| `adana_sakirpasa.json` | Adana Sakirpasa | Adana Sakirpasa | `36.9618,35.2520,37.0021,35.3082` | `--campaign --prune --snap 15 --icao LTAF --runways 05/23 --elev-ft 56` |
| `akrotiri.json` | Akrotiri | Akrotiri | `34.5734,32.9584,34.6073,33.0172` | `--campaign --prune --snap 15 --icao LCRA --runways 10/28 --elev-ft 69` |
| `ben_gurion.json` | Ben Gurion | Ben Gurion | `31.9834,34.8514,32.0316,34.9156` | `--campaign --prune --snap 15 --icao LLBG --runways 03/21,12/30,08/26 --elev-ft 96` |
| `chukurova.json` | Chukurova | Chukurova | `36.8651,35.0425,36.9194,35.0982` | `--campaign --prune --snap 15 --icao LTDB --runways 03R/21L,03L/21R --elev-ft 10` |
| `diyarbakir.json` | Diyarbakir | Diyarbakir | `37.8649,40.1757,37.9224,40.2240` | `--campaign --prune --snap 15 --icao LTCC --runways 16R/34L,16L/34R --elev-ft 2211` |
| `ercan.json` | Ercan | Ercan | `35.1314,33.4815,35.1679,33.5435` | `--campaign --prune --snap 15 --icao LCEN --runways 11R/29L --rename 11R=11,29L=29 --elev-ft 380` |
| `gaziantep.json` | Gaziantep | Gaziantep | `36.9312,37.4458,36.9650,37.5109` | `--campaign --prune --snap 15 --icao LTAJ --runways 10/28 --elev-ft 2236` |
| `gazipasa.json` | Gazipasa | Gazipasa | `36.2841,32.2694,36.3138,32.3259` | `--campaign --prune --snap 15 --icao LTFG --runways 08/26 --elev-ft 75` |
| `gecitkale.json` | Gecitkale | Gecitkale | `35.2224,33.6908,35.2496,33.7510` | `--campaign --prune --snap 15 --icao LCGK --runways 09/27 --elev-ft 148` |
| `haifa.json` | Haifa | Haifa | `32.7930,35.0257,32.8284,35.0614` | `--campaign --prune --snap 15 --icao LLHA --runways 16/34 --elev-ft 20` |
| `hatay.json` | Hatay | Hatay | `36.3397,36.2603,36.3850,36.3146` | `--campaign --prune --snap 15 --icao LTDA --runways 04/22 --elev-ft 228` |
| `hatzor.json` | Hatzor | Hatzor | `31.7409,34.6996,31.7799,34.7614` | `--campaign --prune --snap 15 --icao LLHS --runways 05/23,11R/29L,11L/29R --elev-ft 110` (+ its ramps) |
| `kahramanmaras.json` | Kahramanmaras | Kahramanmaras | `37.5229,36.9255,37.5541,36.9793` | `--campaign --prune --snap 15 --icao LTCN --runways 07/25 --elev-ft 1571` |
| `king_abdullah_ii.json` | King Abdullah II | King Abdullah II | `31.9858,36.1991,32.0253,36.2482` | `--campaign --prune --snap 15 --icao OJKA --runways 13/31 --elev-ft 2297` |
| `king_hussein_air_college.json` | King Hussein Air College | King Hussein Air College | `32.3355,36.2333,32.3779,36.2864` | `--campaign --prune --snap 15 --icao OJMF --runways 13/31 --elev-ft 2205` |
| `kiryat_shmona.json` | Kiryat Shmona | Kiryat Shmona | `33.1987,35.5766,33.2329,35.6151` | `--campaign --prune --snap 15 --icao LLKS --runways 03/21 --elev-ft 345` |
| `konya.json` | Konya | Konya | `37.9517,32.5373,38.0044,32.5834` | `--campaign --prune --snap 15 --icao LTAN --runways 01L/19R,01R/19L --elev-ft 3407` |
| `larnaca.json` | Larnaca | Larnaca | `34.8519,33.5974,34.8944,33.6491` | `--campaign --prune --snap 15 --icao LCLK --runways 04/22 --elev-ft 16` |
| `marka.json` | Marka | Marka | `31.9530,35.9607,31.9925,36.0228` | `--campaign --prune --snap 15 --icao OJAM --runways 06/24 --elev-ft 2495` |
| `megiddo.json` | Megiddo | Megiddo | `32.5834,35.2042,32.6108,35.2560` | `--campaign --prune --snap 15 --icao LLMG --runways 09/27 --elev-ft 180` (+ its ramps) |
| `muwaffaq_salti.json` | Muwaffaq Salti | Muwaffaq Salti | `31.8023,36.7508,31.8536,36.8089` | `--campaign --prune --snap 15 --icao OJMS --runways 13/31,08/26 --elev-ft 1636` |
| `nevatim.json` | Nevatim | Nevatim | `31.1737,34.9728,31.2280,35.0548` | `--campaign --prune --snap 15 --icao LLNV --runways 08L/26R,08R/26L,07/25 --elev-ft 1378` |
| `nicosia.json` | Nicosia | Nicosia | `35.1305,33.2457,35.1749,33.3044` | `--campaign --prune --snap 15 --icao LCNC --runways 08/26,14/32 --ref 1354655673=08/26 --elev-ft 689` |
| `palmachim.json` | Palmachim | Palmachim | `31.8789,34.6702,31.9243,34.7137` | `--campaign --prune --snap 15 --icao LL59 --runways 03L/21R,03R/21L --elev-ft 45` |
| `paphos.json` | Paphos | Paphos | `34.7007,32.4553,34.7356,32.5143` | `--campaign --prune --snap 15 --icao LCPH --runways 11/29 --elev-ft 85` |
| `prince_hassan.json` | Prince Hassan | Prince Hassan | `32.1389,37.1221,32.1826,37.1767` | `--campaign --prune --snap 15 --icao OJPH --runways 13/31 --elev-ft 2165` |
| `ramat_david.json` | Ramat David | Ramat David | `32.6426,35.1467,32.6884,35.2073` | `--campaign --prune --snap 15 --icao LLRD --runways 15/33,11/29,09/27 --elev-ft 128` |
| `rosh_pina.json` | Rosh Pina | Rosh Pina | `32.9659,35.5525,32.9994,35.5890` | `--campaign --prune --snap 15 --icao LLIB --runways 15/33 --elev-ft 869` |
| `ruwayshid.json` | Ruwayshid | Ruwayshid | `32.3905,39.1028,32.4195,39.1582` | `--campaign --prune --snap 15 --runways 09/27 --ref 289333542=09/27 --elev-ft 2977` |
| `sanliurfa.json` | Sanliurfa | Sanliurfa | `37.4220,38.8672,37.4741,38.9296` | `--campaign --prune --snap 15 --icao LTCS --runways 04/22 --elev-ft 2703` |
| `tel_nof.json` | Tel Nof | Tel Nof | `31.8130,34.8015,31.8604,34.8541` | `--campaign --prune --snap 15 --icao LLEK --runways 15R/33L,15L/33R,18/36 --elev-ft 180` (+ its ramps) |
| `teyman.json` | Teyman | Teyman | `31.2703,34.7036,31.3036,34.7420` | `--campaign --prune --snap 15 --icao LLBS --runways 14/32 --elev-ft 574` |
| `zarqa.json` | Zarqa | Zarqa | `32.0100,36.1186,32.0415,36.1688` | `--campaign --prune --snap 15 --icao OJ38 --runways 10L/28R --rename 10L=10,28R=28 --elev-ft 2139` |
| `al_dumayr.json` | Al-Dumayr | Al Dumayr | `33.5905,36.7188,33.6289,36.7794` | `--campaign --prune --snap 15 --icao OS61 --runways 06/24 --ref 30303602=06/24 --elev-ft 2067` |
| `al_qusayr.json` | Al Qusayr | Al Qusayr | `34.5536,36.5411,34.5849,36.6018` | `--campaign --prune --snap 15 --icao OS70 --runways 10/28 --elev-ft 1729` |
| `an_nasiriyah.json` | An Nasiriyah | An Nasiriyah | `33.8970,36.8403,33.9403,36.8913` | `--campaign --prune --snap 15 --icao OS64 --runways 04/22 --ref 102584197=04/22 --elev-ft 2737` |
| `bassel_al_assad.json` | Bassel Al-Assad | Bassel Al Assad | `35.3784,35.9312,35.4263,35.9674` | `--campaign --prune --snap 15 --icao OSLK --runways 17L/35R,17R/35L --elev-ft 94` |
| `beirut_rafic_hariri.json` | Beirut-Rafic Hariri | Beirut-Rafic Hariri | `33.7898,35.4633,33.8543,35.5137` | `--campaign --prune --snap 15 --icao OLBA --runways 16/34,03/21,17/35 --elev-ft 39` |
| `deir_ez_zor.json` | Deir ez-Zor | Deir ez-Zor | `35.2676,40.1448,35.3033,40.2073` | `--campaign --prune --snap 15 --icao OSDZ --runways 10/28 --elev-ft 693` |
| `hama.json` | Hama | Hama | `35.1029,36.6828,35.1332,36.7420` | `--campaign --prune --snap 15 --icao OS58 --runways 09/27 --ref 94912456=09/27 --elev-ft 984` |
| `h3.json` | H3 | H3 | `32.9040,39.7164,32.9542,39.7769` | `--campaign --prune --snap 15 --runways 11/29,06/24 --ref 130650777=11/29,130650770=06/24 --elev-ft 2556` |
| `h3_northwest.json` | H3 Northwest | H3 Northwest | `33.0571,39.5703,33.0948,39.6229` | `--campaign --prune --snap 15 --runways 12/30 --ref 130650776=12/30 --elev-ft 2575` |
| `jirah.json` | Jirah | Jirah | `36.0811,37.9042,36.1126,37.9689` | `--campaign --prune --snap 15 --icao OS62 --runways 10/28 --ref 23015723=10/28 --elev-ft 1158` |
| `khalkhalah.json` | Khalkhalah | Khalkhalah | `33.0497,36.5183,33.1017,36.6014` | `--campaign --prune --snap 15 --icao OS69 --runways 15/33,07/25 --ref 104386562=15/33,24896869=07/25 --elev-ft 2323` |
| `kuweires.json` | Kuweires | Kuweires | `36.1724,37.5537,36.2026,37.6093` | `--campaign --prune --snap 15 --icao OS66 --runways 10/28 --ref 131119074=10/28 --elev-ft 1186` (+ its ramps) |
| `marj_ruhayyil.json` | Marj Ruhayyil | Marj Ruhayyil | `33.2704,36.4283,33.3071,36.4825` | `--campaign --prune --snap 15 --icao OS63 --runways 06/24 --ref 95678643=06/24 --elev-ft 2161` |
| `mezzeh.json` | Mezzeh | Mezzeh | `33.4591,36.1974,33.4964,36.2511` | `--campaign --prune --snap 15 --icao OS67 --runways 06/24 --elev-ft 2362` |
| `palmyra.json` | Palmyra | Palmyra | `34.5425,38.2854,34.5721,38.3482` | `--campaign --prune --snap 15 --icao OSPR --runways 08/26 --elev-ft 1293` |
| `qabr_as_sitt.json` | Qabr as Sitt | Qabr as Sitt | `33.4449,36.3409,33.4726,36.3746` | `--campaign --prune --snap 15 --runways 05/23 --ref 156472017=05/23 --elev-ft 2134` (+ its ramps) |
| `rayak.json` | Rayak | Rayak | `33.8292,35.9609,33.8730,36.0137` | `--campaign --prune --snap 15 --icao OLRA --runways 04/22 --ref 23880576=04/22 --elev-ft 2975` |
| `rene_mouawad.json` | Rene Mouawad | Rene Mouawad | `34.5702,35.9825,34.6084,36.0404` | `--campaign --prune --snap 15 --icao OLKA --runways 06/24 --elev-ft 16` |
| `shayrat.json` | Shayrat | Shayrat | `34.4725,36.8780,34.5079,36.9372` | `--campaign --prune --snap 15 --icao OS65 --runways 11/29 --elev-ft 2638` |
| `taftanaz.json` | Taftanaz | Taftanaz | `35.9600,36.7603,35.9882,36.8026` | `--campaign --prune --snap 15 --runways 10/28 --ref 102589057=10/28 --elev-ft 1020` (+ its ramps) |
| `tiyas.json` | Tiyas | Tiyas | `34.5090,37.5981,34.5363,37.6621` | `--campaign --prune --snap 15 --icao OS72 --runways 09/27 --ref 1453274210=09/27 --elev-ft 1798` |
| `wujah_al_hajar.json` | Wujah Al Hajar | Wujah Al Hajar | `34.2621,35.6602,34.3006,35.7000` | `--campaign --prune --snap 15 --icao Z19O --runways 02/20 --ref 27010706=02/20 --elev-ft 651` |
| `batumi.json` | Batumi | Batumi | `41.5796,41.5596,41.6391,41.6416` | `--campaign --prune --snap 15 --icao UGSB --runways 12/30 --elev-ft 33` |
| `kutaisi.json` | Kutaisi | Kutaisi | `42.1532,42.4362,42.2020,42.5263` | `--campaign --prune --snap 15 --icao UGKO --runways 07/25 --elev-ft 148` |
| `anapa_vityazevo.json` | Anapa-Vityazevo | Anapa-Vityazevo | `44.9732,37.3032,45.0367,37.3925` | `--campaign --prune --snap 15 --icao URKA --runways 03/21 --rename 03=04,21=22 --elev-ft 148` |
| `beslan.json` | Beslan | Beslan | `43.1805,44.5571,43.2308,44.6544` | `--campaign --prune --snap 15 --icao URMO --runways 09/27 --elev-ft 1771` |
| `mineralnye_vody.json` | Mineralnye Vody | Mineralnye Vody | `44.1957,43.0285,44.2601,43.1338` | `--campaign --prune --snap 15 --icao URMM --runways 12/30 --rename 12=11,30=29 --elev-ft 1050` |
| `mozdok.json` | Mozdok | Mozdok | `43.7691,44.5520,43.8144,44.6524` | `--campaign --prune --snap 15 --icao XRMF --runways 08L/26R --rename 08L=08,26R=26 --elev-ft 508` |
| `nalchik.json` | Nalchik | Nalchik | `43.4869,43.5931,43.5412,43.6800` | `--campaign --prune --snap 15 --icao URMN --runways 06/24 --rename 06=05,24=23 --elev-ft 1410` |
| `sochi_adler.json` | Sochi-Adler | Sochi-Adler | `43.4165,39.8929,43.4724,39.9899` | `--campaign --prune --snap 15 --icao URSS --runways 06/24,02/20 --elev-ft 98` |
| `tbilisi_lochini.json` | Tbilisi-Lochini | Tbilisi-Lochini | `41.6365,44.9127,41.7001,44.9968` | `--campaign --prune --snap 15 --icao UGTB --runways 13R/31L --rename 13R=12R,31L=30L --elev-ft 1539` |
