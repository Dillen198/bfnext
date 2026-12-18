# Germany '91: the Central Front under Gulf War rules

A Fowl Engine campaign on the **Cold War Germany** map (DCS theatre
`GermanyCW`), with the kit held to **1991**, the year of Desert Storm. This
is what players asked for: the Cold War Germany map with a Gulf War ruleset.

Status: **design** (3 December 2026). No mission or config yet. Ready:

- the era block ([`era_1991.json`](era_1991.json));
- the story ([`germany91.story.json`](germany91.story.json), section 3);
- the map's magnetic variation in the engine (`bflib/src/atis.rs`).

Both files load in the engine's own config check.

Decided with the owner on 3 December 2026:

| | |
|---|---|
| Sides | **NATO (Blue) against the Warsaw Pact (Red)**, 1991. The setting is an alternate history (section 3) |
| Rules | **Every aircraft may fly. Weapons are held to 1991**: only what was in service in Desert Storm (section 2) |
| Format | **A Levant-style PvP campaign with a story**: objectives, logistics, AI ground war, rounds, war will and story events, as on Levant |

---

## 1. The map

The installed map has **247 airbases: 139 fixed-wing fields and 108
helipads** (one taxiway graph each in `AirfieldsTaxiways`; the dashboard's
scope list has 227 and lacks Ahlhorn, Stuttgart, Lahr, Baden-Söllingen and the
French, Danish and Polish fields). Which side a field starts on is the
inner-German border itself (`tools/border.py` in the build, read off the
towns on either side of it), not `bfdb/src/geo.rs`'s eight-point outline:

| | Fixed-wing fields | Notes |
|---|---|---|
| West Germany | 69 | Every USAF, RAF, Luftwaffe and Canadian base from Kiel to Lahr |
| East Germany | 53 | Soviet (WGF) and NVA bases; Tegel, Gatow and Tempelhof are NATO's (West Berlin) |
| Denmark | 5 | NATO: Kastrup, Værløse, Avnø, Lolland-Falster, Bornholm |
| France | 2 | NATO: Phalsbourg, Strasbourg-Entzheim |
| Poland | 6 | The Pact: Szczecin-Goleniów, Chojna, Kluczewo, Kołobrzeg-Bagicz, Makowice, Śniatowo |
| Sweden | 4 | Neutral, left out: Malmö (Sturup), Revinge, Tagra, Sjöbo |

The border is the front line, as on Levant. Every objective and SAM site
starts on its own side's ground; the build fails if one does not.

### Fronts

| Front | NATO | Warsaw Pact |
|---|---|---|
| **North German Plain** (Hamburg, Lüneburg Heath) | Hamburg, Lübeck, Lüneburg, Uelzen, Fassberg, Celle, Kiel (naval) | Schwerin, Parchim, Pinnow, Wismar, Rostock (naval), Laage |
| **Hannover–Magdeburg corridor** (Helmstedt–Marienborn) | Hannover, Braunschweig, Wolfsburg, Wunstorf, Bückeburg, Hildesheim | Magdeburg, Gardelegen, Stendal, Mahlwinkel, Cochstedt, Grosse Wiese |
| **Fulda Gap** | Fulda, Fritzlar, Kassel, Gelnhausen, Haina | Erfurt (Bindersleben), Obermehler Schlotheim, Allstedt |
| **Hof corridor and the south** | Schweinfurt, Giebelstadt | Leipzig, Merseburg, Brandis, Zöllschen |
| **The rear** | Frankfurt/Rhein-Main, Ramstein, Sembach, Hahn, Bitburg, Spangdahlem, Büchel, Nörvenich, Cologne, Gütersloh, Zweibrücken | Wittstock, Neuruppin, Templin, Finow, Werneuchen, Altes Lager, Zerbst, Sperenberg, Brand, Falkenberg, Holzdorf, Marxwalde, Peenemünde, Damgarten, Neubrandenburg |

### Order of battle (built 3 December 2026)

**The full map: 172 objectives, 86 a side.** Every airfield on the map is an
objective (the owner's call, 3 December 2026), so this is bigger than Levant
(104). The build generates it (`tools/build_oob.py` writes `oob1991.py`).

- **Airbases:** 132 (NATO 76, the Pact 56). Garrison size follows the field:
  a military base within 75 km of the border is `ab_hv`, any other military
  base or big airport `ab`, a club strip or small civil field `ab_lt` (a
  supply dump, a gun and a platoon). Left out: Heidelberg (inside CENTAG HQ's
  zone), Hockenheim (inside Herrenteich's), Landstuhl (its zone would hold a
  helipad: the engine refuses a zone with two airbases) and the four Swedish
  fields.
- **FOBs:** NATO has one, `Point Alpha` on the pad over the Fulda Gap. The
  Pact has 21 on GDR helipads (border-troop, army and radar pads from
  Grevesmühlen to Jena), which evens the count NATO's extra airfields give it.
- **Logistics hubs:** NATO has `Hamburg Port`, `Kassel` and `Mannheim`. The
  Pact has `Magdeburg`, `Leipzig` and `East Berlin`. None of them shares a
  name with an airfield.
- **Factories:** NATO has `Wolfsburg` (VW), `Salzgitter` (steel) and
  `Ludwigshafen` (chemicals). The Pact has `Leuna` (chemicals and fuel),
  `Schwedt Refinery` (PCK) and `Bitterfeld`. All are on the map's town list.
- **Command centres:** one a side. NATO's is `CENTAG HQ` at Heidelberg. The
  Pact's is `Wunsdorf HQ` at Wünsdorf, the Western Group of Forces' HQ by
  Sperenberg.
- **Names in code font are the ones the story uses.** The mission must use
  them exactly, or the story events never fire.
- **Naval bases and fleets:** `Bremerhaven Port` for NATO (where REFORGER's
  ships land; Kiel is an airfield objective) and `Rostock` for the Pact.
  NATO's carrier group (`North Sea Fleet`: Forrestal, two Ticonderogas, three
  Perrys) sits in the German Bight east of Heligoland, the Pact's (`Baltic
  Fleet`: a Slava, two Krivaks, a Grisha, an oiler) in the Mecklenburg Bight
  off Wismar.

**West Berlin is a NATO pocket** (decided 3 December 2026): Tegel, Gatow and
Tempelhof start NATO's, 150 km inside the East with no road in. No logistics
hub serves them: they live on what is flown in. The border check has an
exception for them.

---

## 2. The rules: 1991

The weapon rules come from a database, not a hand-kept list.
[`scripts/weapondb/`](../../../scripts/weapondb/) builds every DCS weapon,
pylon store and aircraft from the
[DCS Lua datamine](https://github.com/Quaggles/dcs-lua-datamine), release
**2.9.32.30490** (the current DCS), into `data/weapondb-baseline.json`.
`data/weapon_service.json` gives each weapon the date it entered service.
[`era_1991.rules.json`](era_1991.rules.json) says what this campaign wants:

- cut-off **February 1991** (Desert Storm): anything in service later is banned;
- three stand-ins allowed, because DCS has only the later variant:
  AGM-88C (for the A/B HARM), AGM-114K (for the 114A/C Hellfire) and Kh-58U
  (for the Kh-58);
- the MiG-21's RN-24 and RN-28 nuclear bombs always banned.

`python scripts/weapondb/era_bans.py "miz/Scenarios/Germany 91/era_1991.rules.json"`
writes [`era_1991.json`](era_1991.json), the config's `era` block, and
[`era_1991.report.md`](era_1991.report.md), which lists what every aircraft
keeps and loses. Do not edit either by hand: change the rules or a service
date and run it again.

**The result:** 60 banned weapon types (55 of them loadable by a flyable
aircraft), each banned by its exact DCS type (`=AIM_120` bans the AIM-120B
and not the AIM-120C, which has its own entry). Exact entries are new in the
engine (`EraCfg::banned`, `bfprotocols/src/cfg/campaign.rs`); the older
substring entries still work. Enforcement is as on Red Storm:

- a player who takes off with a banned weapon has `banned_weapon_land_secs`
  (300) to land;
- firing a banned weapon destroys the aircraft.

**Pods:** DCS does not report targeting pods as ammo, so the engine cannot
ban them. The report lists 10 pod stores (LITENING, Sniper, ATFLIR, the HTS,
the Longbow radar, the Su-25T's Mercury and Fantasmagoria, the JF-17's pods)
for the warehouse build to set to zero. LANTIRN, Pave Spike and TARPS stay.

**Airframes: all of them.** The owner's call: every aircraft may fly, and
only weapons are restricted. The era's aircraft list is empty, which the
engine reads as "no slot restriction" (`bflib/src/db/player.rs`, the
`EraRestricted` check). From the report:

| Aircraft | Keeps | Loses |
|---|---|---|
| F-16C | AIM-7 and AIM-9L/M, HARM, Maverick D/G, Paveway II and GBU-24 | AIM-120B/C, AIM-9X, JSOW, Maverick H/K, CBU-97/103/105, JDAM, Sniper, HTS |
| F/A-18C | AIM-7, AIM-9L/M, HARM, Harpoon, SLAM (84E), Walleye, Maverick E/F, Paveways, TALD | AIM-120, AIM-9X, JSOW, SLAM-ER, Enhanced Paveway, JDAM, LITENING, ATFLIR |
| F-15C | AIM-7 and AIM-9 | AIM-120B/C |
| F-15E | AIM-7, AIM-9, Paveways | AIM-120, JSOW, CBU-97, JDAM |
| A-10C / A-10C II | Maverick D/G, GBU-10/12, AIM-9 | Maverick H/K/L, CBU-97/103/105, JDAM, APKWS, LITENING |
| AV-8B | Sidearm, Maverick E/F, GBU-12/16, AIM-9 | Maverick L, JDAM, APKWS, LITENING |
| AH-64D | AGM-114K (as the 1991 Hellfire), rockets, gun | AGM-114L; the BLK.II's Longbow radar |
| F-14A/B, F-4E, Mirage 2000C, Mirage F1 | everything | nothing (the F-14B(U) loses its JDAM and Enhanced Paveway) |
| MiG-29S, J-11A | R-27, R-73 | R-77, S-8OFP2 |
| Su-27 | everything but the S-8OFP2 | S-8OFP2 |
| Su-25T | Kh-25ML/MP, Kh-29, Kh-58U, KAB-500Kr, S-25L, R-73 | Vikhr, Kh-25MPU, S-8OFP2, its Mercury and ELINT pods |
| Ka-50 | Kh-25ML, rockets, gun | Vikhr, S-8OFP2 |
| JF-17 | GBU-10/12/16, unguided bombs, gun | every Chinese missile and guided bomb, the 90 mm rockets, its pods |
| AJS37 | everything but the BK90 | BK90 / DWS39 |

The pod-dependent jets (A-10C, F-16C, the Chinese jets, Ka-50) lose most of
their precision weapons; the era-correct ones lose almost nothing.

**On the dashboard:** the new ARMORY page (`/armory`, public) shows every
airframe and its weapons, banned or allowed, from bfdb's `/api/weapondb` and
`/api/era`. bfdb resolves the ban list with the engine's own matching, so
the page shows what bflib enforces.

**Other modern defaults to turn off or replace** (as in Red Storm's
DESIGN.md section 5):

- `modern_war.ew` (GPS jamming);
- rail with ES44AH locomotives;
- Iskander/ATACMS raids;
- Type 093 and Arleigh Burke IIa hunters;
- modern civil traffic.

Set `harm_codes` to AGM-88, Kh-58 and Kh-25MP only.

**Ground forces and air defence, 1991 types only:**

- **NATO:** M1A1, Leopard 1 and 2 (A4), M2/M3 Bradley, Marder, M113,
  Gepard, Roland, Chaparral, M163, I-Hawk, Patriot, Rapier.
- **Warsaw Pact:** T-80U, T-72B, T-64, BMP-1/2, BTR-80, BRDM-2, ZSU-23-4,
  2S6 Tunguska, SA-8, SA-9, SA-13, SA-15, SA-11, SA-6, SA-3, SA-2,
  S-300PS, SA-5 (the GDR had them).
- **Never:** T-90, BMPT, Pantsir, NASAMS, IRIS-T, M1A2, Leopard 2A6,
  Challenger 2, the Chinese and [CH] packs.
- **AI air:**
  - NATO: E-3A, KC-135, Tornado IDS, F-117A, B-52H.
  - Pact: A-50, Il-78, Su-24M, MiG-23MLD, MiG-27K, MiG-25PD, Tu-22M3.

**Coalitions:**

- **Blue:** USA, UK, West Germany, France, Belgium, Netherlands, Denmark,
  Canada, and CJTF Blue.
- **Red:** USSR, GDR, Poland, Czechoslovakia, and CJTF Red.

Some engine-spawned units are hard-wired to the CJTF countries (Red Storm's
DESIGN.md section 5).

---

## 3. The story

### The setting

September 1991. In this history the East German regime survived 1989, the
Wall still stands, and the hardliners' coup in Moscow in August succeeded.
The new leadership moves on the West while NATO's best units are still
coming home from the Gulf. They bring Desert Storm's tactics and weapons
back to the Central Front: kill the air defence first, then the fuel, then
the armour. The Pact answers with what it always planned: a fast armoured
thrust through the Fulda Gap and across the North German Plain.

The setting is our own. The story borrows nothing from any book or game.

### How it works

[`germany91.story.json`](germany91.story.json) holds 19 events and is built
like Levant's. Every event is set off by something players or the AI do,
never by a clock, and fires once per round. Each one moves war will, cuts
production or stocks, points the AI HQ, opens an action, and pays the pilots
credited. As on Levant and Red Storm, war will moves but never ends a round
(threshold 0, no `EndRound` effects).

| Event | Set off by | What it does |
|---|---|---|
| **The air war** | | |
| The shield cracks | 10 Pact SAM/EWR radars killed in 2 hours | Unlocks NATO's **F-117 Strike** (locked at round start). Red will −2 |
| Wünsdorf goes dark | `Wunsdorf HQ` destroyed | Red will −4, NATO gets intel 60 km round it |
| The Fulcrums are bleeding | 8 MiG-29s killed in 2 hours | Red will −2 |
| The roads west burn | 6 Pact supply columns destroyed in an hour | Red will −2 |
| **The fuel war** | | |
| Leuna burns | `Leuna` destroyed | Red fuel output −25%, Red HQ covers Schwedt |
| Schwedt burns | `Schwedt Refinery` destroyed | Red fuel output −25% |
| The Pact runs dry | Both refineries down, then Red fuel under 30% | Red will −4, rationing message |
| Rostock closed | `Rostock` naval base destroyed | Red will −3, fuel −10% |
| **NATO's counter-offensive** | | |
| Magdeburg falls | NATO takes `Magdeburg` | Red will −5, 20% of Red's hub fuel lost |
| The road to Berlin | Then NATO takes Altes Lager | Red will −4, Red HQ goes defensive round Wünsdorf and East Berlin |
| **The Pact offensive** | | |
| The Fulda Gap opens | The Pact takes Fulda | Unlocks Red's **Tu-22M3 Attack** (locked at round start). NATO will −3, NATO HQ holds Fritzlar |
| Fritzlar falls | Then the Pact takes Fritzlar | NATO will −4 |
| The Heath is lost | The Pact takes Lüneburg | NATO will −2 |
| Hamburg falls | The Pact takes Hamburg | NATO will −5, equipment output −15% |
| Hannover falls | The Pact takes Hannover | NATO will −5 |
| Wolfsburg hit | `Wolfsburg` destroyed | NATO equipment output −15% |
| CENTAG blinded | `CENTAG HQ` destroyed | NATO will −4, the Pact gets intel 60 km round it |
| Rhein-Main burns | Frankfurt destroyed | NATO will −2, 40% of Frankfurt's fuel lost |
| West Berlin falls | The Pact takes Tempelhof | NATO will −5. Only matters if NATO holds the Berlin pocket |

**The config must define** the two locked actions, `F-117 Strike` (Blue) and
`Tu-22M3 Attack` (Red), or the engine warns and nothing unlocks. The rest of
the action list should be 1991 types too. Levant's has the B-1B, Su-34,
J-11A, JF-17 and Mi-28; use the B-52H, Tornado, F-15C, Su-24M, MiG-29 and
Mi-24 instead.

**On the site, the wiki and the dashboard:** `shared/servers/germany91.ts`
holds the briefing (situation, fronts, orders for both sides, how it ends,
the flying rules) and `shared/servers/germany91Story.ts` the events as the
pages show them. The second is generated; after changing the story, run:

```
python scripts/story_ts.py "miz/Scenarios/Germany 91/germany91.story.json" shared/servers/germany91Story.ts --const GERMANY91_STORY --blue NATO --red "Warsaw Pact"
```

An event's `_when` (the engine ignores it) is how the pages word its
trigger, for the kill-count triggers no sentence can be built from.

**Optional:** a nuclear "last card" like Red Storm's (`NuclearStrike`), on
the 1991 theme of NATO's nuclear threshold. Not done: the era bans the
MiG-21's nuclear bombs, and a last card would sit oddly with that.

---

## 4. Engine and dashboard

| | State |
|---|---|
| ATIS magnetic variation | **Done:** `GermanyCW` → 0° (the 1991 figure; the agonic line ran along the border) |
| bfdb country names, news | `geo.rs` already has East/West Germany and Czechoslovakia |
| News images | Set `news_image_setting` on the bfdb instance (e.g. "1991, the Cold War turned hot on the inner-German border: the North German Plain, the Fulda Gap, pine forest, farm villages and autobahns"), or the generator says "present-day" |
| Campaign ATC | Needs a taxi file per field in `bfdb/data/atc/` (`scripts/atc_field_from_osm.py`). Do the main bases first. Fields without one get no ground control |
| Live weather | Works as is (METAR from the nearest station) |
| Weapon rules on the dashboard | **Done:** the ARMORY page, bfdb `/api/weapondb` and `/api/era` |
| Theme | Its own: the **Iron Curtain** (`curtain`), the inner-German border at night: concrete, steel, wire, the black-and-yellow border posts, stencil type (the owner, 3 December 2026; a green screen and Southern Flank's staff paper were tried and turned down). The site page, the wiki guide and the main dashboard on the `germany91` instance wear it. The dashboard is the main one (bfweb): Southern Flank's own app, bfrsr-web, retires at launch |

---

## 5. The build

Like Southern Flank, generated from scratch from the same donor (the 2008
Caucasus base, its template block moved to a staging area in the Sauerland). The build folder goes outside the repo, in
`Saved Games\DCS\Missions\Vector\germany91\`. It starts as a copy of
`..\redstorm\`'s generators (`build_oob.py`, `airfields.py`, `build_base.py`,
`build_garrisons.py`, `build_sams.py`, `build_warehouse.py`,
`build_options.py`, `build_cfg.py`, `check_cfg.py`, `verify.py`, the probe),
pointed at this map:

1. **Airfields:** done without DCS (`tools/airports.py`): names and
   positions from the taxiway graphs, ids from `radio.lua`, stock missions'
   parking and the helipads' name order. Every fixed-wing field has its id;
   66 helipads have none yet, and the in-DCS dump (`airbase_dump.lua` on the
   `F:\DCS World` install) still has to confirm the inferred ones. Towns come
   from `Mods\terrains\GermanyColdWar\map\towns.lua` (200 places).
2. **OOB:** write the objective list (section 1) and the border check.
3. **Base, garrisons, SAM sites:** 1991 templates per side (section 2).
   The base is built (`build/germany91_base.miz`, 172 objectives).
   **Garrisons** (5 December 2026) are laid out unit by unit
   (`tools/build_garrisons.py` writes `build/garrison_layouts.json`, which
   the config carries; the G zones are removed from the base). They copy
   Southern Flank's hand-built objectives in Red Storm's `RSR_SITES.miz`,
   which `tools/export_rsr_patterns.py` measures into `tools/rsr_patterns.json`:
   - **Airbases and command centres** take Batumi's layout: two gun platoons
     in pairs at both ends of the field on opposite sides, a flak battery
     over the aircraft, a short-range SAM platoon round all four quadrants,
     the medium battery off the runway's middle, a tank platoon across the
     enemy's side and a fuel point. That is about 30 vehicles. The small
     fields (`ab_lt`) get the first gun platoon, the SAM platoon, the tanks
     and the fuel point only.
   - **FOBs** take Ozurgeti's layout, **hubs and naval bases** Batumi port's,
     and **factories** the oil terminal's.
   - **Ships:** the three ports (Hamburg, Bremerhaven, Rostock) get Batumi
     port's warship and transports once the probe has found their water.
   - **Balance:** each side has its own vehicles in the same places. NATO
     has Vulcan, Chaparral, Roland, Gepard and Abrams; the Pact has Shilka,
     Strela-10, Osa, S-60 and T-72B. 1,009 groups: 3,950 NATO and 4,056
     Pact vehicles, counting both sides' versions.
   - **Runways:** an airfield's layout is measured along its runway and
     scaled to its length. The runway comes from DCS (the probe), else from
     the map's ILS and PRMG localizers (`beacons.lua`, exact, 44 fields), else
     a fit to the taxiway graph (88 fields, sometimes on the wrong axis, e.g.
     Fassberg) until the probe runs.
   - **Checks:** every vehicle is inside its objective, off the pavement and
     runway, clear of pads, the sea and its own side's vehicles. After the
     probe it is also on confirmed land, off roads and outside buildings. A
     vehicle that fails moves up to 320 m; 39 found no ground and were left
     out.
   **Hidden SAM sites:** 62 (the Pact 38, NATO 24), built by
   `tools/build_sams.py` into `build/germany91_sams.miz`:
   - **The Pact:**
     - S-200 (SA-5) at Badingen, Rostock and Leipzig;
     - S-300PS by Wuensdorf and Templin;
     - five SA-2 and seven SA-3 sites;
     - five Buk and five Kub regiments;
     - Osa and Strela-10;
     - six P-18/55G6 radars.
   - **NATO:**
     - six Patriot (US, Luftwaffe, Dutch);
     - eleven Hawk (German, US, Dutch, Belgian);
     - Roland and Gepard;
     - three Chaparral;
     - three FPS-117.
   - **Where they stand:** 58 sit where the stock GermanyCW missions put
     their own SAM and radar sites, so the ground is ground DCS has
     accepted. Four stand on dense knots of stock vehicles.
   - **Checks:** every site is on its own side, at least 8 km from the
     border (no NATO site in the Altmark bulge, where `border.py`'s line
     runs too far east), clear of every objective zone and runway, and
     1.5 km from known water.
   - **Waiting for the probe:** eight batteries have no known ground near
     their bases: the RAF Rapiers (Gutersloh, Laarbruch, Bruggen), the
     Roland at Wittmund, Norvenich and Buchel, the Luchow Hawk and the
     Dobraberg radar. Once the probe's `germany_terrain_land.npy` exists,
     `build_sams.py --regenerate` places them.
   - **Editing:** the script does not overwrite the template without
     `--regenerate`, so sites moved in the Mission Editor stay where they
     were put.
4. **Warehouse:** 1991 inventories only (`build/germany91_warehouse.miz`).
   The weapon rows the era bans are zeroed where `wsTypes.lua` names them;
   `build/weapons_to_zero.txt` lists the plugin rows left to zero in the
   Mission Editor. The dynamic spawn templates block every store that
   carries a banned weapon, and the ten pods, pylon by pylon. Both sides
   start with full fuel: the fuel war is the story's.
5. **Options:** 14 September 1991, 06:00, autumn weather. Done.
6. **Config:** done (`GERMANY91_CFG`), and the engine loads it without a
   warning (`check_cfg.py`). It starts from Red Storm's `RGW2008_CFG`
   build, not `LEVANT_CFG`, because the base comes from the same donor and
   its template names match. `era_1991.json` and `germany91.story.json` go
   in as they are. Other changes:
   - The story's two locked actions are defined. `Tu-22M3 Attack` uses a
     new template, `RTU22BOMB` (33 x FAB-500 on NATO runways). The Kh-22
     Backfires stay as the anti-ship raid on the North Sea carrier.
   - Sea lanes: Bremerhaven up the Elbe to Hamburg, and Rostock to Wismar
     and round Ruegen to Peenemuende.
   - Naval patrols: the German Bight, North Frisian waters, the
     Mecklenburg Bight and the Arkona Sea.
   - No Last Stand (section 3).
   - The long- and medium-range SAM sites get a point-defence group that
     stays on when the site's radars go dark: Shilka, Strela, Vulcan,
     Chaparral or Gepard.
7. **Terrain probe** on the F: install, then `verify.py` (it passes on the
   evidence there is now). `tools/make_probe_germany.py` writes
   `tools/probe/bfprobe_germany.lua`:
   - **Run it:** copy it to `Saved Games\DCS\Scripts\Hooks\`, load
     `GERMANY91.miz` and let it run unpaused until `dcs.log` says
     `bfprobe_germany: all done`, then remove the hook. It does nothing on
     other maps.
   - **What it reads:** ground on a 20 m grid over every objective and SAM
     site, and a 250 m grid 25 km round each waiting SAM battery. It also
     lists every runway, airbase and map building.
   - **Afterwards:** `tools/read_probe_germany.py` turns that into
     `germany_*` files in `tools/`. Then run `build_sams.py --regenerate`
     and `rebuild-all.ps1`. The probe replaces the separate airbase dump.

`rebuild-all.ps1` runs it all; `assemble.ps1` writes `GERMANY91.miz`.
Sortie name (working): `GERMANY91`, config `GERMANY91_CFG`.

## 6. Open questions

1. ~~West Berlin: a NATO pocket or Red ground?~~ Decided 3 December 2026: a NATO pocket.
2. ~~Which box, and does it replace a running campaign?~~ Decided 3 December 2026: it replaces Southern Flank 1985 on the second server. See "Launch" below.
3. The campaign's name, for the dashboard and the Discord. "Germany '91" is
   a working title.
4. The stand-ins (AGM-114K, AGM-88C, Kh-58U allowed as their 1991 versions): is that right?
5. The story's setting (section 3): does it work for your players?

## 7. Launch: replacing Southern Flank

Germany '91 takes the second server's slot. At launch, in this order:

1. **bfdb instances file:** add the `germany91` instance (its own id, so
   Southern Flank's rounds and pilot records stay where they are):
   `"theme": "curtain"`, `"brand_name": "Germany '91"`, `"blue_faction": "NATO"`,
   `"red_faction": "the Warsaw Pact"`, optionally `"art"`
   (`deploy/multi-instance.md`). Not `"redstorm"`: that theme sends the
   dashboard to bfrsr-web and writes the war diary in 1985 voices. Set
   Southern Flank's instance `"public": false` once it stops, or remove it.
2. **`shared/servers/profiles.ts`:** drop `upcoming` from Germany '91, and
   remove the Southern Flank profile (its page, guide and tile go with it;
   `bfsite/src/pages/ServerPage.tsx`, `bfwiki/src/servers/guides.ts`). Set
   `instanceId` if the box uses another id than `germany91`, and the
   `browserName` to the server's real name.
3. **bfrsr-web:** retire it. With no profile pointing at it, nothing sends
   viewers there; take the site down, and point its domain at the main
   dashboard (`?instance=germany91`) so old links still land.
4. **The war diary:** set `news_image_setting` on the instance (section 4).
   A 1991 two-voice diary like Red Storm's (NATO wire and Pact communiqué) is
   not built; today it writes the usual wire voice.
