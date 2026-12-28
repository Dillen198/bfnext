# Gulf Ablaze: the modern campaign moves to the Persian Gulf

The campaign that replaces Levant Ablaze on server 1. The players chose it in
two Discord polls that closed on 9 December 2026: the map (**Persian Gulf**,
31%) and the era (**Keep it modern, 2000s-2010s**, 50%).

Status: **first build** (28 December 2026). The mission, config and story exist
and pass every check that runs outside DCS, laid out on a scan of the real
ground. It has been loaded and run in DCS on one PC with nobody playing: the
blockade works and the garrisons stand where planned. **Not yet tried with
players or on the server box.**

Decided with the owner on 28 December 2026:

| | |
|---|---|
| Front | **Coast against coast.** Each side starts on its own shore; nobody holds a bridgehead |
| Size | **90 objectives**, every airfield on the map among them. First set at about 70; the owner lifted that the same day. Levant has 104, and its players reported low server performance |
| Amphibious landings | **After launch.** The campaign goes live on what the engine has |
| Name | **Gulf Ablaze** |

Assumed, not yet confirmed (section 7): the sides stay NATO and the RSII, and
the weapon rules stay Levant's.

## 1. The map

The RSII (Red) holds Iran's shore and islands, NATO (Blue) the Emirates and
Oman. Red holds every island in the Strait except Sir Abu Nuayr.

| | RSII | NATO |
|---|---|---|
| Airbases | 15 | 14 |
| FOBs | 17 | 18 |
| Logistics hubs | 4 | 4 |
| Factories | 5 | 5 |
| Command centres | 2 | 2 |
| Naval bases | 2 | 2 |
| **Total** | **45** | **45** |
| Fleet | RSII Naval Group, south of Lavan and Kish | CVBG, Gulf of Oman |

| Front | RSII | NATO |
|---|---|---|
| **The Strait** | Bandar Abbas Intl, Havadarya, Qeshm Island (airbases); Larak Island, Hormoz Island, Suza, Sarhez (FOBs); Bandar Abbas Naval Base; Tola Industrial City, Fin (hubs); Isin HQ; Sarkhun Gas Plant, Rajaei Port, Gachin (factories) | Khasab, Ras Al Khaimah Intl (airbases); Bukha, Salib, Al Ima, Salhad, Dibba, Ras al Khaimah City, Masafi (FOBs); Al Dhaid (hub) |
| **The islands** | Abu Musa Island, Tunb Island AFB, Tunb Kochak, Sirri Island, Bandar Lengeh (airbases); Basa'idu, Bandar-e-Doulab, Salakh, Kang, Dashte Jayhun (FOBs); Bandar Khamir (factory) | Sir Abu Nuayr, Dubai Intl, Sharjah Intl (airbases); Umm Al Quwain (FOB); Jebel Ali Port (naval base); Port Rashid (factory); Al Awir HQ |
| **The Gulf of Oman** | Bandar-e-Jask (airbase); Jask Naval Base; Seerik, Minab, Dehbarez, Jask North (FOBs) | Fujairah Intl (airbase); Fujairah Port (naval base); Hatta, Shinas, Hansi, Yal Burayk (FOBs); Khalba, Sohar (factories); Falaj al Qabail (hub) |
| **The west** | Kish Intl, Lavan Island (airbases); Gerash (hub); Evaz HQ; Bastak, Dehong, Khonj (FOBs) | |
| **The rear** | Lar, Shiraz Intl, Kerman, Jiroft (airbases); Jahrom (FOB); Darab (factory); Faryab Depot (hub) | Al Minhad, Al Maktoum, Al Dhafra, Al Ain, Abu Dhabi, Al-Bateen, Sas Al Nakheel, Liwa (airbases); Musaffah, Nahel (hubs); Zayed Military City HQ; EMAL Smelter, Margham Gas Plant (factories); Al Madam, Sweihan, Ghantoot, Al Buraimi, Dhafra South, Abu Dhabi West (FOBs) |

Key distances:

| From | To | |
|---|---|---|
| Salib (the tip of Musandam) | Suza (Qeshm) | 54 km |
| Khasab | Suza (Qeshm) | 70 km |
| Umm Al Quwain | Abu Musa | 63 km |
| Abu Musa | Tunb Kochak | 42 km |
| Sir Abu Nuayr | Sirri | 83 km |
| Fujairah | Jask | 160 km |
| Al Minhad | Bandar Abbas | 264 km |

## 2. How it plays

With no land border, **the islands are the front line**. Bases there change
hands by helicopter, C-130 and paratroops, under fighters and SEAD.

- **NATO's way in:** Abu Musa, then the Tunbs and Sirri, then Bandar Lengeh on
  the mainland. Or straight across the Strait from Khasab and Salib to Qeshm.
- **The RSII's way in:** Khasab, cut off at the tip of Musandam, then Ras Al
  Khaimah. Or Sir Abu Nuayr, then the Emirates' coast.
- **Tanks and Combined Arms** have no enemy in reach until one side is ashore.
  From then on there is a land front wherever the landing was.
- **The two sides are not alike.** The RSII's shield is forward, on islands
  that are hard to supply: 14 of its 45 objectives are on islands, 1 of
  NATO's. NATO's bases are joined by road and packed close behind Dubai and
  Abu Dhabi. Tola Industrial City is a hub so that Qeshm feeds itself by road.

### The sea

Drawn and checked against DCS's own land and water map (`tools/oob.py`):

- **Convoy lanes, three a side.** Bandar Abbas to Qeshm and to Abu Musa, Jask
  to Seerik; Jebel Ali to Sir Abu Nuayr and to Ras al Khaimah, Fujairah to
  Khasab round Musandam.
- **Warship patrols, two a side.** The Strait of Hormuz and the Makran coast;
  the Gulf of Oman and the Emirates' coast.
- **The blockade of the Strait** (`modern_war.blockade`), below.
- **Neutral shipping** elsewhere on the map (`air_life.civil_traffic`) and
  **drone-boat raids on warships** (`modern_war.boat_raids`). Both were already
  in the engine; the Levant config in the build folder sets neither.
- **Coastal missiles.** DCS has the Silkworm launcher and its radar; stock
  missions place 176 launchers on this map.

### The blockade

The owner asked for it on 28 December 2026: civilian ships try to pass the
Strait, and the RSII goes for them with anti-ship missiles and motor boats.
New in the engine (`bflib/src/modern_war/blockade.rs`, `BlockadeCfg`); this
map's settings come from `tools/blockade.py` (`build/blockade.json`).

- **The ships.** Tankers and freighters sail a 155 km lane between the Gulf of
  Oman and the Gulf, either way, up to four at once, one about every 25
  minutes. At 23 knots the passage takes 3.6 hours. The first one of a session
  starts part of the way along.
- **Missiles.** A ship within 90 km of a live Silkworm battery is attacked
  about every 25 minutes. The battery is woken and ordered to fire. NATO gets
  the bearing and rough distance from the ship, enough to go looking for it.
- **Motor boats.** Packs of four from Larak, Suza, Salakh, Seerik and Tunb
  Island AFB, about every 30 minutes for each ship, while the RSII holds the
  base. They blow up alongside.
- **What it pays.** A ship that gets through: 500 to NATO's treasury and 50
  points to every NATO player who flew within 40 km of it for 10 minutes. One
  that is sunk: 500 to the RSII's treasury, and 50 points to the RSII player
  who sank it. Sinking your own side's costs 500 points.
- **Opening the Strait.** Four batteries reach the lane: Larak, Qeshm,
  Kuhestak and Mogham. With those dead and the five boat bases taken, the
  Strait is announced open and ships sail twice as often. A rebuilt battery or
  a retaken base closes it again. The change is also sent out with the story
  events, so the war diary can write it up and the Discord bot can post it.
- **The ships fly NATO's flag, not a neutral one.** DCS's AI does not shoot at
  neutral ships. The RSII's warships and any battery already awake will
  therefore engage them on their own as well.
  The lane crosses the RSII's Strait of Hormuz patrol, so that patrol may sink
  most of what sails: watch it in the first test, and move the patrol north if
  so.
- **Seen in DCS on 28 December 2026:** the batteries are ordered to fire and
  every merchant was sunk within about seven minutes, with nobody defending.
  The ships make 14 to 17 knots there, not the 23 they are given, so a whole
  passage would take five to six hours. The numbers are first guesses to tune.
- **In the config:** the Silkworm's radar (`Silkworm_SR`) is classed without a
  SAM tag, or the air-defence network would switch it off.

## 3. The story

In `gulf_ablaze.story.json`, 13 events, written by `tools/gulf_story.py` (change
it there). The setting is ours: the
RSII, checked in the Levant, closes the Strait of Hormuz. As on Levant, every
event is set off by what players or the AI do, fires once a round, and war
will never ends a round (threshold 0, no `EndRound`).

| Event | Set off by |
|---|---|
| The gate opens | NATO takes `Abu Musa Island` |
| The Tunbs fall | NATO takes `Tunb Island AFB` |
| Qeshm ashore | NATO takes `Qeshm Island` |
| The landing | NATO takes `Bandar Lengeh`: the first base on the mainland |
| Bandar Abbas closed | `Bandar Abbas Naval Base` destroyed |
| The shield goes blind | `Isin HQ` destroyed |
| Sarkhun burns | `Sarkhun Gas Plant` destroyed: RSII fuel output down |
| Musandam lost | The RSII takes `Khasab` |
| The Emirates breached | The RSII takes `Ras Al Khaimah Intl` |
| Jebel Ali hit | `Jebel Ali Port` destroyed |
| Magic goes quiet | `Al Awir HQ` destroyed |
| The Strait opens | Not a story event: the engine announces it when every battery and boat base in reach of the lane is gone |
| Convoys on the bottom; NATO's supply cut | Five of a side's supply runs stopped within an hour |

The mission must use these objective names exactly.

## 4. Forces

Levant's, from its build folder (the live server's config may have been edited
since, so compare them first): its garrison types, its
deployables, crates, actions, wingmen and prices (`levant_balance.py`).

- **Garrison air defence:** as on Levant, every base also has its own. The
  make-up of each group is the one Levant uses most (`tools/gulf_garrisons.py`):
  331 groups, 1,607 vehicles at the start (RSII 739, NATO 868), 39 of the groups
  a Buk or Hawk battery at an airfield, hub, naval base or command centre.
- **Where they stand:** 397 of the missions that ship with DCS are on this
  map. `tools/stock_points.json` holds their vehicle, static and ship
  positions: ground DCS already accepts, S-300, Hawk and Patriot sites among
  them.
- **What they protect** (`tools/defend.py`), worked out for each side against
  its own nearest enemy: guns in pairs beside runway ends, helipad, hangars and
  depots, each pair where the least is covered; two thirds of the short-range
  SAMs fanned over the enemy's side; tanks on the roads in, the enemy's side
  first; the battery behind the base. No more than two vehicles within 100 m of
  each other, batteries aside.
- **What they stand on:** only spots DCS itself passed (`make_spots.py`): level
  to 5 degrees, bare land, no road, taxiway or map object under the vehicle.
- **Small islands** (the Tunbs, Abu Musa, Sirri, Larak) take a small garrison:
  there is little ground clear of the runway. No battery.

### Hidden SAM sites

74 (Levant has 89), in `tools/sams.py`: 46 for the RSII, 28 for NATO, early
warning radars included. Each is dark until an aircraft comes near and has no
logistics of its own. **Where they are is not written here, because this repo is
public:** see `SAM_SITES.md` and `build/sams.png` in the build folder.

- **Types follow the region** (the owner asked for this on 28 December 2026).
  NATO has Patriot, Hawk, Pantsir and NASAMS; the RSII has SA-2, SA-3, SA-5,
  SA-6, SA-10, SA-11, SA-15, Hawk and Silkworm. Its SA-11s stand in for Iran's
  Khordad family, which DCS does not have. From general knowledge, not looked up.
- **No SAM reaches an enemy airfield at the start.** The check uses rough ranges
  typed into `sams.py`, not DCS's own figures.
- **The RSII has more, as on Levant** (54 to 35 there).
- **Silkworms wake for aircraft, not ships.** An enemy aircraft within 80 km
  wakes one (`lr_cull_distance`, the launcher is tagged LR), a ship only at
  10 km (`ground_vehicle_cull_distance`). With nobody flying near, ships pass
  unharmed. Never tried as a hidden site in DCS.

## 5. Engine work

| | State |
|---|---|
| **AI ground formations drove across water.** With no road, or a road ending on the near shore, a formation was sent in a straight line whatever lay between. Here that would happen from the start: Salib to Suza is 54 km, inside the AI's 60 km attack range. The AI now skips a target it is refused | **Fixed** in `bflib/src/db/formation.rs` (`plan_path`, `crosses_water`), unit tests pass; not yet seen in DCS |
| **Truck convoys to islands.** The hub sent one by road; it stalled at the shore and was wasted, each time the road reopened | **Fixed** in `bflib/src/db/logistics.rs` (`can_drive`): where only water leads, no truck is sent and aircraft or ships carry it. Unit tests pass; not yet seen in DCS |
| **Blockade of the Strait** (section 2) | **Built**, seen working in DCS on 28 December 2026: missiles and boats attack, two merchants sunk |
| **Ships ran aground or stopped for good.** Four causes, all measured in DCS on 28 December 2026, below | **Fixed** in `bflib/src/sea.rs`, which now plans every ship's course |
| Cargo aircraft to islands without a runway (Larak, Hormoz) | Nothing to do: they deliver by flying over, within 2 km |
| Magnetic variation (`atis.rs`), dashboard terrain, airfields | Already there for Persian Gulf |
| Amphibious landings | After launch |

### Why ships got stuck

DCS ships steer straight at the next waypoint, and three more things stop them:

- **Land.** Every course now goes round it, checked every 150 m.
- **Shallow water.** A ship in water too shallow for her never moves. Of the 21
  types tried, the big warships need more than 13 m and sail in 16 m; the
  supertanker (`Seawise_Giant`) doesn't move even in 26 m; a speedboat goes in
  3 m. The Gulf is shallow: Bandar Abbas has 7 m where the submarines sailed
  from. Ships now keep to 16 m or more, merchants to 35 m, boats to 3 m.
- **An escort ahead of the lead.** DCS keeps each escort on the station she
  spawned on. In a turn the lead brakes for the one ahead, who waits for the
  lead, for ever; new orders don't free them. Both carrier groups did it within
  five minutes. The engine now puts such escorts astern when a group spawns:
  six such groups turned 100 to 180 degrees and none stopped. (Leading them round
  a wide turn was tried too: they circled past the turning points.)

A ship that still stops short is given a new course after five minutes.

One more fault turned up on the way: hunters sent to a point right outside their
own port spawned with no valid position. Such a point is now refused.

Seen in DCS with these fixes, nobody playing: 23 minutes with both carrier
groups, every patrol and Red's submarine at full speed throughout, none ashore
or in shallow water, 550 live units at real-time speed. Planning a long course
holds the game up for up to half a second, once per order. With nobody
defending them, the first four merchants were all sunk within about seven
minutes of sailing.

## 6. The build

In `Saved Games\DCS\Missions\Vector\gulf\`, outside the repo like Levant's.
Sortie `GULF`, mission `GULF.miz`, config `GULF_CFG` (it holds the admins' ids:
never in the repo). `rebuild-all.ps1` makes and checks everything in about 75
seconds. Levant's files are read, never written.

| Step | Tool | State |
|---|---|---|
| Order of battle, SAM sites, blockade | `oob.py`, `sams.py`, `blockade.py` | Done |
| Terrain scan | `make_probe.py`, `read_probe.py` | Run in DCS on 28 December 2026: all 164 areas, 29 airfields, no sea-lane point on land |
| Spot test: can a vehicle stand here? | `make_spots.py` | Run in DCS on 28 December 2026: 465,483 spots at the 90 objectives, 370,058 of them level and clear |
| Base mission: Levant's templates, zones, fleets, helipads, airfields | `gulf_base.py` | Built, on the scan |
| Garrisons, hidden sites | `gulf_garrisons.py`, `defend.py`, `gulf_sams.py` | Built, on the scan and the spot test |
| Warehouse, options, briefing | `gulf_stock.py`, `gulf_briefings.py` | Built |
| Config and story | `gulf_cfg.py`, `gulf_story.py` | Built |
| Checks | `check_cfg.py` (the engine's own loader), `verify.py`, `check_ground.py` (against the scan) | Pass |
| First load in DCS on one PC, nobody playing | | Done 28 December 2026 |
| With players, then the server box | | To do |

What the scan showed:

- **Everything found room.** None of 4,892 positions (both sides' garrisons,
  SAM sites, helipads) is in water, in a building or on a runway.
- **Twelve hidden sites moved** to better ground, two by more than 700 m. Two
  in hills had to bend to fit: each vehicle moved by itself, 200 m at most.
- **The ports are tight.** The Hawk battery at Bandar Abbas Naval Base (once
  NATO holds it) and at Jebel Ali Port is spread among the buildings.
- **Khasab has a road to Ras Al Khaimah**, 105 km.
- **No road for DCS** from any supply hub asked to Fujairah Intl, Port Rashid,
  Abu Dhabi West, Salib and Al Ima (NATO); Havadarya, Lar, Shiraz and Kerman
  (RSII); nor to the islands other than Qeshm. Aircraft and ships supply them.
  Qeshm's hub, Tola Industrial City, has no road to the mainland.

Changes made to `build\gulf_base.miz` in the Mission Editor are kept by the next
build, helipads that were moved among them (`layouts\GULF_TEMPLATE_EDITS.lua`).

### Running the terrain scan again

Needed only if objectives or SAM sites move.

1. Copy `gulf\probe\bfprobe_gulf.lua` to `Saved Games\DCS\Scripts\Hooks\`.
2. Start DCS, load any Persian Gulf mission and leave it running, not paused,
   until `Saved Games\DCS\Logs\dcs.log` has a line with `bfprobe` that ends in
   `all done`. It does nothing on other maps.
3. Quit DCS and delete the copy from `Hooks`.
4. In `gulf\`: `python tools\read_probe.py`, then `.\rebuild-all.ps1`.

### Running the spot test again

Needed when an objective moves (a new scan comes first). The scan cannot see a
quay's edge between its points, and the map gives most buildings no size.

1. `python tools\make_spots.py "<Saved Games>\DCS.gulftest"`.
2. Add the `spots.lua` it writes there to the end of `l10n/DEFAULT/mizinit.lua`
   in the profile's copy of `GULF.miz`, never in the one that is released.
3. `test\start_test.ps1`; wait for `BFSP-DONE` in `dcs.log`, then close DCS.
4. Copy `DCS.gulftest\bfspots_out.txt` to `probe\`, then `.\rebuild-all.ps1`.

### Going live

As Levant did: the running round finishes, and the server switches at a
round's end. The new sortie starts a fresh save.

- **Dashboard:** nothing to do. It reads which mission the server runs, and
  with `GULF` it takes this campaign's name and sides (`runningProfile` in
  `shared/servers/profiles.ts`). The look stays the same. A `brand_name` set
  for the server in bfdb's config still wins, so change or remove one.
- **Site and wiki:** both already have a Gulf Ablaze page, marked "Coming
  soon". On the day, in `profiles.ts`: give `gulf` the line `instanceId: 'vs1'`,
  drop its `upcoming`, take the `syria` entry out, and with it Levant's guide
  in `bfwiki/src/servers/guides.ts` and its page. Also the words "over Syria" in
  `bfsite/index.html` and `bfsite/src/pages/HomePage.tsx`, and the server's
  `label` in bfdb's config.
- **Discord bot:** `metar_station: OMDB` for BFWeather, `news_image_setting` if
  one is set, and `story_channel` for turning points and the Strait opening or
  closing (off until set). Needs Manager 0.3.12 or later on the box.

## 7. Open questions

1. **Sides:** keep NATO and the RSII?
2. **Weapons:** the poll says 2000s-2010s. Levant has no weapon bans and
   fields a few newer ground types. Keep its rules, or hold to 2019?

Answered on 28 December 2026: the dashboard, site and wiki **keep the current
(desert) look** for this campaign. A round is won **at 95% of the map, or ends
after 28 days**, as on Levant.
