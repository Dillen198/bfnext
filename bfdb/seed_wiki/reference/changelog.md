# Changelog

What changed for players, newest first. Current version: **v3.27**. Each update
gets the next number. Below v2.0 is the list of what this engine does
differently from stock Fowl Engine. Where an entry gives a campaign number, it
is read from the server selected at the top of the page; where a later entry or
a linked page says otherwise, the later one is right.

## v3.27 — December 28, 2026

**ATC Tower on the field's own frequencies**
- A field's Tower answers on the field's DCS tower frequencies, VHF and UHF,
  the same "Tower Frequencies" your ATIS panel shows. Where two fields on the
  map share a VHF, or it is one of the campaign's own channels, Tower gets a
  made-up VHF close to it, so every Tower has a VHF and a UHF.
- Clearance and Ground are staffed only at fields that really have them (Ben
  Gurion, Beirut, Akrotiri and others). Everywhere else call Tower for your
  clearance and taxi.

**A Tower at every FOB**
- Every FOB your side holds has a Tower for helicopters on one frequency
  (3xx.3, on the ATC RADIO page). It approves start-up and clears you to lift
  and to land. See [Military ATC](../gameplay/atc.md).

**ATC procedures to the US military rulebook (FAA 7110.65)**
- **In trail on the approach.** Approach keeps arrivals 3 miles apart, 5
  behind a heavy: it slows you ("reduce speed to 210"), turns you out for
  sequencing and back in. The ILS and TACAN clearance gives the turn to join,
  "maintain ... until established", who you follow and "resume normal speed".
- **Runway change** is broadcast on Tower and Approach, and arrivals are told
  to expect the new runway. A departure behind a heavy waits two minutes.
- **Formations.** Players of one flight close together are worked as one
  ("Viper 1-1 flight"): what the lead is cleared for, the flight is. Section
  takeoffs and formation landings are fine.
- **Approaches from DCS's navaids.** Approach offers an ILS only where DCS has
  a localizer and a TACAN approach only where there is a TACAN, and names the
  frequency or channel. Say "full procedure" to fly it yourself. With three on
  the approach or the runway closed, you are held at the field's TACAN or VOR
  with an expect further clearance time. Every field's navaids are on the new
  [Airfield Navaids](airfield-navaids.md) page.
- **Helicopters** at an airfield air-taxi, take off from their ramp clear of
  the runway and land on a ramp. At a FOB, Tower keeps the pads to one at a
  time: hold on the pad, continue, or number 2.

**New: Talking on the Radio**
- One page on how the voice controllers work, setting up SRS (no renaming
  needed in the jet), your callsign, and how to call. See
  [Talking on the Radio](../getting-started/radio-and-voice.md).

## v3.26 — December 28, 2026

**Ships go round land**
- Carrier groups, hunter groups, patrols, sea convoys, merchant ships and fast
  boats now sail round islands and headlands and stay out of water too shallow
  for them. They used to steer straight at their mark and stop at the shore or
  on a shoal.
- You can send a carrier group behind a headland with one mark. A mark on land
  or in shallow water takes it to the nearest sea deep enough. See
  [Carrier operations](../gameplay/carrier-ops.md).
- Carrier groups no longer lock up in a turn: the escorts keep station behind
  the carrier.
- A ship that still stops short gets a new course after five minutes.
- A hunter group can't be sent to a point right outside its own port.

**Ground forces and water**
- AI ground formations no longer set off across a strait or a lake. They take
  the road round it, or leave that target alone. One cut off on an island holds
  where it stands instead of retreating into the sea.
- The supply hub no longer sends trucks to an island. Aircraft or ships go.

**Blockade of a strait**
- New on servers that use it: merchant ships run a strait under coastal missiles
  and fast boats, and both sides are paid for how it ends. See
  [Blockade of a strait](../advanced/modern-war.md#blockade-of-a-strait).

**Next campaign: Gulf Ablaze**
- The Persian Gulf campaign you voted for takes over from Levant Ablaze once
  its current round is over. Its field guide is on the wiki now.

## v3.25 — December 25, 2026

**Shot down aircraft fall**
- An AI flight's last aircraft no longer blinks out of the sky the moment it is
  killed. It falls, burns and leaves its wreck.
- When you are shot down or eject you stay with your aircraft for 20 seconds
  before you go to spectators. Picking a slot yourself is as quick as before.

**AI SEAD stands off**
- AI SEAD flights hold about 40 km short of their target and attack from
  there, instead of flying to an orbit on top of the SAM.

**SAM sites**
- A destroyed special SAM site takes **2 hours** to start rebuilding, up from
  the 30 to 40 minutes a base takes, so a strike on one lasts.
- The Capture Advisor, the Base Detail card and the in-game help now say what
  the engine does: a special SAM site can be captured at any health, and
  rebuilds itself until it is. See
  [Special SAM sites](../gameplay/capturing-objectives.md#special-sam-sites).

## v3.19 — December 17, 2026

**Your flight in the cockpit**
- The cockpit panel (3.8.0) gets an **ATO** tab while you are on a flight:
  your callsign, task and window with a countdown, the target with bearing
  and range from you, your crew, the rest of the package, your radio presets
  and your steerpoints. No more alt-tabbing to the briefing.

**The ATO on the F10 map**
- Your side's flights are drawn on the F10 map from an hour before their
  window until it closes: each route labelled with callsign, task and window
  ("VIPER 1 CAS 1100-1300Z"), CAP stations as racetracks, and kill boxes
  along the front marked open, closed or restricted. Each side sees only its
  own.

**Cartridge in one click**
- On a flight that has a flight plan, **Make it from the flight plan** builds
  the DCS cartridge from the route and attaches it to the flight, so the
  whole flight downloads the same one.
- Flights the Air Tasking Cell drafts now come with radios: the side's comms
  card on COMM1/COMM2 and the package frequency, so their cartridges carry
  them too.

**DTC brought up to DCS 2.9.34**
- The CH-47F gets a DCS built-in cartridge: your route loads as its ACPs and
  flight plan 1, already active on the CDU, with UHF, VHF and FM presets.
- F-16, Hornet and Apache cartridges carry the threat tables of the current
  DCS (the F-104 joined the RWR and countermeasure programs, and the Apache's
  threat symbols changed).
- The ATO page fits a phone: the tabs no longer cut off, the date fields fit,
  and the teleprinter wraps.

## v3.18 — December 17, 2026

**ATO the way the AOC writes it**
- Pick the mission by category (Counter-Air, Counter-Land, Counter-Maritime,
  ISR, EW, Air Mobility) and then the task, from the full NATO list: OCA,
  DCA, DEAD, AI, SCAR, FAC(A), ASUW, ELINT, BDA, SOJ, SAR, MEDEVAC and more.
- A flight can fly two tasks (CAS+SCAR), and CAP flights take a kind:
  BARCAP, TARCAP, HAVCAP, MIGCAP, RESCAP or FORCAP.
- The teleprinter prints a proper ATO number and USMTF-style lines, and the
  report after the window is the MISREP.

**The Air Tasking Cell builds real packages**
- Strikes get a TARCAP and a BDA flight 30 minutes behind; SEAD tasks fly
  SEAD+DEAD; a HAVCAP covers the AWACS and tankers; runway strikes (OCA) are
  drafted where runway damage is on.
- A flight nobody claims by its window is handed to the HQ's AI to fly, and
  the ATO shows what the HQ answered.
- The Cell only drafts aircraft the side still has on hand, and the Fields
  tab lists the squadrons running low.

**BDA, airspace and bridges**
- The BDA or recon flight's look at the target goes into the strike's
  mission report, and recon photos placed near the target after the strike
  attach as imagery.
- The planner's **AIRSPACE** toggle draws kill boxes, tanker tracks, AWACS
  orbits and the ATO's CAP stations.
- Where a server turns it on, dropping a bridge cuts the road supply over it
  until it is repaired, and nearby fields show it as a NOTAM.

## v3.17 — December 16, 2026

**Packages and open seats**
- Plan a flight against a Tasking item and the flights on it become a
  package, each with open seats anyone on the side can claim.
- Fly near another flight of your package over the target and you both get
  a co-op bonus.
- Every two hours the **Air Tasking Cell** drafts each side's ATO from the
  top tasks nobody has picked up: open flights with callsigns, a time over
  target and a route around the known SAM rings. Claim a seat and the
  flight is yours.
- The ATO tab gets a table view and a teleprinter view.

**Briefing and debrief**
- Every flight can print a briefing pack (PDF): package, step and takeoff
  times worked back from the TOT, steerpoints with ETAs, threats, comms and
  weather.
- Check in on the dashboard; after the window your flight gets a mission
  report with a verdict (success, partial or failed) and why.
- The Briefing page gets a **Fields** tab with each airfield's NOTAMs and a
  loadout check, the Planner lists the threats along each leg, and your
  pilot page gets a logbook.
- The HQ's own AI flights show on the ATO, and you can join their package
  as escort, SEAD or CAP.

**Runways and fixes**
- Where a server turns it on, bombs on an enemy runway close it for a while:
  no AI jets launch there and fixed-wing slots are locked until it reopens.
- Cartridges are measured without DCS's indentation, so Hornet SEAD
  cartridges are no longer refused as too big.
- Fixed a crash when a 30 mm round killed something, and a save that one bad
  number could make unreadable.

## v3.16 — December 14, 2026

**War economy: real prices, and a price list**
- Every order is now priced vehicle by vehicle from what the unit is: a
  long-range SAM costs far more than a tank, a tank more than an IFV, an IFV
  more than an AAA gun. A bought formation adds a formation fee once.
- Prices follow the treasury's income, so a server that earns more charges
  more. Where orders cost next to nothing before, they now cost what the
  income says they should.
- The new **PRICE LIST** page (under COMMAND) shows what everything costs and
  why: each order's quote line by line, how long the income takes to pay for
  it, every vehicle and its class, and a formation builder that sends what you
  build straight to the command map. See [Command](../advanced/command.md).
- On the command map, the order you are placing and the formation you are
  buying show their quote: each vehicle, the fees, the total, and what it
  leaves in the treasury.

**AI CAP leaves low helicopters alone**
- A helicopter now has to stay above the low-level line for several seconds
  before CAP is sent after it, so one cresting a ridge no longer draws
  fighters.
- A flight called off because its helicopter went low turns back to its
  station at once instead of pressing the attack.

**Kill feed**
- Kills are sorted by what the engine knows the unit is: a SAM launcher is no
  longer listed as a helicopter, nor a jet as ground.
- Cluster weapons (JSOW and the like) name the weapon instead of leaving it
  blank.

## v3.15 — December 13, 2026

**One THREAT call for the whole flight**
- When a group threatens several of you, GCI makes one call naming you all
  ("Viper flight, Magic, threat...") instead of one each. Bunched up you get
  BRAA from the middle of the flight; spread out, the bandit's bullseye and
  track.
- On your own you hear exactly what you heard before.

**Tune in to be called**
- GCI only makes unprompted calls to pilots whose SRS is on its frequency. Tune
  it in and any threat it was holding for you is called straight away. Asking
  for PICTURE or BOGEY DOPE still works as before. See
  [GCI](../gameplay/gci.md).

## v3.14 — December 13, 2026

**GCI stops calling bandits 100 miles away**
- GCI and the EWR report only call a group on their own when it's inside your
  threat radius and hot or flanking you, or already in its missile range. The
  radius scales with the bandit: about 25–30 nm for a fighter with radar
  missiles, more for a fast F-14 or MiG-31, 15 nm for helos and bombers.
- Set your own radius with `-gci radius 20` in chat, or under
  `F10 → GCI/EWR → Threat Radius`. `-gci auto` puts it back.
- Each group is announced once, THREAT repeats at most every 90 s, and a pair
  reads as one line ("2x Flanker").
- PICTURE, BOGEY DOPE and the F10 report still give you everything.
  See [GCI](../gameplay/gci.md).

## v3.13 — December 13, 2026

**Carriers**
- Full carrier ATC: Marshal, Approach and Paddles on every friendly carrier.
- New **DECK** tab on the cockpit panel. Cold start in the Nimitz hangar and
  get towed by the tug to an elevator, up to the deck and onto a spot, with
  chocks. The deck crew is on by default.

**Planner and DTC**
- Points you drop on the map get the real ground elevation, so no more
  steerpoints at 0 ft.
- The TACMAP picture now shows on the DTC map.
- The Hornet's COMM 1/2 pages are a proper channel list again, and the presets
  you pulled from the mission or the comms card show up there exactly as
  they'll load in the jet.

**ATO**
- Sorties carry flight callsigns, and the voice GCI uses them.
- A sortie links straight to its flight plan with an **Open in Planner**
  button.
- A flight can share one DTC cartridge: anyone in the flight attaches the
  `.dtc` and the rest of the side downloads it. Change it in the jet and
  re-attach to update it.

**Artillery keeps answering your marks**
- The HQ's artillery shells an objective's defenders instead of its empty
  centre.
- The AI no longer fires your deployed batteries dry, so they keep answering
  your marks hours after a restart. A battery you've tasked in the last 10
  minutes is yours, and an empty one now tells you it's out of ammo.
- Ground units fighting in DCS now count their kills on the Command page.

**Cutting supply lines grounds the enemy's air**
- AI jets and helicopters use up their base's munitions every sortie. A
  cut-off field that runs low stops launching until it's resupplied.
- AI wingmen only launch from a field that has their airframe, and commander
  deploys and bought formations cost the base materiel.
- A FARP you build opens with helicopters from its hub.

**Fixes**
- A kill that lands after you died no longer banks points on your next sortie.
- JTAC Control has a **DASHBOARD** key to get back from the pinned web app.
- One Discord sign-in works across all the sites, the range included, and you
  stay signed in as long as you keep coming back.

## v3.12 — December 3, 2026

**Formations and platoons keep driving**
- Formations and crate or dashboard platoons sent on a Move or a path were
  stopping less than a mile out. They now get their route a few km at a
  time, the next stretch before they reach the end of the last, so DCS no
  longer gives up on a long road.
- A platoon on a Move returns fire only while it drives (air defence stays
  weapons free) and opens fire when it gets there. It no longer stops to
  chase whatever it sees within 2 km. Give it a closer Move if you want it
  to engage something.
- A column that stops without shooting or being shot at is re-routed after
  5 minutes (10 with the enemy near), even near the front. Before, any enemy
  within 6 km hid a stuck column. If a platoon is still stuck after two
  re-routes, its Move order is dropped.

## v3.11 — December 2, 2026

**Refresh the Actions menu**
- `F10 → Actions` now has a **Refresh this menu** entry at the top. The menu
  was built once when you opened it, so the bearings and ranges to your
  marks, and the JTACs and guns it offered, went stale as you flew. Refresh
  rebuilds it on the spot. Editing or deleting a map mark now resets the
  menu too, not just adding one. The cockpit panel (plugin 3.7.1) has it
  too, and keeps you in the menu while it rebuilds.

## v3.10 — December 2, 2026

**Real weather is back**
- Restarts were loading the mission's default weather (42 °C on Levant, every
  time). Now each restart pulls the real METAR again: temp, QNH, winds, cloud
  and fog.

**Night ops**
- Restarts can now start at a random time of day. Mostly daylight, sometimes
  night, so check the time in the briefing before you take a jet without NVGs.

**Proper unit and weapon names**
- The dashboards say `SA-6 Kub "Gainful" TEL` and `R-33 (AA-9 Amos)` now
  instead of `Kub 2P25 ln` and `P_33E`. Hover for the DCS name.

**Update bell**
- The bell on the dashboards shows the latest update and links here.

**Website**
- Southern Flank has a live theatre map showing who holds what.
- The Training Range page has a sector chart and tanker cards (TACAN, freq,
  alt, speed).

## v3.9 — December 2, 2026

**FARP slots are back, without the crash**
- Spawning at a crate-built FARP is on again. Last time the FARP's pad
  turned up twice in your game's list of helipads under one name, and
  picking a side crashed the game while it built the slot list. Each FARP's
  pad now has its own name (`farp <grid> <n> pad #<id>` in the spawn list),
  and the pad is cleared away when the FARP goes, so it can't be left
  behind as a stray spawn point.

## v3.8 — December 1, 2026

**Supply helos land at your FARP**
- AI supply and troop helos sent to a crate-built FARP picked a landing spot
  up to 400 m out from the pad, which at a FARP in a field is usually trees.
  They'd hover over it, give up and fly home with the cargo still on board.
  Now they come in to the FARP itself: on the pad, or right beside it clear
  of the tent, ammo and fuel. And if the AI still won't put the skids down
  and just hangs in a low hover over the zone for 45 seconds, it drops the
  load from the hover, like a sling load.

**FARP slots pulled for now**
- Spawning at a crate-built FARP (new in v3.7) could crash your game the
  moment you picked a side, so it's switched off again while we sort it
  out. You can still fly in and out of your FARP, rearm and refuel there as
  before; you just can't start a sortie from it.

## v3.7 — December 1, 2026

**A couple of stuck grunts can't lock your base any more**
- Before, the last one or two guys from an enemy squad could keep a base
  under THREAT, with repairs frozen, for as long as they lived. Bugged into
  a tree line, sunk under the terrain or wedged inside a container, nobody
  could kill them, and one Caucasus airfield sat frozen for days. Now a squad
  only counts as a threat while more than {{cfg:threat_remnant_pct|50}}% of
  its men are alive. The stragglers still wake the base up and the garrison
  still goes hunting for them. Armour and other vehicles count the same as
  before.

**No more truck parade at one base**
- Each AI troop helo that got splashed or turned back on its way to a
  capturable base sent its squad on by road, and the HQ launched the next
  helo straight away. One Vulcan left standing at a base in northern Israel
  ended up pulling 7-8 trucks out of Naqoura. Now a side gets at most
  {{cfg:helo_insertion.max_efforts_per_objective|2}} troop insertions going
  at one base at a time, helos in the air and trucks on the road counted
  together. The HQ won't send another helo while a truck is still driving
  there, and any trucks still on the road when the base falls turn back.

**Spawn at the FARP you built**
- A FARP built from crates never showed up in the dynamic spawn list, so you
  couldn't slot in there. Now it does, once a supply run has dropped
  helicopters into its warehouse. The pad is still the invisible kind, so
  there's no painted H: land by the tent, ammo and fuel.

**Surface action groups actually sail**
- Ordering a surface action group (or Red's sub hunt) from the dashboard got
  you "Surface action group 1 has been lost" straight away. The ships were
  being deleted the second they spawned. They sail now.

**No more ghost fleets**
- After Novorossiysk fell, the Black Sea Fleet's Moskva and Albatros stayed
  out there invisible: they were swatting CH-47s, but AWACS couldn't see
  them, they weren't on the F10 map, and Harpoons had nothing to lock. When
  a fleet changes hands now, every ship still afloat leaves with it. Ships
  you sank stay sunk when a fleet comes back. And every five minutes the
  server sweeps for any fleet ship still at sea that it isn't tracking, and
  removes it.

**Convoys stop beaching themselves**
- DCS ships go dead straight at their next waypoint and don't steer round
  land, so supply convoys kept cutting across headlands or hugging the beach
  and running aground, then sat there for up to three hours. Routes now keep
  the whole convoy at least 500 m offshore and swing wide round headlands.
  If a convoy does get stuck and sits dead in the water for ten minutes, it's
  called off: close to its anchorage it unloads there, otherwise the cargo
  goes back to the naval base. Warship patrols plan their loops the same way.

## v3.6 — November 18, 2026

**Order of battle: regiments, battalions and companies**
- The command map has an order-of-battle panel (**O**). Each formation is a
  battalion and its groups are companies, and up to three battalions on the
  same task or the same stretch of front make a regiment, which keeps its
  number for life. Each regiment shows its task (marked when it is the HQ's
  main effort), strength and contact; each battalion where it is going and
  how it is doing. Click to select and fly there.

**Dismount from a teammate's vehicle**
- Anyone on the side can put the squad out of a BMP, BTR, Bradley or truck a
  player deployed (`-dismount <group id>`), not only whoever deployed it.
  Driving one now works even when the server missed you getting in, and the
  F10 → Troops menu is built for the vehicle whenever someone takes it over.

**Carrier groups don't run aground**
- DCS ships steam straight at their waypoint and don't steer round land, so a
  carrier sent across a headland drove into the coast and sat there. A carrier
  waypoint whose straight course leaves open water is now refused, saying how
  far out it hits land. Move it round in legs.

**JTAC Control page**
- The dashboard has a **JTAC CONTROL** page for a second screen or your phone.
  Every JTAC on your side gets a card with its code, target and the usual
  buttons, plus a list of everything it can see: click a contact and it lases
  that one, no more shifting through them. The cockpit panel's JTAC tab
  (plugin 3.7.0) has the same buttons and list in game. See
  [JTAC System](../f10-menu/jtac.md#jtac-control-on-the-dashboard).

**Shot-down AI CAP stays down**
- When you shot down a CAP the HQ had sent up, a fresh one was back within a
  couple of minutes, every time, and went straight for your JTAC. Now the HQ
  waits 15 minutes after losing a CAP, strike or SEAD package before it
  sends another of the same kind, the same as players' own fighter cover.

**AI fighters hunt helos flying high**
- AI fighters left helicopters alone completely since v3.4. Now a helo
  flying more than {{cfg:campaign_events.cap_hunts_helos_above_ft|100}} ft
  above the ground gets the nearest AI fighter flight sent after it. Drop
  below that and it is called off, so on the deck or landed you are still
  left alone.

**Empty bases call for help**
- A base whose own armour and infantry were all gone never called a quick
  reaction force, so it was the easiest one to drive a few tanks into and
  take. It now calls one like any other base. One still won't come if every
  formation the side may field is already out and busy.

## v3.5 — November 15, 2026

**The ordered-unit cap counts vehicles**
- The cap on what the treasury may have in the field is now in vehicles, not
  groups. A seven-vehicle platoon used one place of the 24 and now uses seven,
  so a side can no longer field 30-odd vehicles while showing 24.

**SAM sites stay put**
- Base SAM sites no longer drive to a new spot inside their base after firing
  or every 45 minutes or so. A site on the move can't fire, and one whose
  vehicle couldn't reach the new spot sat packed up for hours. Sites an old
  move left elsewhere (some on runways) are back where they were laid out.

**Moved vehicles stay where you left them**
- Every vehicle players or the treasury deployed is now tracked wherever it
  drives, so after a restart it comes back where it was. Ural ammo trucks,
  other trucks and SAM vehicles used to come back at their spawn point.

**Captured airfields come with aircraft**
- A captured base starts with half its airframe capacity of each type the
  captors fly, plus any of the loser's aircraft salvaged in one piece, instead
  of waiting hours or days for the supply line.

**Better Red jets on Levant**
- Red's Fighter Cover is a J-11A with PL-12s instead of a lone MiG-31.
- Red SEAD is a JF-17 pair with four LD-10s each instead of Su-24Ms firing
  Kh-58s from too far out.

**AI supply and repair runs can be aimed again**
- On the command map, clicking a base while a two-base order such as the AI
  supply run is armed now picks the base for the order instead of opening its
  info. So do clicks on markers sitting on a base.

**A captured FARP no longer stops the server starting**
- After a FARP changed hands, the mission failed to load on the next restart
  ("no such template DEPBFARPPAD3"). It loads, and the FARP stays with its
  new owner.

**Crates build what you brought**
- With crates for two things lying close together, such as an ATACMS set
  next to a GMLRS one, unpacking could build either. It now builds the set
  nearest you.

**Restarts happen on time**
- A server with players on no longer waits for everyone to leave once the
  restart countdown reaches zero.

## v3.4 — November 10, 2026

**AI pilots are no longer all aces**
- AI aircraft on Levant and the Southern Flank fly at a random skill instead
  of every one at Excellent, so some spot and dodge less than others.
- AI fighters and CAP go after aircraft only. They no longer hunt
  helicopters, which DCS lets them see even sitting landed.
- AI CAP, CAS and strike flights can break off and go home when a SAM or
  fighter engages them, instead of pressing on into the threat. SEAD flights
  still press on: the SAMs are their job.

**Buying a formation gets you what you counted**
- The formation shop sells single vehicles only, so six is six vehicles. On
  Levant it also sold the 7-vehicle platoons, and six of one came out as 42
  vehicles for the price of six tanks.

**War will no longer ends the round**
- On Levant and the Southern Flank a side no longer asks for terms when its
  will to fight collapses, and the story's ceasefire events are gone. Will
  still moves with losses and captures, and still drives the story events
  and the Last Stand. Levant round 3 ended this way after two and a half
  days; that will not happen again.

**Troops can be unloaded anywhere**
- Unload Troops no longer refuses inside your own base while it is
  threatened (`you can't deploy troops here while enemies are near`). Front
  bases near an enemy garrison stayed threatened for good, so their troops
  could never be put down. Troops now go down at your own base, at the enemy
  base, or out in the open.

**The Last Stand**
- A side about to lose can have one last card: when its story says so, an AI
  aircraft flies a nuclear weapon at the enemy's biggest push. The other side
  is warned the moment it takes off and can shoot it down; if it gets there
  the blast destroys everything near the base, both sides' units alike. Once
  a round. On Southern Flank 1985 it is the Soviets' MiG-21bis. See
  [The Last Stand](../advanced/campaign-events.md#the-last-stand-nuclear-strike).

**Southern Flank 1985 brought up to date**
- Supply crates by kind, wingmen by role in period types, naval convoys on
  six Black Sea lanes and warship patrols off Poti and Novorossiysk, fog of
  war on the F10 map, and action cooldowns.
- New actions: CAS, attack helicopters, air assault and a NATO paradrop,
  supply and repair runs, Reinforce Base, recon flights, artillery fire
  missions, and fighter, attack and SEAD waypoints.
- Many more deployables, all 1985 kit: Patriot and S-300PS, Stinger and Igla
  teams, Chieftain, AAV7, BMP-1, BMD-1, MT-LB, BTR-60, the 2B11 mortar and
  more, and whole platoons and batteries.
- Each hidden SAM site has its own close-in defence group now, which stays
  awake when the site goes dark.

## v3.3 — November 10, 2026

Fixes from player reports.

**Landed flights show as landed**
- A flight that landed and then changed slot or went to spectators was shown
  as **No landing** on the dashboard, and counted as a lost aircraft in K/D
  and deaths. It is recorded as landed now, including a touchdown the server
  had not finished registering. Leaving the slot in the air is still not a
  landing. Flights already recorded keep their old outcome.
- Changing straight from one aircraft into another no longer loses the next
  flight's record either.

**Call your wingman on the ground**
- F10 → Wingman → Request now works before takeoff. The wingman starts up at
  the nearest field (usually yours), circles overhead until you are airborne,
  then joins you. If you have not taken off within 20 minutes it goes home.
  See [Calling a wingman](../advanced/air-life.md#calling-a-wingman).

**Squads that take a base are not lost when it consolidates**
- A squad you carried in (by helicopter, or dismounted from an IFV, APC or
  truck) can't be picked up while the base it took is consolidating. When
  consolidation finished it used to be removed, leaving its vehicle with no
  troops. Now it stays where it is and can be embarked or extracted again.
  AI assault squads are still stood down. See
  [Consolidation](../gameplay/capturing-objectives.md#step-5-consolidation).

## v3.2 — November 9, 2026

The engine for **Levant Ablaze**. Everything here is off unless a server's
campaign turns it on; the linked pages say what this server does.

**Put troops out of an IFV, APC or truck**
- Driving one (Combined Arms) or one you deployed, you can dismount its squad
  while it is stopped: F10 → Troops in the vehicle, or `-dismount` /
  `-embark` / `-carriers` in chat. Before, the squad only got out when the
  vehicle was destroyed.
- One squad per vehicle: embark it again to redeploy it. If it is killed the
  vehicle has no more troops. A destroyed vehicle only lets out a squad that
  is actually aboard, and an armoured formation's assault uses up the squad
  of the vehicle that sends it. See
  [Troops](../f10-menu/troops.md#troops-in-ifvs-apcs-and-trucks).

**Supply crates by kind**
- Base Supply can offer one crate per kind of stock: fuel, air-to-air
  missiles, air-to-ground munitions, guns, tanks and pods, ground equipment.
  Each moves only its own kind, so a base short of AMRAAMs needs a load of
  missiles flown in, not a slice of everything.
- The fuel crate now moves only fuel and the weapons crate everything else,
  whichever way it is delivered (the helicopter route used to move both).
- A crate with nothing to move is refused (it stays on the ground), and a
  C-130 supply run pays like any other transfer, but only when it moved
  something. See [Logistics & Supply](../gameplay/logistics.md#supply-transfer-crates).

**Wingmen by type**
- F10 → Wingman → Request lists the kinds you can call, each priced: fighter
  escort, CAS, strike, SEAD, an attack helicopter for helicopter pilots, and
  on some servers a copy of your own aircraft with its slot's loadout.
- **Orders**: cover me, engage air threats, attack near me or at your map
  mark, hold, weapons free / return fire / hold, close or spread formation.
  See [Wingmen](../advanced/air-life.md).

**Naval convoys and patrols**
- Cargo ships with an escort sail fixed sea lanes from a naval base to
  coastal bases, as well as to carrier groups. The lane is drawn on the F10
  map while a convoy is on it; sink the cargo ships and the load is lost.
- Warship patrols sail a loop off each naval base for whoever holds it, and
  are replaced {{cfg:naval_patrols.respawn_minutes|60}} minutes after they
  are sunk. See
  [Logistics & Supply](../gameplay/logistics.md#three-carriers).

**Ground war**
- Commanders can form a formation from their own deployed vehicles near them
  (F10 → Ground Forces), and disband any formation: one formed this way
  becomes their deployed units again where it stands, one raised from a
  garrison goes straight back to its posts. See
  [Ground War](../advanced/ground-war.md#a-formation-from-your-own-deployed-units).

**Actions**
- Actions can have a **cooldown** for the whole side after each use, whoever
  called it. See [Actions Menu](../f10-menu/actions.md#costs-limits-and-refunds).
- A bomber run counts each JTAC contact once, and a server can limit it to
  contacts within a set radius of the aim point (before, one run could clear
  several bases ~30 km apart).
- At most one convoy ambush per side at a time, unless the server allows more.

**Menus and the cockpit panel**
- Every list the engine builds in F10 pages with `More >>`, including the
  formation menus and Base Supply.
- Cockpit panel 3.6: those pages read as one scrolling list, openers such as
  `Actions>>` step straight into the menu they build, and supply crates say
  what they carry.

**Fixes**
- The **Fuel** hex shows the kind of fuel a base is shortest of. An airfield
  out of jet fuel used to read green because its other fuels were full, so
  nothing ever relieved it.
- On some servers AI flights (CAP, strikes, bombers, wingmen) won't take off
  from a field low on fuel, because they burn its fuel and never give it back;
  they use the next field out.
- A naval convoy no longer tries to start on dry land at a naval base that
  sits inland of the shore: it puts to sea in open water first.

## v3.1 — October 22, 2026

**New wiki page: [Buildings at an Objective](../gameplay/objective-buildings.md)**
- What to look for at a base: the warehouses, industrial buildings and fuel
  and storage depots behind its Logi rating, the `logi:` pins that name them,
  Command Centers and FARP pieces.
- What destroying each one does, and how a base gets it back.

## v3.0 — October 21, 2026

**A new look for the dashboard**
- Military lettering throughout: stencilled headings, a condensed body face
  and terminal-style figures.
- The wireframe art is drawn from real 3D models now, the same ones the
  flight replay uses: a carrier behind the sign-in page and along the top
  bar, an F/A-18 over the stat row, and a Flanker, Hornet, Apache, Abrams or
  carrier on each page's header. Lines facing you are drawn strong, the ones
  behind faint, and the art is blended into the panels.

## v2.9 — October 21, 2026

**Fixes**
- A squadron tag can start with the numero sign: "№15" becomes the tag NO15
  instead of an error. The squadron form now says what a tag can be (2 to 5
  letters or digits) before you press Create.

## v2.8 — October 21, 2026

**Dashboard look** — wireframe art in place of the flags: a carrier along the
top bar, an Su-27 behind the sign-in page, an F/A-18 over the stat row, and a
jet, helicopter, tank or carrier on each page's header. Territory Control
keeps the server's flags.

**Fixes**
- Squadrons work again: founding, joining, leaving and removing a member all
  failed with an error (the browser called it a CORS block).
- Transmitting to GCI from the dashboard works again; it failed the same way.
- Rounds show their number even while a server is still on an older version.
- The map no longer floods the browser console with canvas warnings.

## v2.7 — October 21, 2026

**Round over, announced everywhere**
- When a side wins a round, the game says so: a panel and a chat line naming
  the winner, then a countdown to the reset (at least 30 seconds).
- Discord posts a full rundown of the round: who won and how long it ran, the
  final front line, kills and captures by side, the MVP and top five, the
  best ace, striker, capturer and logistician, and the most fought-over
  bases.
- The dashboard and the website show the result too, with a link to the
  round's full report on the Rounds page, which now also lists the round's
  leaders.

**Notifications** — round results, server notices and maintenance now go to a
bell in the top bar of the dashboard and the website, instead of banners
across every page. Only an outage still shows a banner.

**Syria: NATO vs RSII** — the modern server is now NATO against RSII, the
Russia, Syria, Iran and Iraq coalition, with their flags. Each server's
dashboard uses its own side names, so the 2008 server still reads Georgia vs
Russia.

**Fixes**
- Rounds are numbered 1, 2, 3 on each server. They used to show internal ids
  like 108000656.
- Opening a base on the dashboard while signed out, or without a side this
  round, now says why its stock is hidden instead of failing every minute.
- The flags behind the dashboard's stat row fill its full height.

## v2.6 — October 21, 2026

**Cockpit overlay** — see [Cockpit Overlay](../getting-started/cockpit-overlay.md)
- **3.1**: the in-game panel is rebuilt on DCS's own menus. Tabs for MENU,
  CARGO, STATUS, EWR, LOG and WHEEL, plus a radial wheel you drive with your
  head, mouse or keys (works in VR and on HOTAS). The installer is on GitHub.
- **3.2**: it updates itself. When a newer version is out it downloads it and
  installs it once DCS closes (Options → Special → "Update automatically", on
  by default).
- **3.3**: smaller panel sizes (down to 60%) and a separate Text size setting
  for small screens.

**Fixes**
- Picking a slot of the other side used to say "Red does not own the objective
  associated with this slot", and on dynamic slots DCS then showed "All
  spawn/parking slots are occupied", which looked like a full airfield. Chat
  now tells you which side you're on and why you can't change: sides are
  locked, or you have no side switches left.
- The 2008 status map in Discord and on the dashboard no longer shows leftover
  Syria objectives or a Syria front line, and the side totals count only the
  real campaign.
- A JTAC whose target vanished without being destroyed now moves on to the next
  contact instead of staying stuck on it.
- Units the engine picked up after a missed spawn event now show their positions
  in the stats.
- A long run of spaces in the middle of some messages is gone, including
  "Objective is still consolidating".

## v2.5 — October 20, 2026

**Dashboard** — see [Reading the Live Ops Dashboard](../playbooks/reading-live-ops.md)
- **Sortie debriefs**: each flight in your Flight Log opens a panel with that
  sortie's kills, shots, deploys and how it ended, and a full-page debrief
  with the flight profile, ground track and shot log.
- Your pilot page has career charts, your rivals, and a side-by-side compare
  with another pilot.
- **KILL FEED**: one filter row for the whole page, activity over time, what
  each side destroyed, and the top killers and weapons.
- **OBJECTIVES**: a clickable map, a list of the bases that need attention,
  holdings by type, and when each base was last taken.
- **RANKINGS** can show all time or a single round, for either side.
- The sitrep shows the front line, bases at risk, the last hour's kills and
  how territory has moved.
- The top bar shows the selected server's flags.

**Fixes**
- A logistics group whose first unit was a radar dome or a building crashed
  the server when it respawned. It no longer does.
- When an AI jet flight gets stuck on a field's ramp and is removed, jets stop
  starting on the ground there for 30 minutes: they launch from the next field
  out, and cargo flights start in the air over it.
- A cargo flight removed for being stuck returns its load to its hub, instead
  of the load being lost as if it was shot down.

## v2.4 — October 17, 2026

**Your task, and rookie mode** — see [Your Task & Rookie Mode](../gameplay/your-task.md)
- Every slot gets **one task**: the most urgent job on your side's list that
  your aircraft can do, with a zone on your own F10 map. Kills you make inside
  it pay **1.5×** points; captures, repairs, supply runs and FARPs there pay
  bonus XP.
- For your first 5 sorties on the server, the task is picked from the safer
  work (logistics, recon, CSAR, defending a base).

**The war-effort bar** — see [The War Effort Bar](../gameplay/war-effort.md)
- One tug-of-war bar per round, moved by captures. A capture after two hours
  of frozen front moves it twice as far.
- The side it favours gets a shorter takeoff hold, then cheaper actions.
- **Last defenders**: when a battered base is down to its last 8 infantry, the
  attackers get rough F10 marks on the survivors.

**XP, levels and squadrons** — see [XP, Levels & Squadrons](../gameplay/progression.md)
- **XP** that never goes down and carries across rounds, with levels, daily and
  weekly challenges, and achievements. It's on your profile on the PILOTS page.
- **SQUADRONS** on the dashboard: make or join one. A squadron's XP only
  counts what its members earned while in it.
- `/fe_card` in Discord posts your pilot card.
- The landing debrief lists what you contributed on the sortie.
- **ROUNDS** on the dashboard: every round played, who won, how long it ran,
  and its MVP and top pilots.

**New ways to fight**
- **AI Strike** actions (where configured): an AI flight attacks with its own
  weapons, no JTAC needed: precision, runway, anti-ship, interdiction or
  carpet. See [AI Strike Missions](../advanced/strike-missions.md).
- **Fat Cow** (where configured): a heavy-lift FARP you fly in by CH-47 or
  Mi-8, with fuel and weapons for helicopters, that you can pack up and move.
  The **Fat Cow (AI)** action has an AI helicopter set one up at your mark.
  See [Deployables Guide](../advanced/deployables-guide.md#fat-cow-heavy-lift-farp).

**Command** — see [Command](../advanced/command.md)
- **Buy a formation**: commanders can buy a new ground formation from the
  treasury and send it out along a route they draw.
- Units nobody owns and dismount squads show on the map, and commanders can
  **disband** them.
- What a commander puts on the map from the panel now belongs to them: they
  get the credit, and can `-delete` it (nothing is refunded).
- An AI flight given a Station order while still on the ramp now takes off and
  goes there, instead of freezing on its stand.
- **The human GCI seat**: commanders can type a call on the dashboard's radar
  scope and the GCI voice speaks it on the GCI frequency. See
  [Live GCI](../gameplay/gci.md#the-human-gci-seat).

**Server rules** (each only where the server turns it on) — see
[Rear Bases, Era Weapons & Round Length](../gameplay/round-rules.md)
- **Protected rear bases**: enemy aircraft get
  {{cfg:rear_base_protection.grace_secs|60}} s in total near one, then are
  removed.
- **Era weapons**: weapons the round's era bans must not be carried or fired.
- **Round length**: a round that runs past the server's limit ends in a draw.

**Dashboard**
- **TACMAP** is rebuilt: the command map's look, read-only, for everyone on
  your side, with zones of control, supply lines, coverage and threats. Click
  a base for its status, garrison, history and (for your own bases) its full
  warehouse; click an enemy contact for what's known about it. It now needs
  sign-in and a side. The old radar scope is under **SCOPE**. See
  [Reading the Live Ops Dashboard](../playbooks/reading-live-ops.md).
- **WAR DIARY** is a broadsheet front page for each day, with a picture for
  every day (an early edition while the day is running), and it's in the
  sidebar for everyone, signed in or not. See
  [The War Diary](../gameplay/war-diary.md).

**Bases, supply and capture**
- A base you capture starts with
  {{cfg:warehouse.capture_airframe_stock_percent|0}}% of its airframe capacity
  in your own types. See
  [Materiel & the War Economy](../gameplay/war-economy.md#captured-airframes).
- A base you've just taken on the front line is no longer cut off from road
  supply just because an enemy base is near it; only a road that runs through
  the enemy base is cut. Each base gets one convoy or airlift at a time.
- Air transports start in the air near their hub, so they no longer collide on
  the ramp, and a flight with no room to park returns its load.
- AI flights starting on the ground get the airframes and fuel they need at
  their field, fixing vanished drones and AWACS and tankers stuck on the ramp.
- Reinforcement convoys that park close to their base count as arrived.
- Troops and dismount squads that walk into a zone now count for the capture.
- Naval strikes: ships are set weapons free before launch, so they fire.

**Smaller changes**
- **CSAR** moved inside the **Cargo** menu in slots that have one, so **Info**
  no longer falls off the end of the F10 menu.
- Jammer trucks aren't spawned until enemy aircraft come near.
- F10 convoy, fire mission and task markers are see-through, so the base under
  them stays visible.
- The AI ground commander stops reissuing an order a formation got stuck on.

## v2.3 — October 9, 2026

**Flight replay** — see [Debriefing With Flight Replay](../playbooks/flight-replay.md)
- Every sortie can be replayed in the browser, in 2D or 3D, from the server's
  Tacview recordings. No Tacview needed. **REPLAY** in the sidebar; a
  **WATCH** link on each flight in your Flight Log.
- Debrief tools: telemetry, range/aspect/closure measuring, and a Shots tab
  with every missile's result, launch range and miss distance.
- Real 3D models for most aircraft, armour, SAMs, ships and common weapons.

**Stability and fixes**
- A ship firing Tomahawks no longer crashes the server.
- Formations that took over a base's garrison actually drive.
- Ground units are kept clear of runways and taxiways (150 m), and nothing
  patrols an airfield, so AI flights take off and helicopters no longer blow
  up on spawn. A fixed-wing AI flight still on the ground 15 minutes after a
  parking start is removed.
- The dashboard answers in about a second instead of ten, so no more
  "engine slow" errors.
- Fixed-wing transports with no parking spot at a pad or ship start in the air
  over the field; a road a convoy got stuck on is treated as cut for 3 hours.
- A JTAC drone whose aircraft has gone is removed, and its side is told.

**For server admins**
- Flight replay needs `tacview_dir` set per server, matching Tacview's export
  folder. Recordings are kept 30 days (`--replay-days`).
- bfdb's daily backups now really happen on a server restarted more than once
  a day.
- A damaged database says how to recover, and `/feops db_restore` in Discord
  puts back the newest daily backup (the damaged copy is kept).

## v2.2 — October 7, 2026

**Command: a real command display**
- Zones of control, the supply network (cut routes in red), your air-defence
  and radar coverage, and the enemy air defences you know of, on the map.
- Routes with waypoints, and rules of engagement and pace per formation. See
  [Command](../advanced/command.md#moving-formations).

**Command: the full order catalogue**
- Everything your side can do is on the COMMAND panel, at the place you pick:
  air operations, bombers, missile strikes, deployments by road, convoy
  ambushes, reinforcements, naval strikes, hunter groups, transfers. See
  [Command](../advanced/command.md#the-order-catalogue).
- **Naval strikes actually fire**: the ships carrying cruise missiles launch
  them in DCS (before, no ship ever fired).
- **The ground war happens in DCS**: moving and fighting formations are real
  DCS groups; nothing advances or fights off the map.
- **The combat log is kept for the whole round**: every contact, battle, loss,
  capture, order, garrison reaction and hunter group report is saved and
  survives server restarts; only a campaign reset clears it. **LOAD OLDER** on
  the COMBAT LOG pulls in the rest of the round.

**A harder, less predictable enemy**
- **Bases defend themselves**: garrisons drive out to meet enemy vehicles, call
  in a quick reaction force if they stay, and patrol inside the base. See
  [Ground war](../advanced/ground-war.md#bases-defend-themselves).
- **Mobile SAMs shoot and scoot**: after firing, and now and then anyway, they
  move somewhere else inside their base.
- **SEAD works**: SAM sites no longer all shut down perfectly for every HARM.
  Only the site a missile is flying at can react, only some sites are drilled
  to (which ones changes every round), and TALD/MALD decoys in the air make a
  drilled site likelier to miss the real missile. HARMs fired by players are
  now seen by the air-defence network too.
- **Enemy fighters are less predictable**: a reactive CAP may launch at once
  or several minutes into your attack.

**Command** — see [Command](../advanced/command.md)
- **GROUND COMMAND is now COMMAND**: every asset your side has in the field on
  one live map (AI flights, convoys, deployed units, troops, batteries,
  carriers, and the ground war), with the enemy aircraft and formations your
  side can see.
- Commanders order all of it: move formations or troops to any point,
  station or recall AI flights, fire batteries, sail carriers, send convoys and
  helicopter runs, and launch the Theatre HQ's operations. All of it is paid
  from the side's treasury and checked by the server.
- **Command is earned**: it unlocks at rank tier
  {{cfg:command.commander_rank|4}} (Major by default). Admins can grant or
  withdraw it. Commanders get the server's Commander role on Discord.

**Ground war**
- A formation carrying out a player's order is put into DCS, and so is one that
  comes within reach of any enemy ground unit already in DCS.
- Towed and emplaced guns (KS-19, ZU-23 emplacements, mortars) no longer join
  formations: DCS can't move them.
- A commander's **Move** is a road march: the column keeps going past enemies
  it only sees and returns fire, stopping to fight only within about 3 km.
- SAM launchers are no longer mistaken for artillery: fire missions stopped
  picking a Tor that would never fire.
- COMMAND keeps working when the server is busy, showing the last good picture
  marked as old instead of "assets offline".
- The F10 attack arrows point at the target again.

## v2.1 — October 4, 2026

**Theatre HQ** (where enabled) — see [Theatre HQ](../advanced/theatre-hq.md)
- Each side has an AI commander that sets a posture and main effort and runs the
  war's missions and logistics from the treasury: air packages, artillery and
  missiles, convoys and helo supply, troop insertions, reinforcements, AWACS and
  tankers.
- Strike packages: bombers always fly with a fighter escort, and SEAD goes in
  first where air defence is known. The HQ picks the right aircraft for each
  target from the server's roster.
- It steps back as more of you fly. Ask it for support with **F10 → Info → HQ**
  or `-request`; `-hq` shows its intent. The dashboard has a **THEATRE HQ** page.

**Ground war** — see [Ground War](../advanced/ground-war.md)
- Fighting is a proper model now: firepower by vehicle type, supply drawn from
  bases along supply lines that can be cut, morale that breaks, columns that
  have to deploy, positions that get dug in, garrisons that fight back,
  artillery in support.
- You only see enemy formations your forces can see: line of sight, night and
  weather all count, and they are remembered where last seen.
- **GROUND COMMAND** on the dashboard is now a live battlefield for your side,
  with every vehicle, battles, your pilots (you are marked YOU) and game-style
  controls.

**No more magic spawns**
- Every AI aircraft starts on the ground at a friendly airfield and takes off;
  heavies need a large stand. An action no field can launch is refused, free.
- Ambush parties, CSAR search parties, reinforcements and captured carrier task
  forces all set out from a base.

## v2.0 — September 28, 2026

**Bases and captures**
- Repairs now wait out an attack: the repair countdown restarts from the last
  moment an enemy was near the base (see
  [Capturing Objectives](../gameplay/capturing-objectives.md)).
- New **Emergency Repair crate** for logistics pilots (where configured).
- **Empty-server protection**: captures against a side with nobody flying take
  longer (where configured).
- The capture reward is no longer skipped when something fails mid-capture.

**Pilots**
- **Lifeline**: pilots who run out of points can keep flying their own aircraft
  with a small free loadout (where configured). See
  [Points and Lives](../gameplay/points-and-lives.md).
- `/fe_side_switch` lets admins move a pilot to the other side from Discord.

**JTAC**
- JTAC marks disappear with their target; drone JTACs report their radio
  frequency in Status.

**AI helo missions**
- Helos plan around known SAM sites, fly low near them, defend themselves and
  re-route under fire; they land at the safest spot in the zone.
- If the helo can't deliver, the squad goes **by road** from the nearest
  friendly base instead of the mission being refunded. See
  [AI Helo Missions](../advanced/helo-missions.md).
- Fixed AI helos sitting cold on the runway (empty fuel templates, parking).

**War news**
- Daily dispatches get an illustration and are posted to Discord (where
  configured).
- Each illustration now pictures that day's actual story -- a town being
  taken, a burnt-out convoy, a SAM site after a strike, jets over the
  valley -- with real, period-correct equipment (2008-era Russian and Georgian
  kit on the Caucasus campaign), in the style of a news wire photo. The
  camera, time of day and weather change from day to day and from server to
  server.

## Before v2.0: what's different from stock Fowl Engine

What changed from the original open-source Fowl Engine before numbered
releases began. It lists only what is **different from stock Fowl Engine**,
not core mechanics (F10 menus, JTAC, cargo, points and lives, capturing
objectives) that were already part of the base engine and are documented
elsewhere in this wiki. Several of these systems have changed since; the
linked pages describe them as they are now.

## Campaign Balance Pass

Applies to the campaigns run on this server rather than to the engine, so the
numbers below move with whichever server you have selected at the top of the page.

**Air defence moved out of the objectives**
Objectives used to carry their own strategic SAM cover — a Buk battery at every
airfield and an S-125 at most other objectives on the Caucasus map, a full
NASAMS battery in 32 Blue objectives on Syria. That made the classified SAM
sites largely decorative: the real threat arrived free with the ground and was
captured along with it. Garrisons now hold **point defence only** (guns,
short-range launchers). Everything with reach is a SAM site you have to find,
or a deployable you pay for. See [Objectives](../gameplay/objectives.md).

**Early warning is now a network you can dismantle**
Both campaigns gained dedicated EWR sites, placed for area coverage and
capturable on the same terms as a SAM site. Syria had none at all before — the
coalition had no radar anywhere on the map. Caucasus had two Georgian sets,
both on the west coast, leaving Tbilisi and Vaziani more than 250 km from the
nearest one.

**Lives are enforced on the 2008 campaign**
The Caucasus campaign now runs with `limited_lives` **on**, tracked per role —
scarce for air superiority, generous for transport. Syria still runs with them
off. See [Points and Lives](../gameplay/points-and-lives.md).

**Points now constrain**
Deployables, troops and premium airframes all cost points on the 2008 campaign,
and the starting grant was cut to match what a sortie actually earns. Previously
every deployable cost nothing and a new pilot arrived with the equivalent of
1,200 air kills. The live prices are on
[Deployables](./deployables.md).

**Period-correct equipment on the 2008 campaign**
HIMARS, M270 MLRS, M109, T155 Firtina, PLZ-05, TOS-1A and Iskander have been
removed from the Caucasus mission — none of them was in that theatre in August
2008. Both sides gained the guns they did have: 2S3 Akatsiya and 2S1 Gvozdika
for Georgia and Russia, plus the 2S9 Nona for the Russian airborne.

## New Campaign Systems

**IADN — Integrated Air Defence Network**
SAM sites are no longer isolated units. They share a live sensor picture across the coalition, keep search radars dark until a real threat is confirmed, and actively defend each other: fire a HARM or other anti-radiation missile at one and it goes dark to deny the lock, while short-range point-defense systems (Pantsir, Shilka) stay alert specifically to shoot the missile down. A new **Command Center** objective ties into overall network integrity.

**Advanced Radar Physics**
Detection is no longer a simple binary "in range = detected." Probability now depends on target aspect (hot/flank/beam/cold), altitude, and closure rate — flying beam-aspect with low closure rate ("the notch") makes you nearly invisible to pulse-Doppler radars, the way it does in reality. Radar tracks are smoothed instead of snapping between raw returns. AWACS and ground-based EWR are properly differentiated (AWACS gets look-down capability, ground radar degrades at low altitude).

**ELINT/SIGINT Intel Database**
Recon flights now build a persistent, decaying intel picture instead of a one-shot report: detected enemy ground units are classified, clustered, and tracked with a confidence score that fades over time (faster for older/lower-quality sources). Shown as F10 map markers and in a radio "intel picture" report.

**Live GCI — proactive AWACS radio calls**
On servers that enable it, a live GCI controller watches the coalition radar picture and transmits calls to players over SRS, addressed by flight callsign — threat, SAM launch, splash, bogey/bandit/hostile with NATO reporting names, coalition-wide group naming ("north group"), merged, faded, split/converge and periodic picture, all fog-of-war true. Players can also key up and ask (bogey dope, picture, declare, commit) where speech recognition is on, and get GCI-flown intercept vectors after a commit. A short "GCI: &lt;callsign&gt; on &lt;freq&gt;" note shows on slot entry. See [Live GCI](../gameplay/gci.md).

**Player Recon Pass**
Recon-capable airframes (server-configured) get an **F10 → Recon** menu. Start a timed pass while within range of an enemy objective, hold station for the dwell time, and every enemy unit your aircraft has line-of-sight to — SAM and AAA sites included — is revealed on the coalition F10 map through the same decaying intel picture. See [Reconnaissance](../f10-menu/recon.md).

**JTAC eyes-on also marks the map**
Any target a JTAC (ground, drone, or player) has confirmed line-of-sight on now feeds the same intel picture automatically — no menu action needed. The mark stays at full confidence while the JTAC keeps watching; once it loses the target the confidence halves every {{cfg:elint.half_life_jtac_secs|3600}} seconds, so the mark stays on the map for hours instead of vanishing the moment the JTAC looks away. See [JTAC System](../f10-menu/jtac.md#f10-map-intel).

**Mechanized Infantry**
IFVs and APCs carry infantry: a squad gets out when the vehicle is destroyed, and armoured formations send it in to take a base. (Putting a squad out by hand came in v3.2.)

**CSAR — Combat Search & Rescue**
A lost aircraft's life can be won back. A downed pilot unit spawns at the crash site; a friendly helicopter can locate and extract them via the F10 → CSAR menu, giving the pilot the life back (where lives are enforced) and paying the rescuer {{cfg:csar.rescue_reward|0}} points. Come down inside a friendly objective's zone and the pilot recovers on their own — no helo needed. A downed pilot is held by an enemy-capture countdown ({{cfg:csar.capture_timer|15}} minutes here), but as long as a friendly rescue helicopter is near them the timer can't take them, so a pickup that's a few seconds late still works. See [Combat Search & Rescue](../f10-menu/csar.md).

**C-130 Hercules & Airdrop System**
A dedicated logistics role: the C-130 can deliver cargo, troops, and vehicles via parachute or LAPES (low-altitude extraction) runs to unprepared landing zones, with automatic detection-and-unpack on delivery — no manual trigger needed. See [C-130 Hercules & Airdrop](../advanced/c130-airdrop.md).

**Capture mechanics — health/infantry gate, troop scaling, consolidation, anti-revolving-door**
A base is capturable once its **health is 20% or less and every infantry defender is dead** — not when its logistics hit zero (a base whose garrison is wiped out to Health 0 drops to Neutral on its own, except a Command Center). The hold timer is **{{cfg:campaign_events.capture_time_secs|180}} s, divided by how many troop squads you have in the zone** (more squads = faster, never under 30 s). You can't stage troops or crates from a base that is itself capturable — bring them from elsewhere.

After the timer completes the base flips, then your troops **hold it through consolidation** ({{cfg:capture_consolidation_secs|300}} s of progress). During that hold **the enemy cannot start a fresh capture timer** — to take it back they have to wipe out your holding troops, and if they do, the base goes **Neutral**: the new garrison isn't on the map until consolidation ends, so it can't hold the base for you. For **{{cfg:campaign_events.capture_cooldown_secs|120}} s after any capture or Neutral flip** a cooldown blocks a new capture timer entirely.

On capture the previous owner's surviving units are removed and the new owner gets only a **light garrison — AAA and infantry, {{cfg:campaign_events.capture_garrison_revive_fraction|0.25}} of it, no SAMs** unless the server sets `capture_garrison_revive_include_sam`. Everything heavier rebuilds slowly through auto-repair or has to be delivered by deployable crate, so a freshly-taken base is a soft target you invest in rather than an instant fortress. A special SAM site is always open to capture (no health or infantry requirement), but the normal timer and consolidation still run. See [Capturing Objectives](../gameplay/capturing-objectives.md).

**Carrier groups change hands**
Disable an enemy carrier (sink its escorts to knock its logistics to 0) and take the naval base it's linked to, and the carrier group now **passes to the captor as their own ships** — the enemy task force is replaced by your coalition's carrier group in the same spot, with your deck slots. It comes across at 50% and can be brought back up with **carrier repair crates** (air-dropped or flown in by helo — {{cfg:carrier.repair_time|1800}} s at one crate, and stacking several divides the time) or, where the server configures them, the **Repair / Respawn Carrier** actions off the naval-base menu. A carrier whose linked naval base is still friendly and stocked also repairs automatically. An `-admin capture <objective> <blue|red|neutral>` command was also added to force any objective to change hands.

**Artillery — missile TELs, salvos, auto-turn**
The JTAC artillery menu now also commands **ballistic/cruise missile launchers** (Scud, Iskander, Silkworm), enforces each unit type's real min/max range, and adds a **"Fire All Groups Together"** salvo and an **"all ammo"** option. Batteries that spawn facing the wrong way now **reposition to bring the launcher onto the target bearing** before firing, so hull-traverse systems that used to silently no-op actually shoot. The **Move** action follows roads instead of driving cross-country. See [Artillery Missions](../advanced/artillery.md).

**ATIS & weather**
The airfield ATIS now reports the **real DCS runway designator** (it was deriving the number from runway heading and sometimes naming a runway that doesn't exist), fixes a mirrored surface-wind bearing, and adds field elevation, QFE, cloud base AGL, visibility and precipitation — all in **both metric and imperial**. Live weather sync also corrects the wind-speed units and syncs the upper (2000 m / 8000 m) wind layers, not just the surface.

**Last Stand**
A coalition reduced to {{cfg:last_stand.trigger_count|1}} primary objective(s) (airbases, naval bases, FARPs) gets a do-or-die countdown timer ({{cfg:last_stand.countdown_secs|3600}} s) instead of being able to turtle indefinitely. See [Round Rules](../gameplay/round-rules.md).

**Automated Convoys & Strategic Infrastructure**
Ground supply convoys run automatically between logistics hubs and the front — and can be interdicted. Real map buildings (warehouses, fuel depots, industrial complexes) near objectives, when destroyed, degrade that objective's logistics until a Logistics Repair Kit or a capture brings it back — a second, independent way to attack enemy supply. Each objective's logistics buildings carry `logi:` pins on the F10 map, for both sides, while the base is awake (an enemy nearby), so the map stays clean. See [Buildings at an Objective](../gameplay/objective-buildings.md). **Factories** are a new objective type that passively produces ground units for their owner. An objective flagged **fully detached** from the supply chain gets no automatic resupply at all — convoy, cargo plane, or otherwise — and has to be sustained by hand with transport crates and C-130 drops.

**Frontline on the F10 map**
When enabled, the division between blue-held and red-held ground is drawn as three smooth lines per front — blue on the blue side, white down the centre, red on the red side, with a gap between them. It's the zero line of a smooth influence field: every owned objective pulls the ground toward its side with a pull that fades over distance, so the front follows the overall shape of the theatre and ignores a lone base behind enemy lines. A theatre with an island and two land borders shows up as several distinct fronts; nothing is drawn where one side holds everything. Redraws whenever an objective changes hands.

**Live Weather Sync**
On servers that turn it on, real-world weather and time are written into the mission just before each scheduled restart, instead of being fixed at mission build time. See [Weather, ATIS & Time](../gameplay/weather.md#real-world-weather-and-time).

**Coalition tasking board**
Any player can post a task — CAP, CAS, SEAD, STRIKE, LOGISTICS, CSAR at a map
mark, or CAPTURE / SUPPLY against a base — and the whole coalition sees the area
and its pin on the F10 map, ranked into the briefing and called out on the GCI
net. Objective tasks **close themselves out** when the coalition actually does
the job. Usually free, {{cfg:actions.Blue.add-task.kind.AddTask.max_per_side|12}} slots per side. See
[The Tasking Board](../gameplay/tasking-board.md).

**AI helo missions**
Order an AI logistics helo to cold-start at a real field, fly, **land**, and
deliver — capture troops into an objective, or supply into a base running dry.
Shoot it down en route and nothing arrives. Orderable from any slot. See
[AI Helo Missions](../advanced/helo-missions.md).

**Capture Advisor**
`F10 → Objectives` now answers "why won't this base flip?" with a card listing
the specific blockers, the repair outlook, the post-capture cooldown, whether a
capture is already running, and which of your troops are in the zone — including
the ones that **cannot capture because of their troop type**. See
[Objectives Menu](../f10-menu/objectives.md).

**Materiel & the war economy**
Repairs and deployments are now paid for in a real commodity that has to
physically reach the base spending it — no materiel, no repair. Production
output scales with how much healthy territory a side holds (a factory is worth
four airbases), hubs keep an operational reserve, and **supply routing follows
the front line**: a base whose road is cut can only be resupplied by air. See
[Materiel & the War Economy](../gameplay/war-economy.md).

**Captured airframes**
Taking a base now inherits a fraction of the aircraft the losing side left on
the ramp — capped per type, and not flyable until the base is consolidated and
repaired.

**Auto-generated briefing & comms plan**
Every round writes its own per-coalition situational briefing — slot-entry
panel, six F10 pages, and the dashboard map — built from what your side has
actually detected. A server-wide frequency plan keeps the two coalitions on
non-overlapping radios. See [The Auto-Generated Briefing](../gameplay/briefing.md)
and [Comms Plan](../gameplay/comms-plan.md).

**Auto-generated navaids**
FARPs, FOBs, logistics hubs, naval bases and carrier groups — the objective
kinds DCS gives nothing — now get generated TACAN, NDB, ICLS, ACLS and Link-4,
allocated per round from per-coalition channel pools and re-lit when a base
changes hands. Listed in `F10 → Info → Navaids Directory`. See
[Navaids & Approaches](../gameplay/navaids.md).

**Objectives and Info menus**
Two new top-level F10 menus: base reports, threat lists and the Capture Advisor
under **Objectives**; your status, the situation briefing, support frequencies,
convoys in transit, navaids, weather and in-cockpit help under **Info**.

**F10 menus page instead of silently truncating**
DCS drops anything past the tenth entry in a radio menu, with no error. Every
list in the engine now spends its last slot on **`More >>`** and carries on
inside it, so the eleventh JTAC, deployable or objective is reachable instead of
invisible.

## New Tools & Interfaces

**In-DCS Cockpit UI**
An overlay panel that renders inside the DCS window itself (EWR reports, a C-130J CARP bombing-solution planner, crate spawning) for players who install it — strictly additive, the F10 menu is unchanged and always available alongside it.

**bfweb Ops Dashboard**
A full web dashboard: live tactical map with pilot names and NATO-style unit symbology (and a light/dark theme), A/A / A/G / Logistics leaderboard tabs, objective Health/Logistics/Supply/Fuel status with colour-graded bars and repair-progress percentages, sortable columns (ascending/descending) on the Objectives, Kill Feed and Admin tables, engine performance history and hardware monitoring, and Discord OAuth login. Carrier groups appear in the Objectives list with full status but no map position (their location stays hidden). Map objective icons are clean lucide symbols with no coloured glow, and the Pilots page flight/kill/deploy logs scroll cleanly on mobile. The **Briefing** page (navaids, radios, artillery, deployables, RWR/HARM threats, kneeboard PDF) is coalition-locked — you get your own side's briefing and can't pull the enemy's.

**Recon Intel Map (TARPS)**
A shared, coalition-only reconnaissance picture on the dashboard, built from F-14 TARPS photography. Upload your TARPS captures and they're geo-referenced from the filename metadata, perspective-warped onto the map, and made visible only to your own side. Includes a corner-drag align editor for lining a photo up with terrain, and it's wiped with the campaign. See [Recon Intel Map (TARPS)](../advanced/recon-intel-map.md).

**bfwiki**
This wiki — an admin-editable player reference, separate from the web dashboard, backed by the same login. Where one bfdb fronts several DCS servers, the wiki carries a **server selector**: the prose is shared, but every campaign number on a page is read live from the selected server's own engine config, so the two never disagree.

**Discord Integration**
Kill-streak achievement announcements, capture alerts with pilot attribution, and bot plugins for announcements, FAQ, rules, tickets, and server administration.

**In-game Help Menu**
A built-in F10 help menu for quick reference without leaving the game.

## See Also

- [Introduction](../introduction.md)
- [F10 Menu Overview](../f10-menu/overview.md)
- [Materiel & the War Economy](../gameplay/war-economy.md)
- [The Tasking Board](../gameplay/tasking-board.md)
- [C-130 Hercules & Airdrop](../advanced/c130-airdrop.md)
- [Capturing Objectives](../gameplay/capturing-objectives.md)
