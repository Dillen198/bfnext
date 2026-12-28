# Vector Strike Cockpit Plugin

An in-game panel for the Fowl Engine campaign — the F10 radio menu as
something you click instead of something you dig through, plus your status and
the EWR picture. Drawn with DCS's own GUI widgets, so it looks and behaves like
the briefing and ESC menus. Works in VR.

This is a **client-side DCS plugin**. You install it; the server doesn't, and
can't — DCS's mission-scripting state lives on the server and has no route to
a connecting player's screen. A script in your own `Scripts\Hooks` folder does.

![The panel](../bfdb/seed_wiki/images/cockpit-panel-menu.jpeg)
![The wheel](../bfdb/seed_wiki/images/cockpit-wheel-arc.jpeg)

## Download

From the [GitHub releases](https://github.com/Dillen198/bfnext/releases?q=cockpit-v&expanded=true),
tagged `cockpit-v<version>`:

- **`VectorStrike-Cockpit-Install.exe`** — the installer. This is what players want.
- **`VectorStrike-Cockpit-<version>.zip`** — the same files, for installing by
  hand or with a mod manager (below).

A server's bfdb always links the installer for the version it ships at
`/api/cockpit/plugin/installer`. The installer isn't code-signed, so Windows
may say it's from an unknown publisher: **More info → Run anyway**.

## Install

Run **`VectorStrike-Cockpit-Install.exe`**, press **Install**, restart DCS. That's it.
Close DCS first: the installer replaces a DLL that DCS holds open.

A window opens listing every DCS profile it found on your machine — `DCS`,
`DCS.openbeta`, a server profile, anything else named `DCS*`. They all start
ticked, because having more than one profile and installing into only one of
them is the usual reason the plugin "doesn't work". Untick any you don't want.

It looks for your Saved Games folder where Windows actually says it is, so a
Saved Games moved onto another drive or into OneDrive is still found. If yours
is somewhere it can't guess — you launch DCS with `--write-dir`, say — use
**Add profile...** and point at the folder with `Config` and `Logs` in it.

**Uninstall** is the button next to it. Your settings are left in place, so
reinstalling keeps your window position, opacity and key.

Everything is embedded in the exe: nothing to unzip, nothing to keep next to
it, no runtime to install, and no DCS game file touched.

### Updates

From 3.2 the plugin updates itself (**Update automatically** on the Special
page, on by default). When the server's bfdb ships a newer version
(`/api/cockpit/plugin/version`), `bfcockpit_net.dll` downloads that version's
installer from its GitHub release (`cockpit-v<version>`; the address is fixed
in the DLL, the server only supplies the version number) and its
`.minisig`, checks the signature against the cockpit release key compiled into
the DLL, and refuses to run anything that doesn't verify. A verified installer
goes into `%TEMP%\VectorStrikeCockpit\`, is checked once more from disk, and
is started hidden with
`--auto-update --write-dir <profile>`. It waits until DCS has let go of the
DLL, i.e. until DCS is closed, installs into that one profile, logs to
`Logs\bfcockpit-update.log` and exits. It never installs an older version
over a newer one.

### Scripted installs

`bfcockpit-install-cli.exe` is the same thing without the window — for rolling
it out across machines, or for seeing exactly where it looked when the window
found nothing.

```
bfcockpit-install-cli.exe --list                        just show what it finds
bfcockpit-install-cli.exe --yes                         don't ask, do all of them
bfcockpit-install-cli.exe --write-dir "D:\DCS profile"   a profile in an odd place
bfcockpit-install-cli.exe --search   "D:\Saved Games"    another place to look
bfcockpit-install-cli.exe --url http://192.168.1.50:8880 your own bfdb
bfcockpit-install-cli.exe --uninstall
```

`--write-dir` wants the folder DCS *writes* to — the one with `Config` and
`Logs` in it — not the folder DCS is installed in.

### Installing by hand, or with a mod manager

Two folders, mirroring a DCS profile:

```
Scripts\Hooks\bfcockpit.lua                      the panel
Mods\Services\BFCockpit\                         its Options -> Special page
Mods\Services\BFCockpit\bin\bfcockpit_net.dll    HTTPS for it
```

All go under `%USERPROFILE%\Saved Games\DCS\`. The script without the DLL
opens, but can only tell you the DLL is missing.

## Using it

| Key | |
| --- | --- |
| your **Comms / radio-menu** key | opens the panel |
| `Ctrl+Alt+C` (change it in Options → Special) | show / hide, from anywhere |
| `Ctrl+Alt+W` (change it in Options → Special) | the wheel (below) |

The panel has eight tabs (the last, WHEEL, edits the wheel -- see below):

- **MENU** — your whole F10 menu, live from the engine. Click a submenu to go
  in, **< Back** to come out, click a command to run it. Whatever F10 answers
  ("Need 3 crates", "you must land to spawn crates", the cargo list) appears
  in a box at the top of the list, instead of only flashing in the corner of
  the screen. No `More >>` paging: the F10 menu splits long lists into
  pages of nine, and the panel and the wheel put the pages back together
  into one list that scrolls. Clicking an opener such as `Actions>>` or
  `Ground Forces>>` takes you straight into the menu it builds.
- **CARGO** — what you are carrying and how much room is left, the crates
  lying near you (range and bearing), one-click Unpack / Load / Unload, the
  base-supply crates, and every deployable by category with **how many of
  each crate it needs**, what it weighs and what it costs. **SPAWN 1** and
  **SPAWN ALL n** fire the same F10 commands, with the same rules.
- **STATUS** — who you are, your side, points, lives and crates; your aircraft,
  position, altitude, heading and speed; your home base, the base you're
  parked at, and the nearest objective with range and bearing.
- **DASH** — the hosted campaign dashboard, dashboard.vectorstrike.org, in
  DCS's built-in browser, on this server's campaign. Works in single player
  too (it then shows the campaign's main server). If the page doesn't load,
  the panel shows its own version instead until the next server: the round
  and the time to the restart, who is online and flying, the bases at risk,
  each side's share of the objectives, a map of the theatre (each side's
  ground, the front line, the bases, and you), the bases that need attention
  with range and bearing from your jet, what each side is flying, the latest
  kills and captures, and the weather, refreshed every 15 seconds.
- **EWR** — threats, friendlies or ground intel, plus EWR calls on/off and
  imperial/metric.
- **JTAC** — your side's JTACs, nearest first, with range and bearing from
  you: each one's laser code, where it is working, what it is lasing (with
  the target's coordinates and elevation), what it can see, air defences near
  its target, and a danger-close warning when friendlies are within 1 km.
  Under each one: **SHIFT**, **AUTO**, **IR**, **SMOKE**, **9-LINE** (and
  **CLEAR FOCUS** when a mark is set), then its contacts, nearest first: click
  one in laser range and it lases that one. Orders go to
  `/api/cockpit/jtac/command`, run as the player's own `-jtac` command. The
  list needs an engine that sends `units` (v3.6 on); without it only the
  buttons show. **JTAC COMMANDS IN F10** opens MENU at F10 > JTAC for codes,
  artillery, bombers and the rest. Needs a bfdb with `/api/cockpit/jtac`; an
  older one says so.
- **LOG** — every message the server has sent you, newest first, tagged YOU /
  SIDE / ALL. The tab counts what arrived while you were looking elsewhere.
- **WIKI** — the player wiki, wiki.vectorstrike.org itself in DCS's built-in
  browser, with this server's numbers and in the dark theme. Works in single
  player too. If the site doesn't load, the panel shows its own version until
  the next server: pick a section, then a page; **< Back** and the crumb work
  as in MENU. A link to another page is a button under its paragraph. Numbers
  on a page (points, timings, costs) are the ones this server runs. Pictures
  load after a moment and are kept on disk, so they show at once next time.
  The box at the top finds pages: titles as you type, then pages that mention
  the words.

**-** and **+** in the corner change opacity; **X** hides the panel. Drag it
by its title bar and resize it from its edges. Position, size and opacity are
remembered.

## The wheel

A Flow-style radial menu in Vector Strike colours, for doing things without
reading anything.

- **Tap the wheel key** (`Ctrl+Alt+W` unless you change it). The wheel opens
  in the middle of the screen, or where the mouse is if you choose that.
- **Point** with your **head** (TrackIR or VR: a dot shows where you are
  pointing; turning the aircraft does not move it) or with the **mouse**, or
  a VR controller's laser, which DCS treats as the mouse. Whichever moved last
  wins.
- Pointing at a **group** (an F10 menu like Cargo, or a group you made) fans
  its contents out on an **arc** just outside it. Push further out onto the
  arc to pick one: no clicking into submenus. Picking the group itself opens
  it as the whole ring, for long lists.
- **Click**, or **tap the key again**, to fire what is lit up. The **hub** in
  the middle goes back a level, or closes the wheel at the top.
- What the server answers shows in a strip under the wheel. Anything that
  destroys or deletes has to be picked twice.
- **Keys only** (no mouse, no head): while the wheel is open, ← / → step
  round the ring, ↑ moves out onto a group's arc, ↓ comes back, Enter fires,
  Backspace goes back. Numpad (4 6 8 2, 5, 0) and Ctrl+Alt + arrows sets are
  on the Special page. The keys are only taken while the wheel is open; map a
  HOTAS hat to them with your stick's software. While keys drive, small head
  movements are ignored so a VR headset cannot steal the selection.
- **Live info** slots show a value instead of running a command (nearest
  objective with range and bearing, crates aboard, takeoff hold, points, last
  message); picking one opens the panel where it comes from.

**Building your own:** the panel's **WHEEL** tab edits the wheel for the
aircraft type you are in. Add F10 menus, live-info slots, panel shortcuts and
your own groups; reorder with ▲ ▼, change an item's icon, move pinned
commands into a group, rename groups, or reset to the default. The **☆** next
to any command in the MENU tab pins it to the wheel. Until you change it,
each aircraft gets a preset (logistics for helicopters and the C-130, combat
for everything else).

**Options → Special → Vector Strike** sets the wheel key, head pointing, how
far you turn your head to reach the ring (the arc is twice that), look-to-fire
dwell (off by default), size, colour (Vector Strike green, blue, amber, red,
white), opacity, where it opens and which keys drive it.

**VR:** the wheel is drawn larger and always opens where you are looking (DCS
locks its GUI to your head in VR), and head pointing works with the headset
exactly as with TrackIR.

The art (ring segments, arcs, the Vector Strike icon set) is generated by
`bfcockpit/tools/wheelgen.py` and `bfcockpit/tools/vsicons.py`.

A HOTAS button can open it through your stick software's key mapping: DCS
does not let a Hooks script add its own entry to the Controls page.

## Refuelling lights

Behind a friendly tanker, a small see-through panel shows its **pilot
director lights**: the UP/DOWN column on the left, FORE/AFT on the right,
five lamps each. The top lamp in each column is red (D: fly down, F: fly
forward), then green, the centre, green, and red at the bottom (U: fly
up, A: fly aft), the way a KC-135's belly reads. Arrows either side light
when you are off to one side. Clicks go through it to the cockpit.

- **KC-135 (boom):** the lamps are the tanker's own. DCS's KC-135 drives
  its director lights as model arguments 73 and 74; the engine reads them,
  so the panel lights exactly what the tanker shows (tag `TANKER`).
  `CONTACT` lights while you are on the boom.
- **Drogue tankers** (KC-130, KC-135MPRS, IL-78M, S-3B, A-6E): the pod's
  light underneath (amber `CLEARED`, green `FUEL`, red `BACK OFF`) and
  lamps that steer you to the basket you are lined up on, with the
  correction in metres below them.

Where a drogue's basket is depends on the tanker and on where your jet's
probe sits, so the engine **learns it**: each time DCS says a receiver
connected, it keeps where that jet type was behind that tanker type
(`fowl_aar_contacts.json` in the server's Saved Games profile, the median
of the last 31). Until a type has three contacts it steers by a built-in
estimate (tag `EST`, then `LEARNED`). A boom never steers by an estimate:
away from the tanker's own lights it shows only range and closure.

The server can't send the tanker's position to your PC (object export is
off), so the engine works out the cue five times a second and bfdb serves
it at `/api/cockpit/aar`. Between updates the panel moves it on with your
own velocity, so it follows your stick at frame rate. On the **training
range** the plugin finds the range's own API (`range_api`, below) and
runs only the lights there. **Options → Special → Vector Strike → Air
refuelling** turns them off, and sets their size and where they sit.

## Settings

**Options → Special → Vector Strike** sets:

- the show/hide **key**: any letter, digit, F1–F12, numpad digit, Insert,
  Delete, Home, End or Pause, with any of Ctrl / Alt / Shift;
- whether the **Comms key** also opens the panel;
- the **panel size** (Auto is 100% on a monitor, 135% in VR).

Changes apply within a few seconds, even mid-mission.

Everything else is in `%USERPROFILE%\Saved Games\DCS\Config\BFCockpit.lua`,
which the first run writes. Every key is optional:

```lua
cockpit = {
    api      = "https://api.vectorstrike.org",
    range_api = "https://range-api.vectorstrike.org",  -- asked when api does not know the server
    instance = nil,     -- pin a server, e.g. "vs1"
    opacity  = 0.95,
    vr       = "auto",  -- "on" / "off" to force
}
```

`toggle_key`, `open_on_radio_menu` and `scale` in that file are used only
until the Special page has been saved once. A settings file from version 1 is
picked up as it is: a custom `url` becomes `api`.

## VR

Detected automatically from your own DCS options. The window centres itself,
opens larger, and everything in it is scaled up, because a headset cursor
lands near a target more often than on it. Turn `scale` up if your headset
wants more.

## Several servers

Nothing to configure. The plugin tells the campaign which server you're on. If
it ever shows the wrong one, pin it with `instance`.

## How the server knows it is you

The first time you open the panel on a server, the plugin makes up a random
key and sends it to the campaign server as a chat line (`-cockpitkey ...`)
from your own DCS. The server swallows that line — nobody sees it, and it is
not logged — and from then on only requests carrying that key act as you.
Your player number alone is not enough, so nobody else can drive your F10
menu. The key is never written to `dcs.log`, and a new one is made every time
you connect. It comes from Windows' own secure random generator, and travels
in a request header (`X-Cockpit-Key`), not in the address.

The chat line only goes to a server the campaign knows: before sending it the
plugin asks the campaign API whether this server's name is one of its
servers. On anybody else's server the panel says so and stays off, and the
key is never typed into their chat. A pinned `instance` skips that question
(you are saying which server this is), so take the pin out before you play
elsewhere.

If `dcs.log` says `bfcockpit_net.dll is from version ...` or `is older than
this script`, the DLL and the script come from different builds (a copy made
by hand, or an update that stopped halfway): re-run the installer.

## If it doesn't work

Everything it does is logged. Open

```
%USERPROFILE%\Saved Games\DCS\Logs\dcs.log
```

and search for `BFCOCKPIT`. You'll see the version that loaded, whether the
DLL loaded, whether VR was detected and which key is bound. Bring those lines
to the Discord.

- **Nothing in the log** — the script isn't in `Scripts\Hooks`. Re-run the
  installer.
- **The panel says `bfcockpit_net.dll is missing`** — re-run the installer
  with DCS closed.
- **The panel says it can't reach the campaign server** — the message names
  the reason (DNS, TLS, refused, timed out). Check the `api` setting.

## What it touches

`<DCS profile>\Scripts\Hooks\bfcockpit.lua`, `<DCS profile>\Mods\Services\BFCockpit\`
and, if you don't already have one, `<DCS profile>\Config\BFCockpit.lua`. The
WIKI tab keeps the pages and pictures it has shown in
`Mods\Services\BFCockpit\cache\wiki\` (a few MB at most; safe to delete;
**Uninstall** removes it with the rest), and the DASH tab its current map in
`Mods\Services\BFCockpit\cache\dash\` (one picture).
DCS itself stores the Special-page choices in its own `Config\options.lua`. No
DCS install files are modified, nothing is written to the registry, and
nothing is added to startup.

## Do I need to change MissionScripting.lua?

**No.** That file sanitizes the *mission scripting* Lua state, where mission
`.miz` code runs. The plugin runs in the GUI/hooks state, which DCS never
sanitizes — that's why it can draw windows and load its DLL. (Server admins:
your *server* still needs the sanitize block removed for `require("bflib")`;
that is unrelated to this plugin.)

## For developers

```
bfcockpit/
  Scripts/Hooks/bfcockpit.lua   the panel: dxgui widgets, API client, key
  Mods/Services/BFCockpit/      the Options -> Special page (declare_plugin)
  net/                          bfcockpit_net.dll (crate bfcockpit-net)
  installer/                    bfcockpit-install(.exe / -cli.exe)
```

Build the DLL before the installer — Cargo can't build a cdylib as a
dependency, so the installer's `build.rs` embeds whatever is in
`target/release/` (or `$BFCOCKPIT_NET_DLL`). Built without it, the installer
warns at build time and refuses to install.

```
. .\setup-build.ps1
cargo build --release -p bfcockpit-net
cargo build --release -p bfcockpit-installer
```

### Carrier deck: hangar start and tow (hangar start works in DCS; the tow is untested)

On a cold start on a Nimitz-class carrier (ships 310-345 m long) the panel
moves you onto a free hangar stand (DCS's own, the ones its AI deck crew uses:
`hangar_parking_slots` in `CoreMods/tech/USS_Nimitz/scripts/GroundCrew.lua`),
and a DECK tab (shown only on a carrier) offers a tow. The tow runs as steps,
in the deck crew's order:

1. the tug drives up to your nose and hooks the tow bar up;
2. chocks and chains come off;
3. you are pushed back out of the stand and towed down the hangar to the
   elevator's bay (never the elevator you spawned on: DCS keeps you on that
   spot and would carry you down with it);
4. the elevator comes down, and you are pushed tail first onto it;
5. chocks on, tow bar off, and the tug drives back into the hangar;
6. the elevator raises you to the flight deck;
7. a deck tug drives up and hooks up, the chocks come off, and you are towed
   clear to a parking spot;
8. chocks and chains on, and the tug drives away.

Like a real tug, it only ever moves the aircraft along its own nose-to-tail
line or pivots it on the spot. If the aircraft hardly moves, something holds it
(the parking brake, the chocks) and the panel says so. The DECK tab's toggle
(`hangar_start` in `bfcockpit.lua`'s config) turns the hangar start off. The
controller is `deck_api` in `Scripts/Hooks/bfcockpit.lua`.

The chocks: DCS's F8 menu runs in the same GUI Lua state as the panel and asks
the ground crew with `wMsgLeaderGroundToggleWheelChocks` through the player's
communicator (in its `data` table). The panel finds that table through
`getCommunicatorId`'s upvalue and sends the same message. If it can't, it asks
the player to use F8 > Ground Crew > Wheel chocks and press a button when done.

`bfcockpit_net.dll` 1.2 does the moving with its `deck` table
(`net/src/deck.rs`). Only the player's own DCS can move their aircraft, and
DCS's SDK has no call for it, so it uses functions WorldGeneral.dll, edObjects
and Transport.dll export by name (`WorldManager::HumanPtr`,
`MovingObject::Position`/`ForcePosition`, `viObjectManager::GetBoxList`, the
`woShip` elevator calls). It finds them with GetProcAddress at run time, so
there are no hard-coded addresses. `Position()` and `Position(double)` are one
function in MovingObject, so both vtable slots match; an aircraft overrides
them apart, and the probe keeps the slot whose point is within 2 m of the
Export API's own-ship `Position`. Nothing moves before that check passes. A
tow step is at most 3 m; the one jump into the hangar is at most 400 m and must
stay on the ship. This depends on undocumented DCS internals: a DCS update can
break it, and ED's licence may not allow it.

With `deck_crew` on (the default; it was `deck_server`, off until the servers
ran bflib's `src/deck.rs`, and an old saved `deck_server` is dropped) the panel also
asks the engine, with a chat line it swallows (`-cockpitdeck lower|raise <i>`,
`-cockpitdeck tug on|off`), to work the elevator for everyone and to spawn an
AS32-31A tow tractor. DCS can't put a static in the hangar, so the tractor is
spawned under the sea and the panel drives it on your screen, as the
BetteraircraftCarrier mod does; other players don't see it. DCS has no tow
bar model, so the tractor stands with its hitch at the nose wheel. Without the
server there is no tug, and the elevator moves on your screen only.

What happens goes to `Logs/dcs.log` as `BFCOCKPIT: deck: ...` lines (the
probe, the carrier, the stand, the tug, the chocks, every step).

### Releasing

`bfcockpit/release.ps1` builds both crates (`--locked`), signs, and publishes
GitHub release `cockpit-v<BFCOCKPIT_VERSION>` with
`VectorStrike-Cockpit-Install.exe`, `VectorStrike-Cockpit-<version>.zip` and a
`.minisig` for each. The **Cockpit release** Action
(`.github/workflows/cockpit-release.yml`) does the same in three jobs -- build
with no secrets, sign on the `cockpit-release` environment, publish -- like the
engine's (`deploy/auto-update.md`, "The Engine release GitHub Action").

```
.\bfcockpit\release.ps1 -DryRun     # build + sign into %TEMP%\fowl-cockpit-release
.\bfcockpit\release.ps1             # build + sign + publish
```

`bfcockpit_net.dll` runs an update only if its `.minisig` verifies against
`net/updater.pub`, compiled in. A DLL built while that file is empty refuses
every update, and `release.ps1` won't build one. The key is a `tauri signer`
(minisign) key of its own: not the engine's, not the Manager's, since this one
decides what runs on players' PCs.

**One-time key setup (user action; nothing here makes or commits a private key):**

1. Make the key, with a password, on the PC you release from:
   ```
   cd bfmanager; npm ci --ignore-scripts
   npx tauri signer generate -w "$env:USERPROFILE\.tauri\fowl-cockpit.key"
   ```
   Back up `fowl-cockpit.key` and its password off that PC. Lose it and no
   installed copy will take an update again until players reinstall by hand.
2. Copy `fowl-cockpit.key.pub` over `bfcockpit/net/updater.pub` (the whole
   file as written; a plain minisign `.pub` works too), check that
   `cargo test --release -p bfcockpit-net` passes, and commit it.
3. For the Action: **Settings -> Environments -> `cockpit-release`**, add
   required reviewers, limit deployment branches to `vector` and `main`, and
   add the secrets `FOWL_COCKPIT_SIGNING_KEY` (the contents of
   `fowl-cockpit.key`) and `FOWL_COCKPIT_SIGNING_PASSWORD`. Locally, put the
   password in `$env:FOWL_COCKPIT_SIGNING_PASSWORD` instead.

**The first signed release.** Copies from before this change (3.3.0 and
older) don't check signatures, so the first release with the new DLL reaches
them unverified, as every release has until now. Copies from that release on
verify every update after it. In order:

1. Bump `BFCOCKPIT_VERSION`, commit (with `updater.pub`), push.
2. Publish `cockpit-v<that version>` with `release.ps1` or the Action. Check
   that both `.minisig` assets are on the release.
3. Only then deploy the bfdb built from that commit. bfdb advertises the
   version embedded in it (`/api/cockpit/plugin/version`), so players start
   fetching as soon as it runs, and a release that isn't there yet just fails.

To check a built installer against the compiled-in key:
`$env:BFCOCKPIT_VERIFY = "<path>\VectorStrike-Cockpit-Install.exe"; cargo test --release -p bfcockpit-net verify_release_file -- --ignored`.

Rotating the key: ship one release whose DLL carries the NEW `updater.pub`,
signed with the OLD key (`release.ps1 -Rotating`), then sign everything after
it with the new key.

**Why native widgets.** Version 1 hosted a web page in DCS's embedded Chromium
(`WebViewWidget`). When that browser comes up changed between DCS builds, and a
page that fails there is a blank grey box with no console. Version 2 has no
browser: the panel is `Window` / `Button` / `Static` / `ScrollPane` with skins
copied from DCS's own and recoloured, the same approach
[rkusa/dcs-scratchpad](https://github.com/rkusa/dcs-scratchpad) has shipped for
years.

**Why a DLL.** DCS's Lua has LuaSocket but no TLS, and a blocking request on
the GUI thread freezes the sim. `bfcockpit_net` runs HTTPS on background
threads: `request(method, url, body, timeout)` returns an id at once, and
`poll()` — called once a frame — returns whatever has finished. It never
raises a Lua error: raising one from Rust inside DCS's `lua.dll` corrupts the
heap and kills the process, so failures come back as values.

**Why "hidden" isn't hidden.** A dxgui window that is `setVisible(false)` stops
receiving its hotkeys. So the window is made once and never hidden for real:
hidden is DCS's own near-invisible chat-minimised skin, no cursor, no
children, and a 1x1 size so it can't catch a click meant for a cockpit switch.

**The WIKI tab.** Pages come from bfwiki's own routes (`/api/wiki/pages/<slug>`,
`/api/wiki/facts` for the `{{cfg:...}}` numbers); the index with each page's
`updated_at`, the full-text search and the pictures from
`/api/cockpit/wiki/*` (`bfdb/src/cockpit_wiki.rs`). dxgui shows a picture only
from a local file, so `/api/cockpit/wiki/image/<id>/info?w=` says what the file
will be and `bfcockpit_net.dll`'s `download` (1.1) writes it into the cache:
PNGs scaled to the panel's width, SVG diagrams rasterised to PNG by resvg on
the server, JPEGs as they are (dxgui scales them). A 1.0 DLL has no
`download`: the tab still works, with the pictures' alt text in their place.

**The DASH tab.** One request, `/api/cockpit/dash` (`bfdb/src/cockpit_dash.rs`),
every 15 s while the tab shows: the public web dashboard's data
(`/api/objectives`, `/api/frontline`, `/api/stats`, kills, captures, who is
online) put together on the server, so the GUI thread decodes one small table.
It needs no key on a public campaign; a non-public one wants the panel's key.
The map is a PNG bfdb draws (an SVG rasterised by resvg): each base's ground
shaded by its owner (the web map's Voronoi territory, cut to the coast where
`bfweb/src/lib/territory.ts` has one), the engine's front line and the bases.
The answer names it by a `rev` that changes only when what it shows does, so
the panel downloads a new picture only then (`/api/cockpit/dash/map?w=&rev=`,
no key: the rev comes only with the dashboard answer) and deletes the old one.
Your position is a marker the panel puts over the picture from its bounds and
your STATUS position, so it moves between pictures and one picture serves
everyone.

**The web views** (what the DASH and WIKI tabs are; there is no button for
them) load the hosted dashboard (`dashboard_url`,
`https://dashboard.vectorstrike.org`) and the wiki (`wiki_url`,
`https://wiki.vectorstrike.org`) with `?server=<DCS server name>` (or
`?instance=` when pinned) and `&theme=dark`, each into its own dxgui
`WebViewWidget` in the pane's place: bfweb and bfwiki themselves, as players
see them in a browser. Both sites build for Chromium 106, DCS's embedded
CEF (`build.target` in their `vite.config.ts`). This is how version 1 drew
the whole panel, given up because DCS's embedded browser changes between
builds and a page that fails is a grey box; so a browser is made only when
its tab first shows, the page is loaded on `browserCreated` (with a 2 s
fallback, v1's lesson), and if it has not reported itself loaded within
10 s, or `onMountFailed` fires, that tab goes back to its native view until
the next server and says why in the status line. A DCS without
`WebViewWidget` gets the native views too. The dashboard waits until the
server is confirmed; the wiki is public and loads anywhere. No key goes in
either address, so the dashboard shows public campaigns only, and your own
position is not on its map.

**Testing outside DCS.** `D:\DCS World\bin-mt\luae.exe` is a plain interpreter
on DCS's `lua.dll`, so the DLL can be exercised for real with it. The script
runs under it too: `luae.exe bfcockpit\tools\luatest.lua` loads the real
`bfcockpit.lua` with stand-ins for the dxgui modules, `net` and the DLL, puts
every `bfdb/seed_wiki` page through the WIKI tab, a sample dashboard through
the DASH tab (map download, the marker's place, a new map replacing the old)
and checks the tab bar fits.
The pixels still need a look in DCS.
