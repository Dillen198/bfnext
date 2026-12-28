# Gulf Ablaze: first test in DCS

On the build PC, in a DCS profile of its own (`Saved Games\DCS.gulftest`), so
the normal one stays as it is. The kit is in
`Saved Games\DCS\Missions\Vector\gulf\test\`.

## Start

1. Close DCS. In PowerShell, set up the profile:
   `& "E:\Saved Games\DCS\Missions\Vector\gulf\test\install_test.ps1"`
2. Let missions load the engine:
   `& "E:\Saved Games\DCS\Missions\Vector\gulf\test\mission_scripting.ps1" -On`
   **While this is on, any mission you load can read and write files and run
   programs on the PC.** Join no other server until it is off again.
3. Start DCS with the profile: `& "F:\DCS World\bin-mt\DCS.exe" -w DCS.gulftest`
   It asks for your DCS login the first time.
4. Multiplayer > New Server: a password, not public, and
   `DCS.gulftest\Missions\GULF.miz`. Start, and join a side.

## Look for

Logs are in `Saved Games\DCS.gulftest\Logs\`: `dcs.log` (DCS) and `bfnext.txt`
(the engine).

**First five minutes**

| | Good | Bad |
|---|---|---|
| The mission starts | Objectives on the F10 map, blue south, red north | A box or log line `THE MISSION CANNOT START`: stop, the text says why |
| Unit types | nothing | `not classified`, `missing ... template` |
| Sea lanes | `[SEA_LANE] 6 sea lanes configured` | `runs aground`, `is not open water` |
| Patrols | `[NAVAL_PATROL] ... at sea`, four times | `could not sail` |
| Fleets | Both carrier groups afloat and moving | On land, or stopped |

**First hour**

| | What to see |
|---|---|
| Spawning | A jet at Al Dhafra, a helicopter at a FOB's pad (Salib, Bukha), one on the carrier; the same for the RSII at Bandar Abbas and Larak |
| Garrisons | Vehicles on open ground. Look first at **Jebel Ali Port** (spread among buildings) and the islands |
| SAM sites | The Hawks in hills (`SAM_SITES.md` in the build folder): upright, not sliding, and they fire |
| The blockade | `blockade: ... sailing` in `bfnext.txt`, a tanker on the lane west of Khasab |
| Silkworms | `battery ... ordered to fire on`, then a missile. **`never fired` means DCS's AI ignores the order**: the main unknown |
| Boats | They leave Larak, Suza, Salakh, Seerik or Greater Tunb and reach the ship without running ashore |
| The RSII patrol | Whether its warships sink every merchant by themselves; if so the patrol moves north |
| AI ground forces | None drives into the sea; no truck convoy sets out for an island |
| Supply | Fujairah, Port Rashid, Shiraz, Lar and Kerman have no road from the hubs: do aircraft keep them stocked? |
| Performance | Server FPS with both sides' AI running |

## Afterwards

1. Quit DCS and put its own file back:
   `& "E:\Saved Games\DCS\Missions\Vector\gulf\test\mission_scripting.ps1" -Off`
2. Keep `DCS.gulftest\Logs`: the next fixes come from it.

`test\start_test.ps1` does steps 2 and 3 in one go for a test that needs nobody
to fly, and puts DCS's own file back when DCS closes.

To start a new round, delete `DCS.gulftest\GULF` (the save) before starting. A
new build goes in with `install_test.ps1`.
