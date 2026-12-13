# Live GCI (AWACS Radio Calls)

On servers that run it, a **live GCI controller** watches your coalition's
radar picture and calls threats to you **by your pilot name / flight callsign**
over SRS — like a human AWACS/CRC controller, not the F10
[EWR](../f10-menu/ewr.md) text report. It talks on its own; on many servers you
can also key up and ask it questions.

- **Blue** controller is usually **Magic**, **Red** is usually **Overlord**
  (the server sets the names and the frequency).
- Everything it says is **fog-of-war true** — if your coalition's EWR / AWACS /
  fighter radars are not painting a contact, GCI does not know about it either.
- **Players only.** GCI never controls or talks to AI flights.

---

## Getting set up

On servers that publish it, this note appears for
{{cfg:gci_briefing.display_secs|20}} seconds when you take a slot:

```dcsmessage
GCI: Magic on 251.0 AM (SRS)
```

The callsign is your side's (Blue {{cfg:gci_briefing.blue_callsign|Magic}},
Red {{cfg:gci_briefing.red_callsign|Overlord}}), and the server may add a line of
its own under it.

1. **Find the frequency.** It is in that note, and on the
   [comms plan](comms-plan.md) in your briefing.
2. **Tune it in SRS.** Put the GCI frequency on a radio you can hear (COM2 /
   the guard radio / an SRS overlay preset). AM vs FM matters — match what the
   note says. **GCI only speaks first to pilots tuned to it:** it reads the SRS
   client list, and while your radios are off its frequency it holds your
   calls (the moment you tune in, a threat it holds for you is called).
3. **Fly.** Once you are airborne GCI starts tracking your flight and will
   start calling contacts as they appear.

You do **not** have to check in or ask for anything — the proactive calls come
regardless. Checking in is just good manners and lets you confirm two-way.

---

## Talking to GCI

SRS set-up, your name and callsign, and how calls are heard are on
[Talking on the Radio](../getting-started/radio-and-voice.md).

On servers with **speech recognition** enabled you can key up on the GCI
frequency and ask. Two rules make it work:

- **Say the controller's name first** — *"Magic, …"*. GCI ignores anything not
  addressed to it.
- **Speak clearly, plain brevity.** The recogniser is trained on English
  aircrew phraseology. Short sentences. Numbers as digits ("two seven zero",
  not "two hundred seventy").

GCI leaves a short quiet gap between its own transmissions so you have room to
talk, and it listens before it keys up so it won't step on you.

### What you can ask

| Say | You get back |
|---|---|
| *"Magic, **radio check**"* | *"loud and clear"* — confirms two-way. |
| *"Magic, **checking in**"* / *"…on station"* | *"radar contact, 2 groups on the picture"*, or *"radar contact, picture clean"*. |
| *"Magic, **alpha check**"* | your own position as bullseye bearing/range — a nav sanity check. |
| *"Magic, **bogey dope**"* | your nearest hostile group: bearing, range, altitude, aspect, and what it is. |
| *"Magic, **picture**"* | the whole picture — every group GCI holds for you, nearest first, with a group label. |
| *"Magic, **declare**"* / *"…declare bullseye 270 40"* | **hostile** or **clean** for the contact nearest you (or nearest the bullseye point you named). |
| *"Magic, **snaplock**"* | quick hostile / clean confirmation on the group you're pointing at. |
| *"Magic, **commit**"* | The nearest group's BRAA ending *"your control"*; GCI then feeds you **intercept vectors**, see below. |

### A worked intercept

```
You:    Magic, Viper 1-1, checking in, angels 25.
Magic:  Viper 1-1, Magic, radar contact, 1 group on the picture.
Magic:  Viper 1-1, single group, BRAA 040 for 38, 22 thousand, hot, hostile Flankers.
You:    Magic, Viper 1-1, bogey dope.
Magic:  Viper 1-1, Magic, single group, BRAA 042 for 30, 22 thousand, hot, hostile Flankers.
You:    Magic, Viper 1-1, commit.
Magic:  Viper 1-1, Magic, single group, BRAA 042 for 30, 22 thousand, hot, hostile Flankers, your control.
Magic:  Viper 1-1, Magic, come right 055, single group, BRAA 048 for 25, 22 thousand, hot.
Magic:  Viper 1-1, Magic, come left 040, single group, BRAA 041 for 14, 22 thousand, hot.
Magic:  Viper 1-1, merged, merged.
   …after the fight…
Magic:  Viper 1-1, Magic, splash, 040 for 22.
Magic:  Viper 1-1, Magic, clean, resume CAP.
```

Numbers are spoken digit by digit ("zero four zero"). Under **commit**, GCI
works out a lead-collision heading and gives you a turn call ("come left / come
right / continue heading") at most every 10 seconds until you're inside 3 miles
("merged, merged"). It ends the intercept with "clean, resume CAP" when the
group is dead, gone, or more than 60 miles away.

---

## Tuning your own calls

Set these in-game with chat commands, or from the F10 menu under
**GCI/EWR → GCI Voice** (see [GCI / EWR](../f10-menu/ewr.md#gci-voice)):

| Command | F10 entry | Effect |
|---|---|---|
| `-gci` (or `-gci status`) | | Show your settings and this list |
| `-gci on` / `-gci off` | `Toggle GCI Calls` | Off takes you out of the controller's picture entirely: no calls **and** no answers |
| `-gci callouts` / `-gci quiet` | `Toggle Auto Callouts` | Unprompted calls on or off. With them off GCI still answers when you key up |
| `-gci imperial` / `-gci metric` | `Units: Imperial` / `Units: Metric` | Range in nautical miles and altitude in thousands of feet, **or** kilometres and metres |
| `-gci braa` | `Reference: BRAA` | Position as bearing/range **from your jet** |
| `-gci bulls` | `Reference: Bullseye` | Position as bearing/range **from the bullseye** |
| `-gci clock` | `Reference: Clock` | Position as a **clock code + high/low** relative to your nose |
| `-gci radius 20` / `-gci radius auto` | `GCI/EWR → Threat Radius` | Only hear about hostile air inside 20 nm (5-160). Also limits the automatic EWR text reports. `auto` = the server's scaled radius, see below. Also on the cockpit panel's EWR tab |
| `-gci auto` | `Units: Server Default` (units only) | Back to the server's default units, reference and threat radius |

```dcsmessage
GCI voice: ON | auto callouts: OFF | units: server default | reference: BRAA (own jet) | threat radius: automatic
  -gci on | off              GCI on or off entirely
  -gci callouts | quiet      unprompted calls on or off
  -gci metric | imperial     spoken units
  -gci braa | bulls | clock   position reference
  -gci radius 20 | auto      only call hostile air inside 20 nm (EWR text too)
  -gci auto                  follow the server defaults
```

Your choices follow you across slots until the mission restarts, except the
threat radius, which is kept with your pilot for the rest of the round.

### Threat radius

GCI only speaks first about hostile air that matters to you:

- **Inside your radius.** Left on `auto`, the radius depends on the contact:
  how far its missiles reach plus 30 seconds of its closure. That is about
  25-30 nm for a fighter with radar missiles, more for a Tomcat or a Foxhound
  coming fast, and 15 nm for helicopters, bombers and gun or heater-only
  types. It never goes past the server's ceiling ({{cfg:ewr_threat_max_nm|40}} nm
  for the EWR text). Set a number and that is the radius for everything.
- **Pointed at you or able to shoot.** Inside the radius a group is called
  when it is hot or flanking toward you, or already within its own weapons
  range. A group beaming or running cold outside its reach is left for the
  picture.
- **Once per group.** A group is announced once when it comes inside your
  radius. A THREAT about it is repeated at most every 90 s while it stays a
  threat, and other updates about it (turned hot, new altitude, fill-in) at
  most every 60 s.
- **One THREAT for everyone it threatens.** When a group threatens several
  flights, GCI says one call naming them all instead of one each. See
  [Flying together](#flying-together).

Asking always gets you everything: PICTURE, BOGEY DOPE and the F10 `Report`
are not limited by the radius.

### Flying together

Four of you in the same airspace used to hear four THREAT calls about the
same group. Now GCI gathers everyone a group threatens (each pilot's own
radius still decides who that is) and makes **one** call:

```
Magic:  Viper flight, Magic, threat, two ship, 010 for 24, 22 thousand, hot, hostile Flankers.
Magic:  KillerDog, Colt 1-1, Magic, threat, two ship, bullseye 040 for 50, 22 thousand, track south, hostile Flankers.
```

- **Who is named.** Pilots of one ATO sortie (Viper 1-1, Viper 1-2, ...) are "Viper flight";
  anyone else is named by their own callsign, all in one call.
- **Where.** If every one of you would hear the same BRAA within 5° and
  1 nm, the call gives BRAA from the middle of the group of you. Spread out
  (or if anyone chose `-gci bulls`) it gives the group's **bullseye** position
  and the direction it is tracking instead.
- **Repeats.** The 90 s THREAT repeat belongs to the hostile group: the next
  call about it goes to everyone it still threatens. If it starts threatening
  another flight in between, that flight gets its own first call straight
  away.
- **Alone,** you hear exactly what you heard before, in your own units and
  reference.

---

## Calls you will hear (unprompted)

| Call | Meaning |
|------|---------|
| *"…, threat, single group, BRAA 340 for 22, 18 thousand, hot"* | A hostile can shoot you, or will within about 30 s: inside its weapons range and not running away, or inside 5 nm whatever it is doing. Highest priority — it jumps the quiet timer. |
| *"…, bogey, BRAA 090 for 38, 22 thousand, flank"* | A fresh radar hit, no ID yet. It **ripens**: after ~15 s *"bandit Flanker"*, then *"hostile Flanker"* once the track is solid. |
| *"…, single group, BRAA 090 for 32, 24 thousand, flank, hostile fighters"* | A group came inside your threat radius pointed at you (not yet a threat). |
| *"…, north group … / south group …"* | When several flights see the same raid, GCI names groups by direction ("north / south / center group") so the whole coalition shares one picture. |
| *"…, single group, … , hot"* re-call | A group you were told about turned hot, closed inside 10 nm, or changed altitude block. |
| *"…, single group cold, extending"* | A threat turned away. |
| *"…, lead group now two ship"* | The group's count changed. |
| *"…, groups splitting, two groups"* / *"groups converging, single group"* | One group broke into several, or several merged into one. |
| *"…, merged"* | A hostile is inside ~3 nm of you. |
| *"…, single group faded, last bullseye 270 for 50"* | A group you were told about dropped off radar. |
| *"…, splash, 270 for 12"* | A hostile you were warned about went down. |
| *"…, Magic, SAM launch, 210 for 18, defend, defend"* | An enemy SAM missile is in the air near you. |
| *"…, Magic, medium range SAM threat, 210 for 24, defend"* | A live enemy SAM's engagement ring now covers you. |
| *"all players, Magic, chute observed, bullseye 270 for 30"* | A friendly ejected — CSAR cue. |
| *"all players, Magic, tumbleweed, negative radar"* | The coalition radar net is down. |
| *"all players, Magic, support. Texaco, bullseye 090 for 45, angels 22."* | Where your tanker / AWACS is (periodic). |
| *"…, picture, 2 groups. Lead group bullseye 270 for 45 …"* / *"…, picture clean"* | Periodic situation update. |

---

## Brevity glossary

| Term | Meaning |
|---|---|
| **BRAA** | Bearing, Range, Altitude, Aspect — the four numbers in a contact call. Bearing/range are **from your jet** unless you asked for bullseye. |
| **Bullseye** | A fixed reference point both sides share. "Bullseye 270 for 40" = 40 nm on the 270° radial from it. Your briefing may give it a **codeword** GCI will use instead of the word "bullseye". |
| **Hot / Flank / Beam / Cold** | The contact's aspect relative to you: nose-on / ~45° off / ~90° off (side-on) / tail-on and running. |
| **Angels / thousand** | Altitude in thousands of feet. "Angels 22" = 22,000 ft. |
| **Bogey → Bandit → Hostile** | Unknown → radar-identified threat → confirmed hostile. GCI ripens the ID as the track firms up. |
| **Single group / two ship / heavy** | How many aircraft are flying together as one group. |
| **Threat** | This contact can kill you *now* — react. |
| **Defend** | A weapon is in the air — go defensive immediately. |
| **Merged** | Inside ~3 nm — visual / WVR range. |
| **Faded** | Lost radar contact; last known position given. |
| **Splash** | Confirmed kill. |
| **Clean** | Nothing hostile where you're looking. |
| **Tumbleweed** | GCI has lost its own radar picture — you're on your own sensors. |
| **Picture** | The full tactical air situation, groups nearest-first. |

---

## The human GCI seat

A commander (or an admin) can take the GCI seat from the dashboard: open
**TACMAP**, press **SCOPE**, and use the **GCI seat** button at the bottom
left of the radar scope. Type a call of up to 200 characters and press
**Transmit** or Enter. The server's GCI voice speaks it on your side's GCI
frequency over SRS, ahead of the automatic calls.

So a commander watching the whole picture can talk to pilots directly ("Viper
flight, push north, two groups inbound to Kutaisi") without being in DCS. If
the radio is busy with another call, wait a moment and send again.

## Notes & limits

- **One call per flight per cycle** and there's a short cooldown between calls
  to any one flight, so the frequency doesn't flood. Threat / SAM / splash /
  vector calls always come through, and a THREAT about one group is one call
  for every flight it threatens.
- **Tuned in to be called.** Unprompted calls only go to pilots whose SRS is
  tuned to the GCI frequency (in the jet, or an external SRS client with your
  pilot name). If the server's SRS doesn't share who is tuned to what, GCI
  calls everyone as before.
- Contact **type** ("Flankers", "Viper", "bomber") is only spoken when your
  network has identified it; otherwise it's just "hostile".
- **Red** GCI speaks the same English brevity in a Russian-accented voice.
- If speech recognition is off on your server, GCI is **broadcast-only** — the
  proactive calls still work, you just can't ask it anything.

## See Also

- [Early Warning Radar](../f10-menu/ewr.md) — the on-demand F10 text picture
- [Actions Menu](../f10-menu/actions.md) — deploy an AWACS to widen coverage
- [Chat Commands](chat-commands.md) — the full `-gci` command list
