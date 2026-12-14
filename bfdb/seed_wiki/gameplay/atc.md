# Military ATC (Airfield Controllers)

On servers that run it, every airfield your coalition holds has its own
**military air traffic controllers** on SRS: the positions a real military
field would have, from ATIS to the PAR talk-down. Every FOB has a Tower for
helicopters (below). They hear you over SRS,
answer by voice, and work your flight from the ramp to the fight and back.

It is **optional**. Nobody has to talk to ATC, and the controllers never call
a pilot who has not called them first. If you do call, they will always clear
you in the end. Fly the way you always have and ignore them, or use them for
the full experience.

- **Your coalition only.** Blue's controllers only hear and answer Blue
  pilots, Red's only Red. The other side cannot listen in.
- **Fields come and go with the war.** A field's controllers come on the air
  when your side takes it and go off when it is lost.
- **Players only** get worked. AI traffic is on the frequencies too, and you
  will hear it.

---

## The positions at each field

| Position | What it does |
|---|---|
| **ATIS** | The recorded weather, active runway, altimeter and the field's state, repeated every minute. Listen before you call anyone. |
| **Clearance** | Your departure clearance: where you are cleared to, initial altitude, departure frequency and squawk. |
| **Ground** | Engine start and taxi to the active runway (or back to parking after landing). |
| **Tower** | Takeoff and landing clearances, the overhead break and the pattern. |
| **Departure** | Radar after takeoff: climbs you out, then hands you to Control (or straight to GCI where the server has no Control). |
| **Approach** | Radar for arrivals: vectors to the field and the approach you ask for. |
| **Final** | The PAR controller: a precision talk-down to the runway ("on glide path, on course"). |

A field only has a **Clearance** or **Ground** controller where the real
airport has one (Ben Gurion, Beirut, Akrotiri and others). Everywhere else
**Tower does their work**: call Tower for your clearance and taxi. A server
may staff fewer positions, or switch a field off.

ATIS ends with what the field can do for you right now:

| ATIS says | Meaning |
|---|---|
| *"Rearm and refuel available."* | Full service: land here for fuel and weapons. |
| *"Rearm available, no fuel."* | Weapons, but the field's fuel is gone. |
| *"Caution, field under threat."* | The enemy is close. Expect trouble on the approach. |
| *"Field closed, no services."* | Nothing here: divert. |

---

## Finding the frequencies

**Tower** is on the field's own DCS tower frequencies, VHF and UHF: the same
"Tower Frequencies" the in-game ATIS panel shows you (Gaziantep: 120.1 and
250.1). Every Tower has a VHF and a UHF frequency. Where DCS's VHF can't be
used, Tower gets a made-up one close to it instead:

- some fields on the Syria map share a DCS VHF with another field (Bassel
  Al-Assad, Deir ez-Zor, Jirah and Marka are all 118.1), so each gets its own
  (Bassel 118.15, Deir ez-Zor 118.2, ...);
- some Caucasus fields' DCS VHF is one of the campaign's own channels (Kobuleti
  133, Kutaisi 134), so they get the next one up (133.05, 134.05).

A field DCS gives no tower radio at all gets a made-up VHF and its block's UHF.
The ATC RADIO page always shows the frequency in use.

Every other position has a **block of 1 MHz**, starting at **300.0 MHz**. The
fields are numbered in name order, so the first field alphabetically is on
300, the next on 301, and so on. Within a block:

| Position | Offset | Example (field on 301) |
|---|---|---|
| Clearance | +0.1 | 301.1 |
| Ground | +0.2 | 301.2 |
| Tower | +0.3 | 301.3 (only when DCS gives none) |
| Departure | +0.4 | 301.4 |
| Approach | +0.5 | 301.5 |
| Final | +0.6 | 301.6 |
| ATIS | +0.7 | 301.7 |

All AM, UHF. Where the real airport publishes a frequency for a position, its
VHF number answers as well, listed first. A field keeps its block for the
whole mission, whichever side holds it.

**Servers may change this plan**, and a field taken over later in the round
may get the next free block. The sure way to get a field's numbers is the
dashboard: **ATC RADIO** (in the coalition section of the sidebar) lists every
field your side holds with its frequencies, and lets you read and listen to
what is being said.

---

## Talking to ATC

New to voice controllers? Start with
[Talking on the Radio](../getting-started/radio-and-voice.md): SRS set-up,
your name and callsign, and how to make a call.

Key up on the position's frequency and say **who you are calling, who you
are, and what you want**. Plain, standard phraseology works best; say numbers
as digits.

### Departing

```
You:       Incirlik Clearance, Viper 1-1, request clearance.
Clearance: Viper 1-1, Incirlik Clearance, cleared to the operating area via
           radar vectors, fly runway heading, climb and maintain 4,000,
           departure 301.4, squawk 4215.
You:       Cleared to the operating area, 4,000, 301.4, squawk 4215, Viper 1-1.

You:       Incirlik Ground, Viper 1-1, request taxi.
Ground:    Viper 1-1, Incirlik Ground, runway 05, taxi to and hold short of
           runway 05, wind 050 at 10, altimeter 2992.

You:       Incirlik Tower, Viper 1-1, holding short runway 05, ready for departure.
Tower:     Viper 1-1, runway 05, cleared for takeoff.
```

(What the controllers say is shown for flavour: the exact words vary with the
field, the weather and the traffic.)

Clearance is optional on most servers: you can go straight to Ground for
taxi. At a field without a detailed taxi chart, Ground clears you "to and
hold short of" the runway rather than naming taxiways.

After takeoff, Tower sends you to **Departure**. Check in with your altitude
("Incirlik Departure, Viper 1-1, passing 2,000 for 4,000"); Departure climbs
you out and then releases you to **Control**, your side's theatre controller
(see below). Where a server runs no Control, Departure hands you straight to
GCI instead, and from there it is [Live GCI](gci.md) as usual.

### Coming home

```
You:       Incirlik Approach, Viper 1-1, 30 miles north, 15,000, inbound, request PAR.
Approach:  Viper 1-1, Incirlik Approach, radar contact 30 miles north,
           descend and maintain 3,000, vectors for the PAR, runway 05.
Final:     Viper 1-1, Incirlik Final, ... on course, on glide path ...

You:       Incirlik Tower, Viper 1-1, inbound for the overhead.
Tower:     Viper 1-1, Incirlik Tower, runway 05, report initial.
You:       Viper 1-1, initial.
Tower:     Viper 1-1, Incirlik Tower, runway 05, break at the numbers, report base.
```

Check in with Approach without saying what you want and it asks: "say
approach request".

**In trail.** Approach keeps arrivals at least 3 miles apart on final, and
5 miles behind a heavy (4 if you are heavy too). If you are catching the
aircraft ahead, it slows you first ("number 2, reduce speed to 210"), then
turns you out ("turn right heading 120, vectors for sequencing") and back
in once the gap is made. Your approach clearance names the turn to join and
who you follow: *"Viper 1-1, 11 miles from the airport, turn left heading
080, maintain 3,000 until established on the localizer, cleared ILS runway
05 approach, number 2, follow the KC-135 on a 3 mile final, resume normal
speed, contact Incirlik Tower."*

**Flying as a formation.** Pilots of one flight (Viper 1-1, Viper 1-2, ...)
close together are worked as one flight: inside a mile in the air, or 400 m
on the ground. Whoever does the talking leads, usually #1. The controllers
answer "Viper 1-1 flight, ..." and what the lead is cleared for (taxi,
takeoff, the approach, landing) the whole flight is cleared for, so a section
takeoff or a formation landing is fine. Wingmen are not called separately,
but are answered if they call. Split up by more than 3 miles or 3,000 ft
(1,500 m on the ground) and each of you is your own flight again: check in
on your own.

### Instrument approaches and holding

Approach only offers what the field really has, from DCS's own navaids (the
list is on [Airfield Navaids](../reference/airfield-navaids.md)):

- An **ILS** only on a runway with a localizer, and a **TACAN** approach only
  at a field with a TACAN. Ask for one it has not got and you hear what it
  has: *"unable ILS runway 23, no ILS that runway, PAR, ASR and TACAN
  available, say approach request."* **PAR**, **ASR** and visual approaches
  are available everywhere.
- The approach you are told to expect names the navaid: *"expect the ILS
  runway 05, localizer 109.3"*, *"expect the TACAN runway 13, TACAN channel
  16X"*.
- **Full procedure.** Add *"full procedure"* (or *"own navigation"*) to fly
  the approach yourself instead of on vectors: *"cleared direct the Batumi
  TACAN, cross the Batumi TACAN at or above 3,000, cleared TACAN runway 13
  approach"*. Approach leaves you to it and sends you to Tower once you are
  established inbound. A field with no TACAN or VOR has no fix to start from,
  so you get vectors.
- **Holding** (FAA 7110.65 4-6). With three already on the approach, or the
  runway closed, Approach holds you at the field's TACAN or VOR: *"hold
  northwest of the Batumi TACAN on the 300 radial, right turns, 5 mile legs,
  maintain 4,000, expect further clearance at 3-2"*. Each aircraft holding is
  stacked 1,000 ft above the last. The lowest is let go first: *"depart the
  Batumi TACAN heading 130, descend and maintain 3,000, vectors ILS runway
  13"*. Still holding at your time, you get a new one.

**Runway change.** When the wind turns the runway round, Tower and Approach
tell everyone ("Attention all aircraft, runway 23 now in use") and arrivals
are told to expect the new runway.

**Behind a heavy.** A departure waits two minutes behind a heavy off the
same runway: "hold short runway 05, wake turbulence, departing KC-135,
expect 2 minutes".

Ask Approach for the approach you want: **PAR**, **ILS**, **TACAN**, a
**visual** or a **straight-in**, or ask Tower for the **overhead**. When you
have landed and cleared the runway, call Ground for **taxi to parking**.

Other things every position understands: **radio check**, **say again**,
**request weather**, **unable**, and declaring an **emergency** (you are
given priority).

Not sure where to land? Call **Control** with "RTB" (below), or tell GCI:
*"Magic, Viper 1-1, RTB"* (or *"request recovery"*) and GCI sends you to
Control for your recovery.

---

## FOBs

Every FOB your side holds has **one controller, Tower**, on **one
frequency**. FOBs have no real-world frequency, so the number is generated:
the Tower slot (+0.3) of the next free block after the airfields, on 3xx.3.
It is on the ATC RADIO page with the fields, and a FOB keeps it for the whole
mission. FOBs are for helicopters, so Tower does everything there: start-up,
lift-off and landing.

```
You:    FOB Alpha Tower, Hog 1-1, request start-up.
Tower:  Hog 1-1, FOB Alpha Tower, start-up approved, altimeter 2992,
        report ready for departure.
You:    FOB Alpha Tower, Hog 1-1, request departure.
Tower:  Hog 1-1, FOB Alpha Tower, wind 270 at 8, cleared for takeoff,
        report clear of the circuit.
        ... (2 miles out)
Tower:  Hog 1-1, FOB Alpha Tower, frequency change approved.

You:    FOB Alpha Tower, Hog 1-1, 5 miles north, inbound for landing.
Tower:  Hog 1-1, FOB Alpha Tower, wind 270 at 8, altimeter 2992, land into
        the wind, report short final.
        ... (inside a mile)
Tower:  Hog 1-1, FOB Alpha Tower, wind 270 at 8, cleared to land.
```

Inside a mile you are cleared to land whether you called short final or not.
Tower keeps the pads to one helicopter at a time: a departure **holds on the
pad** while another is on short final and is cleared as soon as that one is
down, and an arrival is told to **continue** while one lifts off, or to
follow the one landing ahead ("number 2, follow the Black Hawk on short
final").

### Helicopters at an airfield

At an airfield, helicopters fly the US military helicopter procedures
(FAA 7110.65 3-11) and keep off the runway:

- **Ground** clears you to **air-taxi** rather than taxi.
- **Tower** clears you **for takeoff from your present position** (a ramp or
  pad, not the runway) and tells you to **remain clear of the runway final**,
  with any jet on final called. Staying low, you are let go with
  "frequency change approved" 4 miles out instead of being handed to radar.
- Coming in, call Tower: you are sent **direct to a ramp** (the one you name,
  else the nearest), clear of the fixed-wing final, and **cleared to land the
  ramp** on short final, or automatically as you come in. Ask for a runway
  ("inbound for runway 05") and you are worked like a jet.

---

## Carriers

A carrier group your side holds has its own controllers too, the way a real
carrier runs a recovery. They answer by the **ship's name**: the Lincoln is
"Lincoln Marshal", the Stennis "Stennis Marshal" (a server may give one
another callsign). The carrier has a 1 MHz block like a field:

| Position | Offset | What it does |
|---|---|---|
| **Marshal** | +0.3 | Check in when you are inbound. Marshal gives you your slot: in **Case I** (good weather) an altitude in the stack overhead and an expected Charlie time; in **Case III** (low cloud) a radial, a distance and an altitude in the Marshal stack, and an expected approach time. When your slot comes up, Marshal calls "Charlie" or sends you to Approach. |
| **Approach** | +0.5 | Case III only: talks you down the final bearing (at 10, 6 and 3 miles) until you **call the ball**. **Paddles**, the LSO, works this frequency in Case I too: "roger ball", "a little power", "right for lineup", and "wave off" when it is not going to work. |

```
You:      Lincoln Marshal, Viper 1-1, 30 miles, angels 20, state 6.2.
Marshal:  Viper 1-1, Lincoln Marshal, case one recovery, BRC 085, hold
          overhead at angels 2, expected Charlie time 4-2.
          ... (your slot)
Marshal:  Viper 1-1, Lincoln Marshal, Charlie. Paddles on 301.5.
```

Times are minutes past the hour by the mission clock ("4-2" is :42). When the
group cannot turn aircraft round, Marshal says the deck is closed and holds
you.

Control never sends you to the boat on its own: ask for it by name, *"Sentry,
Viper 1-1, RTB Lincoln"*, and at about 40 miles Control hands you to Marshal.

---

## Control: the theatre controller

Besides the fields, each coalition has **Control**, one radar controller for
the whole theatre, between the fields and the fight:

| Side | Callsign | Frequency |
|---|---|---|
| Blue | **Sentry Control** | 299.0 AM |
| Red | **Bastion Control** | 298.0 AM |

Those are the defaults: a server may rename Control, move it, or switch it
off. **See the server's comms card**, or the ATC RADIO page, which lists it
above the fields.

Departure releases you to Control after takeoff. Call it by its name:

- **Flight following.** *"Sentry, Viper 1-1, request flight following."*
  Control answers "radar contact" with where you are from the nearest field,
  then calls friendly traffic that is closing on you within about 5 miles and
  2,000 feet.
- **Pushing to the fight.** *"Sentry, Viper 1-1, pushing north"* or
  *"…request handoff to Magic"*. Control hands you to GCI: "contact Magic
  251.0".
- **Going home.** *"Sentry, Viper 1-1, RTB"* picks the best friendly field
  for you: one that is open, not under threat, and can **rearm and refuel**
  you. You get a magnetic heading, the distance, and a descent to 12,000.
  Name a field to go there instead: *"Sentry, Viper 1-1, RTB Incirlik"*, or
  a carrier by its ship (see Carriers above). At about **40 miles** out Control
  hands you to that field's **Approach** (a carrier's **Marshal**). If
  the field is lost or comes under threat while you are on the way, Control
  re-routes you to another.
- **Mayday.** Control sends you to the **nearest open field** and hands you
  to its Approach at once.

```
You:     Sentry, Viper 1-1, RTB.
Sentry:  Viper 1-1, Sentry Control, recommend Incirlik, fly heading 215,
         62 miles, descend and maintain 12,000.
         ... (40 miles out)
Sentry:  Viper 1-1, contact Incirlik Approach 301.5.
```

---

## Related

- [Live GCI (AWACS Calls)](gci.md): who Control hands you to when you push.
- [Comms Plan](comms-plan.md): the rest of your side's frequencies.
- [Navaids & Approaches](navaids.md): TACAN, ILS and the approaches the
  controllers clear you for.
- [Weather, ATIS & Time](weather.md): what ATIS is reading you.
