# Talking on the Radio (SRS)

GCI, Control, the airfield and FOB towers, the carriers and the tankers are
**voice controllers**. You talk to them on SRS with your real voice, the
server turns your speech into text, works out what you asked for, and
answers you by voice on the same frequency. You do not type anything and
there are no menus to click.

This page covers what you need once, before your first call: SRS, your name,
and how to say things so the controllers understand you.

---

## How it works

1. **You key up in SRS** on the controller's frequency and speak.
2. **The server listens on that frequency** through its own SRS clients, one
   per controller, and turns the transmission into text with speech
   recognition (whisper).
3. **It reads the text** for who you are calling, who you are and what you
   want ("request taxi", "inbound for landing", "picture"). On servers with
   the language-model fallback, a call it cannot place by those rules is
   classified by the model, so plain English works too. The model only
   decides *what you asked*; what the controller *says back* is always the
   engine's own procedure.
4. **The controller answers by voice** on the frequency, and the same words
   appear as a text line in your cockpit.

Everything you and the controllers say is also on the dashboard's
**ATC RADIO** page, as text and audio, for your coalition only.

If a server has speech recognition switched off, the controllers still make
their unprompted calls (GCI threats, ATIS), but cannot answer you.

---

## Setting up SRS

- **Use the SRS client connected to DCS**, as you normally would. The
  in-cockpit radios drive the SRS frequencies.
- **Nothing to rename.** When your SRS is connected to DCS, SRS tells the
  server which aircraft you are sitting in. That is how every controller knows
  it is *you* calling, which jet you are, where you are, and what you are
  cleared for. Your SRS display name does not matter.
- **External SRS client (not connected to DCS):** then SRS cannot say which
  aircraft you are in, and the controllers match you by name instead. Set your
  SRS name to **exactly your DCS multiplayer name**.
- **Tune the frequency in the jet.** GCI only speaks unprompted to pilots
  whose SRS is tuned to its frequency. The tower answers whoever calls on its
  frequency. Match AM/FM to what the frequency list says (the controllers are
  AM).
- **Your coalition only.** A side's controllers only hear, and only answer,
  that side.

### Where the frequencies are

- **GCI and Control:** the note you get when you take a slot, the
  [comms plan](../gameplay/comms-plan.md) (F10 → Info → Situation → Comms) and
  the kneeboard.
- **Airfields and FOBs:** the dashboard's **ATC RADIO** page lists every
  field and FOB your side holds with its frequencies. Tower is on the field's
  own DCS tower frequencies; see
  [Military ATC](../gameplay/atc.md#finding-the-frequencies).

---

## Your callsign

The controllers call you by your **flight callsign**, taken from your DCS
group: a slot in group "Viper 1-1" (or "Viper11") is **Viper 1-1**. When the
group has no usable callsign, they use your pilot name until you give one.

**Say your callsign in every call.** The first time you say one ("Andersen
Tower, *Hog 2-1*, radio check"), that controller adopts it and calls you by it
from then on.

Players in one flight (Viper 1-1, Viper 1-2) flying together are worked as one
flight through the lead: see
[Flying as a formation](../gameplay/atc.md#coming-home).

---

## How to make a call

Key up, wait half a second, then say three things, in this order:

> **Who you are calling, who you are, what you want.**
>
> *"Incirlik Tower, Viper 1-1, ready for departure."*

- **Name the controller first:** "Magic", "Incirlik Ground", "FOB Alpha
  Tower", "Lincoln Marshal". GCI ignores anything not addressed to it.
- **One request per call.** Short, standard phrases. The recogniser is tuned
  to aircrew English.
- **Numbers as digits:** "two seven zero", "one five thousand", "runway zero
  six right". Not "two hundred seventy".
- **Let go of the key** and wait for the answer. The controllers leave a gap
  between transmissions and listen before they key up, so they will not step
  on you.
- **Read back** clearances and hold-short instructions, as in the real world:
  *"Taxi via Alpha, hold short runway 06R, Viper 1-1."* Ground will ask you to
  read back a hold short if you do not.
- **Did not catch it?** Say **"say again"**. Not sure it can hear you? Say
  **"radio check"**.

If the controller answers *"Station calling, say again callsign"*, it heard
you but not who you are: say your callsign clearly. If it says *"say again"*,
it did not understand the request: shorter and plainer this time.

### The calls that work everywhere

| Say | Gets you |
|---|---|
| "radio check" | "loud and clear" |
| "say again" | the last thing it said to you |
| "request weather" | wind, altimeter, the field's weather |
| "unable" | it asks your intentions |
| "mayday", "declaring an emergency" | priority, and on landing the equipment standing by |

### A full sortie, end to end

| Who | Say |
|---|---|
| Clearance | "Incirlik Clearance, Viper 1-1, request IFR clearance." Then read it back. |
| Ground | "Incirlik Ground, Viper 1-1, request taxi." |
| Tower | "Incirlik Tower, Viper 1-1, holding short 05, ready for departure." |
| Departure | "Incirlik Departure, Viper 1-1, passing 2,000 for 4,000." |
| Control | "Sentry, Viper 1-1, checking in." |
| GCI | "Magic, Viper 1-1, picture." / "Magic, Viper 1-1, bogey dope." |
| Control (home) | "Sentry, Viper 1-1, RTB." |
| Approach | "Incirlik Approach, Viper 1-1, 30 miles north, 15,000, inbound, request ILS." |
| Tower | "Incirlik Tower, Viper 1-1, 3 mile final." |
| Ground | "Incirlik Ground, Viper 1-1, clear of the runway, request taxi to parking." |

At a field with only a Tower, call Tower for all of it: it does Clearance and
Ground itself.

### Helicopters

| Where | Say |
|---|---|
| FOB | "FOB Alpha Tower, Hog 1-1, request start-up." / "ready for departure." / "5 miles north, inbound for landing." / "short final." |
| Airfield | "Incirlik Ground, Hog 1-1, request taxi" (you are cleared to **air-taxi**), "Incirlik Tower, Hog 1-1, ready for departure" (cleared off your spot, clear of the runway), "inbound to land" (sent to a ramp, clear of the fixed-wing final) |

More on each controller:

- [Live GCI](../gameplay/gci.md): what to ask GCI, the calls it makes
  unprompted, and `-gci` settings.
- [Military ATC](../gameplay/atc.md): every airfield position, FOBs,
  carriers, tankers and Control.

---

## Troubleshooting

| Problem | Try |
|---|---|
| Nobody answers | Right frequency, right modulation (AM)? Your side holds that field? The server has speech recognition on? Check ATC RADIO: if your words appear there, it heard you. |
| "Station calling, say again callsign" | It heard you but could not place you. External SRS client: make your SRS name your DCS name. Say your callsign clearly. |
| It answers the wrong thing | One request per call, standard words. The ATC RADIO page shows the text it heard, so you can see what went wrong. |
| GCI never calls me | Tune its frequency in the jet. With `-gci quiet` it only answers, and `-gci off` takes you out of its picture. |
| It calls me by my pilot name | Say your callsign in your next call; it uses that from then on. |
