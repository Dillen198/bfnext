// Copyright (c) 2026 Dillen Weerasinghe. All rights reserved.
// Proprietary and confidential. No license is granted to use, copy, modify, or
// distribute this file or the `milatc` module. See the repository NOTICE file.

//! Control: the campaign's theatre-wide radar controller, one per coalition,
//! at the top of the chain. Departure hands released traffic here; Control
//! hands it on to GCI for the fight and, on the way home, to a field's
//! Approach.
//!
//! - "Sentry Control, Viper 1-1, airborne Incirlik, request flight following"
//!   â†’ radar contact with the position from the nearest friendly field, and
//!   traffic advisories on other friendly aircraft from then on.
//! - "Sentry, Viper 1-1, pushing north" â†’ radar service terminated, contact
//!   the side's GCI on its frequency.
//! - "Sentry, Viper 1-1, RTB" (or "RTB Incirlik") â†’ the best friendly field:
//!   the one named if it can take you, else the nearest that is open, not
//!   under threat and can rearm and refuel. A heading, distance and descent,
//!   and a handoff to its Approach once inside `handoffNm`.
//! - If the destination falls, closes or comes under threat on the way,
//!   Control says so and offers the next best.
//! - "Mayday" â†’ the nearest open runway whatever its state, and its Approach
//!   at once.
//!
//! Threats are GCI's: Control never reports hostile aircraft.

use super::{
    controller::{type_label, Caller, Tx},
    facility::{
        angdiff, locate, range_bearing, traffic, Air, Calls, Facility, Mouth, Picture,
    },
    intent::{Intent, Parsed},
    llm, speech, Pos,
};
use crate::voice::{stt, FreqSpec};
use bfprotocols::atc::AtcAirfield;
use std::{collections::HashMap, sync::Arc};

/// A field's controllers as Control hands to them: their callsign and
/// frequencies by position.
pub(crate) type FieldLookup =
    Arc<dyn Fn(&str) -> (String, HashMap<Pos, Vec<FreqSpec>>) + Send + Sync>;

/// What Control needs to know at start.
pub(crate) struct ControlSetup {
    /// "Sentry": what pilots call it.
    pub callsign: String,
    pub freqs: Vec<FreqSpec>,
    /// The side's GCI, for pushes: ("Magic", 251.0).
    pub gci: Option<(String, f64)>,
    pub fields: FieldLookup,
    /// Hand a recovery to its field's Approach this far out, nm.
    pub handoff_nm: f64,
    /// Call friendly traffic this close, nm.
    pub advisory_nm: f64,
}

/// One flight Control is working.
#[derive(Debug, Clone)]
struct Strip {
    call: String,
    /// Recovering to this field (its id).
    dest: Option<String>,
    seen: f64,
    /// Last time each other aircraft was called as traffic, and its range
    /// then (to tell closing from opening).
    advised: HashMap<u64, f64>,
    ranges: HashMap<u64, f64>,
}

/// The field Control picked, and why.
#[derive(Debug, Clone)]
pub(crate) struct Pick<'a> {
    pub field: &'a AtcAirfield,
    pub nm: f64,
    /// True bearing from the aircraft.
    pub brg: f64,
    /// Why the field the pilot named is not the one picked.
    pub instead: Option<String>,
}

/// Can a field take a recovery at all? A carrier only when the pilot names
/// it: Control does not send just anyone to the boat.
fn usable(f: &AtcAirfield) -> bool {
    f.open && (f.kind == "carrier" || (f.kind == "airbase" && !f.runways.is_empty()))
}

fn is_carrier(f: &AtcAirfield) -> bool {
    f.kind == "carrier"
}

/// Why a usable field is a poor choice, worst first; None for a good one.
fn drawback(f: &AtcAirfield) -> Option<&'static str> {
    if f.threatened {
        Some("under threat")
    } else if f.logi == 0 || f.fuel == 0 {
        Some("unable to refuel")
    } else if f.supply == 0 {
        Some("unable to rearm")
    } else {
        None
    }
}

fn penalty(f: &AtcAirfield) -> f64 {
    match drawback(f) {
        Some("under threat") => 1000.,
        Some("unable to refuel") => 300.,
        Some(_) => 150.,
        None => 0.,
    }
}

/// The best field for an aircraft at (lat, lon): the one named, if it is
/// usable and has nothing against it, else the nearest with the least against
/// it. `any_open`: an emergency, the nearest usable field whatever its state.
pub(crate) fn pick<'a>(
    fields: &'a [AtcAirfield],
    lat: f64,
    lon: f64,
    named: Option<&str>,
    any_open: bool,
) -> Option<Pick<'a>> {
    let at = |f: &'a AtcAirfield| {
        let (nm, brg) = range_bearing(lat, lon, f.lat, f.lon);
        Pick { field: f, nm, brg, instead: None }
    };
    let mut instead = None;
    if let Some(n) = named {
        if let Some(f) = fields.iter().find(|f| f.name.eq_ignore_ascii_case(n)) {
            match (usable(f), drawback(f)) {
                (true, None) => return Some(at(f)),
                (true, Some(why)) if any_open => {
                    let _ = why;
                    return Some(at(f));
                }
                (true, Some(why)) => instead = Some(format!("{} is {why}", f.name)),
                (false, _) if !f.open => instead = Some(format!("{} is closed", f.name)),
                (false, _) => instead = Some(format!("{} cannot take you", f.name)),
            }
        } else {
            instead = Some(format!("{n} is not a friendly field"));
        }
    }
    let score = |p: &Pick| if any_open { p.nm } else { p.nm + penalty(p.field) };
    let mut best = fields
        .iter()
        .filter(|f| usable(f) && !is_carrier(f))
        .map(at)
        .min_by(|a, b| score(a).total_cmp(&score(b)))?;
    best.instead = instead;
    Some(best)
}

/// "north-east".
fn cardinal(brg: f64) -> &'static str {
    const N: [&str; 8] = [
        "north",
        "north-east",
        "east",
        "south-east",
        "south",
        "south-west",
        "west",
        "north-west",
    ];
    N[(((brg.rem_euclid(360.) + 22.5) / 45.) as usize) % 8]
}

/// The clock position of a bearing relative to a heading: 1 to 12.
fn clock(rel: f64) -> u32 {
    let c = ((rel.rem_euclid(360.) + 15.) / 30.).floor() as u32 % 12;
    if c == 0 {
        12
    } else {
        c
    }
}

pub(crate) struct Control {
    me: String,
    wake: String,
    freqs: Vec<FreqSpec>,
    gci: Option<(String, f64)>,
    lookup: FieldLookup,
    handoff_nm: f64,
    advisory_nm: f64,
    fields: Vec<AtcAirfield>,
    air: Vec<Air>,
    magvar: f64,
    calls: Calls,
    strips: HashMap<u64, Strip>,
    last: HashMap<u64, String>,
    mouth: Mouth,
}

impl Control {
    pub(crate) fn new(s: ControlSetup) -> Self {
        Control {
            me: format!("{} Control", s.callsign),
            wake: s.callsign,
            freqs: s.freqs,
            gci: s.gci,
            lookup: s.fields,
            handoff_nm: s.handoff_nm.max(5.),
            advisory_nm: s.advisory_nm.max(1.),
            fields: vec![],
            air: vec![],
            magvar: 0.,
            calls: Calls::default(),
            strips: HashMap::new(),
            last: HashMap::new(),
            mouth: Mouth::default(),
        }
    }

    #[cfg(test)]
    fn seed(&mut self, s: u64) {
        self.mouth = Mouth::seeded(s);
    }

    /// A true bearing as spoken: magnetic, three digits.
    fn mhdg(&self, true_deg: f64) -> String {
        speech::hdg(true_deg - self.magvar)
    }

    fn say(&mut self, a: &Air, call: &str, text: String, now: f64, out: &mut Vec<Tx>) {
        self.last.insert(a.id, text.clone());
        let me = self.me.clone();
        self.mouth.say(Pos::Control, None, a, call, &me, text, now, out);
    }

    /// What a field is called on the radio: a carrier by its ship's name.
    fn spoken(&self, f: &AtcAirfield) -> String {
        if is_carrier(f) {
            (self.lookup)(&f.name).0
        } else {
            f.name.clone()
        }
    }

    /// The field a pilot means by `named`: its name, or a carrier's callsign.
    fn field_named(&self, named: &str) -> String {
        self.fields
            .iter()
            .find(|f| {
                is_carrier(f) && (self.lookup)(&f.name).0.eq_ignore_ascii_case(named)
            })
            .map(|f| f.name.clone())
            .unwrap_or_else(|| named.to_string())
    }

    /// Who a field's arrivals talk to: Approach, else Departure, else Tower;
    /// a carrier's, Marshal.
    fn arrival_contact(&self, field: &AtcAirfield) -> String {
        let (callsign, pos) = (self.lookup)(&field.name);
        if is_carrier(field) {
            return match pos
                .get(&Pos::Marshal)
                .or(pos.get(&Pos::Tower))
                .and_then(|v| v.first())
            {
                Some(f) => format!("contact {callsign} Marshal {}", speech::freq(f.mhz)),
                None => format!("proceed visually, no Marshal on {callsign}"),
            };
        }
        for p in [Pos::Approach, Pos::Departure, Pos::Tower] {
            if let Some(f) = pos.get(&p).and_then(|v| v.first()) {
                return format!(
                    "contact {callsign} {} {}",
                    p.title(),
                    speech::freq(f.mhz)
                );
            }
        }
        format!("proceed visually, no ATC at {}", field.name)
    }

    /// "12 miles north-east of Incirlik".
    fn whereabouts(&self, a: &Air) -> String {
        let near = self
            .fields
            .iter()
            .map(|f| (f, range_bearing(f.lat, f.lon, a.lat, a.lon)))
            .min_by(|x, y| x.1 .0.total_cmp(&y.1 .0));
        match near {
            Some((f, (nm, _))) if nm < 2. => format!("over {}", self.spoken(f)),
            Some((f, (nm, brg))) => {
                format!(
                    "{} miles {} of {}",
                    nm.round() as i64,
                    cardinal(brg),
                    self.spoken(f)
                )
            }
            None => "position unknown".into(),
        }
    }

    /// A field the pilot named, if any: by its name, or a carrier by its
    /// ship's.
    fn named_in(&self, heard: &str) -> Option<String> {
        self.fields
            .iter()
            .flat_map(|f| {
                let mut n = vec![f.name.clone()];
                if is_carrier(f) {
                    n.push((self.lookup)(&f.name).0);
                }
                n.into_iter().map(move |n| (f, n))
            })
            .filter(|(_, n)| n.len() >= 3 && stt::mentions(heard, n))
            .max_by_key(|(_, n)| n.len())
            .map(|(f, _)| f.name.clone())
    }

    /// Send a flight home, or on to a field it named.
    fn recover(
        &mut self,
        a: &Air,
        call: &str,
        named: Option<&str>,
        emergency: bool,
        now: f64,
        out: &mut Vec<Tx>,
    ) {
        let me = self.me.clone();
        let fields = self.fields.clone();
        let named = named.map(|n| self.field_named(n));
        let named = named.as_deref();
        let Some(p) = pick(&fields, a.lat, a.lon, named, emergency) else {
            let t = format!(
                "{call}, {me}, no friendly field is open to you. Say intentions."
            );
            self.say(a, call, t, now, out);
            return;
        };
        let f = p.field;
        let mut t = format!("{call}, {me}, ");
        if emergency {
            t.push_str("roger your emergency, nearest field ");
        } else if let Some(why) = &p.instead {
            t.push_str(&format!("{why}, recommend "));
        }
        t.push_str(&format!(
            "{} {} for {} miles, cleared direct",
            self.spoken(f),
            self.mhdg(p.brg),
            p.nm.round().max(1.) as i64
        ));
        if a.alt_ft > 13_000 && !emergency {
            t.push_str(&format!(
                ", descend at pilot's discretion, maintain {}",
                speech::alt(12_000)
            ));
        }
        t.push('.');
        if !emergency {
            match drawback(f) {
                Some(why) => t.push_str(&format!(" Caution, {} {why}.", f.name)),
                None if p.instead.is_none() && named.is_none() => {
                    t.push_str(&format!(" {} can rearm and refuel.", f.name))
                }
                None => {}
            }
        }
        if emergency || p.nm <= self.handoff_nm {
            t.push_str(&format!(" {}.", capitalize(&self.arrival_contact(f))));
            self.strips.remove(&a.id);
        } else {
            t.push_str(&format!(
                " Expect handoff to {} {}.",
                (self.lookup)(&f.name).0,
                if is_carrier(f) { "Marshal" } else { "Approach" }
            ));
            let s = self.strip(a, call, now);
            s.dest = Some(f.id.clone());
        }
        self.say(a, call, t, now, out);
    }

    fn strip(&mut self, a: &Air, call: &str, now: f64) -> &mut Strip {
        let s = self.strips.entry(a.id).or_insert_with(|| Strip {
            call: call.to_string(),
            dest: None,
            seen: now,
            advised: HashMap::new(),
            ranges: HashMap::new(),
        });
        s.call = call.to_string();
        s.seen = now;
        s
    }

    /// Traffic advisories for one followed flight: other friendly aircraft
    /// closing inside `advisory_nm` and 2,000 ft.
    fn advisories(&mut self, id: u64, now: f64, out: &mut Vec<Tx>) {
        let Some(a) = self.air.iter().find(|x| x.id == id).cloned() else { return };
        let others: Vec<Air> =
            self.air.iter().filter(|b| b.id != id && !b.on_ground).cloned().collect();
        let me = self.me.clone();
        let mut calls = vec![];
        {
            let Some(s) = self.strips.get_mut(&id) else { return };
            for b in &others {
                let (nm, brg) = range_bearing(a.lat, a.lon, b.lat, b.lon);
                let prev = s.ranges.insert(b.id, nm);
                let closing = prev.is_some_and(|p| nm < p - 0.02);
                let dz = b.alt_ft - a.alt_ft;
                if nm > self.advisory_nm || dz.abs() > 2000 || !closing {
                    continue;
                }
                if s.advised.get(&b.id).is_some_and(|t| now - t < 90.) {
                    continue;
                }
                s.advised.insert(b.id, now);
                let dir = match angdiff(b.hdg, a.hdg).abs() {
                    d if d > 135. => "opposite direction",
                    d if d < 45. => "same direction",
                    _ => "crossing",
                };
                let rel = if dz.abs() < 300 {
                    "same altitude".to_string()
                } else {
                    format!(
                        "{} {}",
                        speech::alt(((dz.abs() + 50) / 100) * 100),
                        if dz > 0 { "above" } else { "below" }
                    )
                };
                let typ =
                    type_label(&b.typ).map(|t| format!(", {t}")).unwrap_or_default();
                calls.push(format!(
                    "{}, {me}, traffic, {} o'clock, {} miles, {dir}, {rel}{typ}.",
                    s.call,
                    clock(brg - a.hdg),
                    nm.round().max(1.) as i64
                ));
            }
        }
        let call = self.strips.get(&id).map(|s| s.call.clone()).unwrap_or_default();
        for t in calls {
            self.say(&a, &call, t, now, out);
        }
    }
}

fn capitalize(s: &str) -> String {
    let mut c = s.chars();
    match c.next() {
        Some(f) => f.to_uppercase().collect::<String>() + c.as_str(),
        None => String::new(),
    }
}

impl Facility for Control {
    fn name(&self) -> String {
        self.me.clone()
    }

    fn radios(&self) -> Vec<(Pos, Vec<FreqSpec>)> {
        vec![(Pos::Control, self.freqs.clone())]
    }

    fn facility(&self, _pos: Pos) -> String {
        self.me.clone()
    }

    fn label(&self, _pos: Pos) -> String {
        "Control".into()
    }

    fn wake(&self) -> String {
        self.wake.clone()
    }

    fn update(&mut self, pic: &Picture) -> Vec<Tx> {
        let now = pic.now;
        self.fields = pic
            .atc
            .airfields
            .iter()
            .filter(|f| f.kind == "airbase" || is_carrier(f))
            .cloned()
            .collect();
        if let Some(f) = self.fields.first() {
            self.magvar = f.magvar_deg;
        }
        self.air = traffic(pic.atc);
        let mut out = vec![];
        // Landed or gone: off the scope.
        let air = self.air.clone();
        self.strips.retain(|id, s| match air.iter().find(|a| a.id == *id) {
            Some(a) => {
                s.seen = now;
                !a.on_ground
            }
            None => now - s.seen < 30.,
        });

        let ids: Vec<u64> = self.strips.keys().copied().collect();
        let me = self.me.clone();
        for id in ids {
            let Some(a) = self.air.iter().find(|a| a.id == id).cloned() else { continue };
            let Some(s) = self.strips.get(&id).cloned() else { continue };
            if let Some(dest) = &s.dest {
                let f = self.fields.iter().find(|f| &f.id == dest).cloned();
                let bad = match &f {
                    None => Some("no longer friendly".to_string()),
                    Some(f) if !usable(f) => Some("now closed".to_string()),
                    Some(f) if f.threatened => Some("now under threat".to_string()),
                    _ => None,
                };
                match (f, bad) {
                    (_, Some(why)) => {
                        // Somewhere else, if there is anywhere better.
                        let old = s.dest.clone().unwrap_or_default();
                        let name = self
                            .fields
                            .iter()
                            .find(|f| f.id == old)
                            .map(|f| f.name.clone())
                            .unwrap_or_else(|| "your field".into());
                        let fields = self.fields.clone();
                        match pick(&fields, a.lat, a.lon, None, false)
                            .filter(|p| p.field.id != old)
                        {
                            Some(p) => {
                                let t = format!(
                                    "{}, {me}, {name} is {why}. Recommend {} {} for {} miles.",
                                    s.call,
                                    p.field.name,
                                    self.mhdg(p.brg),
                                    p.nm.round().max(1.) as i64
                                );
                                if let Some(x) = self.strips.get_mut(&id) {
                                    x.dest = Some(p.field.id.clone());
                                }
                                self.say(&a, &s.call, t, now, &mut out);
                            }
                            None => {
                                let t = format!(
                                    "{}, {me}, {name} is {why}. Say intentions.",
                                    s.call
                                );
                                if let Some(x) = self.strips.get_mut(&id) {
                                    x.dest = None;
                                }
                                self.say(&a, &s.call, t, now, &mut out);
                            }
                        }
                    }
                    (Some(f), None) => {
                        let (nm, _) = range_bearing(a.lat, a.lon, f.lat, f.lon);
                        if nm <= self.handoff_nm {
                            let t = format!(
                                "{}, {me}, radar service terminated, {}.",
                                s.call,
                                self.arrival_contact(&f)
                            );
                            self.strips.remove(&id);
                            self.say(&a, &s.call, t, now, &mut out);
                            continue;
                        }
                    }
                    (None, None) => {}
                }
            }
            self.advisories(id, now, &mut out);
        }
        out
    }

    fn respond(
        &mut self,
        pos: Pos,
        who: &Caller,
        heard: &str,
        parsed: Option<Parsed>,
        now: f64,
    ) -> Vec<Tx> {
        let _ = pos;
        let mut out = vec![];
        let me = self.me.clone();
        let Some(a) = locate(&self.air, who, parsed.as_ref(), &self.calls.0).cloned()
        else {
            if stt::mentions(heard, &self.wake) {
                let mut tx = Tx::new(
                    Pos::Control,
                    format!("Station calling {me}, say again callsign."),
                    None,
                    now + 14.,
                );
                tx.delay = self.mouth.between(0.8, 2.);
                out.push(tx);
            }
            return out;
        };
        self.calls.learn(&a, parsed.as_ref());
        let call = self.calls.of(&a);
        let intent = parsed.as_ref().map(|p| p.intent);
        // "pushing" is the rule parser's frequency change; on Control it is
        // a push to the fight
        let intent = match intent {
            Some(Intent::RequestFrequencyChange)
                if stt::contains_phrase(heard, "push") =>
            {
                Some(Intent::Push)
            }
            i => i,
        };
        match intent {
            None => {
                if stt::mentions(heard, &self.wake) {
                    let t = format!("{call}, {me}, say again.");
                    self.say(&a, &call, t, now, &mut out);
                }
            }
            Some(Intent::RadioCheck) => {
                let t = format!("{call}, {me}, loud and clear.");
                self.say(&a, &call, t, now, &mut out);
            }
            Some(Intent::SayAgain) => {
                let t =
                    self.last.get(&a.id).cloned().unwrap_or_else(|| {
                        format!("{call}, {me}, no further instructions.")
                    });
                self.say(&a, &call, t, now, &mut out);
            }
            Some(Intent::RequestFlightFollowing) | Some(Intent::CheckIn) => {
                if a.on_ground {
                    let t = format!("{call}, {me}, call me airborne.");
                    self.say(&a, &call, t, now, &mut out);
                } else {
                    let t = format!(
                        "{call}, {me}, radar contact, {}, {}. Flight following, report pushing or RTB.",
                        self.whereabouts(&a),
                        speech::alt(((a.alt_ft + 50) / 100) * 100)
                    );
                    self.strip(&a, &call, now);
                    self.say(&a, &call, t, now, &mut out);
                }
            }
            Some(Intent::Push) | Some(Intent::RequestFrequencyChange) => {
                self.strips.remove(&a.id);
                let t = match &self.gci {
                    Some((g, mhz)) if intent == Some(Intent::Push) => format!(
                        "{call}, {me}, radar service terminated, contact {g} {}, {}",
                        speech::freq(*mhz),
                        self.mouth.pick(&["good hunting.", "good luck.", "check in with picture."])
                    ),
                    _ => format!("{call}, {me}, radar service terminated, frequency change approved."),
                };
                self.say(&a, &call, t, now, &mut out);
            }
            Some(Intent::Rtb) | Some(Intent::RequestApproach) => {
                let named = parsed
                    .as_ref()
                    .map(|p| p.destination.clone())
                    .filter(|d| !d.is_empty())
                    .or_else(|| self.named_in(heard));
                self.recover(&a, &call, named.as_deref(), false, now, &mut out);
            }
            Some(Intent::Emergency) => self.recover(&a, &call, None, true, now, &mut out),
            Some(Intent::RequestWeather) => {
                let fields = self.fields.clone();
                let dest = self.strips.get(&a.id).and_then(|s| s.dest.clone());
                let f = dest
                    .and_then(|d| fields.iter().find(|f| f.id == d))
                    .or_else(|| pick(&fields, a.lat, a.lon, None, true).map(|p| p.field));
                let t = match f {
                    Some(f) => format!(
                        "{call}, {me}, {} {}, altimeter {}.",
                        f.name,
                        speech::wind(f.wind_from_deg, f.wind_speed_kts, f.magvar_deg),
                        speech::altimeter(f.qnh_inhg)
                    ),
                    None => format!("{call}, {me}, no weather available."),
                };
                self.say(&a, &call, t, now, &mut out);
            }
            Some(Intent::Unable) => {
                let t = format!("{call}, {me}, roger, say intentions.");
                self.say(&a, &call, t, now, &mut out);
            }
            Some(Intent::Readback) | Some(Intent::None) => {}
            Some(_) => {
                let t =
                    format!("{call}, {me}, say request. Flight following, push or RTB.");
                self.say(&a, &call, t, now, &mut out);
            }
        }
        out
    }

    fn caller(
        &mut self,
        who: &Caller,
        parsed: Option<&Parsed>,
    ) -> (Option<String>, Option<String>) {
        match locate(&self.air, who, parsed, &self.calls.0).cloned() {
            Some(a) => {
                self.calls.learn(&a, parsed);
                (Some(self.calls.of(&a)), type_label(&a.typ))
            }
            None => (None, None),
        }
    }

    fn llm_context(&mut self, _pos: Pos, who: &Caller, heard: &str) -> llm::Context {
        let a = locate(&self.air, who, None, &self.calls.0);
        let situation = match a.and_then(|a| self.strips.get(&a.id)) {
            Some(s) => match &s.dest {
                Some(d) => format!(
                    "recovering to {}",
                    self.fields
                        .iter()
                        .find(|f| &f.id == d)
                        .map_or("a field", |f| f.name.as_str())
                ),
                None => "on flight following".into(),
            },
            None => "airborne, not yet working this controller".into(),
        };
        llm::Context {
            position: format!(
                "{} (theatre radar: flight following, push to GCI, RTB)",
                self.me
            ),
            situation,
            last_instruction: a.and_then(|a| self.last.get(&a.id).cloned()),
            heard: heard.to_string(),
        }
    }

    fn vocabulary(&self) -> Vec<String> {
        let mut v = vec![
            self.me.clone(),
            "request flight following".into(),
            "pushing".into(),
            "RTB".into(),
            "request recovery".into(),
        ];
        if let Some((g, _)) = &self.gci {
            v.push(g.clone());
        }
        v.extend(self.fields.iter().map(|f| f.name.clone()));
        v
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::milatc::intent::parse;
    use bfprotocols::atc::{AtcPicture, AtcTraffic};

    fn field(id: &str, name: &str, lat: f64, lon: f64) -> AtcAirfield {
        AtcAirfield {
            id: id.into(),
            name: name.into(),
            lat,
            lon,
            elev_ft: 300,
            kind: "airbase".into(),
            runways: vec![bfprotocols::atc::AtcRunway {
                name: "05".into(),
                heading: 50,
                length_m: 3000,
                width_m: 45,
                thr_lat: Some(lat),
                thr_lon: Some(lon),
            }],
            active_runway: None,
            brc: None,
            carrier: None,
            ends: vec![],
            magvar_deg: 5.,
            wind_from_deg: 50,
            wind_speed_kts: 10,
            qnh_inhg: 29.92,
            qnh_hpa: 1013.,
            qfe_inhg: 29.8,
            qfe_hpa: 1009.,
            temp_c: 20,
            dewpoint_c: 10,
            visibility_m: 10000,
            cloud_base_ft: None,
            cloud_cover: None,
            precipitation: false,
            recovery_case: None,
            logi: 100,
            health: 100,
            supply: 100,
            fuel: 100,
            threatened: false,
            open: true,
        }
    }

    fn plane(id: u64, lat: f64, lon: f64, alt_ft: i32, hdg: u16) -> AtcTraffic {
        AtcTraffic {
            ucid: format!("u{id}"),
            unit_id: Some(id),
            callsign: if id == 1 { "Viper 1-1".into() } else { "Colt 2-1".into() },
            player_name: format!("pilot{id}"),
            lat,
            lon,
            alt_ft,
            agl_ft: alt_ft,
            heading: hdg,
            speed_kts: 350,
            vspd_fpm: 0,
            on_ground: false,
            field: None,
            field_brg: 0,
            field_rng_m: 0,
            rotary: false,
            ai: false,
            ai_plan: None,
            ai_state: None,
            unit_type: "F-16C_50".into(),
        }
    }

    fn control() -> Control {
        let lookup: FieldLookup = Arc::new(|name: &str| {
            let mut m = HashMap::new();
            let base = if name == "Incirlik" { 301. } else { 302. };
            m.insert(
                Pos::Approach,
                vec![FreqSpec { mhz: base + 0.5, modulation: None, label: None }],
            );
            (name.to_string(), m)
        });
        let mut c = Control::new(ControlSetup {
            callsign: "Sentry".into(),
            freqs: vec![FreqSpec { mhz: 299., modulation: None, label: None }],
            gci: Some(("Magic".into(), 251.)),
            fields: lookup,
            handoff_nm: 40.,
            advisory_nm: 5.,
        });
        c.seed(7);
        c
    }

    /// Incirlik at (37, 35.4), Hatay ~60 nm south.
    fn fields() -> Vec<AtcAirfield> {
        vec![field("1", "Incirlik", 37.0, 35.4), field("2", "Hatay", 36.36, 36.28)]
    }

    fn pic(fields: Vec<AtcAirfield>, traffic: Vec<AtcTraffic>) -> AtcPicture {
        AtcPicture { airfields: fields, traffic, mission_s: None }
    }

    fn say(c: &mut Control, text: &str, now: f64) -> Vec<String> {
        let p = parse(text, "Sentry");
        c.respond(
            Pos::Control,
            &Caller { unit_id: Some(1), srs_name: "pilot1".into() },
            text,
            p,
            now,
        )
        .into_iter()
        .map(|t| t.text)
        .collect()
    }

    fn tick(c: &mut Control, p: &AtcPicture, now: f64) -> Vec<String> {
        let pic = Picture { atc: p, range: None, now, mission_s: None };
        c.update(&pic).into_iter().map(|t| t.text).collect()
    }

    #[test]
    fn the_parser_knows_controls_calls() {
        let i = |s: &str| parse(s, "Sentry").map(|p| p.intent);
        assert_eq!(i("Sentry Control, Viper 1-1, RTB"), Some(Intent::Rtb));
        assert_eq!(
            i("Sentry, Viper 11, request flight following"),
            Some(Intent::RequestFlightFollowing)
        );
        assert_eq!(i("Sentry, Viper 11, pushing north"), Some(Intent::Push));
        assert_eq!(i("Sentry, Viper 11, request handoff to Magic"), Some(Intent::Push));
    }

    #[test]
    fn picks_the_named_field_or_the_best_one() {
        let mut f = fields();
        // 70 nm north of Incirlik
        let (lat, lon) = (38.17, 35.4);
        assert_eq!(pick(&f, lat, lon, None, false).unwrap().field.name, "Incirlik");
        assert_eq!(pick(&f, lat, lon, Some("Hatay"), false).unwrap().field.name, "Hatay");
        f[0].threatened = true;
        let p = pick(&f, lat, lon, Some("Incirlik"), false).unwrap();
        assert_eq!(p.field.name, "Hatay");
        assert_eq!(p.instead.as_deref(), Some("Incirlik is under threat"));
        // an emergency takes the nearest open runway whatever its state
        assert_eq!(pick(&f, lat, lon, None, true).unwrap().field.name, "Incirlik");
        f[0].open = false;
        f[1].open = false;
        assert!(pick(&f, lat, lon, None, true).is_none());
    }

    #[test]
    fn flight_following_then_push_to_gci() {
        let mut c = control();
        let p = pic(fields(), vec![plane(1, 37.2, 35.4, 15_000, 0)]);
        tick(&mut c, &p, 1.);
        let r = say(&mut c, "Sentry Control, Viper 1-1, request flight following", 2.);
        assert!(
            r[0].contains("radar contact, 12 miles north of Incirlik, 15,000"),
            "{r:?}"
        );
        let r = say(&mut c, "Sentry, Viper 1-1, pushing north", 3.);
        assert!(r[0].contains("contact Magic 251.0"), "{r:?}");
        assert!(c.strips.is_empty());
    }

    #[test]
    fn rtb_vectors_then_hands_to_approach() {
        let mut c = control();
        // 70 nm north of Incirlik at 25,000
        let mut p = pic(fields(), vec![plane(1, 38.17, 35.4, 25_000, 180)]);
        tick(&mut c, &p, 1.);
        let r = say(&mut c, "Sentry, Viper 1-1, RTB", 2.);
        let t = &r[0];
        // due south, true 180, spoken magnetic with 5 east: 175
        assert!(t.contains("Incirlik 175 for 70 miles, cleared direct"), "{t}");
        assert!(t.contains("descend at pilot's discretion, maintain 12,000"), "{t}");
        assert!(t.contains("Expect handoff to Incirlik Approach"), "{t}");
        // 30 nm out: handed to Approach
        p.traffic = vec![plane(1, 37.5, 35.4, 12_000, 180)];
        let r = tick(&mut c, &p, 60.);
        assert!(r.iter().any(|t| t.contains("contact Incirlik Approach 301.5")), "{r:?}");
        assert!(c.strips.is_empty());
    }

    #[test]
    fn a_carrier_is_a_destination_only_when_named() {
        let lookup: FieldLookup = Arc::new(|name: &str| {
            let mut m = HashMap::new();
            let f = |mhz| vec![FreqSpec { mhz, modulation: None, label: None }];
            if name == "Task Force 1" {
                m.insert(Pos::Tower, f(303.3));
                m.insert(Pos::Approach, f(303.5));
                return ("Lincoln".to_string(), m);
            }
            m.insert(Pos::Approach, f(301.5));
            (name.to_string(), m)
        });
        let mut c = Control::new(ControlSetup {
            callsign: "Sentry".into(),
            freqs: vec![FreqSpec { mhz: 299., modulation: None, label: None }],
            gci: None,
            fields: lookup,
            handoff_nm: 40.,
            advisory_nm: 5.,
        });
        c.seed(7);
        // the boat 10 nm north of the jet, Incirlik 70 nm south of it
        let mut boat = field("9", "Task Force 1", 38.33, 35.4);
        boat.kind = "carrier".into();
        boat.runways = vec![];
        let mut p = pic(
            vec![field("1", "Incirlik", 37.0, 35.4), boat],
            vec![plane(1, 38.17, 35.4, 9_000, 0)],
        );
        tick(&mut c, &p, 1.);
        // unnamed: the runway, though the boat is nearer
        let r = say(&mut c, "Sentry, Viper 1-1, RTB", 2.);
        assert!(r[0].contains("Incirlik"), "{r:?}");
        // named by its ship: the boat, straight to Marshal on its Tower slot
        let r = say(&mut c, "Sentry, Viper 1-1, RTB Lincoln", 3.);
        assert!(r[0].contains("Lincoln 355 for 10 miles, cleared direct"), "{r:?}");
        assert!(r[0].contains("Contact Lincoln Marshal 303.3"), "{r:?}");
        // and from far out, handed over at 40 nm
        p.traffic = vec![plane(1, 37.4, 35.4, 20_000, 0)];
        tick(&mut c, &p, 4.);
        let r = say(&mut c, "Sentry, Viper 1-1, RTB Lincoln", 5.);
        assert!(r[0].contains("Expect handoff to Lincoln Marshal"), "{r:?}");
        p.traffic = vec![plane(1, 37.8, 35.4, 12_000, 0)];
        let r = tick(&mut c, &p, 60.);
        assert!(r.iter().any(|t| t.contains("contact Lincoln Marshal 303.3")), "{r:?}");
    }

    #[test]
    fn a_destination_under_threat_is_changed() {
        let mut c = control();
        let mut p = pic(fields(), vec![plane(1, 38.17, 35.4, 20_000, 180)]);
        tick(&mut c, &p, 1.);
        say(&mut c, "Sentry, Viper 1-1, RTB Incirlik", 2.);
        p.airfields[0].threatened = true;
        let r = tick(&mut c, &p, 3.);
        assert!(
            r.iter().any(|t| t.contains("Incirlik is now under threat. Recommend Hatay")),
            "{r:?}"
        );
    }

    #[test]
    fn friendly_traffic_is_called() {
        let mut c = control();
        let mut p = pic(
            fields(),
            vec![plane(1, 37.5, 35.4, 15_000, 0), plane(2, 37.58, 35.4, 15_500, 180)],
        );
        tick(&mut c, &p, 1.);
        say(&mut c, "Sentry, Viper 1-1, request flight following", 2.);
        tick(&mut c, &p, 3.);
        // closing head on
        p.traffic[1].lat = 37.56;
        let r = tick(&mut c, &p, 4.);
        assert!(
            r.iter().any(|t| t
                .contains("traffic, 12 o'clock, 4 miles, opposite direction, 500 above")),
            "{r:?}"
        );
        // not again straight away
        p.traffic[1].lat = 37.55;
        assert!(tick(&mut c, &p, 5.).is_empty());
    }

    #[test]
    fn clock_and_cardinal() {
        assert_eq!(clock(0.), 12);
        assert_eq!(clock(90.), 3);
        assert_eq!(clock(-60.), 10);
        assert_eq!(cardinal(44.), "north-east");
        assert_eq!(cardinal(350.), "north");
    }
}
