// Copyright (c) 2026 Dillen Weerasinghe. All rights reserved.
// Proprietary and confidential. No license is granted to use, copy, modify, or
// distribute this file or the `milatc` module. See the repository NOTICE file.

//! A FOB's Tower: one controller on one frequency for the helicopters that
//! work from it. A FOB has no runway, taxiways or published frequency, so
//! there is no Clearance, Ground or radar: Tower approves start-up, clears
//! lift-off and landing on the pads with the wind and altimeter, and lets
//! departures go once they are clear.
//!
//! - "Alpha Tower, Hog 1-1, request start-up" → start-up approved, altimeter.
//! - "request departure" / "ready for lift-off" → wind, cleared for takeoff
//!   (7110.65 3-11-2); out past two miles → frequency change approved. With
//!   a helicopter on short final it holds on the pad until that one is down.
//! - "inbound for landing" → wind, altimeter, land into the wind, report
//!   short final; inside a mile → cleared to land (3-11-4), or number two
//!   behind the one landing ahead, or continue while one lifts off the pad.
//! - On the ground again → "welcome to Alpha".

use super::{
    controller::{type_label, Caller, Tx},
    facility::{range_bearing, Air, Calls, Facility, Mouth, Picture},
    intent::{Intent, Parsed},
    llm, speech, Pos,
};
use crate::voice::{stt, FreqSpec};
use bfprotocols::atc::AtcAirfield;
use std::collections::HashMap;

/// Aircraft this close are the FOB's traffic, nm.
const LOCAL_NM: f64 = 3.;
/// A departure this far out is let go, nm.
const RELEASE_NM: f64 = 2.;
/// Short final: inside this a helicopter is cleared to land, nm.
const SHORT_NM: f64 = 1.;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Stage {
    /// Holding on the pad for traffic landing.
    Holding,
    /// Cleared for takeoff: let go once clear.
    Departing,
    /// Told to report short final, or to continue behind traffic.
    Inbound,
    /// Cleared to land.
    Landing,
}

pub(crate) struct Fob {
    /// The engine's objective id.
    id: String,
    /// What it calls itself ("FOB Alpha").
    callsign: String,
    freqs: Vec<FreqSpec>,
    field: AtcAirfield,
    air: Vec<Air>,
    calls: Calls,
    mouth: Mouth,
    /// Flights it has cleared, by unit.
    cleared: HashMap<u64, Stage>,
    /// The last thing said to each unit, for "say again".
    last: HashMap<u64, String>,
    now: f64,
}

impl Fob {
    pub(crate) fn new(field: &AtcAirfield, callsign: &str, freqs: Vec<FreqSpec>) -> Self {
        Fob {
            id: field.id.clone(),
            callsign: callsign.to_string(),
            freqs,
            field: field.clone(),
            air: vec![],
            calls: Calls::default(),
            mouth: Mouth::default(),
            cleared: HashMap::new(),
            last: HashMap::new(),
            now: 0.,
        }
    }

    fn me(&self) -> String {
        format!("{} Tower", self.callsign)
    }

    fn nm(&self, a: &Air) -> f64 {
        range_bearing(self.field.lat, self.field.lon, a.lat, a.lon).0
    }

    /// "wind 270 at 8, altimeter 2992".
    fn weather(&self) -> String {
        format!(
            "{}, altimeter {}",
            speech::wind(
                self.field.wind_from_deg,
                self.field.wind_speed_kts,
                self.field.magvar_deg
            ),
            speech::altimeter(self.field.qnh_inhg)
        )
    }

    /// Other aircraft in the FOB's circuit, airborne: "traffic, one helicopter
    /// in the circuit".
    fn traffic_note(&self, not: u64) -> String {
        let n = self
            .air
            .iter()
            .filter(|a| a.id != not && !a.on_ground && self.nm(a) < LOCAL_NM)
            .count();
        match n {
            0 => String::new(),
            1 => ", traffic, one other aircraft in the circuit".into(),
            n => format!(", traffic, {n} other aircraft in the circuit"),
        }
    }

    fn say(&mut self, a: &Air, call: &str, text: String, out: &mut Vec<Tx>) {
        self.last.insert(a.id, text.clone());
        let me = self.me();
        self.mouth.say(Pos::Tower, None, a, call, &me, text, self.now, out);
    }

    /// "wind 270 at 8".
    fn wind(&self) -> String {
        speech::wind(
            self.field.wind_from_deg,
            self.field.wind_speed_kts,
            self.field.magvar_deg,
        )
    }

    /// "UH-1" for a type, else "helicopter".
    fn kind(a: &Air) -> String {
        type_label(&a.typ).unwrap_or_else(|| "helicopter".into())
    }

    /// The nearest other helicopter coming in to the pads: cleared to land,
    /// or inside short final, and airborne, nearer than `within` nm.
    fn landing_traffic(&self, a: &Air, within: f64) -> Option<&Air> {
        self.air
            .iter()
            .filter(|o| o.id != a.id && !o.on_ground)
            .filter(|o| {
                matches!(self.cleared.get(&o.id), Some(Stage::Landing))
                    || matches!(self.cleared.get(&o.id), Some(Stage::Inbound))
                        && self.nm(o) < SHORT_NM
            })
            .filter(|o| self.nm(o) < within)
            .min_by(|x, y| self.nm(x).total_cmp(&self.nm(y)))
    }

    /// Another helicopter landing ahead of `a`, nearer the pads.
    fn landing_ahead(&self, a: &Air) -> Option<&Air> {
        self.landing_traffic(a, self.nm(a).min(SHORT_NM + 0.5))
    }

    /// Another helicopter cleared off the pads and not yet clear of them.
    fn lifting(&self, a: &Air) -> Option<&Air> {
        self.air.iter().find(|o| {
            o.id != a.id
                && matches!(self.cleared.get(&o.id), Some(Stage::Departing))
                && self.nm(o) < 0.5
        })
    }

    fn depart(&mut self, a: &Air, call: &str, out: &mut Vec<Tx>) {
        let me = self.me();
        if let Some(o) = self.landing_traffic(a, SHORT_NM + 0.5) {
            let t = format!(
                "{call}, {me}, hold on the pad, traffic, {} on short final.",
                Self::kind(o)
            );
            self.say(a, call, t, out);
            self.cleared.insert(a.id, Stage::Holding);
            return;
        }
        let t = format!(
            "{call}, {me}, {}, cleared for takeoff{}, report clear of the circuit.",
            self.wind(),
            self.traffic_note(a.id)
        );
        self.say(a, call, t, out);
        self.cleared.insert(a.id, Stage::Departing);
    }

    /// An inbound helicopter: told to report short final while it is out,
    /// cleared to land inside, or held behind the traffic at the pads.
    fn land(&mut self, a: &Air, call: &str, out: &mut Vec<Tx>) {
        let me = self.me();
        if self.nm(a) > SHORT_NM {
            let t = format!(
                "{call}, {me}, {}, land into the wind, report short final{}.",
                self.weather(),
                self.traffic_note(a.id)
            );
            self.say(a, call, t, out);
            self.cleared.insert(a.id, Stage::Inbound);
            return;
        }
        if let Some(t) = self.continue_for(a, call) {
            self.say(a, call, t, out);
            self.cleared.insert(a.id, Stage::Inbound);
            return;
        }
        let t = format!("{call}, {me}, {}, cleared to land.", self.wind());
        self.say(a, call, t, out);
        self.cleared.insert(a.id, Stage::Landing);
    }

    /// Why `a` must continue rather than land yet, as Tower says it.
    fn continue_for(&self, a: &Air, call: &str) -> Option<String> {
        if let Some(o) = self.landing_ahead(a) {
            return Some(format!(
                "{call}, number 2, follow the {} on short final, continue.",
                Self::kind(o)
            ));
        }
        self.lifting(a).map(|o| {
            format!("{call}, continue, traffic, {} lifting from the pads.", Self::kind(o))
        })
    }
}

impl Facility for Fob {
    fn name(&self) -> String {
        format!("{} ATC", self.callsign)
    }

    fn radios(&self) -> Vec<(Pos, Vec<FreqSpec>)> {
        vec![(Pos::Tower, self.freqs.clone())]
    }

    fn facility(&self, _pos: Pos) -> String {
        self.me()
    }

    fn label(&self, pos: Pos) -> String {
        pos.title().to_string()
    }

    fn wake(&self) -> String {
        self.callsign.clone()
    }

    fn update(&mut self, pic: &Picture) -> Vec<Tx> {
        self.now = pic.now;
        let mut out = vec![];
        if let Some(f) = pic.atc.airfields.iter().find(|f| f.id == self.id) {
            self.field = f.clone();
        }
        self.air = super::facility::traffic(pic.atc);
        let alive: Vec<u64> = self.air.iter().map(|a| a.id).collect();
        self.cleared.retain(|u, _| alive.contains(u));
        // Departures out past the circuit are let go; landings down are
        // welcomed.
        let done: Vec<(Air, Stage)> = self
            .air
            .iter()
            .filter_map(|a| {
                let s = *self.cleared.get(&a.id)?;
                let gone = match s {
                    Stage::Departing => !a.on_ground && self.nm(a) > RELEASE_NM,
                    Stage::Landing => a.on_ground && a.gs < 5. && self.nm(a) < 1.,
                    Stage::Holding | Stage::Inbound => false,
                };
                gone.then(|| (a.clone(), s))
            })
            .collect();
        // inside short final: cleared to land once the pads are free
        let ready: Vec<Air> = self
            .air
            .iter()
            .filter(|a| !a.on_ground && self.nm(a) <= SHORT_NM)
            .filter(|a| matches!(self.cleared.get(&a.id), Some(Stage::Inbound)))
            .filter(|a| self.landing_ahead(a).is_none() && self.lifting(a).is_none())
            .cloned()
            .collect();
        for a in ready {
            let call = self.calls.of(&a);
            let t = format!("{call}, {}, {}, cleared to land.", self.me(), self.wind());
            self.say(&a, &call, t, &mut out);
            self.cleared.insert(a.id, Stage::Landing);
        }
        // held on the pad: off once the landing traffic is down
        let free: Vec<Air> = self
            .air
            .iter()
            .filter(|a| matches!(self.cleared.get(&a.id), Some(Stage::Holding)))
            .filter(|a| self.landing_traffic(a, SHORT_NM + 0.5).is_none())
            .cloned()
            .collect();
        for a in free {
            let call = self.calls.of(&a);
            self.depart(&a, &call, &mut out);
        }
        for (a, s) in done {
            self.cleared.remove(&a.id);
            let call = self.calls.of(&a);
            let t = match s {
                Stage::Departing => {
                    format!("{call}, {}, frequency change approved.", self.me())
                }
                _ => format!("{call}, welcome to {}.", self.callsign),
            };
            self.say(&a, &call, t, &mut out);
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
        self.now = now;
        let mut out = vec![];
        let me = self.me();
        let Some(a) =
            super::facility::locate(&self.air, who, parsed.as_ref(), &self.calls.0)
                .cloned()
        else {
            match parsed.as_ref().map(|p| p.intent) {
                Some(Intent::RadioCheck) => out.push(Tx::new(
                    pos,
                    format!("Station calling {me}, loud and clear, say callsign."),
                    None,
                    now + 20.,
                )),
                Some(Intent::None) | Some(Intent::Readback) | None => {}
                _ if stt::mentions(heard, &self.callsign) => out.push(Tx::new(
                    pos,
                    format!("Station calling {me}, say again callsign."),
                    None,
                    now + 20.,
                )),
                _ => {}
            }
            return out;
        };
        self.calls.learn(&a, parsed.as_ref());
        let call = self.calls.of(&a);
        use Intent as I;
        match parsed.map(|p| p.intent) {
            None => {
                if stt::mentions(heard, &self.callsign) {
                    let t = format!("{call}, {me}, say again.");
                    self.say(&a, &call, t, &mut out);
                }
            }
            Some(I::RadioCheck) => {
                let t = format!("{call}, {me}, loud and clear.");
                self.say(&a, &call, t, &mut out);
            }
            Some(I::SayAgain) => {
                let t =
                    self.last.get(&a.id).cloned().unwrap_or_else(|| {
                        format!("{call}, {me}, no further instructions.")
                    });
                self.say(&a, &call, t, &mut out);
            }
            Some(I::RequestWeather) => {
                let t = format!(
                    "{call}, {me}, {}, temperature {}.",
                    self.weather(),
                    self.field.temp_c
                );
                self.say(&a, &call, t, &mut out);
            }
            Some(I::RequestStartup) => {
                let t = format!(
                    "{call}, {me}, start-up approved, altimeter {}, report ready for departure.",
                    speech::altimeter(self.field.qnh_inhg)
                );
                self.say(&a, &call, t, &mut out);
            }
            // Tower does it all: a clearance, taxi or departure request on
            // the pad is a request to lift.
            Some(
                I::RequestClearance
                | I::ClearanceReadback
                | I::RequestTaxi
                | I::ReadyForDeparture
                | I::RequestCrossing,
            ) if a.on_ground => self.depart(&a, &call, &mut out),
            Some(I::RequestTaxiParking | I::ClearOfRunway) if a.on_ground => {
                self.cleared.remove(&a.id);
                let t = format!("{call}, {me}, welcome to {}.", self.callsign);
                self.say(&a, &call, t, &mut out);
            }
            Some(
                I::CheckIn
                | I::RequestApproach
                | I::ReportInitial
                | I::ReportBreak
                | I::ReportDownwind
                | I::ReportBase
                | I::ReportFinal
                | I::RequestClosed
                | I::Rtb,
            ) if !a.on_ground => self.land(&a, &call, &mut out),
            Some(I::GoingAround) => {
                self.cleared.remove(&a.id);
                let t = format!("{call}, {me}, roger, report final.");
                self.say(&a, &call, t, &mut out);
            }
            Some(I::RequestFrequencyChange | I::Push) => {
                self.cleared.remove(&a.id);
                let t = format!("{call}, {me}, frequency change approved.");
                self.say(&a, &call, t, &mut out);
            }
            Some(I::Emergency) => {
                let t = format!(
                    "{call}, {me}, roger, {}, cleared to land any pad, the FOB is yours.",
                    self.weather()
                );
                self.say(&a, &call, t, &mut out);
                self.cleared.insert(a.id, Stage::Landing);
            }
            Some(I::Unable) => {
                let t = format!("{call}, roger, say intentions.");
                self.say(&a, &call, t, &mut out);
            }
            Some(I::Readback | I::None) => {}
            // anything else, or a request that does not fit where it is
            Some(_) => {
                let t = if a.on_ground {
                    format!(
                        "{call}, {me}, {}, report ready for departure.",
                        self.weather()
                    )
                } else {
                    format!(
                        "{call}, {me}, {}, report inbound for landing.",
                        self.weather()
                    )
                };
                self.say(&a, &call, t, &mut out);
            }
        }
        out
    }

    fn caller(
        &mut self,
        who: &Caller,
        parsed: Option<&Parsed>,
    ) -> (Option<String>, Option<String>) {
        match super::facility::locate(&self.air, who, parsed, &self.calls.0).cloned() {
            Some(a) => {
                self.calls.learn(&a, parsed);
                (Some(self.calls.of(&a)), type_label(&a.typ))
            }
            None => (None, None),
        }
    }

    fn llm_context(&mut self, _pos: Pos, who: &Caller, heard: &str) -> llm::Context {
        let a = super::facility::locate(&self.air, who, None, &self.calls.0).cloned();
        let situation = match &a {
            Some(a) => {
                let nm = self.nm(a);
                let state = match self.cleared.get(&a.id) {
                    Some(Stage::Holding) => ", holding on the pad for landing traffic",
                    Some(Stage::Departing) => ", cleared for takeoff",
                    Some(Stage::Inbound) => ", inbound, to report short final",
                    Some(Stage::Landing) => ", cleared to land",
                    None => "",
                };
                if a.on_ground && nm < 1. {
                    format!("on the ground at the FOB{state}")
                } else if nm < LOCAL_NM {
                    format!("airborne in the FOB's circuit{state}")
                } else {
                    format!("airborne {:.0} miles from the FOB{state}", nm)
                }
            }
            None => "unknown".into(),
        };
        llm::Context {
            position: self.me(),
            situation,
            last_instruction: a.and_then(|a| self.last.get(&a.id).cloned()),
            heard: heard.to_string(),
        }
    }

    fn vocabulary(&self) -> Vec<String> {
        vec![
            self.me(),
            "request start-up".into(),
            "request departure".into(),
            "inbound for landing".into(),
            "short final".into(),
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::milatc::{facility::NM, intent::parse};
    use bfprotocols::atc::{AtcPicture, AtcTraffic};

    const LAT: f64 = 33.0;
    const LON: f64 = 36.0;

    fn fob() -> AtcAirfield {
        AtcAirfield {
            id: "7".into(),
            name: "FOB Alpha".into(),
            lat: LAT,
            lon: LON,
            elev_ft: 1200,
            kind: "fob".into(),
            runways: vec![],
            active_runway: None,
            brc: None,
            carrier: None,
            ends: vec![],
            magvar_deg: 0.,
            wind_from_deg: 270,
            wind_speed_kts: 8,
            qnh_inhg: 29.92,
            qnh_hpa: 1013.,
            qfe_inhg: 28.7,
            qfe_hpa: 972.,
            temp_c: 21,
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

    /// A helicopter `nm` north of the FOB.
    fn helo(nm: f64, on_ground: bool) -> AtcTraffic {
        AtcTraffic {
            ucid: "u1".into(),
            unit_id: Some(1),
            callsign: "Hog 1-1".into(),
            player_name: "pilot1".into(),
            lat: LAT + nm * NM / 111_132.,
            lon: LON,
            alt_ft: if on_ground { 1200 } else { 1700 },
            agl_ft: if on_ground { 0 } else { 500 },
            heading: 0,
            speed_kts: if on_ground { 0 } else { 80 },
            vspd_fpm: 0,
            on_ground,
            field: None,
            field_brg: 0,
            field_rng_m: 0,
            rotary: true,
            ai: false,
            ai_plan: None,
            ai_state: None,
            unit_type: "UH-1H".into(),
        }
    }

    struct World {
        f: Fob,
        now: f64,
    }

    impl World {
        fn new() -> Self {
            let field = fob();
            World {
                f: Fob::new(
                    &field,
                    "FOB Alpha",
                    vec![FreqSpec { mhz: 312.3, modulation: None, label: None }],
                ),
                now: 0.,
            }
        }

        fn tick(&mut self, t: AtcTraffic) -> Vec<String> {
            self.tick_all(vec![t])
        }

        fn tick_all(&mut self, traffic: Vec<AtcTraffic>) -> Vec<String> {
            self.now += 1.;
            let atc = AtcPicture { airfields: vec![fob()], traffic, mission_s: None };
            let pic = Picture { atc: &atc, range: None, now: self.now, mission_s: None };
            self.f.update(&pic).into_iter().map(|t| t.text).collect()
        }

        fn say(&mut self, text: &str) -> Vec<String> {
            self.say_as(1, text)
        }

        fn say_as(&mut self, id: u64, text: &str) -> Vec<String> {
            let p = parse(text, "FOB Alpha");
            self.f
                .respond(
                    Pos::Tower,
                    &Caller { unit_id: Some(id), srs_name: format!("pilot{id}") },
                    text,
                    p,
                    self.now,
                )
                .into_iter()
                .map(|t| t.text)
                .collect()
        }
    }

    #[test]
    fn one_tower_on_one_frequency() {
        let w = World::new();
        let r = w.f.radios();
        assert_eq!(r.len(), 1);
        assert_eq!(r[0].0, Pos::Tower);
        assert_eq!(r[0].1[0].mhz, 312.3);
        assert_eq!(w.f.facility(Pos::Ground), "FOB Alpha Tower");
    }

    #[test]
    fn tower_does_start_up_departure_and_landing() {
        let mut w = World::new();
        w.tick(helo(0., true));
        let r = w.say("FOB Alpha Tower, Hog 1-1, request start-up");
        assert!(
            r[0].contains("start-up approved") && r[0].contains("altimeter 2992"),
            "{r:?}"
        );

        // asking for taxi or clearance on the pad is asking to lift
        let r = w.say("FOB Alpha Tower, Hog 1-1, request taxi");
        assert!(
            r[0].contains("cleared for takeoff") && r[0].contains("wind 270 at 8"),
            "{r:?}"
        );
        assert!(w.tick(helo(1., false)).is_empty(), "not yet clear");
        let r = w.tick(helo(2.5, false));
        assert!(r.iter().any(|t| t.contains("frequency change approved")), "{r:?}");

        // back for landing
        w.tick(helo(5., false));
        let r = w.say("FOB Alpha Tower, Hog 1-1, 5 miles north, inbound for landing");
        assert!(r[0].contains("land into the wind, report short final"), "{r:?}");
        assert!(w.tick(helo(3., false)).is_empty());
        // inside a mile: cleared without having to call
        let r = w.tick(helo(0.8, false));
        assert!(r.iter().any(|t| t.contains("cleared to land")), "{r:?}");
        let r = w.tick(helo(0.05, true));
        assert!(r.iter().any(|t| t.contains("welcome to FOB Alpha")), "{r:?}");
    }

    /// A second helicopter, Hog 2-1, `nm` north.
    fn helo2(nm: f64, on_ground: bool) -> AtcTraffic {
        AtcTraffic {
            ucid: "u2".into(),
            unit_id: Some(2),
            callsign: "Hog 2-1".into(),
            player_name: "pilot2".into(),
            unit_type: "UH-60A".into(),
            ..helo(nm, on_ground)
        }
    }

    #[test]
    fn a_departure_holds_on_the_pad_for_one_landing() {
        let mut w = World::new();
        w.tick_all(vec![helo(0., true), helo2(3., false)]);
        // Hog 2-1 inbound and cleared inside a mile
        w.say_as(2, "FOB Alpha Tower, Hog 2-1, 3 miles north, inbound for landing");
        let r = w.tick_all(vec![helo(0., true), helo2(0.7, false)]);
        assert!(
            r.iter().any(|t| t.contains("Hog 2-1") && t.contains("cleared to land")),
            "{r:?}"
        );
        // Hog 1-1 asks to lift: holds for it
        let r = w.say("FOB Alpha Tower, Hog 1-1, ready for departure");
        assert!(
            r[0].contains("hold on the pad, traffic, Black Hawk on short final"),
            "{r:?}"
        );
        // Hog 2-1 down: Hog 1-1 goes
        let r = w.tick_all(vec![helo(0., true), helo2(0.05, true)]);
        assert!(
            r.iter().any(|t| t.contains("Hog 1-1") && t.contains("cleared for takeoff")),
            "{r:?}"
        );
    }

    #[test]
    fn an_arrival_continues_while_one_lifts() {
        let mut w = World::new();
        w.tick_all(vec![helo(0., true), helo2(0.8, false)]);
        w.say("FOB Alpha Tower, Hog 1-1, ready for departure");
        let r = w.say_as(2, "FOB Alpha Tower, Hog 2-1, short final");
        assert!(
            r[0].contains("continue, traffic, Huey") && r[0].contains("lifting"),
            "{r:?}"
        );
        // Hog 1-1 has gone: Hog 2-1 is cleared
        let r = w.tick_all(vec![helo(1., false), helo2(0.6, false)]);
        assert!(
            r.iter().any(|t| t.contains("Hog 2-1") && t.contains("cleared to land")),
            "{r:?}"
        );
    }

    #[test]
    fn radio_check_and_say_again() {
        let mut w = World::new();
        w.tick(helo(0., true));
        let r = w.say("FOB Alpha Tower, Hog 1-1, radio check");
        assert!(r[0].contains("loud and clear"), "{r:?}");
        let r = w.say("FOB Alpha Tower, Hog 1-1, say again");
        assert!(r[0].contains("loud and clear"), "{r:?}");
    }
}
