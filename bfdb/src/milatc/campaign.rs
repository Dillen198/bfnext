// Copyright (c) 2026 Dillen Weerasinghe. All rights reserved.
// Proprietary and confidential. No license is granted to use, copy, modify, or
// distribute this file or the `milatc` module. See the repository NOTICE file.

//! The military ATC on the campaign: every airfield a coalition holds gets
//! the full set of positions the training range has (ATIS, Clearance, Ground,
//! Tower, Departure, Approach, PAR Final), on that coalition's SRS.
//!
//! One runtime per coalition, each polling the engine's `query-atc` for its
//! side. A field's controllers come on the air when the side holds it and go
//! off when it is lost; the other side's come on for it on the same
//! frequencies, so a field keeps its numbers whoever holds it.
//!
//! A field with a file in the data folder (see `scripts/atc_field_from_osm.py`)
//! gets real taxi routes. Every other field is built from the runways DCS
//! reports: Ground taxis "to and hold short of" the runway, and everything
//! else works as it does at a field with a file.
//!
//! Using ATC is optional here, the way the campaign's old tower was: the
//! controllers speak unprompted only to pilots who have called them, and
//! always clear you in the end. Released departures are handed to GCI.

use super::{
    airfield::Airfield,
    airport::Airport,
    build_cast,
    controller::{Controller, CtlCfg},
    facility::Picture,
    llm, prime, start, update_all, Engine, NeuralCfg, Pos, Setup, VoiceCfg,
};
use crate::{voice::FreqSpec, worker::host::EngineHost};
use bfprotocols::atc::AtcPicture;
use serde::Deserialize;
use std::{
    collections::{BTreeSet, HashMap, HashSet},
    path::PathBuf,
    sync::{Arc, Mutex},
    time::Duration,
};

// ─── config ────────────────────────────────────────────────────────────────

fn d_true() -> bool {
    true
}
fn d_poll_ms() -> u64 {
    1000
}
fn d_gca() -> f64 {
    5.
}
fn d_atis() -> f64 {
    60.
}
fn d_base() -> f64 {
    // Clear of the comms plan's blue UHF 251-270 and red UHF 228-237 blocks,
    // and of the old spoken tower's 340 and ATIS's 370 runs.
    300.
}
fn d_field_step() -> f64 {
    1.
}
fn d_clearance_limit() -> String {
    "the operating area".into()
}
fn d_handoff_nm() -> f64 {
    40.
}
fn d_advisory_nm() -> f64 {
    5.
}
fn d_blue_control() -> String {
    "Sentry".into()
}
fn d_red_control() -> String {
    "Bastion".into()
}

/// Control: one theatre-wide radar controller per side, above the fields.
/// Departure hands released traffic to it, it hands pushes to GCI and
/// recoveries to a field's Approach.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct ControlCfg {
    #[serde(default = "d_true")]
    pub enabled: bool,
    /// "Sentry" → "Sentry Control".
    #[serde(default = "d_blue_control")]
    pub blue_callsign: String,
    #[serde(default = "d_red_control")]
    pub red_callsign: String,
    /// Default 299.0 (blue) and 298.0 (red), below the fields' blocks.
    #[serde(default)]
    pub blue_freqs: Vec<FreqSpec>,
    #[serde(default)]
    pub red_freqs: Vec<FreqSpec>,
    /// Recoveries go to the field's Approach this far out, nm.
    #[serde(default = "d_handoff_nm")]
    pub handoff_nm: f64,
    /// Friendly traffic this close is called to flights on following, nm.
    #[serde(default = "d_advisory_nm")]
    pub advisory_nm: f64,
}

impl Default for ControlCfg {
    fn default() -> Self {
        serde_json::from_str("{}").unwrap()
    }
}

impl ControlCfg {
    /// A side's callsign ("Sentry") and frequencies.
    pub(crate) fn side(&self, red: bool) -> (String, Vec<FreqSpec>) {
        let (call, freqs, mhz) = if red {
            (&self.red_callsign, &self.red_freqs, 298.)
        } else {
            (&self.blue_callsign, &self.blue_freqs, 299.)
        };
        let freqs = if freqs.is_empty() {
            vec![FreqSpec { mhz, modulation: None, label: None }]
        } else {
            freqs.clone()
        };
        (call.clone(), freqs)
    }
}

/// Where in a field's block each position sits, MHz above the block's base.
/// Nothing sits on the whole MHz: the comms plan's channels and flight
/// frequencies (blue's from 305.0) are all whole or half MHz.
fn default_offset(pos: Pos) -> f64 {
    match pos {
        Pos::Atis => 0.7,
        Pos::Clearance => 0.1,
        Pos::Ground => 0.2,
        Pos::Tower => 0.3,
        Pos::Departure => 0.4,
        Pos::Approach => 0.5,
        Pos::Final => 0.6,
        _ => 0.9,
    }
}

/// How fields get their frequencies: each field a block of `fieldStepMhz`
/// from `baseMhz`, its positions at `offsets` within the block. Fields are
/// numbered by name, so a field keeps its block for the life of the run
/// whoever holds it; a field first seen later takes the next free block.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct FreqPlanCfg {
    #[serde(default = "d_base")]
    pub base_mhz: f64,
    #[serde(default = "d_field_step")]
    pub field_step_mhz: f64,
    /// Per-position offsets within a block, MHz. Missing ones use the
    /// default (Clearance .1, Ground .2, Tower .3, Departure .4, Approach .5,
    /// Final .6, ATIS .7).
    #[serde(default)]
    pub offsets: HashMap<Pos, f64>,
    /// "AM" (default above 108 MHz) or "FM".
    #[serde(default)]
    pub modulation: Option<String>,
    /// Put each field's Tower on DCS's own tower radio (VHF and UHF, as the
    /// in-game ATIS panel gives it) and its other positions' real-world VHF
    /// frequencies ahead of their block's UHF one, and staff Ground and
    /// Clearance only where the research lists them, Tower doing their work
    /// elsewhere (`data/atc_realfreqs.json`; on by default). Off, every field
    /// is on its block alone, with every position in `positions`.
    #[serde(default = "d_true")]
    pub real_world: bool,
    /// More frequencies no real-world one may take, MHz, on top of the comms
    /// plan's, GCI's, Control's and guard.
    #[serde(default)]
    pub reserved: Vec<f64>,
}

impl Default for FreqPlanCfg {
    fn default() -> Self {
        serde_json::from_str("{}").unwrap()
    }
}

/// One field's overrides, by the name the campaign knows it by.
#[derive(Debug, Clone, Deserialize, Default)]
#[serde(rename_all = "camelCase")]
pub(crate) struct CampaignFieldCfg {
    /// No controllers at this field.
    #[serde(default)]
    pub off: bool,
    /// What its controllers call themselves ("Incirlik"). Default: the
    /// field's name.
    #[serde(default)]
    pub callsign: Option<String>,
    /// An airfield file with its taxi network, when the data folder's
    /// match is not the one wanted.
    #[serde(default)]
    pub data: Option<PathBuf>,
    /// Frequencies by position. An empty list switches a position off.
    #[serde(default)]
    pub positions: HashMap<Pos, Vec<FreqSpec>>,
}

/// The `campaignAtc` block of `gci.json`. SRS, EAM, opus, whisper and Piper
/// come from the rest of that file, shared with GCI.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct CampaignAtcConfig {
    #[serde(default = "d_true")]
    pub enabled: bool,
    /// "blue", "red": the coalitions that get controllers. Default: both.
    #[serde(default)]
    pub sides: Vec<String>,
    #[serde(default = "d_poll_ms")]
    pub poll_ms: u64,
    /// The positions every field is staffed with. Default: all seven.
    #[serde(default)]
    pub positions: Vec<Pos>,
    #[serde(default)]
    pub freq_plan: FreqPlanCfg,
    /// Airfield files (`*.json`, see `scripts/atc_field_from_osm.py`): a
    /// field with one gets real taxi routes.
    #[serde(default)]
    pub data_dir: Option<PathBuf>,
    /// Per-field overrides, by the name the campaign knows the field by.
    /// FOBs take them too (their Tower only).
    #[serde(default)]
    pub fields: HashMap<String, CampaignFieldCfg>,
    /// A Tower at every FOB the side holds, for helicopters, on its block's
    /// Tower frequency (on by default).
    #[serde(default = "d_true")]
    pub fobs: bool,
    /// What Clearance Delivery clears departures to when they name nothing.
    #[serde(default = "d_clearance_limit")]
    pub clearance_limit: String,
    /// Departure hands released traffic to the side's GCI controller, on its
    /// first frequency (on by default). With Control on, Departure hands to
    /// Control and Control hands pushes to GCI.
    #[serde(default = "d_true")]
    pub handoff_to_gci: bool,
    /// The theatre controller above the fields (on by default).
    #[serde(default)]
    pub control: ControlCfg,
    /// Ground refuses taxi until Clearance Delivery has issued a clearance.
    #[serde(default)]
    pub require_clearance: bool,
    #[serde(default = "d_gca")]
    pub gca_interval_secs: f64,
    #[serde(default = "d_atis")]
    pub atis_interval_secs: f64,
    #[serde(default)]
    pub llm: Option<llm::LlmCfg>,
    #[serde(default)]
    pub voices: HashMap<Pos, VoiceCfg>,
    #[serde(default)]
    pub tts: Option<NeuralCfg>,
    /// Keep players' own transmissions for replay (off by default: the
    /// campaign has no public listening page yet).
    #[serde(default)]
    pub publish_pilot_audio: bool,
}

impl CampaignAtcConfig {
    fn staffed(&self) -> Vec<Pos> {
        if self.positions.is_empty() {
            Pos::ALL.to_vec()
        } else {
            Pos::ALL.into_iter().filter(|p| self.positions.contains(p)).collect()
        }
    }

    fn side_on(&self, side: &str) -> bool {
        self.sides.is_empty() || self.sides.iter().any(|s| s.eq_ignore_ascii_case(side))
    }
}

// ─── frequencies ───────────────────────────────────────────────────────────

/// Fields' frequencies by position, primary first, built from
/// `data/atc_frequencies` by `scripts/atc_freqdb.py --engine-out`: Tower on
/// DCS's own tower radio (VHF, UHF); the other positions' real-world VHF ones,
/// medium or high confidence only, airband only; none two fields on one map
/// share. With it, which positions the research lists for each field.
const REAL_FREQS: &str = include_str!("../../data/atc_realfreqs.json");
const NAVAIDS: &str = include_str!("../../data/atc_navaids.json");

#[derive(Deserialize, Default)]
struct NavaidFile {
    #[serde(default)]
    fields: HashMap<String, super::airport::Navaids>,
}

/// Each field's TACAN, VOR and ILS, from DCS's terrain data.
fn navaids() -> HashMap<String, super::airport::Navaids> {
    match serde_json::from_str::<NavaidFile>(NAVAIDS) {
        Ok(f) => f.fields,
        Err(e) => {
            log::error!("ATC: data/atc_navaids.json: {e}");
            HashMap::new()
        }
    }
}

type RealFreqs = HashMap<String, HashMap<Pos, Vec<f64>>>;

#[derive(Deserialize, Default)]
struct RealFile {
    fields: RealFreqs,
    #[serde(default)]
    researched: HashMap<String, Vec<Pos>>,
    /// Each field's DCS tower VHF, whether it is on the air or not.
    #[serde(default)]
    tower_vhf: HashMap<String, f64>,
}

fn real_file() -> RealFile {
    match serde_json::from_str::<RealFile>(REAL_FREQS) {
        Ok(f) => f,
        Err(e) => {
            log::error!("ATC: data/atc_realfreqs.json: {e}");
            RealFile::default()
        }
    }
}

#[cfg(test)]
fn real_freqs() -> RealFreqs {
    real_file().fields
}

/// A map keyed by field name: the exact name, else the same name in another
/// case.
fn by_name<'a, V>(m: &'a HashMap<String, V>, name: &str) -> Option<&'a V> {
    m.get(name)
        .or_else(|| m.iter().find(|(k, _)| k.eq_ignore_ascii_case(name)).map(|(_, v)| v))
}

/// The same channel: within a kHz.
fn same_channel(a: f64, b: f64) -> bool {
    (a - b).abs() < 0.001
}

/// VHF, not UHF.
fn is_vhf(mhz: f64) -> bool {
    mhz < 200.
}

/// A made-up Tower VHF: the free airband channel nearest `near`, on 50 kHz
/// steps from 118 to 136.95 MHz, clear of guard and of every channel in
/// `used`.
fn free_vhf(near: f64, used: &[f64]) -> Option<f64> {
    const LO: f64 = 118.;
    const STEP: f64 = 0.05;
    let n = ((136.95 - LO) / STEP).round() as i64;
    let at = ((near.clamp(LO, 136.95) - LO) / STEP).round() as i64;
    (0..=n)
        .flat_map(|d| [at + d, at - d])
        .filter(|i| (0..=n).contains(i))
        .map(|i| ((LO + STEP * i as f64) * 1000.).round() / 1000.)
        .find(|m| (m - 121.5).abs() > 0.06 && !used.iter().any(|u| same_channel(*u, *m)))
}

/// Channels no field's real-world frequency may take: guard, the default
/// comms plan's (every card channel and the flight channels, both sides),
/// GCI's, Control's and any the config reserves. A campaign's own comms plan
/// lives in the engine's config, out of sight here: reserve its changes.
fn taken_channels(gci: &crate::gci::GciConfig, cfg: &CampaignAtcConfig) -> Vec<f64> {
    let comms = bfprotocols::cfg::CommsPlanCfg::default();
    let mut t = vec![121.5, 243.];
    t.extend(comms.blue.iter().chain(&comms.red).map(|c| c.freq_mhz));
    for base in [comms.blue_flight_base_mhz, comms.red_flight_base_mhz] {
        t.extend(
            (0..comms.flight_count).map(|i| base + comms.flight_step_mhz * i as f64),
        );
    }
    t.extend(gci.blue_freqs.iter().chain(&gci.red_freqs).map(|f| f.mhz));
    t.extend([gci.blue_freq_mhz, gci.red_freq_mhz]);
    if cfg.control.enabled {
        for red in [false, true] {
            t.extend(cfg.control.side(red).1.iter().map(|f| f.mhz));
        }
    }
    t.extend(cfg.freq_plan.reserved.iter().copied());
    t.retain(|m| *m > 0.);
    t
}

/// Each instance's live plan and the config it was made from, by instance
/// id, for the admin frequency sheet (`routes::freqs`).
type LivePlan = (Arc<Mutex<FreqPlan>>, CampaignAtcConfig);
static LIVE: std::sync::LazyLock<Mutex<HashMap<String, LivePlan>>> =
    std::sync::LazyLock::new(Default::default);

/// Every frequency the instance's campaign ATC is on: Control for each side,
/// then each field's positions, with where each one came from ("override",
/// "real-world" or "block"). `None` when the instance runs no campaign ATC.
pub(crate) fn live_rows(inst: &str) -> Option<Vec<serde_json::Value>> {
    let (plan, cfg) = LIVE.lock().unwrap().get(inst).cloned()?;
    let modulation = |f: &FreqSpec| {
        f.modulation.clone().unwrap_or_else(|| {
            if f.mhz < 108. {
                "FM".into()
            } else {
                "AM".into()
            }
        })
    };
    let mut rows = vec![];
    if cfg.control.enabled {
        for red in [false, true] {
            let (call, freqs) = cfg.control.side(red);
            for f in &freqs {
                rows.push(serde_json::json!({
                    "field": format!("{call} Control"), "side": if red { "Red" } else { "Blue" },
                    "position": "Control", "key": "control", "mhz": f.mhz, "modulation": modulation(f),
                    "source": if (if red { &cfg.control.red_freqs } else { &cfg.control.blue_freqs }).is_empty() { "default" } else { "override" },
                }));
            }
        }
    }
    let mut p = plan.lock().unwrap();
    for name in p.fields() {
        let over = cfg.fields.get(&name);
        if over.is_some_and(|o| o.off) {
            rows.push(serde_json::json!({ "field": name, "position": "", "key": "", "mhz": null, "source": "off" }));
            continue;
        }
        let mut positions: Vec<(Pos, Vec<FreqSpec>)> =
            p.positions(&cfg, &name).into_iter().collect();
        positions.sort_by_key(|(pos, _)| *pos as u8);
        for (pos, freqs) in positions {
            let overridden = over
                .is_some_and(|o| o.positions.get(&pos).is_some_and(|v| !v.is_empty()));
            for f in &freqs {
                let source = if overridden {
                    "override"
                } else if pos == Pos::Tower
                    && p.made_up.get(&name).is_some_and(|m| same_channel(*m, f.mhz))
                {
                    "made-up"
                } else if p.is_real(&name, pos, f.mhz) {
                    "real-world"
                } else {
                    "block"
                };
                rows.push(serde_json::json!({
                    "field": name, "position": pos.title(),
                    "key": serde_json::to_value(pos).ok(),
                    "mhz": f.mhz, "modulation": modulation(f), "source": source,
                    "callsign": over.and_then(|o| o.callsign.clone()),
                }));
            }
        }
    }
    Some(rows)
}

/// Which block each field has. Shared by both sides' runtimes so a captured
/// field comes back on the air on the numbers it had.
#[derive(Debug, Default)]
pub(crate) struct FreqPlan {
    slots: HashMap<String, usize>,
    /// Real-world frequencies in use, by field name.
    real: RealFreqs,
    /// The positions the research lists, by field name, when the real-world
    /// plan is on: Ground and Clearance are staffed only where listed.
    researched: Option<HashMap<String, Vec<Pos>>>,
    /// Every channel a made-up Tower VHF must stay off: the taken ones, every
    /// field's real and DCS frequencies, and the ones already made up.
    used: Vec<f64>,
    /// Made-up Tower VHFs, by field name.
    made_up: HashMap<String, f64>,
}

impl FreqPlan {
    /// Put fields' real-world frequencies on the air ahead of their blocks',
    /// less any on a channel in `taken`. Returns what was left out ("Tbilisi-
    /// Lochini Tower 119.000"), for the log.
    pub(crate) fn use_real(
        &mut self,
        cfg: &CampaignAtcConfig,
        taken: &[f64],
    ) -> Vec<String> {
        self.real.clear();
        self.researched = None;
        self.used.clear();
        self.made_up.clear();
        if !cfg.freq_plan.real_world {
            return vec![];
        }
        let mut left_out = vec![];
        let RealFile { fields: mut real, researched, tower_vhf } = real_file();
        self.researched = Some(researched);
        // nothing made up may land on a channel any field has, on the air or
        // not
        self.used = taken.to_vec();
        self.used.extend(real.values().flat_map(|p| p.values().flatten().copied()));
        self.used.extend(tower_vhf.values().copied());
        for (name, positions) in &mut real {
            for (pos, mhz) in positions.iter_mut() {
                mhz.retain(|m| {
                    let free = !taken.iter().any(|t| same_channel(*t, *m));
                    if !free {
                        left_out.push(format!("{name} {} {m:.3}", pos.title()));
                    }
                    free
                });
            }
            positions.retain(|_, v| !v.is_empty());
        }
        // a Tower whose DCS VHF is shared or taken gets a free one near it
        let mut names: Vec<&String> = tower_vhf.keys().collect();
        names.sort();
        for name in names {
            let tower = real.get(name).and_then(|p| p.get(&Pos::Tower));
            if tower.is_some_and(|v| v.iter().any(|m| is_vhf(*m))) {
                continue;
            }
            if let Some(m) = free_vhf(tower_vhf[name], &self.used) {
                self.used.push(m);
                self.made_up.insert(name.clone(), m);
                real.entry(name.clone())
                    .or_default()
                    .entry(Pos::Tower)
                    .or_default()
                    .insert(0, m);
            }
        }
        real.retain(|_, p| !p.is_empty());
        left_out.sort();
        self.real = real;
        left_out
    }

    /// Made-up Tower VHFs, by field name, for the log.
    pub(crate) fn made_up(&self) -> Vec<String> {
        let mut v: Vec<String> =
            self.made_up.iter().map(|(n, m)| format!("{n} {m:.2}")).collect();
        v.sort();
        v
    }

    /// The fields numbered so far, in slot order.
    pub(crate) fn fields(&self) -> Vec<String> {
        let mut v: Vec<(&String, &usize)> = self.slots.iter().collect();
        v.sort_by_key(|(_, s)| **s);
        v.into_iter().map(|(n, _)| n.clone()).collect()
    }

    /// Is `mhz` one of the field's real-world frequencies on `pos`?
    fn is_real(&self, name: &str, pos: Pos, mhz: f64) -> bool {
        self.real_for(name, pos).iter().any(|m| same_channel(*m, mhz))
    }

    /// Fields with a real-world frequency on the air.
    pub(crate) fn real_fields(&self) -> usize {
        self.real.len()
    }

    fn real_for(&self, name: &str, pos: Pos) -> &[f64] {
        by_name(&self.real, name)
            .and_then(|p| p.get(&pos))
            .map(|v| v.as_slice())
            .unwrap_or(&[])
    }

    /// Whether Tower does this position's work at the field: Ground and
    /// Clearance where the research lists none, with the real-world plan on.
    fn tower_does(&self, name: &str, pos: Pos) -> bool {
        matches!(pos, Pos::Ground | Pos::Clearance)
            && self
                .researched
                .as_ref()
                .is_some_and(|r| !by_name(r, name).is_some_and(|ps| ps.contains(&pos)))
    }

    /// A position's frequency in the field's block, if it is not past the top
    /// of UHF.
    fn block(&self, cfg: &CampaignAtcConfig, name: &str, pos: Pos) -> Option<FreqSpec> {
        let plan = &cfg.freq_plan;
        let slot = self.slots[name];
        let off = plan.offsets.get(&pos).copied().unwrap_or_else(|| default_offset(pos));
        let mhz = plan.base_mhz + plan.field_step_mhz * slot as f64 + off;
        // whole kHz, so 300.1 is not 300.09999
        let mhz = (mhz * 1000.).round() / 1000.;
        (mhz <= 399.975).then(|| FreqSpec {
            mhz,
            modulation: plan.modulation.clone(),
            label: None,
        })
    }

    /// The field's made-up Tower VHF, made up now if it has none yet.
    fn made_up_for(&mut self, name: &str) -> Option<f64> {
        if let Some(m) = self.made_up.get(name) {
            return Some(*m);
        }
        let m = free_vhf(118., &self.used)?;
        self.used.push(m);
        self.made_up.insert(name.to_string(), m);
        Some(m)
    }

    /// A FOB's one frequency: its Tower, on its block's Tower frequency (a
    /// FOB has no real-world one); a field override wins.
    pub(crate) fn fob(&mut self, cfg: &CampaignAtcConfig, name: &str) -> Vec<FreqSpec> {
        self.seed([name]);
        if let Some(f) = cfg.fields.get(name).and_then(|o| o.positions.get(&Pos::Tower)) {
            return f.clone();
        }
        match self.block(cfg, name, Pos::Tower) {
            Some(f) => vec![f],
            None => {
                log::warn!(
                    "ATC: FOB {name}'s Tower would be past the top of UHF; off the air (set freqPlan or a field override)"
                );
                vec![]
            }
        }
    }

    /// Number the fields not yet numbered, in name order after the ones that
    /// are.
    pub(crate) fn seed<'a>(&mut self, names: impl IntoIterator<Item = &'a str>) {
        let new: BTreeSet<&str> =
            names.into_iter().filter(|n| !self.slots.contains_key(*n)).collect();
        for n in new {
            let slot = self.slots.len();
            self.slots.insert(n.to_string(), slot);
        }
    }

    /// The frequencies of a field's staffed positions; overrides win. Tower is
    /// on DCS's own tower radio when it has one, else on its block's. The
    /// others have their real-world frequencies first, then their block's.
    /// Ground and Clearance are left off where Tower does their work.
    pub(crate) fn positions(
        &mut self,
        cfg: &CampaignAtcConfig,
        name: &str,
    ) -> HashMap<Pos, Vec<FreqSpec>> {
        self.seed([name]);
        let over = cfg.fields.get(name);
        let mut out = HashMap::new();
        for pos in cfg.staffed() {
            if let Some(f) = over.and_then(|o| o.positions.get(&pos)) {
                if !f.is_empty() {
                    out.insert(pos, f.clone());
                }
                continue;
            }
            if self.tower_does(name, pos) {
                continue;
            }
            let mut freqs: Vec<FreqSpec> = self
                .real_for(name, pos)
                .iter()
                .map(|&mhz| FreqSpec { mhz, modulation: None, label: None })
                .collect();
            // DCS's own tower radio is the Tower's whole story, unless it has
            // no UHF left
            if pos != Pos::Tower || !freqs.iter().any(|f| !is_vhf(f.mhz)) {
                match self.block(cfg, name, pos) {
                    Some(f) => freqs.push(f),
                    None => log::warn!(
                        "ATC: {name} {} would be past the top of UHF; {} (set freqPlan or a field override)",
                        pos.title(),
                        if freqs.is_empty() {
                            "off the air"
                        } else {
                            "on its real-world frequency only"
                        }
                    ),
                }
            }
            // a field DCS gives no tower radio has a made-up VHF Tower too,
            // with the real-world plan on
            if pos == Pos::Tower
                && self.researched.is_some()
                && !freqs.iter().any(|f| is_vhf(f.mhz))
            {
                if let Some(m) = self.made_up_for(name) {
                    freqs.insert(0, FreqSpec { mhz: m, modulation: None, label: None });
                }
            }
            if !freqs.is_empty() {
                out.insert(pos, freqs);
            }
        }
        // positions named only in an override are staffed too
        if let Some(o) = over {
            for (pos, f) in &o.positions {
                if !f.is_empty() && !out.contains_key(pos) {
                    out.insert(*pos, f.clone());
                }
            }
        }
        out
    }
}

// ─── the picture ───────────────────────────────────────────────────────────

/// The campaign's picture as the controllers work from it: its runways are
/// the ends with thresholds and true headings, and the wind is true. Bearings
/// are spoken magnetic again from `magvar_deg`.
pub(crate) fn to_true(mut pic: AtcPicture) -> AtcPicture {
    for f in &mut pic.airfields {
        f.runways = std::mem::take(&mut f.ends);
        f.wind_from_deg =
            (f.wind_from_deg as f64 + f.magvar_deg).round().rem_euclid(360.) as u16;
    }
    pic
}

/// Airfield files from the data folder, by path.
fn load_files(dir: Option<&PathBuf>) -> Vec<(PathBuf, Airport)> {
    let Some(dir) = dir.filter(|d| !d.as_os_str().is_empty()) else { return vec![] };
    let rd = match std::fs::read_dir(dir) {
        Ok(r) => r,
        Err(e) => {
            log::warn!("ATC: airfield folder {}: {e}", dir.display());
            return vec![];
        }
    };
    let mut out = vec![];
    for e in rd.flatten() {
        let p = e.path();
        if p.extension().and_then(|x| x.to_str()) != Some("json") {
            continue;
        }
        match std::fs::read_to_string(&p)
            .map_err(anyhow::Error::from)
            .and_then(|j| Airport::from_json(&j))
        {
            Ok(ap) => out.push((p, ap)),
            Err(e) => log::warn!("ATC: airfield file {}: {e:#}", p.display()),
        }
    }
    out
}

/// A field's airport: its file if it has one, else its DCS runways.
fn airport_for(
    cfg: &CampaignAtcConfig,
    files: &[(PathBuf, Airport)],
    field: &bfprotocols::atc::AtcAirfield,
    positions: HashMap<Pos, Vec<FreqSpec>>,
) -> anyhow::Result<Airport> {
    let over = cfg.fields.get(&field.name);
    let callsign =
        over.and_then(|o| o.callsign.clone()).unwrap_or_else(|| field.name.clone());
    let file = match over.and_then(|o| o.data.as_ref()) {
        Some(p) => Some(Airport::from_json(&std::fs::read_to_string(p)?)?),
        None => {
            // exact name first, so "H3" does not take "H3 Northwest"'s file
            let exact = files
                .iter()
                .find(|(_, ap)| ap.dcs_name.eq_ignore_ascii_case(&field.name));
            exact
                .or_else(|| files.iter().find(|(_, ap)| ap.is_named(&field.name)))
                .map(|(_, ap)| ap.clone())
        }
    };
    let mut ap = match file {
        Some(mut ap) => {
            ap.callsign = callsign;
            // the station finds its field in the picture by this name
            ap.dcs_name = field.name.clone();
            ap
        }
        None => Airport::from_runways(
            &field.name,
            &callsign,
            field.elev_ft,
            &field.runways,
            &cfg.clearance_limit,
        )?,
    };
    ap.positions = positions;
    ap.navaids = by_name(&navaids(), &field.name).cloned();
    Ok(ap)
}

/// The ship's own name for a DCS carrier type, the way its controllers
/// answer ("Lincoln Marshal").
fn ship_for_type(unit_type: &str) -> Option<&'static str> {
    let t = unit_type.to_ascii_lowercase();
    const SHIPS: [(&str, &str); 12] = [
        ("cvn_70", "Vinson"),
        ("vinson", "Vinson"),
        ("cvn_71", "Roosevelt"),
        ("cvn_72", "Lincoln"),
        ("cvn_73", "Washington"),
        ("stennis", "Stennis"),
        ("cvn_75", "Truman"),
        ("forrestal", "Forrestal"),
        ("kuznecow", "Kuznetsov"),
        ("cv_1143_5", "Kuznetsov"),
        ("tarawa", "Tarawa"),
        ("invincible", "Invincible"),
    ];
    SHIPS.iter().find(|(k, _)| t.contains(k)).map(|(_, v)| *v)
}

/// What a carrier group's controllers call themselves: the configured
/// callsign, else the ship's name, else the group's.
fn carrier_callsign(
    cfg: &CampaignAtcConfig,
    f: &bfprotocols::atc::AtcAirfield,
) -> String {
    cfg.fields
        .get(&f.name)
        .and_then(|o| o.callsign.clone())
        .or_else(|| {
            f.carrier
                .as_ref()
                .and_then(|c| ship_for_type(&c.unit_type))
                .map(str::to_string)
        })
        .unwrap_or_else(|| f.name.clone())
}

/// A carrier's Marshal and Approach from its block: Marshal on the Tower slot
/// (or a `marshal` override), Approach on the Approach slot.
fn carrier_freqs(
    positions: &HashMap<Pos, Vec<FreqSpec>>,
) -> super::carrier::CarrierFreqCfg {
    let get = |p: Pos| positions.get(&p).cloned().unwrap_or_default();
    let marshal = Some(get(Pos::Marshal))
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| get(Pos::Tower));
    super::carrier::CarrierFreqCfg { marshal, approach: get(Pos::Approach) }
}

/// Should this carrier group have a Marshal? Only with its ship in the
/// picture.
fn wanted_carrier(cfg: &CampaignAtcConfig, f: &bfprotocols::atc::AtcAirfield) -> bool {
    f.kind == "carrier"
        && f.carrier.is_some()
        && !cfg.fields.get(&f.name).is_some_and(|o| o.off)
}

/// Should this field have controllers?
fn wanted(cfg: &CampaignAtcConfig, f: &bfprotocols::atc::AtcAirfield) -> bool {
    f.kind == "airbase"
        && !f.runways.is_empty()
        && !cfg.fields.get(&f.name).is_some_and(|o| o.off)
}

fn wanted_fob(cfg: &CampaignAtcConfig, f: &bfprotocols::atc::AtcAirfield) -> bool {
    cfg.fobs && f.kind == "fob" && !cfg.fields.get(&f.name).is_some_and(|o| o.off)
}

// ─── runtime ───────────────────────────────────────────────────────────────

async fn fetch(inst: &EngineHost, side: &str) -> Result<AtcPicture, String> {
    let res = tokio::time::timeout(
        Duration::from_secs(8),
        inst.rpc_str(
            "query-atc",
            vec![("side", netidx::publisher::Value::from(side.to_string()))],
        ),
    )
    .await;
    match res {
        Ok(Ok(json)) => serde_json::from_str::<AtcPicture>(&json)
            .map(to_true)
            .map_err(|e| format!("bad query-atc JSON: {e}")),
        Ok(Err(e)) => Err(format!("query-atc RPC error: {e:?}")),
        Err(_) => Err("query-atc timed out".to_string()),
    }
}

/// Run the campaign's controllers for one instance until the process exits.
pub(crate) async fn run(
    inst: EngineHost,
    gci: crate::gci::GciConfig,
    cfg: CampaignAtcConfig,
) {
    if !cfg.enabled {
        return;
    }
    let sides: Vec<&'static str> =
        ["blue", "red"].into_iter().filter(|s| cfg.side_on(s)).collect();
    if sides.is_empty() {
        log::warn!("[{}] ATC: campaignAtc names no side it knows", inst.id);
        return;
    }
    let Some(cast) = build_cast(&inst.id, &gci, &cfg.voices, cfg.tts.as_ref()).await
    else {
        return;
    };
    let files = {
        let d = cfg.data_dir.clone();
        Arc::new(
            tokio::task::spawn_blocking(move || load_files(d.as_ref()))
                .await
                .unwrap_or_default(),
        )
    };
    log::info!(
        "[{}] ATC: campaign controllers for {}; {} airfield file(s){}",
        inst.id,
        sides.join(" and "),
        files.len(),
        if files.is_empty() {
            String::new()
        } else {
            format!(
                " ({})",
                files
                    .iter()
                    .map(|(_, a)| a.dcs_name.as_str())
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        }
    );

    // Number the fields from both sides' first pictures, so the plan does
    // not depend on which side answered first.
    let plan = Arc::new(Mutex::new(FreqPlan::default()));
    LIVE.lock().unwrap().insert(inst.id.to_string(), (plan.clone(), cfg.clone()));
    if cfg.freq_plan.real_world {
        let mut p = plan.lock().unwrap();
        let left_out = p.use_real(&cfg, &taken_channels(&gci, &cfg));
        log::info!(
            "[{}] ATC: DCS tower and real-world frequencies for {} field(s){}",
            inst.id,
            p.real_fields(),
            if left_out.is_empty() {
                String::new()
            } else {
                format!(
                    "; left out, on a GCI, Control or comms-plan channel: {}",
                    left_out.join(", ")
                )
            }
        );
        let made = p.made_up();
        if !made.is_empty() {
            log::info!(
                "[{}] ATC: made-up Tower VHF (DCS's is shared or a campaign channel): {}",
                inst.id,
                made.join(", ")
            );
        }
    }
    let mut seeded: HashSet<&str> = HashSet::new();
    let mut tries = 0u32;
    let mut fobs: Vec<String> = vec![];
    while seeded.len() < sides.len() && tries < 30 {
        for side in &sides {
            if seeded.contains(side) {
                continue;
            }
            if let Ok(p) = fetch(&inst, side).await {
                plan.lock().unwrap().seed(
                    p.airfields
                        .iter()
                        .filter(|a| a.kind != "fob")
                        .map(|a| a.name.as_str()),
                );
                fobs.extend(
                    p.airfields
                        .iter()
                        .filter(|a| a.kind == "fob")
                        .map(|a| a.name.clone()),
                );
                seeded.insert(side);
            }
        }
        if seeded.len() < sides.len() {
            tries += 1;
            tokio::time::sleep(Duration::from_secs(2)).await;
        }
    }
    // FOBs after every airfield, so a FOB does not move a field's block
    plan.lock().unwrap().seed(fobs.iter().map(|n| n.as_str()));

    for side in sides {
        tokio::spawn(run_side(
            inst.clone(),
            gci.clone(),
            cfg.clone(),
            side,
            cast.clone(),
            plan.clone(),
            files.clone(),
        ));
    }
}

/// One coalition's controllers.
async fn run_side(
    inst: EngineHost,
    gci: crate::gci::GciConfig,
    cfg: CampaignAtcConfig,
    side: &'static str,
    cast: Arc<super::voices::Cast>,
    plan: Arc<Mutex<FreqPlan>>,
    files: Arc<Vec<(PathBuf, Airport)>>,
) {
    let red = side == "red";
    let gci_out = if cfg.handoff_to_gci {
        let (specs, legacy, name) = if red {
            (&gci.red_freqs, gci.red_freq_mhz, &gci.red_controller_callsign)
        } else {
            (&gci.blue_freqs, gci.blue_freq_mhz, &gci.blue_controller_callsign)
        };
        let mhz = specs.first().map(|s| s.mhz).unwrap_or(legacy);
        (mhz > 0.).then(|| (name.clone(), mhz))
    } else {
        None
    };
    let (control_call, control_freqs) = cfg.control.side(red);
    let handoff_out = if cfg.control.enabled {
        control_freqs.first().map(|f| (format!("{control_call} Control"), f.mhz))
    } else {
        gci_out.clone()
    };
    let ctl_cfg = CtlCfg {
        require_clearance: cfg.require_clearance,
        handoff_out,
        gca_interval_s: cfg.gca_interval_secs.max(2.),
        atis_interval_s: cfg.atis_interval_secs.max(20.),
        engaged_only: true,
        campaign_status: true,
    };
    let board = format!("{}/{side}", inst.id);
    let (ctx, stt) = start(Setup {
        gci: &gci,
        coalition: if red { 1 } else { 2 },
        board: board.clone(),
        what: if red { "red ATC" } else { "blue ATC" },
        client_name: if red { "Red ATC" } else { "Blue ATC" },
        engine: Engine { inst: inst.clone(), campaign: true },
        cast,
        llm: cfg.llm.as_ref(),
        publish_pilot_audio: cfg.publish_pilot_audio,
    });
    // carriers' callsigns by group name, for Control
    let carrier_calls: Arc<Mutex<HashMap<String, String>>> = Arc::default();
    if cfg.control.enabled {
        let (plan, fcfg, calls) = (plan.clone(), cfg.clone(), carrier_calls.clone());
        let fields: super::control::FieldLookup = Arc::new(move |name: &str| {
            let call = calls.lock().unwrap().get(name).cloned().unwrap_or_else(|| {
                fcfg.fields
                    .get(name)
                    .and_then(|o| o.callsign.clone())
                    .unwrap_or_else(|| name.to_string())
            });
            (call, plan.lock().unwrap().positions(&fcfg, name))
        });
        log::info!(
            "[{board}] ATC: {control_call} Control on {}",
            control_freqs
                .iter()
                .map(|f| format!("{:.3}", f.mhz))
                .collect::<Vec<_>>()
                .join(", ")
        );
        ctx.add(
            "control".into(),
            Box::new(super::control::Control::new(super::control::ControlSetup {
                callsign: control_call,
                freqs: control_freqs,
                gci: gci_out,
                fields,
                handoff_nm: cfg.control.handoff_nm,
                advisory_nm: cfg.control.advisory_nm,
            })),
        );
    }

    let mut ticker = tokio::time::interval(Duration::from_millis(cfg.poll_ms.max(500)));
    ticker.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    let mut last_vocab = f64::NEG_INFINITY;
    let mut fails = 0u32;
    // fields that could not be built, so the error is logged once
    let mut failed: HashSet<String> = HashSet::new();
    loop {
        ticker.tick().await;
        let atc = match fetch(&inst, side).await {
            Ok(p) => {
                fails = 0;
                p
            }
            Err(e) => {
                fails += 1;
                if fails == 10 {
                    log::warn!("[{board}] ATC: no picture from the engine: {e}");
                }
                continue;
            }
        };
        let now = ctx.clock();
        ctx.players_on.store(
            atc.traffic.iter().any(|t| !t.ai),
            std::sync::atomic::Ordering::Relaxed,
        );

        // Fields come on the air as the side takes them, and go off as it
        // loses them.
        let want: HashMap<String, &bfprotocols::atc::AtcAirfield> = atc
            .airfields
            .iter()
            .filter(|f| wanted(&cfg, f))
            .map(|f| (format!("airfield:{}", f.id), f))
            .chain(
                atc.airfields
                    .iter()
                    .filter(|f| wanted_carrier(&cfg, f))
                    .map(|f| (format!("carrier:{}", f.id), f)),
            )
            .chain(
                atc.airfields
                    .iter()
                    .filter(|f| wanted_fob(&cfg, f))
                    .map(|f| (format!("fob:{}", f.id), f)),
            )
            .collect();
        let lost: Vec<usize> = ctx
            .stations
            .read()
            .unwrap()
            .iter()
            .filter(|s| {
                (s.key.starts_with("airfield:")
                    || s.key.starts_with("carrier:")
                    || s.key.starts_with("fob:"))
                    && !want.contains_key(&s.key)
            })
            .map(|s| s.index)
            .collect();
        for i in lost {
            ctx.remove(i);
        }
        for (key, f) in &want {
            if ctx.has(key) || failed.contains(key) {
                continue;
            }
            if key.starts_with("fob:") {
                let freqs = plan.lock().unwrap().fob(&cfg, &f.name);
                if freqs.is_empty() {
                    failed.insert(key.clone());
                    continue;
                }
                let call = cfg
                    .fields
                    .get(&f.name)
                    .and_then(|o| o.callsign.clone())
                    .unwrap_or_else(|| f.name.clone());
                log::info!(
                    "[{board}] ATC: {} ({call} Tower {:.3})",
                    f.name,
                    freqs[0].mhz
                );
                ctx.add(key.clone(), Box::new(super::fob::Fob::new(f, &call, freqs)));
                continue;
            }
            let positions = plan.lock().unwrap().positions(&cfg, &f.name);
            if key.starts_with("carrier:") {
                let call = carrier_callsign(&cfg, f);
                let freqs = carrier_freqs(&positions);
                let Some(live) = super::carrier::from_field(f, &call, None) else {
                    continue;
                };
                if freqs.marshal.is_empty() || freqs.approach.is_empty() {
                    log::warn!("[{board}] ATC: {} ({call}) not staffed: no Marshal or Approach frequency", f.name);
                    failed.insert(key.clone());
                    continue;
                }
                log::info!(
                    "[{board}] ATC: {} ({call} Marshal {:.3}, Approach {:.3})",
                    f.name,
                    freqs.marshal[0].mhz,
                    freqs.approach[0].mhz
                );
                carrier_calls.lock().unwrap().insert(f.name.clone(), call.clone());
                ctx.add(
                    key.clone(),
                    Box::new(
                        super::carrier::Carrier::new(&live, Some(&freqs)).called(&call),
                    ),
                );
                continue;
            }
            match airport_for(&cfg, &files, f, positions) {
                Ok(ap) => {
                    let taxi =
                        if ap.holds.is_empty() { "runways only" } else { "taxi network" };
                    log::info!("[{board}] ATC: {} ({taxi})", f.name);
                    ctx.add(
                        key.clone(),
                        Box::new(Airfield::new(
                            Controller::new(ap, ctl_cfg.clone()),
                            &board,
                        )),
                    );
                }
                Err(e) => {
                    log::warn!("[{board}] ATC: {} not staffed: {e:#}", f.name);
                    failed.insert(key.clone());
                }
            }
        }

        let pic = Picture { atc: &atc, range: None, now, mission_s: atc.mission_s };
        let stations = update_all(&ctx, &pic);
        if now - last_vocab > 30. {
            last_vocab = now;
            if let Some(stt) = &stt {
                prime(stt, &stations);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bfprotocols::atc::{AtcAirfield, AtcRunway};

    fn cfg(json: &str) -> CampaignAtcConfig {
        serde_json::from_str(json).unwrap()
    }

    #[test]
    fn no_default_frequency_is_a_whole_mhz() {
        // blue flight frequencies are 305.0, 306.0, ..., and every UHF channel
        // of the comms plan is a whole MHz
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        let names: Vec<String> = (0..60).map(|i| format!("Field {i:02}")).collect();
        plan.seed(names.iter().map(|n| n.as_str()));
        for n in &names {
            for f in plan.positions(&c, n).values().flatten() {
                let frac = f.mhz.fract();
                assert!(frac > 1e-6 && frac < 1. - 1e-6, "{n} on {}", f.mhz);
            }
        }
    }

    #[test]
    fn control_defaults() {
        let c = cfg("{}");
        assert!(c.control.enabled);
        let (call, f) = c.control.side(false);
        assert_eq!((call.as_str(), f[0].mhz), ("Sentry", 299.));
        let (call, f) = c.control.side(true);
        assert_eq!((call.as_str(), f[0].mhz), ("Bastion", 298.));
        let c =
            cfg(r#"{"control":{"blueCallsign":"Darkstar","blueFreqs":[{"mhz":289.5}]}}"#);
        let (call, f) = c.control.side(false);
        assert_eq!((call.as_str(), f[0].mhz), ("Darkstar", 289.5));
        assert_eq!(c.control.handoff_nm, 40.);
    }

    #[test]
    fn config_defaults() {
        let c = cfg("{}");
        assert!(c.enabled && c.handoff_to_gci && !c.publish_pilot_audio);
        assert_eq!(c.staffed(), Pos::ALL.to_vec());
        assert!(c.side_on("blue") && c.side_on("red"));
        let c = cfg(r#"{"sides":["Blue"],"positions":["tower","ground","atis"]}"#);
        assert!(c.side_on("blue") && !c.side_on("red"));
        assert_eq!(c.staffed(), vec![Pos::Atis, Pos::Ground, Pos::Tower]);
    }

    #[test]
    fn a_carrier_answers_by_its_ship() {
        let mut g = field();
        g.name = "Task Force 1".into();
        g.kind = "carrier".into();
        g.runways = vec![];
        let c = cfg("{}");
        // no ship in the picture: no Marshal
        assert!(!wanted_carrier(&c, &g));
        g.carrier = Some(bfprotocols::atc::AtcCarrier {
            unit_type: "CVN_72".into(),
            heading_true: 0.,
            speed_kts: 20.,
        });
        assert!(wanted_carrier(&c, &g));
        assert!(!wanted(&c, &g));
        assert_eq!(carrier_callsign(&c, &g), "Lincoln");
        // a type it does not know: the group's own name
        g.carrier.as_mut().unwrap().unit_type = "Some_Boat".into();
        assert_eq!(carrier_callsign(&c, &g), "Task Force 1");
        // a configured callsign wins, and "off" takes it off the air
        let c = cfg(r#"{"fields":{"Task Force 1":{"callsign":"Mother"}}}"#);
        assert_eq!(carrier_callsign(&c, &g), "Mother");
        let c = cfg(r#"{"fields":{"Task Force 1":{"off":true}}}"#);
        assert!(!wanted_carrier(&c, &g));
        assert_eq!(ship_for_type("Stennis"), Some("Stennis"));
        assert_eq!(ship_for_type("KUZNECOW"), Some("Kuznetsov"));
        assert_eq!(ship_for_type("LHA_Tarawa"), Some("Tarawa"));
    }

    #[test]
    fn a_carrier_takes_its_block() {
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        plan.seed(["Alpha", "Task Force 1"]);
        let f = carrier_freqs(&plan.positions(&c, "Task Force 1"));
        // the second block: Marshal on its Tower slot, Approach above it
        assert_eq!((f.marshal[0].mhz, f.approach[0].mhz), (301.3, 301.5));
        // a "marshal" override moves Marshal alone
        let c = cfg(
            r#"{"fields":{"Task Force 1":{"positions":{"marshal":[{"mhz":309.0}]}}}}"#,
        );
        let f = carrier_freqs(&plan.positions(&c, "Task Force 1"));
        assert_eq!((f.marshal[0].mhz, f.approach[0].mhz), (309.0, 301.5));
    }

    #[test]
    fn the_sample_config_parses() {
        let v: serde_json::Value =
            serde_json::from_str(include_str!("../../../gci.sample.json")).unwrap();
        let c: CampaignAtcConfig =
            serde_json::from_value(v["campaignAtc"].clone()).unwrap();
        assert!(!c.enabled);
        assert_eq!(c.staffed().len(), 7);
        assert!(load_files(c.data_dir.as_ref()).is_empty());
    }

    #[test]
    fn fields_keep_their_blocks() {
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        plan.seed(["Rayak", "Incirlik", "Hatay"]);
        // name order: Hatay 300, Incirlik 301, Rayak 302
        let inc = plan.positions(&c, "Incirlik");
        assert_eq!(inc[&Pos::Atis][0].mhz, 301.7);
        assert_eq!(inc[&Pos::Tower][0].mhz, 301.3);
        assert_eq!(inc[&Pos::Final][0].mhz, 301.6);
        // a field first seen later takes the next block, the others keep theirs
        let late = plan.positions(&c, "Abu al-Duhur");
        assert_eq!(late[&Pos::Ground][0].mhz, 303.2);
        assert_eq!(plan.positions(&c, "Incirlik")[&Pos::Tower][0].mhz, 301.3);
    }

    #[test]
    fn the_real_world_table_is_sound() {
        let real = real_freqs();
        assert!(real.len() > 20, "the table has {} fields", real.len());
        for (name, positions) in &real {
            assert!(!positions.is_empty(), "{name}");
            let mut seen = vec![];
            for (pos, mhz) in positions {
                assert!(!mhz.is_empty(), "{name} {pos:?}");
                for m in mhz {
                    // Tower is DCS's own radio, VHF or UHF; the rest airband
                    let ok = if *pos == Pos::Tower {
                        (118. ..=156.).contains(m) || (225. ..=399.975).contains(m)
                    } else {
                        (118. ..=136.975).contains(m)
                    };
                    assert!(ok, "{name} {pos:?} {m}: out of band");
                    assert!(
                        !same_channel(*m, 121.5) && !same_channel(*m, 243.),
                        "{name} {pos:?} is on guard"
                    );
                    assert!(
                        !seen.iter().any(|s| same_channel(*s, *m)),
                        "{name} has {m} on two positions"
                    );
                    seen.push(*m);
                }
            }
        }
    }

    fn mhz(f: &[FreqSpec]) -> Vec<f64> {
        f.iter().map(|f| f.mhz).collect()
    }

    #[test]
    fn the_navaid_table_is_dcs_data() {
        let n = navaids();
        assert!(n.len() > 80, "{}", n.len());
        let b = &n["Batumi"];
        assert_eq!(b.tacan_channel().as_deref(), Some("16X"));
        assert_eq!(b.ils_for("13").map(|i| i.mhz), Some(110.3));
        // the localizers pydcs ties to no runway, from the kneeboard
        let t = &n["Tbilisi-Lochini"];
        assert_eq!(t.ils_for("31L").map(|i| i.mhz), Some(108.9));
        assert_eq!(n["Ben Gurion"].ils_for("26").map(|i| i.mhz), Some(108.7));
        // a VOR/DME's channel is no TACAN; a real TACAN is
        assert!(n["Gazipasa"].tacan.is_none());
        assert_eq!(n["Konya"].tacan_channel().as_deref(), Some("88X"));
        // a field DCS gives nothing is known to have nothing
        let t = &n["Tabqa"];
        assert!(t.tacan.is_none() && t.vor.is_none() && t.ils.is_empty());
    }

    #[test]
    fn tower_is_on_the_dcs_tower_radio() {
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        assert!(plan.use_real(&c, &[]).is_empty());
        plan.seed(["Batumi", "Krymsk", "Tabqa"]);
        let b = plan.positions(&c, "Batumi");
        // DCS's VHF and UHF, as the ATIS panel gives them; no block UHF
        assert_eq!(mhz(&b[&Pos::Tower]), vec![131.0, 260.0]);
        // the others: real-world first, the block's UHF kept
        assert_eq!(mhz(&b[&Pos::Approach]), vec![124.425, 300.5]);
        assert_eq!(mhz(&b[&Pos::Atis]), vec![300.7]);
        // a field nothing public is known for still has DCS's tower
        assert_eq!(mhz(&plan.positions(&c, "Krymsk")[&Pos::Tower]), vec![124.0, 253.0]);
        // a DCS VHF two fields on the map share (Tabqa and H4, 118.5) is
        // left off both: each gets a made-up one near it, the UHF stays
        let t = mhz(&plan.positions(&c, "Tabqa")[&Pos::Tower]);
        let h = mhz(&plan.positions(&c, "H4 Emergency")[&Pos::Tower]);
        assert_eq!((t.len(), t[1], h.len()), (2, 251.65, 2), "{t:?} {h:?}");
        assert!(t[0] != 118.5 && h[0] != 118.5 && t[0] != h[0], "{t:?} {h:?}");
        assert!((t[0] - 118.5).abs() < 1. && (h[0] - 118.5).abs() < 1., "{t:?} {h:?}");
        // names match whatever their case
        assert_eq!(plan.positions(&c, "BATUMI")[&Pos::Tower][0].mhz, 131.0);
    }

    #[test]
    fn tower_does_ground_and_clearance_unless_research_lists_them() {
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        plan.use_real(&c, &[]);
        plan.seed(["Batumi", "Ben Gurion", "Gaziantep"]);
        // Batumi: no Ground or Clearance anywhere in the research
        let b = plan.positions(&c, "Batumi");
        assert!(
            !b.contains_key(&Pos::Ground) && !b.contains_key(&Pos::Clearance),
            "{b:?}"
        );
        assert!(b.contains_key(&Pos::Tower) && b.contains_key(&Pos::Approach));
        // Ben Gurion has both
        let g = plan.positions(&c, "Ben Gurion");
        assert_eq!(g[&Pos::Ground][0].mhz, 129.2);
        // its researched Clearance (118.3) is King Hussein's DCS tower: the
        // position stays, on its block
        assert_eq!(mhz(&g[&Pos::Clearance]), vec![301.1]);
        // Gaziantep has Ground researched but not Clearance
        let z = plan.positions(&c, "Gaziantep");
        assert!(z.contains_key(&Pos::Ground) && !z.contains_key(&Pos::Clearance));
        // an override staffs a position anyway
        let c = cfg(r#"{"fields":{"Batumi":{"positions":{"ground":[{"mhz":262.2}]}}}}"#);
        let mut plan = FreqPlan::default();
        plan.use_real(&c, &[]);
        assert_eq!(plan.positions(&c, "Batumi")[&Pos::Ground][0].mhz, 262.2);
    }

    #[test]
    fn a_fob_has_one_tower_frequency() {
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        plan.use_real(&c, &[]);
        plan.seed(["Batumi", "Krymsk"]);
        // after the fields: the next block's Tower
        assert_eq!(mhz(&plan.fob(&c, "FOB Alpha")), vec![302.3]);
        assert_eq!(mhz(&plan.fob(&c, "FOB Alpha")), vec![302.3], "it keeps it");
        let c = cfg(
            r#"{"fields":{"FOB Alpha":{"positions":{"tower":[{"mhz":40.5,"modulation":"FM"}]}}}}"#,
        );
        assert_eq!(mhz(&plan.fob(&c, "FOB Alpha")), vec![40.5]);
        // FOBs are on by default and come off with the switch or "off"
        let mut f = field();
        f.kind = "fob".into();
        f.runways.clear();
        assert!(wanted_fob(&cfg("{}"), &f) && !wanted(&cfg("{}"), &f));
        assert!(!wanted_fob(&cfg(r#"{"fobs":false}"#), &f));
        assert!(!wanted_fob(&cfg(r#"{"fields":{"Incirlik":{"off":true}}}"#), &f));
    }

    #[test]
    fn a_taken_channel_stays_off_a_field() {
        let c = cfg("{}");
        let mut plan = FreqPlan::default();
        let out = plan.use_real(&c, &[131., 260.]);
        assert!(out.contains(&"Batumi Tower 131.000".to_string()), "{out:?}");
        // a Tower whose DCS VHF is taken gets a made-up one near it; its
        // UHF taken too, it has its block's
        let b = mhz(&plan.positions(&c, "Batumi")[&Pos::Tower]);
        assert!(b.len() == 2 && b[0] != 131. && (b[0] - 131.).abs() <= 0.1, "{b:?}");
        assert_eq!(b[1], 300.3);
        assert_eq!(plan.positions(&c, "Batumi")[&Pos::Approach][0].mhz, 124.425);

        // the comms plan, GCI, Control and guard are taken
        let gci: crate::gci::GciConfig =
            serde_json::from_str(include_str!("../../../gci.sample.json")).unwrap();
        let taken = taken_channels(&gci, &cfg(r#"{"freqPlan":{"reserved":[133.5]}}"#));
        for m in [119., 121.5, 124., 299., 298., 133., 133.5, 305.] {
            assert!(taken.iter().any(|t| same_channel(*t, m)), "{m} is not taken");
        }
        let mut plan = FreqPlan::default();
        let out = plan.use_real(&c, &taken);
        // Krymsk's DCS tower VHF is red GCI's
        assert!(out.contains(&"Krymsk Tower 124.000".to_string()), "{out:?}");
        // every Tower DCS gives a VHF still has one, on no taken channel and
        // none two fields share
        let names: Vec<String> = real_file().tower_vhf.into_keys().collect();
        plan.seed(names.iter().map(|n| n.as_str()));
        let mut vhfs = vec![];
        for n in &names {
            let t = mhz(&plan.positions(&c, n)[&Pos::Tower]);
            let v =
                *t.iter().find(|m| is_vhf(**m)).unwrap_or_else(|| panic!("{n}: {t:?}"));
            assert!(!taken.iter().any(|x| same_channel(*x, v)), "{n}: {v}");
            vhfs.push(v);
        }
        // the made-up ones are all different, and no field's DCS VHF
        let file = real_file();
        let made: Vec<f64> = plan.made_up.values().copied().collect();
        assert!(made.len() >= 25, "{}", made.len());
        for (i, m) in made.iter().enumerate() {
            assert!(!made[i + 1..].iter().any(|x| same_channel(*x, *m)), "{m}");
            assert!(!file.tower_vhf.values().any(|x| same_channel(*x, *m)), "{m}");
        }
        assert_eq!(vhfs.len(), names.len());
        // a field with no DCS radio at all has a made-up VHF and its block
        let n = mhz(&plan.positions(&c, "Nicosia")[&Pos::Tower]);
        assert!(n.len() == 2 && is_vhf(n[0]) && !is_vhf(n[1]), "{n:?}");
    }

    #[test]
    fn real_world_can_be_switched_off_and_overridden() {
        let c = cfg(r#"{"freqPlan":{"realWorld":false}}"#);
        let mut plan = FreqPlan::default();
        plan.use_real(&c, &[]);
        assert_eq!(plan.real_fields(), 0);
        let b = plan.positions(&c, "Batumi");
        assert_eq!(mhz(&b[&Pos::Tower]), vec![300.3]);
        // and every position is staffed again
        assert!(b.contains_key(&Pos::Ground) && b.contains_key(&Pos::Clearance));
        // an override wins over the real-world frequency
        let c = cfg(r#"{"fields":{"Batumi":{"positions":{"tower":[{"mhz":251.1}]}}}}"#);
        let mut plan = FreqPlan::default();
        plan.use_real(&c, &[]);
        assert_eq!(plan.positions(&c, "Batumi")[&Pos::Tower][0].mhz, 251.1);
        assert_eq!(plan.positions(&c, "Batumi")[&Pos::Tower].len(), 1);
    }

    #[test]
    fn overrides_win_and_switch_off() {
        let c = cfg(
            r#"{"positions":["tower","ground"],"fields":{"Incirlik":{"positions":{"tower":[{"mhz":360.1}],"ground":[],"approach":[{"mhz":360.5}]}}}}"#,
        );
        let mut plan = FreqPlan::default();
        let p = plan.positions(&c, "Incirlik");
        assert_eq!(p[&Pos::Tower][0].mhz, 360.1);
        assert!(!p.contains_key(&Pos::Ground), "an empty list switches it off");
        assert_eq!(p[&Pos::Approach][0].mhz, 360.5, "an override staffs a position");
        assert!(!p.contains_key(&Pos::Atis));
    }

    #[test]
    fn past_uhf_is_off_the_air() {
        let c = cfg(r#"{"freqPlan":{"baseMhz":399.5}}"#);
        let mut plan = FreqPlan::default();
        let p = plan.positions(&c, "X");
        // 399.6 (Clearance) to 399.9 (Departure) fit; Approach on 400.0 does not
        assert!(p.contains_key(&Pos::Clearance) && p.contains_key(&Pos::Departure));
        assert!(!p.contains_key(&Pos::Approach) && !p.contains_key(&Pos::Atis));
    }

    fn field() -> AtcAirfield {
        // Incirlik-ish: one strip, 05/23, threshold 05 to the south-west
        let (lat, lon): (f64, f64) = (37.0, 35.42);
        let k_lon = 111_320. * lat.to_radians().cos();
        let len = 3000.;
        let h: f64 = 52.;
        let (dn, de) = (len * h.to_radians().cos(), len * h.to_radians().sin());
        AtcAirfield {
            id: "7".into(),
            name: "Incirlik".into(),
            lat,
            lon,
            elev_ft: 238,
            kind: "airbase".into(),
            runways: vec![],
            active_runway: Some("05".into()),
            brc: None,
            carrier: None,
            ends: vec![
                AtcRunway {
                    name: "05".into(),
                    heading: 52,
                    length_m: 3000,
                    width_m: 45,
                    thr_lat: Some(lat),
                    thr_lon: Some(lon),
                },
                AtcRunway {
                    name: "23".into(),
                    heading: 232,
                    length_m: 3000,
                    width_m: 45,
                    thr_lat: Some(lat + dn / 111_132.),
                    thr_lon: Some(lon + de / k_lon),
                },
            ],
            magvar_deg: 5.,
            wind_from_deg: 45,
            wind_speed_kts: 10,
            qnh_inhg: 29.92,
            qnh_hpa: 1013.,
            qfe_inhg: 29.7,
            qfe_hpa: 1005.,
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

    #[test]
    fn picture_is_made_true() {
        let p = to_true(AtcPicture {
            airfields: vec![field()],
            traffic: vec![],
            mission_s: None,
        });
        let f = &p.airfields[0];
        assert_eq!(f.wind_from_deg, 50, "magnetic 045 + 5 east");
        assert_eq!(f.runways.len(), 2);
        assert!(f.runways[0].thr_lat.is_some() && f.ends.is_empty());
        assert!(wanted(&cfg("{}"), f));
        assert!(!wanted(&cfg(r#"{"fields":{"Incirlik":{"off":true}}}"#), f));
    }

    #[test]
    fn a_field_without_a_file_is_built_from_its_runways() {
        let c = cfg("{}");
        let p = to_true(AtcPicture {
            airfields: vec![field()],
            traffic: vec![],
            mission_s: None,
        });
        let f = &p.airfields[0];
        let positions = FreqPlan::default().positions(&c, &f.name);
        let ap = airport_for(&c, &[], f, positions).unwrap();
        assert_eq!(ap.callsign, "Incirlik");
        assert!(ap.holds.is_empty() && ap.ramps.is_empty());
        assert_eq!(ap.runways.len(), 2);
        assert!(ap.runways.iter().all(|r| r.pair == "05/23"));
        // altitudes from the field's elevation (238 ft)
        assert_eq!(ap.arrival.pattern_alt_ft, 1800);
        assert_eq!(ap.arrival.approach_alt_ft, 3000);
        assert_eq!(ap.departure.initial_alt_ft, 4000);
        assert_eq!(ap.departure.clearance_limit, "the operating area");
        assert_eq!(ap.positions.len(), 7);
        // the runway into a north-easterly is 05
        assert_eq!(ap.direction_for_wind(50., 10., None), "05");
    }

    #[test]
    fn each_field_takes_its_own_file() {
        // "H3" is inside "H3 Northwest": the exact name must win
        let dir = PathBuf::from(concat!(env!("CARGO_MANIFEST_DIR"), "/data/atc"));
        let files = load_files(Some(&dir));
        assert!(files.len() > 60, "{} files", files.len());
        let c = cfg("{}");
        for (name, rwy) in [("H3", "06"), ("H3 Northwest", "12")] {
            let mut f = field();
            f.name = name.into();
            let positions = FreqPlan::default().positions(&c, name);
            let ap = airport_for(&c, &files, &f, positions).unwrap();
            assert_eq!(ap.dcs_name, name);
            assert!(ap.runway(rwy).is_some(), "{name}: {:?}", ap.runways);
            assert!(!ap.holds.is_empty(), "{name} has no taxi network");
        }
    }
}
