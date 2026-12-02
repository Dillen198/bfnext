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

/// Where in a field's block each position sits, MHz above the block's base.
fn default_offset(pos: Pos) -> f64 {
    match pos {
        Pos::Atis => 0.,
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
    /// default (ATIS 0, Clearance .1, Ground .2, Tower .3, Departure .4,
    /// Approach .5, Final .6).
    #[serde(default)]
    pub offsets: HashMap<Pos, f64>,
    /// "AM" (default above 108 MHz) or "FM".
    #[serde(default)]
    pub modulation: Option<String>,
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
    #[serde(default)]
    pub fields: HashMap<String, CampaignFieldCfg>,
    /// What Clearance Delivery clears departures to when they name nothing.
    #[serde(default = "d_clearance_limit")]
    pub clearance_limit: String,
    /// Departure hands released traffic to the side's GCI controller, on its
    /// first frequency (on by default).
    #[serde(default = "d_true")]
    pub handoff_to_gci: bool,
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

/// Which block each field has. Shared by both sides' runtimes so a captured
/// field comes back on the air on the numbers it had.
#[derive(Debug, Default)]
pub(crate) struct FreqPlan {
    slots: HashMap<String, usize>,
}

impl FreqPlan {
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

    /// The frequencies of a field's staffed positions; overrides win.
    pub(crate) fn positions(
        &mut self,
        cfg: &CampaignAtcConfig,
        name: &str,
    ) -> HashMap<Pos, Vec<FreqSpec>> {
        self.seed([name]);
        let slot = self.slots[name];
        let plan = &cfg.freq_plan;
        let over = cfg.fields.get(name);
        let mut out = HashMap::new();
        for pos in cfg.staffed() {
            if let Some(f) = over.and_then(|o| o.positions.get(&pos)) {
                if !f.is_empty() {
                    out.insert(pos, f.clone());
                }
                continue;
            }
            let off =
                plan.offsets.get(&pos).copied().unwrap_or_else(|| default_offset(pos));
            let mhz = plan.base_mhz + plan.field_step_mhz * slot as f64 + off;
            // whole kHz, so 300.1 is not 300.09999
            let mhz = (mhz * 1000.).round() / 1000.;
            if mhz > 399.975 {
                log::warn!(
                    "ATC: {name} {} would be on {mhz:.3} MHz, past the top of UHF; off the air (set freqPlan or a field override)",
                    pos.title()
                );
                continue;
            }
            out.insert(
                pos,
                vec![FreqSpec { mhz, modulation: plan.modulation.clone(), label: None }],
            );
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
        None => files
            .iter()
            .find(|(_, ap)| ap.is_named(&field.name))
            .map(|(_, ap)| ap.clone()),
    };
    let mut ap = match file {
        Some(mut ap) => {
            ap.callsign = callsign;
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
    Ok(ap)
}

/// Should this field have controllers?
fn wanted(cfg: &CampaignAtcConfig, f: &bfprotocols::atc::AtcAirfield) -> bool {
    f.kind == "airbase"
        && !f.runways.is_empty()
        && !cfg.fields.get(&f.name).is_some_and(|o| o.off)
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
    let mut seeded: HashSet<&str> = HashSet::new();
    let mut tries = 0u32;
    while seeded.len() < sides.len() && tries < 30 {
        for side in &sides {
            if seeded.contains(side) {
                continue;
            }
            if let Ok(p) = fetch(&inst, side).await {
                plan.lock().unwrap().seed(p.airfields.iter().map(|a| a.name.as_str()));
                seeded.insert(side);
            }
        }
        if seeded.len() < sides.len() {
            tries += 1;
            tokio::time::sleep(Duration::from_secs(2)).await;
        }
    }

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
    let handoff_out = if cfg.handoff_to_gci {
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
    let ctl_cfg = CtlCfg {
        require_clearance: cfg.require_clearance,
        handoff_out,
        gca_interval_s: cfg.gca_interval_secs.max(2.),
        atis_interval_s: cfg.atis_interval_secs.max(20.),
        engaged_only: true,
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
            .collect();
        let lost: Vec<usize> = ctx
            .stations
            .read()
            .unwrap()
            .iter()
            .filter(|s| s.key.starts_with("airfield:") && !want.contains_key(&s.key))
            .map(|s| s.index)
            .collect();
        for i in lost {
            ctx.remove(i);
        }
        for (key, f) in &want {
            if ctx.has(key) || failed.contains(key) {
                continue;
            }
            let positions = plan.lock().unwrap().positions(&cfg, &f.name);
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

        let pic = Picture { atc: &atc, range: None, now, mission_s: None };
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
        assert_eq!(inc[&Pos::Atis][0].mhz, 301.0);
        assert_eq!(inc[&Pos::Tower][0].mhz, 301.3);
        assert_eq!(inc[&Pos::Final][0].mhz, 301.6);
        // a field first seen later takes the next block, the others keep theirs
        let late = plan.positions(&c, "Abu al-Duhur");
        assert_eq!(late[&Pos::Ground][0].mhz, 303.2);
        assert_eq!(plan.positions(&c, "Incirlik")[&Pos::Tower][0].mhz, 301.3);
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
        assert!(p.contains_key(&Pos::Atis) && !p.contains_key(&Pos::Final));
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
        let p = to_true(AtcPicture { airfields: vec![field()], traffic: vec![] });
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
        let p = to_true(AtcPicture { airfields: vec![field()], traffic: vec![] });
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
}
