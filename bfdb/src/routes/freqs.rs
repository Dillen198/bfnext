//! The frequency sheet's server side (`/api/admin/freqs`): the frequency
//! parts of this instance's `gci.json` and the live campaign-ATC plan, read
//! and saved. The engine CFG's frequencies go through the config editor's
//! own routes (`/api/admin/cfg`); the dashboard reads and writes both and
//! builds the spreadsheet itself.
//!
//! `gci.json` also holds SRS passwords and tool paths: those never leave the
//! server, and a save only replaces the frequency keys it is given.

use crate::*;

/// `gci.json`'s top-level frequency keys.
const GCI_KEYS: &[&str] =
    &["blueFreqMhz", "redFreqMhz", "blueFreqs", "redFreqs", "modulation"];
/// The legacy tower/ATIS block's frequency keys.
const ATC_KEYS: &[&str] =
    &["towerBaseMhz", "towerStepMhz", "atisBaseMhz", "atisStepMhz", "fields"];
/// Campaign ATC's Control keys.
const CONTROL_KEYS: &[&str] =
    &["enabled", "blueCallsign", "redCallsign", "blueFreqs", "redFreqs"];
/// A campaign field override's keys.
const FIELD_KEYS: &[&str] = &["off", "callsign", "positions"];

fn pick(
    v: &serde_json::Value,
    keys: &[&str],
) -> serde_json::Map<String, serde_json::Value> {
    keys.iter().filter_map(|k| v.get(*k).map(|x| ((*k).to_string(), x.clone()))).collect()
}

/// The frequency parts of a whole `gci.json`, and nothing else.
pub(crate) fn freq_subset(gci: &serde_json::Value) -> serde_json::Value {
    let mut out = pick(gci, GCI_KEYS);
    if let Some(atc) = gci.get("atc").filter(|v| v.is_object()) {
        out.insert("atc".into(), pick(atc, ATC_KEYS).into());
    }
    if let Some(c) = gci.get("campaignAtc").filter(|v| v.is_object()) {
        let mut ca = serde_json::Map::new();
        if let Some(fp) = c.get("freqPlan") {
            ca.insert("freqPlan".into(), fp.clone());
        }
        if let Some(ctl) = c.get("control").filter(|v| v.is_object()) {
            ca.insert("control".into(), pick(ctl, CONTROL_KEYS).into());
        }
        if let Some(fields) = c.get("fields").and_then(|v| v.as_object()) {
            let f: serde_json::Map<_, _> = fields
                .iter()
                .map(|(k, v)| (k.clone(), pick(v, FIELD_KEYS).into()))
                .collect();
            ca.insert("fields".into(), f.into());
        }
        out.insert("campaignAtc".into(), ca.into());
    }
    out.into()
}

/// `gci` with the frequency keys of `patch` (a [`freq_subset`]) put in. Keys
/// the subset does not know are refused; everything else in the file stays.
pub(crate) fn apply_subset(
    gci: &serde_json::Value,
    patch: &serde_json::Value,
) -> std::result::Result<serde_json::Value, String> {
    use serde_json::{Map, Value};
    let mut out = gci.as_object().cloned().ok_or("gci.json is not a JSON object")?;
    let patch = patch.as_object().ok_or("the frequencies are not a JSON object")?;
    let set = |into: &mut Map<String, Value>,
               from: &Map<String, Value>,
               keys: &[&str],
               what: &str| {
        for (k, v) in from {
            if !keys.contains(&k.as_str()) {
                return Err(format!("{what}: {k} is not a frequency key"));
            }
            into.insert(k.clone(), v.clone());
        }
        Ok(())
    };
    for (k, v) in patch {
        match k.as_str() {
            "atc" => {
                let from = v.as_object().ok_or("atc is not an object")?;
                let into = out.entry("atc").or_insert_with(|| Value::Object(Map::new()));
                let into = into.as_object_mut().ok_or("gci.json atc is not an object")?;
                set(into, from, ATC_KEYS, "atc")?;
            }
            "campaignAtc" => {
                let from = v.as_object().ok_or("campaignAtc is not an object")?;
                let into =
                    out.entry("campaignAtc").or_insert_with(|| Value::Object(Map::new()));
                let into = into
                    .as_object_mut()
                    .ok_or("gci.json campaignAtc is not an object")?;
                for (ck, cv) in from {
                    match ck.as_str() {
                        "freqPlan" => {
                            into.insert(ck.clone(), cv.clone());
                        }
                        "control" => {
                            let f = cv
                                .as_object()
                                .ok_or("campaignAtc.control is not an object")?;
                            let i = into
                                .entry("control")
                                .or_insert_with(|| Value::Object(Map::new()));
                            let i = i
                                .as_object_mut()
                                .ok_or("gci.json campaignAtc.control is not an object")?;
                            set(i, f, CONTROL_KEYS, "campaignAtc.control")?;
                        }
                        "fields" => {
                            let f = cv
                                .as_object()
                                .ok_or("campaignAtc.fields is not an object")?;
                            let i = into
                                .entry("fields")
                                .or_insert_with(|| Value::Object(Map::new()));
                            let i = i
                                .as_object_mut()
                                .ok_or("gci.json campaignAtc.fields is not an object")?;
                            for (name, fv) in f {
                                let fv = fv
                                    .as_object()
                                    .ok_or("a campaignAtc field is not an object")?;
                                let fi = i
                                    .entry(name.clone())
                                    .or_insert_with(|| Value::Object(Map::new()));
                                let fi = fi.as_object_mut().ok_or(
                                    "a gci.json campaignAtc field is not an object",
                                )?;
                                set(fi, fv, FIELD_KEYS, "campaignAtc.fields")?;
                            }
                        }
                        other => {
                            return Err(format!(
                                "campaignAtc: {other} is not a frequency key"
                            ))
                        }
                    }
                }
            }
            _ => {
                if !GCI_KEYS.contains(&k.as_str()) {
                    return Err(format!("{k} is not a frequency key"));
                }
                out.insert(k.clone(), v.clone());
            }
        }
    }
    Ok(Value::Object(out))
}

/// GET /api/admin/freqs -- this instance's name, the frequency parts of its
/// `gci.json` and the live campaign-ATC plan (OPS).
pub(crate) async fn api_admin_freqs_get(
    session_id: Option<Uuid>,
    db: StatsDb,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    require_role(session_id, db.clone(), admin::Role::OPS).await?;
    let path = inst.cfg.gci_config.clone();
    let (gci, gci_error) = match &path {
        None => {
            (serde_json::Value::Null, Some("no gci_config for this instance".to_string()))
        }
        Some(p) => match task::block_in_place(|| std::fs::read_to_string(p)) {
            Ok(s) => match serde_json::from_str::<serde_json::Value>(&s) {
                Ok(v) => (freq_subset(&v), None),
                Err(e) => (
                    serde_json::Value::Null,
                    Some(format!("gci.json is not valid JSON: {e}")),
                ),
            },
            Err(e) => (serde_json::Value::Null, Some(format!("reading gci.json: {e}"))),
        },
    };
    Ok(warp::reply::json(&serde_json::json!({
        "server": inst.id.to_string(),
        "has_engine_config": inst.cfg.engine_config.is_some(),
        "gci_file": path.as_ref().and_then(|p| p.file_name()).and_then(|n| n.to_str()),
        "gci": gci,
        "gci_error": gci_error,
        "atc": crate::milatc::campaign::live_rows(inst.id.as_ref()),
        // for the keys a CFG leaves out
        "defaults": {
            "comms_plan": bfprotocols::cfg::CommsPlanCfg::default(),
            "navaids": bfprotocols::cfg::NavaidsCfg::default(),
        },
    })))
}

#[derive(Deserialize)]
pub(crate) struct SaveGciBody {
    gci: serde_json::Value,
}

/// POST /api/admin/freqs/gci -- put the frequency keys of `gci` into this
/// instance's `gci.json` (OPS). The result must still load as bfdb's GCI
/// config; the old file is kept as a backup. bfdb reads the file when it
/// starts, so it takes effect at its next restart.
pub(crate) async fn api_admin_freqs_gci_post(
    session_id: Option<Uuid>,
    body: SaveGciBody,
    db: StatsDb,
    inst: Inst,
) -> std::result::Result<impl warp::Reply, Error> {
    let who = require_role(session_id, db.clone(), admin::Role::OPS).await?;
    let path = inst
        .cfg
        .gci_config
        .clone()
        .ok_or_else(|| websec::not_found("no gci_config for this instance"))?;
    let raw = task::block_in_place(|| std::fs::read_to_string(&path))
        .map_err(|e| anyhow::anyhow!("reading {path:?}: {e}"))?;
    let current: serde_json::Value = serde_json::from_str(&raw)
        .map_err(|e| websec::bad_request(format!("gci.json is not valid JSON: {e}")))?;
    let next = apply_subset(&current, &body.gci).map_err(websec::bad_request)?;
    let _valid: crate::gci::GciConfig = serde_json::from_value(next.clone())
        .map_err(|e| websec::bad_request(format!("gci.json would be invalid: {e}")))?;
    task::block_in_place(|| crate::routes::admin::write_cfg_backed_up(&path, &next))?;
    audit(&db, &who, "save gci.json frequencies", path.to_str(), Some(&inst.id));
    Ok(warp::reply::json(&serde_json::json!({ "ok": true })))
}

pub(crate) fn routes(db: StatsDb) -> warp::filters::BoxedFilter<(Response,)> {
    let get = warp::path!("api" / "admin" / "freqs")
        .and(warp::get())
        .and(extract_session_cookie())
        .and(with_db(db.clone()))
        .and(with_instance(db.clone()))
        .then(api_admin_freqs_get)
        .map(warp::Reply::into_response);
    let save = warp::path!("api" / "admin" / "freqs" / "gci")
        .and(warp::post())
        .and(extract_session_cookie())
        .and(warp::body::content_length_limit(1024 * 1024))
        .and(warp::body::json::<SaveGciBody>())
        .and(with_db(db.clone()))
        .and(with_instance(db))
        .then(api_admin_freqs_gci_post)
        .map(warp::Reply::into_response);
    get.or(save).unify().boxed()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn file() -> serde_json::Value {
        json!({
            "srsHost": "127.0.0.1", "blueEamPassword": "secret",
            "blueFreqs": [{"mhz": 251.0}], "redFreqs": [{"mhz": 124.0}],
            "atc": {"towerBaseMhz": 340.0, "pttKey": "x"},
            "campaignAtc": {"enabled": true, "pollMs": 500, "freqPlan": {"baseMhz": 300.0},
                "control": {"enabled": true, "handoffNm": 30.0, "blueFreqs": []},
                "fields": {"Incirlik": {"callsign": "Incirlik", "data": "x.json", "positions": {"tower": [{"mhz": 360.1}]}}}},
        })
    }

    #[test]
    fn the_subset_has_the_frequencies_and_no_secrets() {
        let s = freq_subset(&file());
        assert!(s.get("blueEamPassword").is_none() && s.get("srsHost").is_none());
        assert_eq!(s["blueFreqs"][0]["mhz"], 251.0);
        assert!(s["atc"].get("pttKey").is_none());
        assert!(s["campaignAtc"].get("pollMs").is_none());
        assert!(s["campaignAtc"]["control"].get("handoffNm").is_none());
        assert!(s["campaignAtc"]["fields"]["Incirlik"].get("data").is_none());
    }

    #[test]
    fn a_save_changes_the_frequencies_and_keeps_the_rest() {
        let patch = json!({
            "blueFreqs": [{"mhz": 252.0, "modulation": "AM"}],
            "campaignAtc": {"control": {"blueFreqs": [{"mhz": 299.5}]},
                "fields": {"Incirlik": {"positions": {"tower": [{"mhz": 360.2}]}}, "Adana": {"off": true}}},
        });
        let out = apply_subset(&file(), &patch).unwrap();
        assert_eq!(out["blueFreqs"][0]["mhz"], 252.0);
        assert_eq!(out["blueEamPassword"], "secret");
        assert_eq!(out["campaignAtc"]["pollMs"], 500);
        assert_eq!(out["campaignAtc"]["control"]["handoffNm"], 30.0);
        assert_eq!(out["campaignAtc"]["control"]["blueFreqs"][0]["mhz"], 299.5);
        assert_eq!(out["campaignAtc"]["fields"]["Incirlik"]["data"], "x.json");
        assert_eq!(
            out["campaignAtc"]["fields"]["Incirlik"]["positions"]["tower"][0]["mhz"],
            360.2
        );
        assert_eq!(out["campaignAtc"]["fields"]["Adana"]["off"], true);
        // still loads as the GCI config
        let _: crate::gci::GciConfig = serde_json::from_value(out).unwrap();
    }

    #[test]
    fn a_save_cannot_reach_past_the_frequencies() {
        assert!(apply_subset(&file(), &json!({"blueEamPassword": "x"})).is_err());
        assert!(apply_subset(&file(), &json!({"atc": {"pttKey": "y"}})).is_err());
        assert!(apply_subset(&file(), &json!({"campaignAtc": {"pollMs": 1}})).is_err());
        assert!(apply_subset(
            &file(),
            &json!({"campaignAtc": {"fields": {"A": {"data": "z"}}}})
        )
        .is_err());
    }
}
