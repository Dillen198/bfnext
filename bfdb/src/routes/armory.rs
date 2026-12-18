//! The armory: every DCS weapon, pylon store and aircraft, and what the
//! instance's era rules ban.
//!
//! `/api/weapondb` is `data/weapondb-baseline.json` (built from the DCS Lua
//! datamine by `scripts/weapondb/build_weapondb.py`), compiled in. It is the
//! same for every instance.
//!
//! `/api/era` reads the instance's engine config and resolves its `era`
//! block against that database with the engine's own matching
//! (`EraCfg::banned`), so the dashboard shows exactly what bflib will
//! enforce, substring entries and exact (`=AIM_120`) ones alike.

use crate::*;
use bfprotocols::cfg::EraCfg;
use std::collections::BTreeMap;
use std::sync::OnceLock;

static WEAPONDB: &str = include_str!("../../../data/weapondb-baseline.json");

#[derive(Debug, serde::Deserialize)]
struct WeaponDb {
    weapons: BTreeMap<std::string::String, Weapon>,
}

#[derive(Debug, serde::Deserialize)]
struct Weapon {
    display_name: std::string::String,
    #[serde(default)]
    on_stores: bool,
}

fn weapondb() -> &'static WeaponDb {
    static DB: OnceLock<WeaponDb> = OnceLock::new();
    DB.get_or_init(|| {
        serde_json::from_str(WEAPONDB).expect("data/weapondb-baseline.json is valid")
    })
}

/// The `era` block of an engine config, resolved against the weapon
/// database: `{"era": null}` when the campaign has none.
pub(crate) fn era_view(cfg: &serde_json::Value) -> serde_json::Value {
    let Some(raw) = cfg.get("era").filter(|v| !v.is_null()) else {
        return serde_json::json!({ "era": null });
    };
    let era: EraCfg = match serde_json::from_value(raw.clone()) {
        Ok(e) => e,
        Err(e) => return serde_json::json!({ "era": null, "error": e.to_string() }),
    };
    let aircraft = era.eras.get(era.current.as_str()).cloned().unwrap_or_default();
    let entries =
        era.banned_weapons.get(era.current.as_str()).cloned().unwrap_or_default();
    // weapon type -> the entry that bans it, for every weapon a store carries
    let banned: BTreeMap<&str, &str> = weapondb()
        .weapons
        .iter()
        .filter(|(_, w)| w.on_stores)
        .filter_map(|(t, w)| {
            era.banned(t).or_else(|| era.banned(&w.display_name)).map(|b| (t.as_str(), b))
        })
        .collect();
    serde_json::json!({
        "era": {
            "current": era.current,
            "all_aircraft": aircraft.is_empty(),
            "aircraft": aircraft,
            "entries": entries,
            "banned_weapon_land_secs": era.banned_weapon_land_secs,
            "banned": banned,
        }
    })
}

async fn api_weapondb() -> Response {
    let mut r = warp::reply::with_header(WEAPONDB, "content-type", "application/json")
        .into_response();
    r.headers_mut().insert(
        "cache-control",
        warp::http::HeaderValue::from_static("public, max-age=3600"),
    );
    r
}

async fn api_era(inst: Inst) -> Response {
    let Some(path) = inst.cfg.engine_config.clone() else {
        return warp::reply::json(&serde_json::json!({ "era": null })).into_response();
    };
    let cfg = task::block_in_place(|| {
        std::fs::read_to_string(&path)
            .ok()
            .and_then(|t| serde_json::from_str::<serde_json::Value>(&t).ok())
    });
    let view = match cfg {
        Some(cfg) => era_view(&cfg),
        None => {
            log::warn!(
                "armory: cannot read engine config {:?} for instance {}",
                path,
                inst.cfg.id
            );
            serde_json::json!({ "era": null })
        }
    };
    warp::reply::json(&view).into_response()
}

/// `/api/weapondb` and `/api/era`, as one boxed filter (public GETs).
pub(crate) fn routes(db: StatsDb) -> warp::filters::BoxedFilter<(Response,)> {
    let weapons = warp::path!("api" / "weapondb").and(warp::get()).then(api_weapondb);
    let era =
        warp::path!("api" / "era").and(warp::get()).and(with_instance(db)).then(api_era);
    weapons.or(era).unify().boxed()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_database_loads() {
        let db = weapondb();
        assert!(db.weapons.len() > 300);
        assert!(db.weapons.contains_key("AIM_120C"));
    }

    #[test]
    fn no_era_is_null() {
        assert_eq!(era_view(&serde_json::json!({}))["era"], serde_json::Value::Null);
    }

    #[test]
    fn exact_and_substring_bans_resolve() {
        let cfg = serde_json::json!({ "era": {
            "current": "1991",
            "eras": { "1991": [] },
            "banned_weapons": { "1991": ["=AIM_120", "R-77"] }
        }});
        let v = era_view(&cfg);
        let era = &v["era"];
        assert_eq!(era["current"], "1991");
        assert_eq!(era["all_aircraft"], true);
        let banned = era["banned"].as_object().unwrap();
        // exact: the AIM-120B, not the C
        assert_eq!(banned["AIM_120"], "=AIM_120");
        assert!(!banned.contains_key("AIM_120C"));
        // substring on the display name: "R-77 (AA-12 Adder)"
        assert_eq!(banned["P_77"], "R-77");
        assert!(!banned.contains_key("P_73"));
    }
}
