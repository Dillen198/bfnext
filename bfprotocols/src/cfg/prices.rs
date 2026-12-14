//! What the treasury charges for an order (`CommandCfg::prices`).
//!
//! Every ground order used to cost its deployable's player-points price, which
//! is 0 for anything built from crates, so the command map charged its floor
//! of 10 for an MBT, a 155 mm battery and a HIMARS alike while a side banked a
//! million (Discord, 14 December 2026). Prices are now built from what an
//! order actually puts in the field:
//!
//! * every vehicle has a price, `baseline` times the multiple for its class
//!   (worked out from the engine's unit tags), or an exact figure from
//!   `units`;
//! * a road deployment adds `deploy_fee` and a bought formation adds
//!   `formation_fee`, once per order: moving and keeping a force together
//!   costs something on top of its vehicles;
//! * an air, naval or fire-support action costs what the HQ pays for the
//!   same operation (`smart_commander.hq.costs`: fighter cover is a CAP,
//!   SEAD is SEAD), so the command map and the HQ charge alike; an action
//!   with no such operation costs its own `cost` times `action_factor`.
//!
//! All of it is multiplied by one scale. That is the HQ's `cost_scale`, but
//! with `follow_income` never less than the server's treasury income over
//! `reference_income_per_hour`: a server paying 98,000 every five minutes
//! prices at 196 times the defaults whatever `cost_scale` says, so raising
//! the income can no longer make everything free by accident. The default
//! prices are set against the default income (500 every 300 s): a
//! six-tank formation is about ten minutes of it. The dashboard shows each
//! order's price line by line.

use super::default_true;
use serde_derive::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// `CommandCfg::prices`.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct PricesCfg {
    /// Off = the old prices (each deployable's player-points cost, at least
    /// 10; actions and operations at their configured cost). Default true.
    #[serde(default = "default_true")]
    pub enabled: bool,
    /// Price everything at least at the server's income over
    /// `reference_income_per_hour` (see the top of this file). Off = the
    /// HQ's `cost_scale` alone. Default true.
    #[serde(default = "default_true")]
    pub follow_income: bool,
    /// The treasury income per hour the prices here are set for. Default
    /// 6000 (500 every 300 s, the default income).
    #[serde(default = "default_reference_income")]
    pub reference_income_per_hour: i64,
    /// Treasury points of one unit of value, before the scale. A class
    /// multiple of 1 (an AAA gun) costs this. Default 50.
    #[serde(default = "default_baseline")]
    pub baseline: i64,
    /// Multiples of `baseline` per class of vehicle.
    #[serde(default)]
    pub classes: PriceClasses,
    /// Exact treasury points for a DCS unit type, ahead of its class:
    /// `{"M-1 Abrams": 180}`. Not multiplied by `baseline`, still by the
    /// scale.
    #[serde(default)]
    pub units: BTreeMap<String, i64>,
    /// Added once to every road deployment from the command map: fuel, the
    /// drive, the crews. Default 25.
    #[serde(default = "default_deploy_fee")]
    pub deploy_fee: i64,
    /// Added once to every formation bought: forming, training and keeping a
    /// force together. Default 100.
    #[serde(default = "default_formation_fee")]
    pub formation_fee: i64,
    /// An action no HQ operation matches (a nuke, a paratroop drop on a
    /// server without an HQ, ...) costs its own `cost` times this. Default 1.
    #[serde(default = "default_action_factor")]
    pub action_factor: f64,
}

/// Multiples of `PricesCfg::baseline`, by class. A vehicle takes the first
/// class its tags match, in the order below, so a Shilka (AAA and armour) is
/// AAA and a 2S19 (artillery and armour) is artillery.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct PriceClasses {
    /// A long-range SAM's units (S-300, Patriot). Default 12.
    #[serde(default = "c_sam_long")]
    pub sam_long: f64,
    /// A medium-range SAM's units (Buk, Hawk, Kub). Default 6.
    #[serde(default = "c_sam_medium")]
    pub sam_medium: f64,
    /// A short-range SAM (Tor, Osa, Strela, Roland, Avenger). Default 2.5.
    #[serde(default = "c_sam_short")]
    pub sam_short: f64,
    /// Early warning radars. Default 4.
    #[serde(default = "c_ewr")]
    pub ewr: f64,
    /// Surface-to-surface missile launchers (Scud, Iskander, ATACMS).
    /// Default 8.
    #[serde(default = "c_missile")]
    pub missile: f64,
    /// Guns, howitzers and rocket artillery. Default 2.5.
    #[serde(default = "c_artillery")]
    pub artillery: f64,
    /// AAA (Vulcan, Shilka, Gepard): the baseline. Default 1.
    #[serde(default = "c_aaa")]
    pub aaa: f64,
    /// Main battle tanks. Default 3.
    #[serde(default = "c_armor")]
    pub armor: f64,
    /// Infantry fighting vehicles and ATGM carriers. Default 2.
    #[serde(default = "c_atgm")]
    pub atgm: f64,
    /// Armoured personnel carriers. Default 1.5.
    #[serde(default = "c_apc")]
    pub apc: f64,
    /// Trucks and supply vehicles. Default 0.4.
    #[serde(default = "c_logistics")]
    pub logistics: f64,
    /// An infantry soldier (a MANPADS gunner is a short-range SAM).
    /// Default 0.2.
    #[serde(default = "c_infantry")]
    pub infantry: f64,
    /// Anything unarmed not above (command posts, jeeps). Default 0.5.
    #[serde(default = "c_unarmed")]
    pub unarmed: f64,
    /// What no class takes, and a type the engine has no tags for.
    /// Default 1.
    #[serde(default = "c_other")]
    pub other: f64,
}

fn default_reference_income() -> i64 {
    6000
}
fn default_baseline() -> i64 {
    50
}
fn default_deploy_fee() -> i64 {
    25
}
fn default_formation_fee() -> i64 {
    100
}
fn default_action_factor() -> f64 {
    1.
}
fn c_sam_long() -> f64 {
    12.
}
fn c_sam_medium() -> f64 {
    6.
}
fn c_sam_short() -> f64 {
    2.5
}
fn c_ewr() -> f64 {
    4.
}
fn c_missile() -> f64 {
    8.
}
fn c_artillery() -> f64 {
    2.5
}
fn c_aaa() -> f64 {
    1.
}
fn c_armor() -> f64 {
    3.
}
fn c_atgm() -> f64 {
    2.
}
fn c_apc() -> f64 {
    1.5
}
fn c_logistics() -> f64 {
    0.4
}
fn c_infantry() -> f64 {
    0.2
}
fn c_unarmed() -> f64 {
    0.5
}
fn c_other() -> f64 {
    1.
}

impl Default for PriceClasses {
    fn default() -> Self {
        Self {
            sam_long: c_sam_long(),
            sam_medium: c_sam_medium(),
            sam_short: c_sam_short(),
            ewr: c_ewr(),
            missile: c_missile(),
            artillery: c_artillery(),
            aaa: c_aaa(),
            armor: c_armor(),
            atgm: c_atgm(),
            apc: c_apc(),
            logistics: c_logistics(),
            infantry: c_infantry(),
            unarmed: c_unarmed(),
            other: c_other(),
        }
    }
}

impl Default for PricesCfg {
    fn default() -> Self {
        Self {
            enabled: true,
            follow_income: true,
            reference_income_per_hour: default_reference_income(),
            baseline: default_baseline(),
            classes: PriceClasses::default(),
            units: BTreeMap::new(),
            deploy_fee: default_deploy_fee(),
            formation_fee: default_formation_fee(),
            action_factor: default_action_factor(),
        }
    }
}

/// The largest price or fee an admin may set, before the scale: no single
/// figure should be able to overflow a treasury on its own.
pub const MAX_PRICE: i64 = 10_000_000;
/// The largest class multiple or factor.
pub const MAX_MULTIPLE: f64 = 1000.;

impl PriceClasses {
    /// Every class as (config key, multiple), in the order the dashboard
    /// lists them.
    pub fn entries(&self) -> [(&'static str, f64); 14] {
        [
            ("sam_long", self.sam_long),
            ("sam_medium", self.sam_medium),
            ("sam_short", self.sam_short),
            ("ewr", self.ewr),
            ("missile", self.missile),
            ("artillery", self.artillery),
            ("aaa", self.aaa),
            ("armor", self.armor),
            ("atgm", self.atgm),
            ("apc", self.apc),
            ("logistics", self.logistics),
            ("infantry", self.infantry),
            ("unarmed", self.unarmed),
            ("other", self.other),
        ]
    }
}

impl PricesCfg {
    /// What is wrong with these prices, if anything: what bfdb refuses
    /// before saving an admin's edit, and the engine before applying it.
    pub fn check(&self) -> Result<(), String> {
        let money = [
            ("baseline", self.baseline),
            ("deploy_fee", self.deploy_fee),
            ("formation_fee", self.formation_fee),
        ];
        for (name, v) in money {
            if !(0..=MAX_PRICE).contains(&v) {
                return Err(format!("{name} must be between 0 and {MAX_PRICE}"));
            }
        }
        if !(1..=1_000_000_000).contains(&self.reference_income_per_hour) {
            return Err("reference_income_per_hour must be at least 1".into());
        }
        let mult = |name: &str, v: f64| {
            if v.is_finite() && (0. ..=MAX_MULTIPLE).contains(&v) {
                Ok(())
            } else {
                Err(format!("{name} must be between 0 and {MAX_MULTIPLE}"))
            }
        };
        mult("action_factor", self.action_factor)?;
        for (name, v) in self.classes.entries() {
            mult(name, v)?;
        }
        if self.units.len() > 2000 {
            return Err("at most 2000 unit prices".into());
        }
        for (typ, v) in &self.units {
            if typ.trim().is_empty() || typ.len() > 128 {
                return Err("a unit price needs a DCS type name".into());
            }
            if !(0..=MAX_PRICE).contains(v) {
                return Err(format!(
                    "the price of {typ} must be between 0 and {MAX_PRICE}"
                ));
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checks_refuse_what_cannot_be_a_price() {
        assert_eq!(PricesCfg::default().check(), Ok(()));
        let bad = |f: fn(&mut PricesCfg)| {
            let mut p = PricesCfg::default();
            f(&mut p);
            p.check().is_err()
        };
        assert!(bad(|p| p.baseline = -1));
        assert!(bad(|p| p.formation_fee = MAX_PRICE + 1));
        assert!(bad(|p| p.reference_income_per_hour = 0));
        assert!(bad(|p| p.classes.armor = f64::NAN));
        assert!(bad(|p| p.classes.sam_long = -2.));
        assert!(bad(|p| p.action_factor = f64::INFINITY));
        assert!(bad(|p| {
            p.units.insert(" ".into(), 10);
        }));
        assert!(bad(|p| {
            p.units.insert("T-72B".into(), -5);
        }));
    }

    #[test]
    fn an_empty_block_is_the_defaults() {
        let p: PricesCfg = serde_json::from_str("{}").unwrap();
        assert!(p.enabled);
        assert!(p.follow_income);
        assert_eq!(p.baseline, 50);
        assert_eq!(p.formation_fee, 100);
        assert_eq!(p.classes.armor, 3.);
        let p: PricesCfg =
            serde_json::from_str(r#"{"classes": {"armor": 4}, "units": {"T-72B": 140}}"#)
                .unwrap();
        assert_eq!(p.classes.armor, 4.);
        assert_eq!(p.classes.aaa, 1.);
        assert_eq!(p.units.get("T-72B"), Some(&140));
    }
}
