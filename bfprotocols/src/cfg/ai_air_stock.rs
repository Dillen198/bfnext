//! Real orders of battle for AI aircraft (`Cfg::ai_air_stock`, Red Storm
//! Rising ENGINE.md 3.1).
//!
//! With it on, an AI flight -- an HQ package, an `air_life` package, or any
//! air action a player or commander buys (fighters, strikes, SEAD, AWACS,
//! tankers, bombers, transports, drones) -- takes its airframes out of the
//! warehouse of the field it launches from, the same stock players fly
//! from. A field without enough of the type can't launch it, so the HQ
//! sends what its bases still hold, and a side whose Tu-22M3s are gone flies
//! no more Backfire raids until replacements arrive by production, supply
//! transfer, convoy, ferry flight or a story event (`ReinforceAirframes`).
//!
//! What happens to the airframes afterwards:
//!
//! - shot down, crashed or ejected: gone;
//! - landed at a friendly base (`return_on_land`): back in that base's stock
//!   once every live aircraft of the flight is down (the engine then removes
//!   the flight);
//! - removed by the engine at the end of its life (package lifetime, the
//!   return-to-base cull, a restart dropping it, an admin delete): every
//!   aircraft still alive goes back to the field it launched from while its
//!   side holds it, else to the side's nearest field that can operate it,
//!   else it is lost.
//!
//! An air_life wingman (`wingmen`, default on) is a flight like any other:
//! it launches only from a field holding its airframe and is booked out and
//! back in the same way.
//!
//! Airframes conserve: a flight that survives gives its aircraft back.
//! What a sortie burns is its stores. DCS takes the fuel in its tanks from
//! the field; on top of that each aircraft takes `sortie_supply_pct` of the
//! field's munitions, and a field whose munitions readiness has fallen
//! under `min_supply_pct` launches no flight that draws from stock. A base
//! cut off from its hub therefore runs down with every AI sortie and stops
//! launching, while one that convoys, airlifts and players keep supplied
//! carries on. Exempt flights take no stores either.
//!
//! Players and the AI share the stock, first come first served: nothing is
//! reserved, so a player can take the last airframe a flight was about to
//! use and the flight then launches from another field or not at all.
//! `unlimited_aircraft` fields and `warehouse.exempt_airframes` types are
//! never drawn from or counted, exactly as for players. The block absent
//! (or `enabled: false`, or no `warehouse`) is the old behaviour: AI
//! aircraft cost treasury points only.

use super::default_true;
use serde_derive::{Deserialize, Serialize};

#[derive(Debug, Clone, Serialize, Deserialize, schemars::JsonSchema)]
pub struct AiAirStockCfg {
    /// Off switch that keeps the block around. Default true.
    #[serde(default = "default_true")]
    pub enabled: bool,
    /// An AI flight that lands at a friendly base puts its airframes back
    /// into that base's stock. With false, landing does nothing and the
    /// airframes only go back when the engine removes the flight (to the
    /// field it launched from). Default true.
    #[serde(default = "default_true")]
    pub return_on_land: bool,
    /// Action names (as in `actions`) or .miz template names whose flights
    /// never draw on stock, e.g. a campaign's tanker and AWACS.
    #[serde(default)]
    pub exempt_actions: Vec<String>,
    /// air_life wingmen take their airframe out of the field they start
    /// from too, and can't be called from a field that has none. Default
    /// true.
    #[serde(default = "default_true")]
    pub wingmen: bool,
    /// Percent of each munition's full stock at the launch field that each
    /// AI aircraft drawing from stock takes with it (a pair at 1.5 takes 3%
    /// of a full magazine of each, at least one round). 0 (the default) =
    /// only what DCS itself takes. At most 50% per flight.
    #[serde(default)]
    pub sortie_supply_pct: f32,
    /// A field whose munitions readiness (the dashboard's supply figure) is
    /// below this percent launches no AI flight that draws from stock; the
    /// next field out does, and the HQ won't plan one no field can fly. A
    /// field that stocks no munitions is never held back. 0 (the default) =
    /// no check.
    #[serde(default)]
    pub min_supply_pct: u8,
}

impl Default for AiAirStockCfg {
    fn default() -> Self {
        Self {
            enabled: true,
            return_on_land: true,
            exempt_actions: vec![],
            wingmen: true,
            sortie_supply_pct: 0.,
            min_supply_pct: 0,
        }
    }
}

impl AiAirStockCfg {
    /// Is a flight from this action (or template) free of the stock?
    pub fn exempt(&self, action: &str, template: &str) -> bool {
        self.exempt_actions.iter().any(|n| n.as_str() == action || n.as_str() == template)
    }

    /// `sortie_supply_pct` as a fraction per aircraft, clamped to [0, 0.5]
    /// (a NaN or negative value is 0).
    pub fn sortie_share(&self) -> f32 {
        let p = self.sortie_supply_pct;
        if p.is_finite() && p > 0. {
            (p / 100.).min(0.5)
        } else {
            0.
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn defaults_and_exemptions() {
        let c: AiAirStockCfg = serde_json::from_str("{}").unwrap();
        assert!(
            c.enabled && c.return_on_land && c.wingmen && c.exempt_actions.is_empty()
        );
        let c: AiAirStockCfg = serde_json::from_str(
            r#"{"enabled": true, "return_on_land": false, "wingmen": false, "exempt_actions": ["Tanker", "BAWACS"]}"#,
        )
        .unwrap();
        assert!(!c.return_on_land && !c.wingmen);
        assert_eq!((c.sortie_supply_pct, c.min_supply_pct), (0., 0));
        assert_eq!(c.sortie_share(), 0.);
        assert!(c.exempt("Tanker", "BKC135"));
        assert!(c.exempt("HQ CAP 3", "BAWACS"));
        assert!(!c.exempt("Fighters", "BF15"));
    }

    #[test]
    fn sortie_share_is_a_clamped_fraction() {
        let share = |p: f32| {
            AiAirStockCfg { sortie_supply_pct: p, ..Default::default() }.sortie_share()
        };
        assert_eq!(share(1.5), 0.015);
        assert_eq!(share(80.), 0.5);
        assert_eq!(share(-3.), 0.);
        assert_eq!(share(f32::NAN), 0.);
        let c: AiAirStockCfg =
            serde_json::from_str(r#"{"sortie_supply_pct": 2, "min_supply_pct": 15}"#)
                .unwrap();
        assert_eq!((c.sortie_share(), c.min_supply_pct), (0.02, 15));
    }

    /// The block in `miz/SAMPLE_CFG.json` reads.
    #[test]
    fn the_sample_parses() {
        let raw = include_str!("../../../miz/SAMPLE_CFG.json");
        let v: serde_json::Value =
            serde_json::from_str(raw.trim_start_matches('\u{feff}')).unwrap();
        let c: AiAirStockCfg = serde_json::from_value(v["ai_air_stock"].clone()).unwrap();
        assert!(c.enabled && c.return_on_land);
        assert!(!c.exempt_actions.is_empty());
    }
}
