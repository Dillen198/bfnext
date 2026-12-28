/*
Copyright 2026 Dillen Weerasinghe.

This file is part of bflib.

bflib is free software: you can redistribute it and/or modify it under
the terms of the GNU Affero Public License as published by the Free
Software Foundation, either version 3 of the License, or (at your
option) any later version.

bflib is distributed in the hope that it will be useful, but WITHOUT
ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero Public License
for more details.
*/

//! Empty-server protection (`Cfg::population_scaling`).
//!
//! When one side has (almost) nobody online, the other side could otherwise
//! roll its bases up unopposed overnight. While a base's owner has fewer than
//! `min_defenders` players in a slot, a capture there takes a multiple of the
//! normal time, and optionally the owner's bases self-repair faster. The
//! multipliers themselves are pure functions on `PopulationScalingCfg`; this
//! module only counts heads and feeds them in.
//!
//! "Active" means in a slot: `Ephemeral::players_by_slot`, which a player
//! joins when their unit is born and leaves when they deslot, die or
//! disconnect. Spectators -- connected, side picked, but not flying -- do not
//! defend anything and are not counted. The count is taken live every time,
//! so a defender slotting in shortens a running capture straight away, and a
//! defender briefly between aircraft can only make a capture slower, never
//! faster.
//!
//! With `ai_fill` on (and its `protection` switch), the AI fighting for a
//! side counts as its defence: a side short of players is undefended only
//! while the other side has nobody in a slot either. A lone pilot then
//! captures from the AI at normal speed, and an empty server keeps its
//! protection.

use super::{Db, ephemeral::Ephemeral, objective::Objective, persisted::Persisted};
use bfprotocols::cfg::{Cfg, PopulationScalingCfg, fmt_mult};
use compact_str::{CompactString, format_compact};
use dcso3::coalition::Side;

/// Players in a slot on `side`.
pub(super) fn active_players(eph: &Ephemeral, persisted: &Persisted, side: Side) -> u32 {
    eph.players_by_slot
        .values()
        .filter(|ucid| persisted.players.get(ucid).is_some_and(|p| p.side == side))
        .count() as u32
}

fn scaling(cfg: &Cfg) -> Option<&PopulationScalingCfg> {
    cfg.population_scaling.as_ref().filter(|p| p.enabled)
}

/// `ai_fill` is defending `owner`: the switch is on and the other side has
/// someone in a slot for the AI to fight.
fn ai_defends(eph: &Ephemeral, persisted: &Persisted, owner: Side) -> bool {
    eph.cfg.ai_fill.as_ref().is_some_and(|a| a.enabled && a.protection)
        && active_players(eph, persisted, owner.opposite()) > 0
}

/// Players in a slot on `owner`, for population scaling: with the AI
/// defending it (see the module docs), at least `min_defenders`.
fn defenders(
    eph: &Ephemeral,
    persisted: &Persisted,
    ps: &PopulationScalingCfg,
    owner: Side,
) -> u32 {
    let have = active_players(eph, persisted, owner);
    if ai_defends(eph, persisted, owner) { have.max(ps.min_defenders) } else { have }
}

/// Auto-repair speed multiplier for a base owned by `owner` right now.
pub(super) fn repair_speed_mult(
    eph: &Ephemeral,
    persisted: &Persisted,
    owner: Side,
) -> f64 {
    match scaling(&eph.cfg) {
        Some(ps) if owner != Side::Neutral => {
            ps.repair_speed_mult(defenders(eph, persisted, ps, owner))
        }
        _ => 1.,
    }
}

/// Seconds between auto-repair pulses for `obj`: `repair_time` scaled by its
/// logistics (special SAM sites have none and run on `special_sam_repair_time`),
/// divided by the undefended speed-up. Infinite for a base with no logistics
/// left, which never self-repairs. `maybe_do_repairs` and every repair ETA
/// shown to players go through this, so the text can't drift from the rule.
pub(crate) fn repair_pulse_secs(cfg: &Cfg, obj: &Objective, speed_mult: f64) -> f64 {
    let base = if obj.kind().is_special_sam_site() {
        cfg.special_sam_repair_time as f64
    } else {
        cfg.repair_time as f64 / (obj.logi() as f64 / 100.)
    };
    base / speed_mult.max(1.)
}

impl Db {
    /// Players in a slot on `side` -- see the module docs for what counts.
    pub fn active_players(&self, side: Side) -> u32 {
        active_players(&self.ephemeral, &self.persisted, side)
    }

    /// How many times longer `attacker`'s capture of a base owned by `owner`
    /// takes right now. Always 1 for a Neutral base, or with the feature off.
    pub fn capture_time_mult(&self, owner: Side, attacker: Side) -> f64 {
        match scaling(&self.ephemeral.cfg) {
            Some(ps) if owner != Side::Neutral => ps.capture_time_mult(
                defenders(&self.ephemeral, &self.persisted, ps, owner),
                self.active_players(attacker),
            ),
            _ => 1.,
        }
    }

    /// Auto-repair speed multiplier for a base owned by `owner` right now.
    pub fn repair_speed_mult(&self, owner: Side) -> f64 {
        repair_speed_mult(&self.ephemeral, &self.persisted, owner)
    }

    /// See `repair_pulse_secs`.
    pub fn repair_pulse_secs(&self, obj: &Objective) -> f64 {
        let mult = repair_speed_mult(&self.ephemeral, &self.persisted, obj.owner());
        repair_pulse_secs(&self.ephemeral.cfg, obj, mult)
    }

    /// One line on the undefended state of `owner` for the Capture Advisor
    /// and the repair outlook, or None when the feature is off or `owner`
    /// has enough players up that normal rules apply.
    pub fn undefended_note(&self, owner: Side, attacker: Side) -> Option<CompactString> {
        let ps = scaling(&self.ephemeral.cfg)?;
        if owner == Side::Neutral {
            return None;
        }
        let have = self.active_players(owner);
        if !ps.undefended(defenders(&self.ephemeral, &self.persisted, ps, owner)) {
            return None;
        }
        let cap = self.capture_time_mult(owner, attacker);
        let rep = ps.repair_speed_mult(have);
        let mut s = format_compact!(
            "{owner:?} has {have} pilot(s) in a slot (under {}) -- ",
            ps.min_defenders
        );
        if cap > 1. {
            s.push_str(&format_compact!("captures take {} longer", fmt_mult(cap)));
        } else {
            s.push_str("captures run at normal speed");
        }
        if rep > 1. {
            s.push_str(&format_compact!(", repairs run {} faster", fmt_mult(rep)));
        }
        Some(s)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn objective(kind: &str, logi: u8) -> Objective {
        serde_json::from_value(serde_json::json!({
            "id": 1, "name": "X", "owner": "Red", "kind": kind, "groups": {},
            "health": 0, "logi": logi, "threatened": false,
            "last_threatened_ts": "2026-12-25T00:00:00Z",
            "last_change_ts": "2026-12-25T00:00:00Z",
        }))
        .unwrap()
    }

    #[test]
    fn sam_sites_rebuild_on_their_own_clock() {
        let cfg =
            Cfg { repair_time: 1800, special_sam_repair_time: 7200, ..Cfg::default() };
        let site = objective("SpecialSamSite", 0);
        assert_eq!(repair_pulse_secs(&cfg, &site, 1.), 7200.);
        assert_eq!(repair_pulse_secs(&cfg, &site, 2.), 3600.);
        // bases keep theirs, slower with less logistics
        assert_eq!(repair_pulse_secs(&cfg, &objective("Fob", 100), 1.), 1800.);
        assert_eq!(repair_pulse_secs(&cfg, &objective("Fob", 50), 1.), 3600.);
    }

    /// The servers' configs don't have the key yet.
    #[test]
    fn a_config_without_the_sam_repair_time_gets_two_hours() {
        let mut v = serde_json::to_value(Cfg::default()).unwrap();
        v.as_object_mut().unwrap().remove("special_sam_repair_time").unwrap();
        let cfg: Cfg = serde_json::from_value(v).unwrap();
        assert_eq!(cfg.special_sam_repair_time, 7200);
    }
}
