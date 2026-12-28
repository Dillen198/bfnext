//! Who a battery answers to: a player's fire mission wins over the AI's.
//!
//! The HQ and the ground war order fire missions of their own through
//! `Db::artillery_strike` (the ground war as often as every three minutes
//! wherever its formations fight). Those used to take whichever batteries
//! were nearest the target, the ones players deployed included, and an AI
//! mission fires until the battery is empty: it sets no `expendQty`. Nothing
//! reloads a deployed battery before the next restart respawns it full, so a
//! HIMARS or a Firtina that answered one AI call for fire was silent to its
//! players until then, loaded or not as far as they could tell.
//!
//! Now the AI leaves deployed batteries alone (unless
//! `ArtilleryCfg::ai_uses_deployed`), and any battery a player tasked, from
//! the JTAC menu, Request Fires or a commander's order, is theirs for
//! `player_claim_secs`. `ai_fire_missions: false` turns the AI's fire
//! missions off altogether.

use super::Db;
use bfprotocols::{cfg::ArtilleryCfg, db::group::GroupId};
use chrono::{DateTime, Duration, Utc};
use log::info;

/// The switches that govern the AI's fire missions, copied out of the
/// campaign's `artillery` block so the caller can go on borrowing the db.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AiArtyRules {
    pub enabled: bool,
    pub uses_deployed: bool,
    pub claim_secs: u32,
}

impl AiArtyRules {
    pub(crate) fn of(cfg: &ArtilleryCfg) -> Self {
        Self {
            enabled: cfg.ai_fire_missions,
            uses_deployed: cfg.ai_uses_deployed,
            claim_secs: cfg.player_claim_secs,
        }
    }

    fn claim_window(&self) -> Duration {
        Duration::seconds(self.claim_secs as i64)
    }
}

/// Why the AI may not task a battery.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AiHold {
    /// A player deployed it.
    Deployed,
    /// A player tasked it within `player_claim_secs`.
    PlayerMission,
}

/// Whether the AI's fire mission has to pass this battery over. `deployed`:
/// a player deployed it; `claimed_at`: when a player last tasked it.
pub(crate) fn ai_hold(
    rules: AiArtyRules,
    deployed: bool,
    claimed_at: Option<DateTime<Utc>>,
    now: DateTime<Utc>,
) -> Option<AiHold> {
    if deployed && !rules.uses_deployed {
        return Some(AiHold::Deployed);
    }
    match claimed_at {
        Some(t) if now - t < rules.claim_window() => Some(AiHold::PlayerMission),
        _ => None,
    }
}

impl Db {
    /// The AI's artillery switches: the campaign's top-level `artillery`
    /// block, else the one this call came with (an HQ action's own copy).
    pub(crate) fn ai_arty_rules(&self, call: &ArtilleryCfg) -> AiArtyRules {
        AiArtyRules::of(self.ephemeral.cfg.artillery.as_ref().unwrap_or(call))
    }

    /// Whether the HQ and the ground war order fire missions at all: on
    /// unless the campaign's `artillery` block turns them off.
    pub(crate) fn ai_fire_missions_on(&self) -> bool {
        self.ephemeral.cfg.artillery.as_ref().is_none_or(|a| a.ai_fire_missions)
    }

    /// A player just tasked `gid`: the AI keeps its hands off it for a while.
    pub(crate) fn claim_battery_for_player(&mut self, gid: GroupId, why: &str) {
        let now = self.ephemeral.now();
        let name = self.persisted.groups.get(&gid).map(|g| g.name.to_string());
        info!(
            "artillery: {gid} ({}) on a player mission ({why})",
            name.as_deref().unwrap_or("?")
        );
        self.ephemeral.arty_player_claim.insert(gid, now);
    }

    /// Why the AI may not task `gid` now, if it may not.
    pub(crate) fn ai_battery_hold(
        &self,
        rules: AiArtyRules,
        gid: &GroupId,
        now: DateTime<Utc>,
    ) -> Option<AiHold> {
        ai_hold(
            rules,
            self.persisted.deployed.contains(gid),
            self.ephemeral.arty_player_claim.get(gid).copied(),
            now,
        )
    }

    /// Forget the claims that have run out, so the map stays small.
    pub(crate) fn expire_battery_claims(
        &mut self,
        rules: AiArtyRules,
        now: DateTime<Utc>,
    ) {
        let window = rules.claim_window();
        self.ephemeral.arty_player_claim.retain(|_, t| now - *t < window);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rules() -> AiArtyRules {
        AiArtyRules::of(&ArtilleryCfg::default())
    }

    fn t0() -> DateTime<Utc> {
        DateTime::from_timestamp(1_800_000_000, 0).unwrap()
    }

    #[test]
    fn defaults_keep_the_ai_on_but_off_players_guns() {
        let r = rules();
        assert!(r.enabled);
        assert!(!r.uses_deployed);
        assert_eq!(r.claim_secs, 600);
    }

    #[test]
    fn the_ai_leaves_deployed_batteries_alone() {
        assert_eq!(ai_hold(rules(), true, None, t0()), Some(AiHold::Deployed));
        let shared = AiArtyRules { uses_deployed: true, ..rules() };
        assert_eq!(ai_hold(shared, true, None, t0()), None);
    }

    #[test]
    fn a_free_garrison_battery_is_the_ais() {
        assert_eq!(ai_hold(rules(), false, None, t0()), None);
    }

    #[test]
    fn a_player_mission_holds_the_battery_for_the_claim_window() {
        let now = t0();
        let fired = now - Duration::seconds(30);
        assert_eq!(
            ai_hold(rules(), false, Some(fired), now),
            Some(AiHold::PlayerMission)
        );
        // Even when the AI may use deployed guns, a player's mission wins.
        let shared = AiArtyRules { uses_deployed: true, ..rules() };
        assert_eq!(ai_hold(shared, true, Some(fired), now), Some(AiHold::PlayerMission));
    }

    #[test]
    fn the_claim_runs_out() {
        let now = t0();
        let old = now - Duration::seconds(600);
        assert_eq!(ai_hold(rules(), false, Some(old), now), None);
        let none = AiArtyRules { claim_secs: 0, ..rules() };
        assert_eq!(ai_hold(none, false, Some(now), now), None);
    }

    #[test]
    fn an_old_cfg_reads_with_the_new_defaults() {
        let cfg: ArtilleryCfg = serde_json::from_str(r#"{"radius_m": 150.0}"#).unwrap();
        assert_eq!(AiArtyRules::of(&cfg), rules());
        let cfg: ArtilleryCfg = serde_json::from_str(
            r#"{"ai_fire_missions": false, "player_claim_secs": 60}"#,
        )
        .unwrap();
        let r = AiArtyRules::of(&cfg);
        assert!(!r.enabled);
        assert_eq!(r.claim_secs, 60);
    }
}
