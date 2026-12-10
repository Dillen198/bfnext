//! A random mission start time for `bftools miz --random-time`: a daytime
//! start on most rebuilds and, by chance, a night one.
//!
//! The time is the theatre's local clock, the one DCS shows in the Mission
//! Editor (`mission.start_time`, seconds after midnight of `mission.date`).
//! The date is left alone, so the moon and the sunrise/sunset times are the
//! template's.

use anyhow::{bail, Context, Result};
use log::info;
use mlua::Table;
use serde_derive::Serialize;
use std::{fmt, str::FromStr};

const DAY_MINUTES: u32 = 24 * 60;

/// A span of the local clock, "7-14" or "21:30-03:00". A span whose end is
/// earlier than its start runs on past midnight ("21-3" is 21:00 to 03:00).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct HourWindow {
    /// minutes after midnight
    start: u32,
    end: u32,
}

impl HourWindow {
    /// length in minutes
    fn len(&self) -> u32 {
        (self.end + DAY_MINUTES - self.start) % DAY_MINUTES
    }

    /// The start time (seconds after midnight, on whole minutes) at `roll`,
    /// 0 <= roll < 1, of the way through the window.
    fn at(&self, roll: f64) -> u32 {
        let offset = (roll.clamp(0., 1.) * self.len() as f64).floor() as u32;
        // roll 1.0 lands on the end itself, which is still inside the window
        ((self.start + offset.min(self.len())) % DAY_MINUTES) * 60
    }
}

fn parse_clock(s: &str) -> Result<u32, String> {
    let (h, m) = match s.split_once(':') {
        Some((h, m)) => (h, m),
        None => (s, "0"),
    };
    let h: u32 = h.trim().parse().map_err(|_| format!("{s:?} is not a time"))?;
    let m: u32 = m.trim().parse().map_err(|_| format!("{s:?} is not a time"))?;
    // 24 is allowed as the end of a window ("14-24"), meaning midnight
    if h > 24 || m > 59 || (h == 24 && m > 0) {
        return Err(format!("{s:?} is not a time of day"));
    }
    Ok((h * 60 + m) % DAY_MINUTES)
}

impl FromStr for HourWindow {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, String> {
        let (a, b) = s
            .split_once('-')
            .ok_or_else(|| format!("{s:?} is not a window like 7-14 or 21:30-3"))?;
        let w = HourWindow { start: parse_clock(a)?, end: parse_clock(b)? };
        if w.len() == 0 {
            return Err(format!("{s:?} is an empty window"));
        }
        Ok(w)
    }
}

impl fmt::Display for HourWindow {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{:02}:{:02}-{:02}:{:02}",
            self.start / 60,
            self.start % 60,
            self.end / 60,
            self.end % 60
        )
    }
}

/// Pick a start time: night when `night_roll < night_chance`, else day, at
/// `pos_roll` of the way through that window. Returns (seconds after
/// midnight, whether it is a night start).
pub fn pick(
    night_chance: f64,
    day: HourWindow,
    night: HourWindow,
    night_roll: f64,
    pos_roll: f64,
) -> (u32, bool) {
    let is_night = night_roll < night_chance;
    let w = if is_night { night } else { day };
    (w.at(pos_roll), is_night)
}

/// A number in [0, 1), different on every call. std's RandomState is seeded
/// from the OS once per process and stepped on every new(); the clock is
/// mixed in as well. Plenty for choosing a time of day, and no new crate.
fn roll() -> f64 {
    use std::hash::{BuildHasher, Hasher};
    let mut h = std::collections::hash_map::RandomState::new().build_hasher();
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    h.write_u128(nanos);
    (h.finish() >> 11) as f64 / (1u64 << 53) as f64
}

/// Set `mission.start_time` to a random time in `day` or, with chance
/// `night_chance`, in `night`.
pub fn apply(
    mission: &Table,
    night_chance: f64,
    day: HourWindow,
    night: HourWindow,
) -> Result<()> {
    if !(0. ..=1.).contains(&night_chance) {
        bail!("--night-chance must be between 0 and 1, not {night_chance}")
    }
    let (secs, is_night) = pick(night_chance, day, night, roll(), roll());
    mission.raw_set("start_time", secs as i64).context("setting start_time")?;
    info!(
        "random start time {:02}:{:02} local ({} window {}, night chance {:.0}%)",
        secs / 3600,
        secs / 60 % 60,
        if is_night { "night" } else { "day" },
        if is_night { night } else { day },
        night_chance * 100.
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn w(s: &str) -> HourWindow {
        s.parse().unwrap()
    }

    #[test]
    fn parses_windows() {
        assert_eq!(w("7-14"), HourWindow { start: 420, end: 840 });
        assert_eq!(w("21:30-03:00"), HourWindow { start: 1290, end: 180 });
        assert_eq!(w("14-24"), HourWindow { start: 840, end: 0 });
        assert_eq!(w("21-3").to_string(), "21:00-03:00");
        for bad in ["", "7", "7-7", "25-3", "7:60-9", "a-b", "7-14-20"] {
            assert!(bad.parse::<HourWindow>().is_err(), "{bad:?} parsed");
        }
    }

    #[test]
    fn stays_inside_the_window() {
        let day = w("7-14");
        let night = w("21-3");
        for i in 0..=1000 {
            let r = i as f64 / 1000.;
            let (s, n) = pick(0.3, day, night, 0.9, r);
            assert!(!n);
            assert!((7 * 3600..=14 * 3600).contains(&s), "day {s}");
            let (s, n) = pick(0.3, day, night, 0.1, r);
            assert!(n);
            assert!(s >= 21 * 3600 || s <= 3 * 3600, "night {s}");
            assert!(s < 24 * 3600);
        }
    }

    #[test]
    fn night_chance_edges() {
        let (day, night) = (w("7-14"), w("21-3"));
        assert!(!pick(0., day, night, 0., 0.5).1);
        assert!(pick(1., day, night, 0.999, 0.5).1);
        // halfway through 21:00-03:00 is midnight
        assert_eq!(pick(1., day, night, 0., 0.5).0, 0);
    }

    #[test]
    fn rolls_vary_and_stay_in_range() {
        let rolls: Vec<f64> = (0..50).map(|_| roll()).collect();
        assert!(rolls.iter().all(|r| (0. ..1.).contains(r)));
        assert!(rolls.windows(2).any(|p| p[0] != p[1]));
    }

    #[test]
    fn sets_start_time() {
        let lua = mlua::Lua::new();
        let mission = lua.create_table().unwrap();
        mission.raw_set("start_time", 28800).unwrap();
        apply(&mission, 1., w("7-14"), w("22-23")).unwrap();
        let s: i64 = mission.raw_get("start_time").unwrap();
        assert!((22 * 3600..=23 * 3600).contains(&s));
        assert!(apply(&mission, 1.5, w("7-14"), w("22-23")).is_err());
    }
}
