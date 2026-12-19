/*
Copyright 2024 Eric Stokes.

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

//! Spending a side's treasury: the one path the HQ's planner, its rules
//! mode and a human commander's orders all pay through. (Income -- treasury
//! pay, objective funding, holding bonuses -- is `crate::economy`.)

use crate::db::Db;
use bfprotocols::cfg::{Cfg, PricesCfg};
use compact_str::{CompactString, format_compact};
use dcso3::coalition::Side;

/// Treasury income per hour from the periodic deposit, or None when the
/// period is 0 (no regular deposit to measure by).
pub(crate) fn income_per_hour(amount: i64, period_secs: u32) -> Option<f64> {
    (period_secs > 0).then(|| amount.max(0) as f64 * 3600. / period_secs as f64)
}

/// The scale every treasury price on this server is charged at: the HQ's
/// `cost_scale` (1 without an HQ), never below what the income implies
/// when `command.prices.follow_income` is on (see `bfprotocols::cfg::prices`).
/// Red Storm's 98,000 every 300 s is 196, the `cost_scale` it already sets by
/// hand; a server that raised its income and left `cost_scale` at 1 sold an
/// F-15E flight for 150 out of a million.
pub(crate) fn price_scale(cfg: &Cfg) -> f64 {
    let sc = cfg.smart_commander.as_ref();
    let hq = sc.and_then(|s| s.hq.as_ref()).filter(|h| h.enabled).map(|h| h.cost_scale);
    let income = sc.and_then(|s| {
        income_per_hour(s.treasury_income_amount, s.treasury_income_period_secs)
    });
    scale_of(hq, income, &cfg.command.prices)
}

/// `price_scale` from its parts.
fn scale_of(hq_scale: Option<f64>, income_per_hour: Option<f64>, p: &PricesCfg) -> f64 {
    let hq = hq_scale.unwrap_or(1.).max(0.);
    match income_per_hour {
        Some(inc) if p.enabled && p.follow_income && p.reference_income_per_hour > 0 => {
            hq.max(inc / p.reference_income_per_hour as f64)
        }
        _ => hq,
    }
}

/// A raw config price at the HQ's `cost_scale`.
pub(crate) fn scaled(raw: i64, scale: f64) -> i64 {
    ((raw as f64) * scale.max(0.)).round() as i64
}

/// Can `side`'s treasury pay `cost`?
pub(crate) fn afford(db: &Db, side: Side, cost: i64) -> Result<(), CompactString> {
    let t = db.persisted.treasury(side);
    if cost > t {
        return Err(format_compact!("that costs {cost} and the treasury has {t}"));
    }
    Ok(())
}

/// Why `side` can't pay `cost`, or empty when it can.
pub(crate) fn shortfall(db: &Db, side: Side, cost: i64) -> String {
    let t = db.persisted.treasury(side);
    if t < cost { format!("the treasury has {t} of {cost}") } else { String::new() }
}

/// Take `cost` from `side`'s treasury. Returns the balance after.
pub(crate) fn pay(db: &mut Db, side: Side, cost: i64) -> i64 {
    let bal = db.persisted.adjust_treasury(side, -cost);
    db.ephemeral.dirty();
    bal
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_scale_follows_the_income() {
        let p = PricesCfg::default();
        let rsr = income_per_hour(98_000, 300);
        // Red Storm: income and cost_scale already agree
        assert_eq!(scale_of(Some(196.), rsr, &p), 196.);
        // the same income with cost_scale left at 1
        assert_eq!(scale_of(Some(1.), rsr, &p), 196.);
        assert_eq!(scale_of(None, rsr, &p), 196.);
        // the default income changes nothing
        assert_eq!(scale_of(Some(1.), income_per_hour(500, 300), &p), 1.);
        // a cost_scale above the income's still wins
        assert_eq!(scale_of(Some(3.), income_per_hour(500, 300), &p), 3.);
        // switched off: cost_scale alone, as before
        let off = PricesCfg { follow_income: false, ..PricesCfg::default() };
        assert_eq!(scale_of(Some(1.), rsr, &off), 1.);
        let disabled = PricesCfg { enabled: false, ..PricesCfg::default() };
        assert_eq!(scale_of(Some(1.), rsr, &disabled), 1.);
        // no regular deposit to measure
        assert_eq!(income_per_hour(500, 0), None);
        assert_eq!(scale_of(Some(2.), None, &p), 2.);
    }

    #[test]
    fn prices_and_payment() {
        assert_eq!(scaled(100, 1.5), 150);
        assert_eq!(scaled(100, -2.), 0);
        assert_eq!(scaled(5, 0.5), 3);
        let mut db = Db::default();
        db.persisted.blue_treasury = 100;
        let t = db.persisted.treasury(Side::Blue);
        assert!(afford(&db, Side::Blue, t).is_ok());
        assert!(afford(&db, Side::Blue, t + 1).is_err());
        assert!(shortfall(&db, Side::Blue, t).is_empty());
        assert_eq!(pay(&mut db, Side::Blue, 10), db.persisted.treasury(Side::Blue));
        assert_eq!(db.persisted.treasury(Side::Blue), t - 10);
        // never below zero
        assert_eq!(pay(&mut db, Side::Blue, 1000), 0);
    }
}
