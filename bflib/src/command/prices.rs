/*
Copyright 2024 Eric Stokes.

This file is part of bflib.

bflib is free software: you can redistribute it and/or modify it under
the terms of the GNU Affero Public License as published by the Free
Software Foundation, either version 3 of the License, or (at your option)
any later version.

bflib is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
FOR A PARTICULAR PURPOSE. See the GNU Affero Public License for more
details.
*/

//! Treasury prices, itemised (`bfprotocols::cfg::PricesCfg`).
//!
//! An order's price is the vehicles it puts in the field, each at its own
//! price, plus a fee per order; an action or operation is its configured
//! price times a factor. Every price comes back as `PriceLine`s that add up
//! to it, so the dashboard can show where the number comes from. Pure: the
//! callers pass in the config, the unit tags and the HQ's cost scale.

use bfprotocols::{
    cfg::{PriceClasses, PricesCfg, UnitTag, UnitTags, Vehicle},
    command::PriceLine,
};
use fxhash::FxHashMap;

/// The class a vehicle is priced as.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PriceClass {
    SamLong,
    SamMedium,
    SamShort,
    Ewr,
    Missile,
    Artillery,
    Aaa,
    Armor,
    Atgm,
    Apc,
    Infantry,
    Logistics,
    Unarmed,
    Other,
}

impl PriceClass {
    /// Every class, in the order the price list shows them.
    pub(crate) const ALL: [Self; 14] = [
        Self::SamLong,
        Self::SamMedium,
        Self::SamShort,
        Self::Ewr,
        Self::Missile,
        Self::Artillery,
        Self::Aaa,
        Self::Armor,
        Self::Atgm,
        Self::Apc,
        Self::Logistics,
        Self::Infantry,
        Self::Unarmed,
        Self::Other,
    ];

    /// Its key in `command.prices.classes`.
    pub(crate) fn key(self) -> &'static str {
        match self {
            Self::SamLong => "sam_long",
            Self::SamMedium => "sam_medium",
            Self::SamShort => "sam_short",
            Self::Ewr => "ewr",
            Self::Missile => "missile",
            Self::Artillery => "artillery",
            Self::Aaa => "aaa",
            Self::Armor => "armor",
            Self::Atgm => "atgm",
            Self::Apc => "apc",
            Self::Infantry => "infantry",
            Self::Logistics => "logistics",
            Self::Unarmed => "unarmed",
            Self::Other => "other",
        }
    }

    /// First match wins, most specific first: a Tunguska (SAM and AAA) is a
    /// SAM, a Shilka (AAA and armour) is AAA, a 2S19 (artillery and armour)
    /// is artillery, a T-90 (armour with an ATGM) is a tank.
    pub(crate) fn of(tags: UnitTags) -> Self {
        let t = tags.0;
        if t.contains(UnitTag::SAM) {
            if t.contains(UnitTag::LR) {
                Self::SamLong
            } else if t.contains(UnitTag::MR) {
                Self::SamMedium
            } else {
                Self::SamShort
            }
        } else if t.contains(UnitTag::EWR) {
            Self::Ewr
        } else if t.contains(UnitTag::ALCM) {
            Self::Missile
        } else if t.contains(UnitTag::Artillery) {
            Self::Artillery
        } else if t.contains(UnitTag::AAA) {
            Self::Aaa
        } else if t.contains(UnitTag::Armor) {
            Self::Armor
        } else if t.contains(UnitTag::ATGM) {
            Self::Atgm
        } else if t.contains(UnitTag::APC) {
            Self::Apc
        } else if t.contains(UnitTag::Infantry) {
            Self::Infantry
        } else if t.contains(UnitTag::Logistics) {
            Self::Logistics
        } else if t.contains(UnitTag::Unarmed) {
            Self::Unarmed
        } else {
            Self::Other
        }
    }

    pub(crate) fn label(self) -> &'static str {
        match self {
            Self::SamLong => "long-range SAM",
            Self::SamMedium => "medium-range SAM",
            Self::SamShort => "short-range SAM",
            Self::Ewr => "EWR",
            Self::Missile => "missile launcher",
            Self::Artillery => "artillery",
            Self::Aaa => "AAA",
            Self::Armor => "MBT",
            Self::Atgm => "IFV / ATGM",
            Self::Apc => "APC",
            Self::Infantry => "infantry",
            Self::Logistics => "logistics",
            Self::Unarmed => "unarmed",
            Self::Other => "other",
        }
    }

    pub(crate) fn multiple(self, c: &PriceClasses) -> f64 {
        match self {
            Self::SamLong => c.sam_long,
            Self::SamMedium => c.sam_medium,
            Self::SamShort => c.sam_short,
            Self::Ewr => c.ewr,
            Self::Missile => c.missile,
            Self::Artillery => c.artillery,
            Self::Aaa => c.aaa,
            Self::Armor => c.armor,
            Self::Atgm => c.atgm,
            Self::Apc => c.apc,
            Self::Infantry => c.infantry,
            Self::Logistics => c.logistics,
            Self::Unarmed => c.unarmed,
            Self::Other => c.other,
        }
    }
}

/// `raw` at the HQ's cost scale, never negative.
pub(crate) fn scale(raw: f64, cost_scale: f64) -> i64 {
    (raw * cost_scale.max(0.)).round().max(0.) as i64
}

/// One vehicle of DCS type `typ`: its price and how it was reached.
pub(crate) fn vehicle(
    p: &PricesCfg,
    classes: &FxHashMap<Vehicle, UnitTags>,
    typ: &str,
    cost_scale: f64,
) -> (i64, String) {
    if let Some(exact) = p.units.get(typ) {
        return (scale(*exact as f64, cost_scale), "fixed".into());
    }
    let class = class_of(classes, typ);
    let raw = p.baseline.max(0) as f64 * class.multiple(&p.classes).max(0.);
    (scale(raw, cost_scale), class.label().into())
}

/// The vehicles of one template, a line per type, dearest first.
pub(crate) fn vehicles<S: AsRef<str>>(
    p: &PricesCfg,
    classes: &FxHashMap<Vehicle, UnitTags>,
    types: &[S],
    cost_scale: f64,
) -> Vec<PriceLine> {
    let mut lines: Vec<PriceLine> = vec![];
    for typ in types {
        let typ = typ.as_ref();
        match lines.iter_mut().find(|l| l.label == typ) {
            Some(l) => l.count += 1,
            None => {
                let (each, basis) = vehicle(p, classes, typ, cost_scale);
                lines.push(PriceLine {
                    label: typ.into(),
                    basis,
                    count: 1,
                    each,
                    per_order: false,
                });
            }
        }
    }
    lines.sort_by(|a, b| b.each.cmp(&a.each).then_with(|| a.label.cmp(&b.label)));
    lines
}

/// A fee paid once per order.
pub(crate) fn fee(label: &str, raw: i64, cost_scale: f64) -> PriceLine {
    PriceLine {
        label: label.into(),
        basis: "per order".into(),
        count: 1,
        each: scale(raw.max(0) as f64, cost_scale),
        per_order: true,
    }
}

/// A configured price times `factor`, as a single line.
pub(crate) fn factored(label: &str, raw: i64, factor: f64, cost_scale: f64) -> PriceLine {
    PriceLine {
        label: label.into(),
        basis: format!("{raw} x {}", fmt_factor(factor)),
        count: 1,
        each: scale(raw as f64 * factor.max(0.), cost_scale),
        per_order: true,
    }
}

fn fmt_factor(f: f64) -> String {
    if f.fract() == 0. { format!("{f:.0}") } else { format!("{f}") }
}

/// What `lines` cost for `copies` copies: the per-copy lines times the
/// copies, the per-order lines once.
pub(crate) fn total(lines: &[PriceLine], copies: u32) -> i64 {
    lines
        .iter()
        .map(|l| {
            let n = if l.per_order { 1 } else { copies as i64 };
            l.each * l.count as i64 * n
        })
        .sum()
}

/// The class `typ` is priced as, from the engine's unit tags.
pub(crate) fn class_of(classes: &FxHashMap<Vehicle, UnitTags>, typ: &str) -> PriceClass {
    classes.get(typ).copied().map_or(PriceClass::Other, PriceClass::of)
}

#[cfg(test)]
mod tests {
    use super::*;
    use enumflags2::BitFlags;

    fn tags(t: &[UnitTag]) -> UnitTags {
        UnitTags(t.iter().fold(BitFlags::empty(), |a, b| a | *b))
    }

    fn classes() -> FxHashMap<Vehicle, UnitTags> {
        let mut m = FxHashMap::default();
        m.insert(Vehicle::from("Vulcan"), tags(&[UnitTag::AAA]));
        m.insert(Vehicle::from("M-2 Bradley"), tags(&[UnitTag::APC, UnitTag::ATGM]));
        m.insert(Vehicle::from("T-72B"), tags(&[UnitTag::Armor]));
        m.insert(Vehicle::from("ZSU-23-4 Shilka"), tags(&[UnitTag::AAA, UnitTag::Armor]));
        m.insert(Vehicle::from("SAU Msta"), tags(&[UnitTag::Artillery, UnitTag::Armor]));
        m.insert(
            Vehicle::from("S-300PS 5P85C ln"),
            tags(&[UnitTag::SAM, UnitTag::LR, UnitTag::Launcher]),
        );
        m.insert(
            Vehicle::from("2S6 Tunguska"),
            tags(&[UnitTag::SAM, UnitTag::AAA, UnitTag::SR]),
        );
        m.insert(
            Vehicle::from("Ural-375"),
            tags(&[UnitTag::Logistics, UnitTag::Unarmed]),
        );
        m
    }

    #[test]
    fn every_class_has_its_own_key() {
        let keys: Vec<_> = PriceClass::ALL.iter().map(|c| c.key()).collect();
        let cfg: Vec<_> =
            PriceClasses::default().entries().iter().map(|(k, _)| *k).collect();
        let mut a = keys.clone();
        a.sort();
        let mut b = cfg.clone();
        b.sort();
        assert_eq!(a, b);
        // and the multiple read through the key is the configured one
        let c = PriceClasses::default();
        for class in PriceClass::ALL {
            let (_, m) =
                c.entries().into_iter().find(|(k, _)| *k == class.key()).unwrap();
            assert_eq!(class.multiple(&c), m);
        }
    }

    #[test]
    fn the_discord_ratios() {
        // Vulcan 1x, Bradley 2x, MBT 3x (Discord, 14 December 2026), at the
        // default income
        let p = PricesCfg::default();
        let c = classes();
        assert_eq!(vehicle(&p, &c, "Vulcan", 1.).0, 50);
        assert_eq!(vehicle(&p, &c, "M-2 Bradley", 1.).0, 100);
        assert_eq!(vehicle(&p, &c, "T-72B", 1.).0, 150);
        // six tanks as a formation: 6 x 150 + 100, ten minutes of income
        let mut lines = vehicles(&p, &c, &["T-72B"], 1.);
        lines.push(fee("formation fee", p.formation_fee, 1.));
        assert_eq!(total(&lines, 6), 1000);
        // at ten times the income, the figures suggested on Discord
        assert_eq!(vehicle(&p, &c, "T-72B", 10.).0, 1500);
    }

    #[test]
    fn the_most_specific_class_wins() {
        let c = classes();
        let class = |t: &str| PriceClass::of(c[t]);
        assert_eq!(class("ZSU-23-4 Shilka"), PriceClass::Aaa);
        assert_eq!(class("SAU Msta"), PriceClass::Artillery);
        assert_eq!(class("2S6 Tunguska"), PriceClass::SamShort);
        assert_eq!(class("S-300PS 5P85C ln"), PriceClass::SamLong);
        assert_eq!(class("M-2 Bradley"), PriceClass::Atgm);
        assert_eq!(class("Ural-375"), PriceClass::Logistics);
    }

    #[test]
    fn exact_prices_scale_and_unknown_types() {
        let mut p = PricesCfg::default();
        p.units.insert("T-72B".into(), 140);
        let c = classes();
        assert_eq!(vehicle(&p, &c, "T-72B", 1.), (140, "fixed".into()));
        // the scale applies to everything
        assert_eq!(vehicle(&p, &c, "T-72B", 2.).0, 280);
        assert_eq!(vehicle(&p, &c, "Vulcan", 0.5).0, 25);
        // a type the engine has no tags for is "other"
        assert_eq!(vehicle(&p, &c, "Mystery", 1.), (50, "other".into()));
    }

    #[test]
    fn a_template_is_a_line_per_type() {
        let p = PricesCfg::default();
        let types = ["Ural-375", "S-300PS 5P85C ln", "S-300PS 5P85C ln", "Ural-375"];
        let lines = vehicles(&p, &classes(), &types, 1.);
        assert_eq!(lines.len(), 2);
        assert_eq!(lines[0].label, "S-300PS 5P85C ln");
        assert_eq!((lines[0].count, lines[0].each), (2, 600));
        assert_eq!((lines[1].count, lines[1].each), (2, 20));
        assert_eq!(total(&lines, 1), 1240);
    }

    #[test]
    fn factored_prices() {
        let l = factored("NUKE", 150, 2., 3.);
        assert_eq!(l.each, 900);
        assert_eq!(l.basis, "150 x 2");
        // paid once, however many copies
        assert_eq!(total(&[l], 4), 900);
    }
}
