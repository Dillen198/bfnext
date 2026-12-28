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

//! The command map's order catalogue: everything a side can do, at the
//! place the commander picks, paid from the treasury.
//!
//! The command map used to reach only the HQ's own candidates -- wherever
//! the planner happened to want a strike, a tanker or a drone -- and no
//! deployment, ambush, paratroop drop or transfer at all. Every entry here
//! runs the same engine code the F10 menu does, so what is ordered happens
//! in DCS: aircraft take off and fly there, batteries fire, deployments
//! drive out of a base by road (and can be caught on the way), ambush
//! forces drive to the convoy, ships sail and shoot. Nothing is decided on
//! the map instead of in DCS.

use super::{afford, from_ll, pay, prices, to_ll};
use crate::{
    Context,
    db::{
        actions::{ActionArgs, ActionCmd, WithFromTo, WithJtac, WithObj, WithPos},
        group::DeployKind,
        markup::objective_visible_to,
        order_supply::OrderBaseErr,
    },
    sea,
    spawnctx::SpawnCtx,
};
use bfprotocols::{
    cfg::{
        Action, ActionKind, Deployable, DeployableKind, GroundWarCfg, PricesCfg,
        PurchasedFormationCfg, UnitTag,
    },
    command::{
        Asset, AssetKind, AssetUnit, FormationPurchase, LatLon, OrderOption, OrderTarget,
        PriceClassRow, PriceLine, PriceSheet, VehiclePrice, Verb,
    },
    db::{group::GroupId, objective::ObjectiveId},
    hq::OpKind,
    perf::PerfInner,
};
use chrono::{DateTime, Duration, Utc};
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaEnv, LuaVec2, MizLua, Vector2,
    coalition::{Coalition, Side},
    controller::{AiOption, GroundRoe, NavalOption},
    coord::Coord,
    country::Country,
    env::miz,
    group::{Group, GroupCategory},
    land::{Land, SurfaceType},
    net::Ucid,
};
use enumflags2::BitFlags;
use fxhash::FxHashMap;
use log::{info, warn};
use mlua::{FromLua, Value};
use smallvec::SmallVec;

/// Aircraft launched for an order must have a friendly airfield this close
/// to where they are sent.
const AIR_REACH_M: f64 = 250_000.;
/// A bomber order takes the JTAC target nearest the point within this.
const JTAC_NEAR_M: f64 = 15_000.;
/// Road deployments drive at this speed, m/s.
const DEPLOY_MPS: f64 = 10.;
const KTS: f64 = 0.514_444;

fn dist(a: Vector2, b: Vector2) -> f64 {
    (a - b).norm()
}

fn err(e: impl std::fmt::Display) -> CompactString {
    format_compact!("{e}")
}

/// (category, target, what it does) for an action kind the catalogue
/// offers; None for the ones driven from an asset instead (waypoints,
/// Move, RTB, sailing, tasks).
fn meta(kind: &ActionKind) -> Option<(&'static str, OrderTarget, &'static str)> {
    use OrderTarget::*;
    Some(match kind {
        ActionKind::Tanker(_) => {
            ("Air", Point, "a tanker flies out and holds over the point")
        }
        ActionKind::Awacs(_) => {
            ("Air", Point, "an AWACS flies out and orbits over the point")
        }
        ActionKind::Fighters(_) => {
            ("Air", Point, "fighters take off and patrol over the point")
        }
        ActionKind::Attackers(_) => {
            ("Air", Point, "an attack flight takes off and works the area")
        }
        ActionKind::Sead(_) => {
            ("Air", Point, "a SEAD flight takes off and hunts air defences there")
        }
        ActionKind::Bomber(_) => {
            ("Air", Point, "heavy bombers on the JTAC target nearest the point")
        }
        ActionKind::Drone(_) => {
            ("Intel", Point, "a JTAC drone flies out and lases targets there")
        }
        ActionKind::Recon(_) => ("Intel", Point, "a recon flight photographs the area"),
        ActionKind::CruiseMissileSpawn(_) => {
            ("Fires", Point, "a bomber launches cruise missiles at the point")
        }
        ActionKind::Nuke(_) => ("Fires", Point, "a nuclear strike on the point"),
        ActionKind::Artillery(_) => {
            ("Fires", Point, "every battery of ours in range fires on the point")
        }
        ActionKind::Paratrooper(_) => {
            ("Ground", Land, "a transport drops paratroopers at the point")
        }
        ActionKind::Deployable(_) => ("Ground", Land, "units delivered to the point"),
        ActionKind::Reinforce(_) => {
            ("Ground", OwnBase, "a transporter convoy rebuilds the base's lost units")
        }
        ActionKind::LogisticsRepair(_) => {
            ("Logistics", OwnBase, "a transport flies repair supplies to the base")
        }
        ActionKind::LogisticsTransfer(_) => {
            ("Logistics", Transfer, "a transport flies supplies from one base to another")
        }
        ActionKind::CarrierRepair => {
            ("Naval", OwnBase, "repairs a damaged carrier group")
        }
        ActionKind::CarrierRespawn => {
            ("Naval", OwnBase, "a sunk carrier group sails again from its naval base")
        }
        ActionKind::NavalCruiseMissileStrike(_) => {
            ("Naval", EnemyBase, "our ships launch cruise missiles at the base")
        }
        ActionKind::Strike(s) if s.mission.targets_objective() => {
            ("Air", EnemyBase, "a strike flight hits the base with its own weapons")
        }
        ActionKind::Strike(_) => {
            ("Air", Point, "a strike flight attacks what is at the point")
        }
        _ => return None,
    })
}

fn scaled(ctx: &Context, raw: i64) -> i64 {
    crate::hq::treasury::scaled(raw, crate::hq::cost_scale(ctx))
}

fn why_not_cost(ctx: &Context, side: Side, cost: i64) -> String {
    crate::hq::treasury::shortfall(&ctx.db, side, cost)
}

/// `side`'s treasury-paid ground vehicles in the field and the cap on them
/// (`command.max_ordered_vehicles`), or None with no cap.
fn ordered_use(ctx: &Context, side: Side) -> Option<(usize, usize)> {
    let cap = ctx.db.ephemeral.cfg.command.max_ordered_vehicles as usize;
    (cap > 0).then(|| (ctx.db.ordered_vehicles(side), cap))
}

/// Vehicles one copy of `d` puts on the ground, for the cap: its template's
/// size, or 1 if the mission doesn't say.
fn vehicles_per_copy(sizes: &FxHashMap<dcso3::String, usize>, d: &Deployable) -> usize {
    copy_size(sizes, d).unwrap_or(1).max(1)
}

/// Why `n` more treasury-paid ground vehicles can't go out, if they can't.
fn why_not_room(used: Option<(usize, usize)>, n: usize) -> Option<String> {
    let (have, cap) = used?;
    if have + n <= cap {
        None
    } else if have >= cap {
        Some(format!(
            "{have} of {cap} ordered ground vehicles are in the field: disband some first"
        ))
    } else {
        Some(format!(
            "that is {n} vehicles, and there is room for {} more: {have} of {cap} ordered ground vehicles are in the field",
            cap - have
        ))
    }
}

/// Everything `side` can order now, for the command map.
pub(super) fn catalog(ctx: &Context, side: Side) -> Vec<OrderOption> {
    let mut out = vec![];
    if let Some(actions) = ctx.db.ephemeral.cfg.actions.get(&side) {
        for (name, action) in actions {
            let Some((category, target, detail)) = meta(&action.kind) else { continue };
            let breakdown = action_lines(ctx, side, name.as_str(), action);
            let cost = prices::total(&breakdown, 1);
            out.push(OrderOption {
                key: format!("action:{name}"),
                label: name.to_string(),
                category: category.into(),
                target,
                cost,
                detail: detail.into(),
                why_not: why_not_cost(ctx, side, cost),
                breakdown,
            });
        }
    }
    let used = ordered_use(ctx, side);
    let sizes = ctx.idx.vehicle_group_sizes(side);
    let types = ctx.idx.vehicle_group_types(side);
    if let Some(deps) = ctx.db.ephemeral.cfg.deployables.get(&side) {
        for d in deps {
            if !d.kind.is_group() {
                continue;
            }
            let name = d.path.join(" / ");
            let breakdown = deploy_lines(ctx, &types, d);
            let cost = prices::total(&breakdown, 1);
            let out_now = deployed_count(ctx, side, &d.path);
            let mut why = why_not_cost(ctx, side, cost);
            if d.limit > 0 && out_now >= d.limit as usize && why.is_empty() {
                why = format!("{out_now} of {} already deployed", d.limit);
            }
            if why.is_empty()
                && let Some(full) = why_not_room(used, vehicles_per_copy(&sizes, d))
            {
                why = full;
            }
            out.push(OrderOption {
                key: format!("deploy:{name}"),
                label: d.path.last().map(|s| s.to_string()).unwrap_or_else(|| name.clone()),
                category: d.path.first().map(|s| s.to_string()).unwrap_or_else(|| "Ground".into()),
                target: OrderTarget::Land,
                cost,
                detail: format!(
                    "drives out from our nearest base, by road, to the point (within {:.0} km of a base)",
                    ctx.db.ephemeral.cfg.command.deploy_range_m / 1000.
                ),
                why_not: why,
                breakdown,
            });
        }
    }
    if let (Some(gw), Some(deps)) =
        (purchase_cfg(ctx), ctx.db.ephemeral.cfg.deployables.get(&side))
    {
        let p = &gw.purchase;
        let in_field = ctx.db.formations().filter(|f| f.side == side).count();
        for d in deps.iter() {
            let size = copy_size(&sizes, d);
            if !purchasable(p, d, size) {
                continue;
            }
            let name = d.path.join(" / ");
            let short =
                d.path.last().map(|s| s.to_string()).unwrap_or_else(|| name.clone());
            // a listed platoon or battery says what one copy is
            let label = match size {
                Some(n) if n > 1 => format!("{short} ({n} vehicles each)"),
                _ => short,
            };
            let breakdown = formation_lines(ctx, &types, p, d);
            // one copy: the shop multiplies by the count and adds the fee
            let cost = copy_part(&breakdown);
            let mut why =
                why_not_cost(ctx, side, prices::total(&breakdown, p.min_count.max(1)));
            if in_field >= gw.max_formations_per_side as usize && why.is_empty() {
                why = format!(
                    "{in_field} of {} formations already in the field",
                    gw.max_formations_per_side
                );
            }
            if why.is_empty()
                && let Some(full) = why_not_room(
                    used,
                    p.min_count.max(1) as usize * vehicles_per_copy(&sizes, d),
                )
            {
                why = full;
            }
            out.push(OrderOption {
                key: format!("formation:{name}"),
                label,
                category: "Formations".into(),
                target: OrderTarget::Land,
                cost,
                detail: format!(
                    "{}-{} of them set out together from our nearest base, as one formation, along the route you draw",
                    p.min_count.max(1),
                    p.max_count.max(p.min_count.max(1))
                ),
                why_not: why,
                breakdown,
            });
        }
    }
    let events = ctx.db.ephemeral.cfg.campaign_events.is_some();
    if events {
        if let Some(cost) = crate::hq::cost_of(ctx, OpKind::Ambush) {
            out.push(OrderOption {
                key: "op:ambush".into(),
                label: "Ambush convoy".into(),
                category: "Ground".into(),
                target: OrderTarget::Point,
                cost,
                detail: "a force drives out from our nearest base to cut off the enemy convoy nearest the point".into(),
                why_not: why_not_cost(ctx, side, cost),
                breakdown: vec![op_line("Ambush convoy", "the HQ's ambush", cost)],
            });
        }
        if let Some(cost) = crate::hq::cost_of(ctx, OpKind::MissileStrike) {
            let have = missile_groups(ctx, side).len();
            let mut why = why_not_cost(ctx, side, cost);
            if have == 0 && why.is_empty() {
                why = "we have no missile launchers deployed".into();
            }
            out.push(OrderOption {
                key: "op:missile".into(),
                label: "Missile strike".into(),
                category: "Fires".into(),
                target: OrderTarget::Point,
                cost,
                detail: "our deployed missile launchers in range fire on the point"
                    .into(),
                why_not: why,
                breakdown: vec![op_line(
                    "Missile strike",
                    "the HQ's missile strike",
                    cost,
                )],
            });
        }
    }
    let h = &ctx.db.ephemeral.cfg.command.hunters;
    let types = match side {
        Side::Red => &h.red,
        _ => &h.blue,
    };
    if !types.is_empty() && has_harbour(ctx, side) {
        let cost = scaled(ctx, h.cost);
        let at_sea = ctx.hunters.list.iter().filter(|x| x.side == side).count();
        let mut why = why_not_cost(ctx, side, cost);
        if at_sea >= h.max_per_side as usize && why.is_empty() {
            why = format!("{at_sea} hunter groups already at sea");
        }
        let label =
            if side == Side::Red { "Submarine hunt" } else { "Surface action group" };
        out.push(OrderOption {
            key: "op:hunt".into(),
            label: label.into(),
            category: "Naval".into(),
            target: OrderTarget::Sea,
            cost,
            detail: format!(
                "{} sail out from our nearest naval base or carrier group and attack the enemy ships they find there",
                types.join(", ")
            ),
            why_not: why,
            breakdown: vec![PriceLine {
                label: format!("{label} ({})", types.join(", ")),
                basis: format!("{} x {}", h.cost, fmt_scale(crate::hq::cost_scale(ctx))),
                count: 1,
                each: cost,
                per_order: true,
            }],
        });
    }
    out
}

/// The ground war's config when it sells formations.
fn purchase_cfg(ctx: &Context) -> Option<&GroundWarCfg> {
    ctx.db.ephemeral.cfg.ground_war.as_ref().filter(|c| c.enabled && c.purchase.enabled)
}

/// Can `d` be bought as a formation? A radar or a GCI station is no
/// manoeuvre force; drivability is checked against the template when ordered.
/// `size` is how many vehicles one copy of its template is (None: the
/// mission has no such vehicle group). With no list in the config only
/// single-vehicle deployables are sold, so "6" in the shop is six vehicles:
/// six copies of a seven-vehicle platoon came out as 42 (Levant, 12 November
/// 2026), and of a Hawk battery as 72. A campaign that wants whole platoons
/// or batteries in a formation lists them in `purchase.deployables`.
fn purchasable(p: &PurchasedFormationCfg, d: &Deployable, size: Option<usize>) -> bool {
    d.kind.is_group()
        && d.ewr.is_none()
        && d.gci.is_none()
        && size.is_some_and(|n| n > 0)
        && if p.deployables.is_empty() {
            size == Some(1)
        } else {
            let name = d.path.join(" / ");
            p.deployables.iter().any(|n| n.as_str() == name)
        }
}

/// Vehicles in one copy of `d`'s template, from `sizes`
/// (`MizIndex::vehicle_group_sizes` for `d`'s side).
fn copy_size(sizes: &FxHashMap<dcso3::String, usize>, d: &Deployable) -> Option<usize> {
    match &d.kind {
        DeployableKind::Group { template } => sizes.get(template).copied(),
        _ => None,
    }
}

/// The price list for `side`: the scale and where it comes from, the fees,
/// every class and every vehicle type the side can deploy, buy or drop.
pub(super) fn price_sheet(ctx: &Context, side: Side) -> PriceSheet {
    let cfg = &ctx.db.ephemeral.cfg;
    let p = &cfg.command.prices;
    let scale = crate::hq::cost_scale(ctx);
    let tags = &cfg.unit_classification;
    let sc = cfg.smart_commander.as_ref();
    let income = sc.and_then(|s| {
        crate::hq::treasury::income_per_hour(
            s.treasury_income_amount,
            s.treasury_income_period_secs,
        )
    });
    let cost_scale = sc
        .and_then(|s| s.hq.as_ref())
        .filter(|h| h.enabled)
        .map_or(1., |h| h.cost_scale.max(0.));
    let classes = prices::PriceClass::ALL
        .iter()
        .map(|c| {
            let multiple = c.multiple(&p.classes);
            PriceClassRow {
                key: c.key().into(),
                label: c.label().into(),
                multiple,
                each: prices::scale(p.baseline.max(0) as f64 * multiple.max(0.), scale),
            }
        })
        .collect();
    // every vehicle type, and what it comes in
    let types = ctx.idx.vehicle_group_types(side);
    let mut used: std::collections::BTreeMap<String, Vec<String>> = Default::default();
    let mut note = |template: &str, what: String| {
        for t in template_types(&types, template) {
            let e = used.entry(t.to_string()).or_default();
            if !e.contains(&what) {
                e.push(what.clone());
            }
        }
    };
    for d in cfg.deployables.get(&side).into_iter().flatten() {
        if let DeployableKind::Group { template } = &d.kind {
            note(template.as_str(), d.path.join(" / "));
        }
    }
    for t in cfg.troops.get(&side).into_iter().flatten() {
        note(t.template.as_str(), format!("Troops / {}", t.name));
    }
    let mut vehicles: Vec<VehiclePrice> = used
        .into_iter()
        .map(|(typ, used_in)| {
            let (each, class) = prices::vehicle(p, tags, &typ, scale);
            let fixed = p.units.contains_key(&typ);
            let class_key = if fixed {
                String::new()
            } else {
                prices::class_of(tags, &typ).key().into()
            };
            VehiclePrice { typ, class, class_key, each, fixed, used_in }
        })
        .collect();
    vehicles.sort_by(|a, b| b.each.cmp(&a.each).then_with(|| a.typ.cmp(&b.typ)));
    PriceSheet {
        enabled: p.enabled,
        scale,
        cost_scale,
        income_per_hour: income,
        baseline_each: prices::scale(p.baseline.max(0) as f64, scale),
        deploy_fee: prices::scale(p.deploy_fee.max(0) as f64, scale),
        formation_fee: prices::scale(p.formation_fee.max(0) as f64, scale),
        classes,
        vehicles,
        settings: p.clone(),
    }
}

/// `command.prices`, when it is on.
fn price_cfg(ctx: &Context) -> Option<&PricesCfg> {
    let p = &ctx.db.ephemeral.cfg.command.prices;
    p.enabled.then_some(p)
}

fn fmt_scale(f: f64) -> String {
    if f.fract() == 0. { format!("{f:.0}") } else { format!("{f:.2}") }
}

/// An operation priced as the HQ prices it, as one line.
fn op_line(label: &str, basis: &str, each: i64) -> PriceLine {
    PriceLine {
        label: label.into(),
        basis: basis.into(),
        count: 1,
        each,
        per_order: true,
    }
}

/// The DCS types in `template`, one per vehicle.
fn template_types<'a>(
    types: &'a FxHashMap<dcso3::String, Vec<dcso3::String>>,
    template: &str,
) -> &'a [dcso3::String] {
    types.get(template).map(|v| v.as_slice()).unwrap_or(&[])
}

/// The vehicles of `template`, itemised (`command.prices` on). A template
/// the mission doesn't have is one vehicle of class "other" named `what`.
fn vehicle_lines(
    ctx: &Context,
    p: &PricesCfg,
    types: &FxHashMap<dcso3::String, Vec<dcso3::String>>,
    template: &str,
    what: &str,
) -> Vec<PriceLine> {
    let scale = crate::hq::cost_scale(ctx);
    let classes = &ctx.db.ephemeral.cfg.unit_classification;
    let tys = template_types(types, template);
    if tys.is_empty() {
        let (each, basis) = prices::vehicle(p, classes, what, scale);
        return vec![PriceLine {
            label: what.into(),
            basis,
            count: 1,
            each,
            per_order: false,
        }];
    }
    prices::vehicles(p, classes, tys, scale)
}

/// One copy of `d`, itemised, each line times `factor`. With prices off,
/// the old single line: the deployable's player-points cost, at least 10.
fn copy_lines(
    ctx: &Context,
    types: &FxHashMap<dcso3::String, Vec<dcso3::String>>,
    d: &Deployable,
    factor: f64,
) -> Vec<PriceLine> {
    let what = d.path.last().map(|s| s.as_str()).unwrap_or("deployable");
    let factor = factor.max(0.);
    let mut lines = match (price_cfg(ctx), &d.kind) {
        (Some(p), DeployableKind::Group { template }) => {
            vehicle_lines(ctx, p, types, template.as_str(), what)
        }
        _ => vec![PriceLine {
            label: what.into(),
            basis: "points".into(),
            count: 1,
            each: scaled(ctx, (d.cost as i64).max(10)),
            per_order: false,
        }],
    };
    if factor != 1. {
        for l in &mut lines {
            l.each = (l.each as f64 * factor).round() as i64;
            l.basis = format!("{} x {factor}", l.basis);
        }
    }
    lines
}

/// A road deployment of `d`: its vehicles and the deployment fee.
fn deploy_lines(
    ctx: &Context,
    types: &FxHashMap<dcso3::String, Vec<dcso3::String>>,
    d: &Deployable,
) -> Vec<PriceLine> {
    let mut lines = copy_lines(ctx, types, d, 1.);
    if let Some(p) = price_cfg(ctx) {
        lines.push(prices::fee(
            "deployment fee",
            p.deploy_fee,
            crate::hq::cost_scale(ctx),
        ));
    }
    lines
}

/// One copy of `d` in a bought formation, and the formation fee (paid once
/// per order, `per_order`).
fn formation_lines(
    ctx: &Context,
    types: &FxHashMap<dcso3::String, Vec<dcso3::String>>,
    fp: &PurchasedFormationCfg,
    d: &Deployable,
) -> Vec<PriceLine> {
    let mut lines = copy_lines(ctx, types, d, fp.cost_factor);
    if let Some(p) = price_cfg(ctx) {
        lines.push(prices::fee(
            "formation fee",
            p.formation_fee,
            crate::hq::cost_scale(ctx),
        ));
    }
    lines
}

/// What one copy costs, without the once-per-order lines.
fn copy_part(lines: &[PriceLine]) -> i64 {
    lines.iter().filter(|l| !l.per_order).map(|l| l.each * l.count as i64).sum()
}

/// The HQ operation an action is the same thing as, for its price.
fn op_for(kind: &ActionKind) -> Option<OpKind> {
    Some(match kind {
        ActionKind::Fighters(_) => OpKind::Cap,
        ActionKind::Attackers(_) => OpKind::Strike,
        ActionKind::Sead(_) => OpKind::Sead,
        ActionKind::Bomber(_) => OpKind::Bomber,
        ActionKind::Awacs(_) => OpKind::Awacs,
        ActionKind::Tanker(_) => OpKind::Tanker,
        ActionKind::Recon(_) | ActionKind::Drone(_) => OpKind::Recon,
        ActionKind::Artillery(_) => OpKind::Artillery,
        ActionKind::CruiseMissileSpawn(_) => OpKind::MissileStrike,
        ActionKind::NavalCruiseMissileStrike(_) => OpKind::NavalStrike,
        ActionKind::Reinforce(_) => OpKind::Reinforce,
        ActionKind::LogisticsRepair(_) | ActionKind::LogisticsTransfer(_) => {
            OpKind::AirRepair
        }
        ActionKind::Strike(s)
            if matches!(s.mission, bfprotocols::cfg::StrikeMission::AntiShip) =>
        {
            OpKind::AntiShip
        }
        ActionKind::Strike(_) => OpKind::Strike,
        _ => return None,
    })
}

/// What an action costs, itemised. An action the HQ also flies costs what
/// the HQ pays for it. One that drops units (paratroopers, an air-delivered
/// deployable) is its units plus the airlift. Anything else is its own
/// `cost` times `action_factor`. With prices off, its `cost` at the scale.
fn action_lines(
    ctx: &Context,
    side: Side,
    name: &str,
    action: &Action,
) -> Vec<PriceLine> {
    let Some(p) = price_cfg(ctx) else {
        return vec![op_line(name, "action cost", scaled(ctx, action.cost as i64))];
    };
    let cfg = &ctx.db.ephemeral.cfg;
    let types = || ctx.idx.vehicle_group_types(side);
    let airlift = |kind: OpKind| {
        op_line(
            "airlift",
            &format!("the HQ's {}", op_label(kind)),
            crate::hq::op_price(ctx, kind),
        )
    };
    match &action.kind {
        ActionKind::Deployable(c) => {
            let dep = cfg.deployables.get(&side).and_then(|ds| {
                ds.iter().find(|d| {
                    d.path.last().is_some_and(|l| l.as_str() == c.name.as_str())
                        || d.path.join(" / ") == c.name.as_str()
                })
            });
            if let Some(d) = dep {
                let mut lines = copy_lines(ctx, &types(), d, 1.);
                lines.push(airlift(OpKind::HeloSupply));
                return lines;
            }
        }
        ActionKind::Paratrooper(c) => {
            let troop = cfg
                .troops
                .get(&side)
                .and_then(|ts| ts.iter().find(|t| t.name.as_str() == c.name.as_str()));
            if let Some(t) = troop {
                let mut lines =
                    vehicle_lines(ctx, p, &types(), t.template.as_str(), t.name.as_str());
                lines.push(airlift(OpKind::HeloTroops));
                return lines;
            }
        }
        k => {
            if let Some(op) = op_for(k) {
                return vec![op_line(
                    name,
                    &format!("the HQ's {}", op_label(op)),
                    crate::hq::op_price(ctx, op),
                )];
            }
        }
    }
    vec![prices::factored(
        name,
        action.cost as i64,
        p.action_factor,
        crate::hq::cost_scale(ctx),
    )]
}

fn op_label(kind: OpKind) -> &'static str {
    match kind {
        OpKind::Cap => "CAP",
        OpKind::Strike => "strike",
        OpKind::Sead => "SEAD",
        OpKind::Recon => "recon",
        OpKind::Artillery => "artillery mission",
        OpKind::MissileStrike => "missile strike",
        OpKind::Ambush => "ambush",
        OpKind::Convoy => "convoy",
        OpKind::HeloSupply => "helo supply run",
        OpKind::HeloTroops => "helo troop lift",
        OpKind::Reinforce => "reinforcement",
        OpKind::Bomber => "bomber",
        OpKind::Awacs => "AWACS",
        OpKind::Tanker => "tanker",
        OpKind::NavalStrike => "naval strike",
        OpKind::AirRepair => "air repair",
        OpKind::AntiShip => "anti-ship strike",
    }
}

/// The limits on buying a formation, for the picture.
pub(super) fn formation_purchase(ctx: &Context, side: Side) -> Option<FormationPurchase> {
    let gw = purchase_cfg(ctx)?;
    let min = gw.purchase.min_count.max(1);
    Some(FormationPurchase {
        min_count: min,
        max_count: gw.purchase.max_count.max(min),
        in_field: ctx.db.formations().filter(|f| f.side == side).count() as u32,
        max_in_field: gw.max_formations_per_side,
        range_m: ctx.db.ephemeral.cfg.command.deploy_range_m,
    })
}

/// Our nearest base within `deploy_range_m` of `pos` that ground forces can
/// set out from: not under threat, not at sea, not a special SAM site.
fn deploy_base(
    ctx: &Context,
    side: Side,
    pos: Vector2,
    materiel: u32,
) -> Result<(ObjectiveId, Vector2), CompactString> {
    let reach = ctx.db.ephemeral.cfg.command.deploy_range_m;
    ctx.db
        .pick_order_base(side, pos, reach, materiel, |o| {
            !o.threatened()
                && !o.kind().is_carrier_group()
                && !o.kind().is_naval_base()
                && !o.kind().is_special_sam_site()
        })
        .map_err(|e| match e {
            OrderBaseErr::NoneInRange => format_compact!(
                "none of our bases is within {:.0} km of that point",
                reach / 1000.
            ),
            OrderBaseErr::NoMateriel { nearest, have, need } => format_compact!(
                "none of our bases within {:.0} km has the {need} materiel to build it \
                 ({nearest} has {have}): it needs a convoy or supply run first",
                reach / 1000.
            ),
        })
}

fn deployed_count(ctx: &Context, side: Side, path: &[dcso3::String]) -> usize {
    ctx.db
        .deployed()
        .filter(|g| g.side == side)
        .filter(|g| matches!(&g.origin, DeployKind::Deployed { spec, .. } if spec.path.as_slice() == path))
        .count()
}

fn missile_groups(ctx: &Context, side: Side) -> SmallVec<[(GroupId, Vector2); 4]> {
    ctx.db
        .deployed()
        .chain(ctx.db.actions())
        .filter(|g| g.side == side && g.tags.contains(UnitTag::ALCM))
        .filter_map(|g| ctx.db.group_center(&g.id).ok().map(|p| (g.id, p)))
        .collect()
}

fn has_harbour(ctx: &Context, side: Side) -> bool {
    ctx.db.objectives().any(|(_, o)| {
        o.owner() == side && (o.kind().is_naval_base() || o.kind().is_carrier_group())
    })
}

fn wet(lua: MizLua, p: Vector2) -> Result<bool, CompactString> {
    let land = Land::singleton(lua).map_err(err)?;
    Ok(matches!(
        land.get_surface_type(LuaVec2(p)),
        Ok(SurfaceType::Water | SurfaceType::ShallowWater)
    ))
}

fn in_enemy_base(ctx: &Context, side: Side, p: Vector2) -> Option<String> {
    ctx.db
        .objectives()
        .find(|(_, o)| o.owner() != side && o.owner() != Side::Neutral && o.contains(p))
        .map(|(_, o)| o.name.to_string())
}

fn near_airfield(ctx: &Context, side: Side, p: Vector2) -> bool {
    ctx.db.objectives().any(|(_, o)| {
        o.owner() == side && o.is_airbase() && dist(o.pos(), p) <= AIR_REACH_M
    })
}

fn objective_name(ctx: &Context, oid: &ObjectiveId) -> String {
    ctx.db.persisted.objectives.get(oid).map(|o| o.name.to_string()).unwrap_or_default()
}

fn own_base(
    ctx: &Context,
    side: Side,
    id: Option<i64>,
) -> Result<ObjectiveId, CompactString> {
    let id = id.ok_or_else(|| CompactString::from("pick one of our bases"))?;
    let oid = ObjectiveId::from(id);
    match ctx.db.persisted.objectives.get(&oid) {
        Some(o) if o.owner() == side => Ok(oid),
        Some(o) => Err(format_compact!("{} isn't ours", o.name)),
        None => Err("no such base".into()),
    }
}

fn enemy_base(
    ctx: &Context,
    side: Side,
    id: Option<i64>,
) -> Result<ObjectiveId, CompactString> {
    let id = id.ok_or_else(|| CompactString::from("pick an enemy base"))?;
    let oid = ObjectiveId::from(id);
    match ctx.db.persisted.objectives.get(&oid) {
        // Fog of war: a base the enemy keeps off our map can't be aimed at.
        Some(o)
            if o.owner() != side
                && o.owner() != Side::Neutral
                && objective_visible_to(o, side) =>
        {
            Ok(oid)
        }
        Some(o) if o.owner() == side => Err(format_compact!("{} is ours", o.name)),
        _ => Err("no enemy base we know of there".into()),
    }
}

/// Run a configured action through the engine as the side, with its real
/// name (so its limit counts) and no player charged: the caller pays.
/// `owner` (the ordering commander) owns any group it puts on the map.
#[allow(clippy::too_many_arguments)]
fn start(
    lua: MizLua,
    ctx: &mut Context,
    perf: &mut PerfInner,
    side: Side,
    owner: Option<Ucid>,
    name: &str,
    action: Action,
    args: ActionArgs,
) -> Result<(), CompactString> {
    let spctx = SpawnCtx::new(lua).map_err(err)?;
    let cmd = ActionCmd { name: name.into(), action, args };
    ctx.db
        .start_treasury_action(lua, perf, &spctx, &ctx.idx, &ctx.jtac, side, owner, cmd)
        .map_err(err)
}

/// Carry out a catalogue order. Returns what to announce; the caller has
/// checked the commander and the rate limit.
#[allow(clippy::too_many_arguments)]
pub(super) fn order(
    lua: MizLua,
    ctx: &mut Context,
    perf: &mut PerfInner,
    side: Side,
    ucid: Option<Ucid>,
    key: &str,
    at: Option<LatLon>,
    objective: Option<i64>,
    to_objective: Option<i64>,
    now: DateTime<Utc>,
) -> Result<CompactString, CompactString> {
    let point = match at {
        Some(ll) => Some(from_ll(lua, ll)?),
        None => None,
    };
    let need_point =
        || point.ok_or_else(|| CompactString::from("pick a point on the map"));
    if let Some(name) = key.strip_prefix("action:") {
        let action = ctx
            .db
            .ephemeral
            .cfg
            .actions
            .get(&side)
            .and_then(|a| a.get(name))
            .cloned()
            .ok_or_else(|| format_compact!("{side:?} has no action called {name}"))?;
        let Some((_, target, _)) = meta(&action.kind) else {
            return Err("that is ordered from the asset on the map".into());
        };
        let cost = prices::total(&action_lines(ctx, side, name, &action), 1);
        afford(ctx, side, cost)?;
        let air = matches!(
            action.kind,
            ActionKind::Tanker(_)
                | ActionKind::Awacs(_)
                | ActionKind::Fighters(_)
                | ActionKind::Attackers(_)
                | ActionKind::Sead(_)
                | ActionKind::Drone(_)
                | ActionKind::Recon(_)
                | ActionKind::CruiseMissileSpawn(_)
                | ActionKind::Paratrooper(_)
        ) || matches!(&action.kind, ActionKind::Deployable(d) if d.plane.is_some());
        let (args, what) = match (&action.kind, target) {
            (_, OrderTarget::Point | OrderTarget::Land | OrderTarget::Sea) => {
                let pos = need_point()?;
                if target == OrderTarget::Land && wet(lua, pos)? {
                    return Err("that point is in the water".into());
                }
                if air && !near_airfield(ctx, side, pos) {
                    return Err(format_compact!(
                        "none of our airfields is within {:.0} km of that point",
                        AIR_REACH_M / 1000.
                    ));
                }
                if matches!(action.kind, ActionKind::Deployable(_))
                    && let Some(b) = in_enemy_base(ctx, side, pos)
                {
                    return Err(format_compact!("that is inside {b}"));
                }
                let args = match &action.kind {
                    ActionKind::Tanker(c) => {
                        ActionArgs::Tanker(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Awacs(c) => {
                        ActionArgs::Awacs(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Fighters(c) => {
                        ActionArgs::Fighters(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Attackers(c) => {
                        ActionArgs::Attackers(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Sead(c) => {
                        ActionArgs::Sead(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Drone(c) => {
                        ActionArgs::Drone(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Recon(c) => {
                        ActionArgs::Recon(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::CruiseMissileSpawn(c) => {
                        ActionArgs::CruiseMissileSpawn(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Nuke(c) => {
                        ActionArgs::Nuke(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Artillery(c) => {
                        ActionArgs::Artillery(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Paratrooper(c) => {
                        ActionArgs::Paratrooper(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Deployable(c) => {
                        ActionArgs::Deployable(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Strike(c) => {
                        ActionArgs::Strike(WithPos { cfg: c.clone(), pos })
                    }
                    ActionKind::Bomber(c) => {
                        let jtac = ctx
                            .jtac
                            .jtacs()
                            .filter(|j| j.side() == side && j.target().is_some())
                            .map(|j| (j.gid(), dist(j.location().pos, pos)))
                            .filter(|(_, d)| *d <= JTAC_NEAR_M)
                            .min_by(|a, b| a.1.total_cmp(&b.1))
                            .map(|(g, _)| g)
                            .ok_or_else(|| {
                                format_compact!(
                                    "bombers need a JTAC of ours lasing a target within {:.0} km of the point",
                                    JTAC_NEAR_M / 1000.
                                )
                            })?;
                        ActionArgs::Bomber(WithJtac { cfg: c.clone(), jtac })
                    }
                    _ => return Err("that can't be aimed at a point".into()),
                };
                (args, "at the point".to_string())
            }
            (kind, OrderTarget::OwnBase) => {
                let oid = own_base(ctx, side, objective)?;
                let args = match kind {
                    ActionKind::Reinforce(c) => {
                        ActionArgs::Reinforce(WithObj { cfg: c.clone(), oid })
                    }
                    ActionKind::LogisticsRepair(c) => {
                        ActionArgs::LogisticsRepair(WithObj { cfg: c.clone(), oid })
                    }
                    ActionKind::CarrierRepair => {
                        ActionArgs::CarrierRepair(WithObj { cfg: (), oid })
                    }
                    ActionKind::CarrierRespawn => {
                        ActionArgs::CarrierRespawn(WithObj { cfg: (), oid })
                    }
                    _ => return Err("that can't be aimed at a base".into()),
                };
                (args, format!("at {}", objective_name(ctx, &oid)))
            }
            (ActionKind::Strike(c), OrderTarget::EnemyBase) => {
                let oid = enemy_base(ctx, side, objective)?;
                let pos = ctx
                    .db
                    .objective(&oid)
                    .map(|o| o.pos())
                    .map_err(|e| format_compact!("{e}"))?;
                (
                    ActionArgs::Strike(WithPos { cfg: c.clone(), pos }),
                    format!("on {}", objective_name(ctx, &oid)),
                )
            }
            (ActionKind::NavalCruiseMissileStrike(c), OrderTarget::EnemyBase) => {
                let oid = enemy_base(ctx, side, objective)?;
                (
                    ActionArgs::NavalCruiseMissileStrike(WithObj { cfg: c.clone(), oid }),
                    format!("on {}", objective_name(ctx, &oid)),
                )
            }
            (ActionKind::LogisticsTransfer(c), OrderTarget::Transfer) => {
                let from = own_base(ctx, side, objective)?;
                let to = own_base(ctx, side, to_objective)?;
                if from == to {
                    return Err("pick two different bases".into());
                }
                (
                    ActionArgs::LogisticsTransfer(WithFromTo {
                        cfg: c.clone(),
                        from,
                        to,
                    }),
                    format!(
                        "from {} to {}",
                        objective_name(ctx, &from),
                        objective_name(ctx, &to)
                    ),
                )
            }
            _ => return Err("that order needs a different target".into()),
        };
        start(lua, ctx, perf, side, ucid, name, action, args)?;
        pay(ctx, side, cost);
        return Ok(format_compact!("{name} {what} ({cost} from the treasury)"));
    }
    if let Some(name) = key.strip_prefix("deploy:") {
        return deploy(lua, ctx, side, ucid, name, need_point()?);
    }
    match key {
        "op:ambush" => {
            let pos = need_point()?;
            let cost = crate::hq::cost_of(ctx, OpKind::Ambush)
                .ok_or("this server has no theatre HQ to pay for that")?;
            afford(ctx, side, cost)?;
            let ecfg = ctx
                .db
                .ephemeral
                .cfg
                .campaign_events
                .clone()
                .ok_or_else(|| CompactString::from("campaign events are off"))?;
            let cands = ctx.event_scheduler.build_candidates(&ctx.db);
            let (mut msgs, mut effects) = (vec![], vec![]);
            let ok = ctx.event_scheduler.spawn_convoy_ambush(
                &ctx.db,
                &ecfg,
                now,
                side,
                &cands,
                &mut msgs,
                &mut effects,
                Some(pos),
            );
            ctx.event_scheduler.pending_effects.extend(effects);
            if !ok {
                return Err(
                    "no enemy convoy we can get ahead of within 20 km of that point"
                        .into(),
                );
            }
            pay(ctx, side, cost);
            Ok(format_compact!(
                "ambush force on its way to the convoy ({cost} from the treasury)"
            ))
        }
        "op:missile" => {
            let pos = need_point()?;
            let cost = crate::hq::cost_of(ctx, OpKind::MissileStrike)
                .ok_or("this server has no theatre HQ to pay for that")?;
            afford(ctx, side, cost)?;
            let ecfg = ctx
                .db
                .ephemeral
                .cfg
                .campaign_events
                .clone()
                .ok_or_else(|| CompactString::from("campaign events are off"))?;
            let range = ctx.db.ephemeral.cfg.alcm_mission_range as f64;
            let shooters: SmallVec<[GroupId; 4]> = missile_groups(ctx, side)
                .into_iter()
                .filter(|(_, p)| dist(*p, pos) <= range)
                .map(|(g, _)| g)
                .collect();
            if shooters.is_empty() {
                return Err(format_compact!(
                    "no launcher of ours within {:.0} km of the point",
                    range / 1000.
                ));
            }
            let n = shooters.len();
            let mut msgs = vec![];
            ctx.event_scheduler.spawn_missile_strike_event(
                &ecfg,
                now,
                side,
                shooters,
                pos,
                "the commander's target".into(),
                &mut msgs,
            );
            for m in msgs {
                ctx.db.ephemeral.msgs().panel_to_all(15, false, m);
            }
            pay(ctx, side, cost);
            Ok(format_compact!("{n} launcher(s) firing ({cost} from the treasury)"))
        }
        "op:hunt" => hunt(lua, ctx, side, need_point()?, now),
        _ => Err(format_compact!("no such order: {key}")),
    }
}

/// A deployment by road: the units are put together at our nearest base in
/// range and drive to the point, where they set up. On the way they are a
/// convoy anyone can find and kill.
fn deploy(
    lua: MizLua,
    ctx: &mut Context,
    side: Side,
    ucid: Option<Ucid>,
    name: &str,
    pos: Vector2,
) -> Result<CompactString, CompactString> {
    let spec = ctx
        .db
        .ephemeral
        .cfg
        .deployables
        .get(&side)
        .and_then(|d| d.iter().find(|d| d.path.join(" / ") == name))
        .cloned()
        .ok_or_else(|| format_compact!("{side:?} has no deployable called {name}"))?;
    let DeployableKind::Group { template } = &spec.kind else {
        return Err("bases are built by their crates, not ordered".into());
    };
    let template = template.clone();
    let cost =
        prices::total(&deploy_lines(ctx, &ctx.idx.vehicle_group_types(side), &spec), 1);
    afford(ctx, side, cost)?;
    if spec.limit > 0 && deployed_count(ctx, side, &spec.path) >= spec.limit as usize {
        return Err(format_compact!("all {} allowed are already deployed", spec.limit));
    }
    let n = vehicles_per_copy(&ctx.idx.vehicle_group_sizes(side), &spec);
    if let Some(full) = why_not_room(ordered_use(ctx, side), n) {
        return Err(full.into());
    }
    if wet(lua, pos)? {
        return Err("that point is in the water".into());
    }
    if let Some(b) = in_enemy_base(ctx, side, pos) {
        return Err(format_compact!("that is inside {b}"));
    }
    let materiel = ctx.db.order_materiel(1);
    let (from, from_pos) = deploy_base(ctx, side, pos, materiel)?;
    // A deploy order takes about a second on the DCS thread ("admin command
    // took 944 ms", even for a 2 km drive). Time the two suspects so the log
    // says which one it is.
    let t_route = std::time::Instant::now();
    let plan = ctx
        .db
        .plan_drive(lua, from_pos, pos, true)
        .ok_or_else(|| CompactString::from("no way to drive there"))?;
    let route_ms = t_route.elapsed().as_millis();
    let t_queue = std::time::Instant::now();
    let spctx = SpawnCtx::new(lua).map_err(err)?;
    // Owned by the commander who ordered it, so they can -delete it and are
    // credited for what it does. The treasury paid, not them, so
    // cost_fraction 0 means a -delete refunds them nothing, and `ordered`
    // lets any commander of the side disband it.
    let origin = DeployKind::Deployed {
        player: ucid.unwrap_or_default(),
        moved_by: None,
        spec: spec.clone(),
        cost_fraction: 0.0,
        origin: None,
        jtac: None,
        ordered: true,
    };
    ctx.db
        .queue_drive(
            &spctx,
            &ctx.idx,
            side,
            origin,
            &template,
            &plan,
            DEPLOY_MPS,
            BitFlags::empty(),
        )
        .map_err(err)?;
    let queue_ms = t_queue.elapsed().as_millis();
    ctx.db.spend_order_materiel(from, materiel);
    pay(ctx, side, cost);
    let from_name = objective_name(ctx, &from);
    info!(
        "command: {side:?} deploying {name} from {from_name}, {:.1} km by {} \
         (route {route_ms} ms, queue {queue_ms} ms)",
        plan.route_m / 1000.,
        if plan.by_road { "road" } else { "cross country" }
    );
    Ok(format_compact!(
        "{} leaving {from_name}, {:.0} km {} ({cost} from the treasury)",
        spec.path.last().map(|s| s.as_str()).unwrap_or(name),
        plan.route_m / 1000.,
        if plan.by_road { "by road" } else { "across country" }
    ))
}

/// A purchased formation: `count` copies of a deployable's template, built
/// at our nearest base to the start of the route and sent along it as one
/// formation (`Db::buy_formation`), paid from the treasury.
#[allow(clippy::too_many_arguments)]
pub(super) fn buy_formation(
    lua: MizLua,
    ctx: &mut Context,
    side: Side,
    ucid: Option<Ucid>,
    key: &str,
    count: u32,
    to: LatLon,
    via: &[LatLon],
    now: DateTime<Utc>,
) -> Result<CompactString, CompactString> {
    let gw = purchase_cfg(ctx)
        .ok_or_else(|| CompactString::from("this server doesn't sell formations"))?;
    let p = gw.purchase.clone();
    let name = key
        .strip_prefix("formation:")
        .ok_or_else(|| format_compact!("no such formation: {key}"))?;
    let spec = ctx
        .db
        .ephemeral
        .cfg
        .deployables
        .get(&side)
        .and_then(|d| d.iter().find(|d| d.path.join(" / ") == name))
        .filter(|d| purchasable(&p, d, copy_size(&ctx.idx.vehicle_group_sizes(side), d)))
        .cloned()
        .ok_or_else(|| format_compact!("{side:?} can't buy {name} as a formation"))?;
    let DeployableKind::Group { template } = &spec.kind else {
        return Err("bases are built by their crates, not ordered".into());
    };
    let (min, max) = (p.min_count.max(1), p.max_count.max(p.min_count.max(1)));
    if count < min || count > max {
        return Err(format_compact!("a formation is {min} to {max} of them"));
    }
    let lines = formation_lines(ctx, &ctx.idx.vehicle_group_types(side), &p, &spec);
    let cost = prices::total(&lines, count);
    afford(ctx, side, cost)?;
    let n = count as usize * vehicles_per_copy(&ctx.idx.vehicle_group_sizes(side), &spec);
    if let Some(full) = why_not_room(ordered_use(ctx, side), n) {
        return Err(full.into());
    }
    let to = from_ll(lua, to)?;
    let mut wps = Vec::with_capacity(via.len());
    for ll in via {
        wps.push(from_ll(lua, *ll)?);
    }
    let first = wps.first().copied().unwrap_or(to);
    let materiel = ctx.db.order_materiel(count);
    let (from, _) = deploy_base(ctx, side, first, materiel)?;
    let (_, what) = ctx
        .db
        .buy_formation(
            &mut ctx.groundwar.rt,
            lua,
            &ctx.idx,
            side,
            from,
            &spec,
            template,
            count,
            to,
            &wps,
            ucid,
            now,
        )
        .map_err(err)?;
    ctx.db.spend_order_materiel(from, materiel);
    pay(ctx, side, cost);
    if let Some(u) = ucid {
        ctx.groundwar.last_order.insert(u, now);
    }
    info!("command: {side:?} bought {count} x {name} at {}", objective_name(ctx, &from));
    Ok(format_compact!("{what} ({cost} from the treasury)"))
}

/// A naval hunter group at sea: real DCS ships, outside the campaign db.
#[derive(Debug, Clone)]
pub(crate) struct Hunter {
    id: u32,
    side: Side,
    name: String,
    home: Vector2,
    target: Vector2,
    until: DateTime<Utc>,
    going_home: bool,
    speed: f64,
    label: String,
    lookout: sea::Lookout,
}

#[derive(Debug, Default)]
pub(crate) struct Hunters {
    pub(crate) list: Vec<Hunter>,
    seq: u32,
    last_tick: Option<DateTime<Utc>>,
}

/// The room a group of `n` hunters needs: they sail 600 m apart, one astern of
/// the other.
fn hunter_room(n: usize) -> f64 {
    sea::SHIP_ROOM_M + n.saturating_sub(1) as f64 * HUNTER_GAP_M
}

/// Sail hunter group `name` from where it is to `to`, round any land. Returns
/// where that takes it.
fn sail(
    lua: MizLua,
    name: &str,
    from: Vector2,
    to: Vector2,
    speed: f64,
) -> anyhow::Result<Vector2> {
    let group = Group::get_by_name(lua, name)?;
    let con = group.get_controller()?;
    con.set_option(AiOption::Naval(NavalOption::Roe(GroundRoe::WeaponFree)))?;
    let room = hunter_room(group.get_units()?.into_iter().count());
    let path = sea::route(lua, from, to, room)
        .ok_or_else(|| anyhow::anyhow!("there is no way there by sea"))?;
    con.set_task(sea::sail_task(&path, speed))?;
    Ok(path.last().copied().unwrap_or(to))
}

/// Group and unit name prefix of the ships a surface action group or a
/// submarine hunt sends out. They live outside the campaign db, so the birth
/// handler leaves them alone (`modern_war::is_unmanaged`): taken for empty
/// dynamic slots, they were destroyed the moment they spawned and the order
/// reported "has been lost" straight away.
pub(crate) const HUNTER_PREFIX: &str = "HUNTER ";
/// Metres between the ships of a group.
const HUNTER_GAP_M: f64 = 600.;
/// The shortest voyage worth sending hunters on.
const HUNTER_MIN_M: f64 = 2_000.;

fn spawn_hunter(
    lua: MizLua,
    side: Side,
    name: &str,
    types: &[String],
    path: &[Vector2],
    speed: f64,
) -> anyhow::Result<()> {
    let [at, _, ..] = path else { anyhow::bail!("nowhere to sail") };
    let at = *at;
    let l = lua.inner();
    let pts = l.create_table()?;
    for (i, p) in sea::points(path, speed).into_iter().enumerate() {
        pts.raw_set(i + 1, p)?;
    }
    let route = l.create_table()?;
    route.raw_set("points", pts)?;
    let units = l.create_table()?;
    let dir = sea::sets_out(path);
    let heading = dir.y.atan2(dir.x);
    let across = Vector2::new(-dir.y, dir.x);
    for (i, typ) in types.iter().enumerate() {
        // Line astern, a little to the right: DCS locks a group up that has
        // a ship level with its lead or ahead (`sea::astern`).
        let p = at - dir * (i as f64 * HUNTER_GAP_M) + across * (i as f64 * 200.);
        let unit = l.create_table()?;
        unit.raw_set("name", format_compact!("{name}-{}", i + 1).as_str())?;
        unit.raw_set("type", typ.as_str())?;
        unit.raw_set("x", p.x)?;
        unit.raw_set("y", p.y)?;
        unit.raw_set("heading", heading)?;
        unit.raw_set("skill", "Excellent")?;
        units.raw_set(i + 1, unit)?;
    }
    let group = l.create_table()?;
    group.raw_set("name", name)?;
    group.raw_set("route", route)?;
    group.raw_set("units", units)?;
    let group = miz::Group::from_lua(Value::Table(group), l)?;
    let country = match side {
        Side::Blue => Country::CJTF_BLUE,
        _ => Country::CJTF_RED,
    };
    Coalition::singleton(lua)?.add_group(country, GroupCategory::Ship, group)?;
    Ok(())
}

pub(crate) fn hunt(
    lua: MizLua,
    ctx: &mut Context,
    side: Side,
    to: Vector2,
    now: DateTime<Utc>,
) -> Result<CompactString, CompactString> {
    let h = ctx.db.ephemeral.cfg.command.hunters.clone();
    let types = match side {
        Side::Red => h.red.clone(),
        _ => h.blue.clone(),
    };
    if types.is_empty() {
        return Err("this side has no hunter ships configured".into());
    }
    let at_sea = ctx.hunters.list.iter().filter(|x| x.side == side).count();
    if at_sea >= h.max_per_side as usize {
        return Err(format_compact!("{at_sea} hunter groups are already at sea"));
    }
    let cost = scaled(ctx, h.cost);
    afford(ctx, side, cost)?;
    let land = Land::singleton(lua).map_err(err)?;
    if !matches!(land.get_surface_type(LuaVec2(to)), Ok(SurfaceType::Water)) {
        return Err("pick a point in open water".into());
    }
    // Sail from the nearest naval base or carrier group in range.
    let mut homes: Vec<(String, Vector2, f64)> = ctx
        .db
        .objectives()
        .filter(|(_, o)| {
            o.owner() == side && (o.kind().is_naval_base() || o.kind().is_carrier_group())
        })
        .map(|(_, o)| (o.name.to_string(), o.pos(), dist(o.pos(), to)))
        .filter(|(_, _, d)| *d <= h.range_m)
        .collect();
    homes.sort_by(|a, b| a.2.total_cmp(&b.2));
    let Some((home_name, home, _)) = homes.into_iter().next() else {
        return Err(format_compact!(
            "no naval base or carrier group of ours within {:.0} km",
            h.range_m / 1000.
        ));
    };
    let room = hunter_room(types.len());
    let start = sea::put_to_sea(lua, home, room)
        .ok_or_else(|| format_compact!("no open water near {home_name} to sail from"))?;
    let path = sea::route(lua, start, to, room).ok_or_else(|| {
        format_compact!("there is no way by sea from {home_name} to that point")
    })?;
    if sea::length(&path) < HUNTER_MIN_M {
        return Err(format_compact!(
            "that point is right outside {home_name}: pick one farther out"
        ));
    }
    let to = path.last().copied().unwrap_or(to);
    ctx.hunters.seq += 1;
    let id = ctx.hunters.seq;
    let name = format!("{HUNTER_PREFIX}{side:?} {id}");
    let speed = h.speed_kts.max(5.) * KTS;
    spawn_hunter(lua, side, &name, &types, &path, speed).map_err(err)?;
    let label = if side == Side::Red {
        format!("Submarine group {id}")
    } else {
        format!("Surface action group {id}")
    };
    ctx.hunters.list.push(Hunter {
        id,
        side,
        name: name.clone(),
        home: start,
        target: to,
        until: now + Duration::seconds(h.lifetime_secs as i64),
        going_home: false,
        speed,
        label: label.clone(),
        lookout: sea::Lookout::default(),
    });
    pay(ctx, side, cost);
    info!("command: {side:?} {label} ({}) sailing from {home_name}", types.join(", "));
    Ok(format_compact!(
        "{label} sailing from {home_name}, {:.0} km at {:.0} kts ({cost} from the treasury)",
        sea::length(&path) / 1000.,
        h.speed_kts
    ))
}

fn lead_pos(lua: MizLua, name: &str) -> Option<Vector2> {
    let g = Group::get_by_name(lua, name).ok()?;
    let u = g.get_units().ok()?.into_iter().filter_map(|u| u.ok()).next()?;
    let p = u.get_point().ok()?;
    Some(Vector2::new(p.x, p.z))
}

/// Keep the hunter groups honest: forget the sunk, bring the old home.
pub(crate) fn tick_hunters(lua: MizLua, ctx: &mut Context, now: DateTime<Utc>) {
    if ctx.hunters.last_tick.is_some_and(|t| now - t < Duration::seconds(20)) {
        return;
    }
    ctx.hunters.last_tick = Some(now);
    let mut gone: SmallVec<[usize; 4]> = SmallVec::new();
    for (i, h) in ctx.hunters.list.iter_mut().enumerate() {
        let Some(pos) = lead_pos(lua, &h.name) else {
            info!("command: {:?} {} lost", h.side, h.label);
            ctx.groundwar.rt.event(
                h.side,
                "destroyed",
                format_compact!("{} has been lost", h.label),
                None,
                None,
                now,
            );
            ctx.db.ephemeral.msgs().panel_to_side(
                15,
                false,
                h.side,
                format_compact!("COMMAND: {} has been lost.", h.label),
            );
            gone.push(i);
            continue;
        };
        if !h.going_home && now >= h.until {
            h.going_home = true;
            h.lookout.clear();
            if let Err(e) = sail(lua, &h.name, pos, h.home, h.speed) {
                warn!("command: {} heading home: {e:?}", h.label);
            }
        }
        let to = if h.going_home { h.home } else { h.target };
        if dist(pos, to) < 3_000. {
            h.lookout.clear();
        } else if let Some(times) = h.lookout.stuck(pos, now) {
            info!(
                "command: {} has stopped {:.0} km short at ({:.0}, {:.0})",
                h.label,
                dist(pos, to) / 1000.,
                pos.x,
                pos.y
            );
            if times > 3 && h.going_home {
                // aground on the way in: nothing more to be had from it
                if let Ok(g) = Group::get_by_name(lua, &h.name) {
                    let _ = g.destroy();
                }
                gone.push(i);
                continue;
            }
            if let Err(e) = sail(lua, &h.name, pos, to, h.speed) {
                warn!("command: {}: no new course: {e:?}", h.label);
            }
        }
        if h.going_home && dist(pos, h.home) < 3_000. {
            if let Ok(g) = Group::get_by_name(lua, &h.name) {
                let _ = g.destroy();
            }
            gone.push(i);
        }
    }
    for i in gone.into_iter().rev() {
        ctx.hunters.list.remove(i);
    }
}

/// Send a hunter group somewhere else (the command map's Sail on one).
pub(super) fn retask_hunter(
    lua: MizLua,
    ctx: &mut Context,
    side: Side,
    id: u32,
    to: Vector2,
) -> Result<CompactString, CompactString> {
    let h = ctx
        .hunters
        .list
        .iter_mut()
        .find(|h| h.id == id && h.side == side)
        .ok_or_else(|| CompactString::from("no such hunter group"))?;
    let pos = lead_pos(lua, &h.name)
        .ok_or_else(|| CompactString::from("that group has been lost"))?;
    h.target = sail(lua, &h.name, pos, to, h.speed).map_err(err)?;
    h.lookout.clear();
    h.going_home = false;
    Ok(format_compact!("{} heading for the new point", h.label))
}

/// Hunter groups as command-map assets. Ids are negative: they aren't
/// campaign groups.
pub(super) fn hunter_assets(
    lua: MizLua,
    ctx: &Context,
    side: Side,
    coord: Option<&Coord>,
) -> Vec<Asset> {
    ctx.hunters
        .list
        .iter()
        .filter(|h| h.side == side)
        .filter_map(|h| {
            let g = Group::get_by_name(lua, &h.name).ok()?;
            let mut units = vec![];
            let mut lead: Option<(Vector2, String, f64, f64)> = None;
            for u in g.get_units().ok()?.into_iter().filter_map(|u| u.ok()) {
                let Ok(p) = u.get_point() else { continue };
                let pos = Vector2::new(p.x, p.z);
                let typ = u.get_type_name().map(|t| t.to_string()).unwrap_or_default();
                let v = u
                    .get_velocity()
                    .map(|v| Vector2::new(v.0.x, v.0.z))
                    .unwrap_or_default();
                let heading = (v.y.atan2(v.x).to_degrees() + 360.) % 360.;
                let kts = v.norm() / KTS;
                lead.get_or_insert((pos, typ.clone(), heading, kts));
                units.push(AssetUnit {
                    typ,
                    pos: to_ll(coord, pos, 0.),
                    heading,
                    alt_m: 0.,
                    speed_kts: kts,
                });
            }
            let (pos, typ, heading, kts) = lead?;
            let n = units.len() as u32;
            Some(Asset {
                id: -(h.id as i64),
                name: h.label.clone(),
                kind: AssetKind::Naval,
                role: "Hunter group".into(),
                typ,
                pos: to_ll(coord, pos, 0.),
                heading,
                alt_m: 0.,
                speed_kts: kts,
                alive: n,
                total: n,
                kills: 0,
                live: true,
                task: Some(if h.going_home {
                    "returning to port".into()
                } else {
                    "hunting enemy ships".into()
                }),
                dest: Some(to_ll(
                    coord,
                    if h.going_home { h.home } else { h.target },
                    0.,
                )),
                base: None,
                range_m: None,
                orders: vec![Verb::Sail],
                units,
            })
        })
        .collect()
}

#[cfg(test)]
mod tests {
    #[test]
    fn hunter_ships_are_left_alone_at_birth() {
        // the unit names spawn_hunter gives, Blue's surface action group and
        // Red's submarine hunt
        use dcso3::coalition::Side;
        for side in [Side::Blue, Side::Red] {
            let unit = format!("{}{side:?} 3-1", super::HUNTER_PREFIX);
            assert!(crate::modern_war::is_unmanaged(&unit), "{unit}");
        }
        assert!(!crate::modern_war::is_unmanaged("RCARRIER-1"));
    }

    use super::{copy_size, purchasable, vehicles_per_copy, why_not_room};
    use bfprotocols::cfg::{Deployable, PurchasedFormationCfg};
    use fxhash::FxHashMap;

    fn dep(path: &[&str], template: &str) -> Deployable {
        serde_json::from_value(serde_json::json!({
            "path": path,
            "kind": {"Group": {"template": template}},
            "persist": "Forever", "limit": 3, "limit_enforce": "DeleteOldest",
            "crates": [], "repair_crate": null, "ewr": null, "jtac": null
        }))
        .unwrap()
    }

    #[test]
    fn only_single_vehicles_by_default() {
        let sizes: FxHashMap<dcso3::String, usize> = [
            (dcso3::String::from("DEPT90"), 1),
            (dcso3::String::from("DEPRARMOR"), 7),
            (dcso3::String::from("DEPHAWK"), 12),
        ]
        .into_iter()
        .collect();
        let tank = dep(&["MBT", "T-90M"], "DEPT90");
        let platoon = dep(&["MBT", "T-80UD / BMP-2 Platoon"], "DEPRARMOR");
        let hawk = dep(&["SAM - Medium Range", "Hawk System"], "DEPHAWK");
        let missing = dep(&["MBT", "Ghost"], "DEPNONE");
        let p = PurchasedFormationCfg::default();
        assert!(purchasable(&p, &tank, copy_size(&sizes, &tank)));
        // six of these were 42 vehicles
        assert!(!purchasable(&p, &platoon, copy_size(&sizes, &platoon)));
        assert!(!purchasable(&p, &hawk, copy_size(&sizes, &hawk)));
        assert!(!purchasable(&p, &missing, copy_size(&sizes, &missing)));
        // a campaign can still sell whole platoons by naming them
        let listed = PurchasedFormationCfg {
            deployables: vec!["MBT / T-80UD / BMP-2 Platoon".into()],
            ..Default::default()
        };
        assert!(purchasable(&listed, &platoon, copy_size(&sizes, &platoon)));
        assert!(!purchasable(&listed, &tank, copy_size(&sizes, &tank)));
        // the cap counts what each copy puts on the ground
        assert_eq!(vehicles_per_copy(&sizes, &tank), 1);
        assert_eq!(vehicles_per_copy(&sizes, &platoon), 7);
        assert_eq!(vehicles_per_copy(&sizes, &missing), 1);
        assert!(
            why_not_room(Some((20, 24)), vehicles_per_copy(&sizes, &platoon)).is_some()
        );
        assert_eq!(
            why_not_room(Some((17, 24)), vehicles_per_copy(&sizes, &platoon)),
            None
        );
    }

    #[test]
    fn ordered_vehicle_cap() {
        assert_eq!(why_not_room(None, 50), None);
        assert_eq!(why_not_room(Some((3, 24)), 1), None);
        assert_eq!(why_not_room(Some((20, 24)), 4), None);
        assert!(why_not_room(Some((24, 24)), 1).is_some_and(|w| w.contains("disband")));
        assert!(
            why_not_room(Some((22, 24)), 4).is_some_and(|w| w.contains("room for 2"))
        );
    }
}
