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

//! Ground units a commander's order builds come out of the base that
//! builds them (`MaterielConfig::order_cost`).
//!
//! A deploy order or a bought formation used to cost treasury points only,
//! so a base cut off from its hub could keep turning points into armour for
//! ever. With an order cost each group takes that much materiel from the
//! base it is built at: the nearest base in range that holds it is used, and
//! with none the order is refused (and nothing is charged). The materiel is
//! taken once the units are built. Everything else on the ground already
//! runs on the same stock: a garrison's losses are rebuilt by repairs that
//! cost materiel, formations draw their supply from it, reinforcement
//! convoys carry it, and a crate's deployable is paid out of it.

use super::{Db, objective::Objective};
use bfprotocols::{cfg::MATERIEL_ITEM, db::objective::ObjectiveId, stats::Stat};
use dcso3::{String, Vector2, coalition::Side};
use log::info;

/// Why no base can build a commander's order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum OrderBaseErr {
    /// No base of ours that may build it is in range.
    NoneInRange,
    /// Bases are in range, but none holds the materiel: the nearest, and
    /// what it has.
    NoMateriel { nearest: String, have: u32, need: u32 },
}

impl Db {
    /// The materiel an order that builds `groups` ground groups takes from
    /// its base. 0 with the materiel commodity or `order_cost` off.
    pub(crate) fn order_materiel(&self, groups: u32) -> u32 {
        self.ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.materiel.as_ref())
            .filter(|m| m.enabled)
            .map_or(0, |m| m.order_cost.saturating_mul(groups))
    }

    /// Materiel on hand at `oid`.
    pub(crate) fn materiel_at(&self, oid: &ObjectiveId) -> u32 {
        self.persisted
            .objectives
            .get(oid)
            .and_then(|o| o.warehouse.equipment.get(MATERIEL_ITEM))
            .map_or(0, |inv| inv.stored)
    }

    /// The base `side` builds an order at: the nearest one `may_build`
    /// accepts within `reach_m` of `pos` that holds `need` materiel.
    pub(crate) fn pick_order_base(
        &self,
        side: Side,
        pos: Vector2,
        reach_m: f64,
        need: u32,
        may_build: impl Fn(&Objective) -> bool,
    ) -> Result<(ObjectiveId, Vector2), OrderBaseErr> {
        let mut in_range: Vec<(ObjectiveId, &Objective, f64)> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, o)| o.owner == side && may_build(o))
            .map(|(id, o)| (*id, o, (o.zone.pos() - pos).norm()))
            .filter(|(_, _, d)| *d <= reach_m)
            .collect();
        in_range.sort_by(|a, b| a.2.total_cmp(&b.2));
        let Some((_, nearest, _)) = in_range.first() else {
            return Err(OrderBaseErr::NoneInRange);
        };
        in_range
            .iter()
            .find(|(id, _, _)| need == 0 || self.materiel_at(id) >= need)
            .map(|(id, o, _)| (*id, o.zone.pos()))
            .ok_or_else(|| OrderBaseErr::NoMateriel {
                nearest: nearest.name.clone(),
                have: nearest
                    .warehouse
                    .equipment
                    .get(MATERIEL_ITEM)
                    .map_or(0, |inv| inv.stored),
                need,
            })
    }

    /// An order's units are built at `oid`: take its `n` materiel.
    pub(crate) fn spend_order_materiel(&mut self, oid: ObjectiveId, n: u32) {
        if n == 0 {
            return;
        }
        let Some(obj) = self.persisted.objectives.get_mut_cow(&oid) else { return };
        let item = String::from(MATERIEL_ITEM);
        let Some(inv) = obj.warehouse.equipment.get_mut_cow(&item) else { return };
        let took = inv.debit(n);
        let amount = inv.stored;
        let name = obj.name.clone();
        let id = obj.id;
        info!("[MATERIEL] {name} spent {took} materiel on an order, {amount} left");
        self.ephemeral.stat(Stat::EquipmentInventory { id, item, amount });
        self.ephemeral.dirty();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::{logistics::Inventory, objective::Zone};
    use bfprotocols::cfg::{Cfg, MaterielConfig};
    use std::sync::Arc;

    fn base(db: &mut Db, id: i64, name: &str, owner: &str, x: f64, materiel: u32) {
        let mut o: Objective = serde_json::from_value(serde_json::json!({
            "id": id, "name": name, "owner": owner, "kind": "Fob", "groups": {},
            "health": 100, "logi": 100, "threatened": false,
            "last_threatened_ts": "2026-10-31T00:00:00Z", "last_change_ts": "2026-10-31T00:00:00Z",
        }))
        .unwrap_or_else(|e| panic!("objective: {e}"));
        o.zone = Zone::Circle { pos: Vector2::new(x, 0.), radius: 2000. };
        o.warehouse.equipment.insert_cow(
            MATERIEL_ITEM.into(),
            Inventory { stored: materiel, capacity: 6000, ..Default::default() },
        );
        let oid = ObjectiveId::from(id);
        db.persisted.objectives.insert_cow(oid, o);
        db.persisted.objectives_by_name.insert_cow(name.into(), oid);
    }

    /// Blue's Front (20 km out, 50 materiel) and Rear (60 km, 900), Red's
    /// Enemy right on the point; `order_cost` as given (None = no materiel
    /// commodity).
    fn db(order_cost: Option<u32>) -> Db {
        let mut cfg = Cfg::default();
        let mut wh = cfg.warehouse.clone().expect("a default warehouse");
        wh.materiel = order_cost.map(|order_cost| MaterielConfig {
            enabled: true,
            hub_production: 2000,
            hub_capacity: 6,
            airbase_capacity: 3,
            repair_cost: 250,
            deploy_cost: 100,
            order_cost,
        });
        cfg.warehouse = Some(wh);
        let mut db = Db::default();
        db.ephemeral.cfg = Arc::new(cfg);
        base(&mut db, 1, "Front", "Blue", 20_000., 50);
        base(&mut db, 2, "Rear", "Blue", 60_000., 900);
        base(&mut db, 3, "Enemy", "Red", 0., 5000);
        db
    }

    fn pick(db: &Db, need: u32, reach: f64) -> Result<ObjectiveId, OrderBaseErr> {
        db.pick_order_base(Side::Blue, Vector2::new(0., 0.), reach, need, |_| true)
            .map(|(id, _)| id)
    }

    #[test]
    fn order_cost_off_costs_nothing_and_takes_the_nearest_base() {
        for db in [db(None), db(Some(0))] {
            assert_eq!(db.order_materiel(4), 0);
            assert_eq!(pick(&db, 0, 100_000.), Ok(ObjectiveId::from(1)));
        }
        // the old commodity-off case: a disabled block costs nothing either
        let mut d = db(Some(100));
        let mut cfg = (*d.ephemeral.cfg).clone();
        cfg.warehouse.as_mut().unwrap().materiel.as_mut().unwrap().enabled = false;
        d.ephemeral.cfg = Arc::new(cfg);
        assert_eq!(d.order_materiel(4), 0);
    }

    #[test]
    fn a_dry_base_is_passed_over_for_one_that_holds_it() {
        let db = db(Some(100));
        assert_eq!(db.order_materiel(3), 300);
        // Front holds 50: one group's worth is not there, Rear builds it
        assert_eq!(pick(&db, 100, 100_000.), Ok(ObjectiveId::from(2)));
        // Front is enough for a cheap order
        assert_eq!(pick(&db, 50, 100_000.), Ok(ObjectiveId::from(1)));
        // Rear out of reach: nobody can, and the message names Front
        assert_eq!(
            pick(&db, 100, 30_000.),
            Err(OrderBaseErr::NoMateriel {
                nearest: "Front".into(),
                have: 50,
                need: 100
            })
        );
        // nothing of ours in range at all (Red's base doesn't count)
        assert_eq!(pick(&db, 100, 10_000.), Err(OrderBaseErr::NoneInRange));
        // the caller's own filter still applies
        assert_eq!(
            db.pick_order_base(Side::Blue, Vector2::new(0., 0.), 100_000., 0, |o| {
                o.name.as_str() != "Front"
            })
            .map(|(id, _)| id),
            Ok(ObjectiveId::from(2))
        );
    }

    #[test]
    fn spending_takes_it_out_and_an_isolated_base_runs_dry() {
        let mut db = db(Some(100));
        let rear = ObjectiveId::from(2);
        let need = db.order_materiel(3);
        db.spend_order_materiel(rear, need);
        assert_eq!(db.materiel_at(&rear), 600);
        // six more groups and Rear has nothing left to build with
        for _ in 0..2 {
            let need = db.order_materiel(3);
            assert_eq!(pick(&db, need, 100_000.), Ok(rear));
            db.spend_order_materiel(rear, need);
        }
        assert_eq!(db.materiel_at(&rear), 0);
        assert!(matches!(
            pick(&db, db.order_materiel(1), 100_000.),
            Err(OrderBaseErr::NoMateriel { .. })
        ));
        // a convoy gets through and it builds again
        db.persisted
            .objectives
            .get_mut_cow(&rear)
            .unwrap()
            .warehouse
            .equipment
            .get_mut_cow(&String::from(MATERIEL_ITEM))
            .unwrap()
            .credit(250);
        assert_eq!(pick(&db, db.order_materiel(1), 100_000.), Ok(rear));
        // spending more than is there never wraps
        db.spend_order_materiel(rear, 10_000);
        assert_eq!(db.materiel_at(&rear), 0);
    }
}
