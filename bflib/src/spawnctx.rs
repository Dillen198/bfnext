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

use anyhow::{Context, Result, anyhow};
use bfprotocols::perf::PerfInner;
use chrono::Utc;
use compact_str::format_compact;
use dcso3::{
    DeepClone, LuaEnv, LuaVec2, LuaVec3, MizLua, String, Vector2, Vector3,
    coalition::{Coalition, Side, Static},
    env::miz::{self, GroupInfo, GroupKind, Miz, MizIndex, TriggerZone},
    group::{Group, GroupCategory},
    land::Land,
    object::{ClassObject, DcsObject, DcsOid, ObjectCategory},
    perf::record_perf,
    world::{SearchVolume, World},
};
use fxhash::FxHashMap;
use log::info;
use mlua::Value;
use serde_derive::{Deserialize, Serialize};

fn default_speed() -> f64 {
    220.
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum SpawnLoc {
    /// only for air units, obviously
    InAir {
        pos: Vector2,
        heading: f64,
        altitude: f64,
        #[serde(default = "default_speed")]
        speed: f64,
    },
    AtPos {
        /// the position of the player. the group will be offset in the
        /// direction offset_direction from this point by the group radius + 10 meters
        pos: Vector2,
        /// this should be a unit vector pointing in the direction
        /// you want to offset the group
        offset_direction: Vector2,
        /// rotate the group to this heading in radians
        group_heading: f64,
    },
    /// like AtPos, but places the group's center exactly at pos with no
    /// added clearance offset. Use this when the caller has already picked
    /// a specific, deconflicted spawn point (e.g. a crate grid scan) and an
    /// extra automatic offset would defeat that placement.
    AtPosExact {
        pos: Vector2,
        /// rotate the group to this heading in radians
        group_heading: f64,
    },
    AtPosWithComponents {
        pos: Vector2,
        /// the position of sub components of the group by unit type
        component_pos: FxHashMap<String, Vector2>,
        /// rotate the group to this heading in radians
        group_heading: f64,
    },
    /// spawn the group as a direct translation from an original (provided) center
    /// to a new center. This is useful if you have statics, or multiple groups,
    /// and you want their relative positions to be preserved
    AtPosWithCenter {
        /// pos is the new center position of the group
        pos: Vector2,
        /// center is the original center of the group
        center: Vector2,
    },
    AtTrigger {
        name: String,
        /// rotate the group to this heading in radians
        group_heading: f64,
    },
}

impl Default for SpawnLoc {
    fn default() -> Self {
        Self::AtPos {
            pos: Vector2::new(0., 0.),
            offset_direction: Vector2::new(0., 0.),
            group_heading: 0.,
        }
    }
}

pub struct SpawnCtx<'lua> {
    coalition: Coalition,
    miz: Miz,
    lua: MizLua<'lua>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Despawn {
    Group(DcsOid<ClassObject>),
    /// Destroy a group by name when the DCS object ID is not yet tracked (e.g. the
    /// group spawned so recently that no DCS event has fired to populate object_id_by_gid).
    GroupByName(std::string::String),
    Static(String),
    /// Destroy a static object by its DCS object ID. Used when the DCS name may
    /// differ from the bflib name (e.g. after C-130 cargo load/drop renames).
    StaticObject(DcsOid<ClassObject>),
    /// Destroy one unit by its DCS object ID, whatever group it is in now.
    Unit(DcsOid<ClassObject>),
}

#[derive(Debug, Clone)]
pub enum Spawned {
    Group(Group),
    Static(DcsOid<ClassObject>),
}

impl<'lua> SpawnCtx<'lua> {
    pub fn new(lua: MizLua<'lua>) -> Result<Self> {
        Ok(Self { coalition: Coalition::singleton(lua)?, miz: Miz::singleton(lua)?, lua })
    }

    pub fn lua(&self) -> MizLua<'lua> {
        self.lua
    }

    pub fn get_template(
        &self,
        idx: &MizIndex,
        kind: GroupKind,
        side: Side,
        template_name: &str,
    ) -> Result<GroupInfo> {
        let mut template = self
            .miz
            .get_group_by_name(idx, kind, side, template_name)?
            .ok_or_else(|| anyhow!("no such template {template_name}"))?;
        template.group = template.group.deep_clone(self.lua.inner())?;
        Ok(template)
    }

    /// get at template that you pinky promise not to modify
    pub fn get_template_ref(
        &self,
        idx: &MizIndex,
        kind: GroupKind,
        side: Side,
        template_name: &str,
    ) -> Result<GroupInfo> {
        self.miz
            .get_group_by_name(idx, kind, side, template_name)?
            .ok_or_else(|| anyhow!("no such template {template_name}"))
    }

    pub fn get_trigger_zone(&self, idx: &MizIndex, name: &str) -> Result<TriggerZone> {
        self.miz
            .get_trigger_zone(idx, name)?
            .ok_or_else(|| anyhow!("no such trigger zone {name}"))
    }

    /// Put the pad of a built FARP down at `pos`, from template
    /// `pad_template`, as a heliport of its own called `name`.
    ///
    /// Its own name, and no unit or group id from the template: re-added
    /// under the template's name, the pad sat beside the mission's own
    /// template pad as a second heliport of the same name. Harmless until
    /// v3.7 made the copy a dynamic-spawn point, when clients picking that
    /// side crashed building the slot list (two spawn pads, one name).
    pub fn move_farp_pad(
        &self,
        idx: &MizIndex,
        side: Side,
        pad_template: &str,
        name: &str,
        pos: Vector2,
    ) -> Result<Spawned> {
        let pad = {
            // A FARP keeps the pad template of the side that built it, so a
            // captured one's pad is in the other coalition's templates. Look
            // there too: the airbase is handed to the owner afterwards
            // (`Airbase::set_coalition`), as when it was built. Looking only
            // under the owner stopped the mission loading ("no such template
            // DEPBFARPPAD3") once a FARP had changed hands.
            let found = [side, Side::Blue, Side::Red, Side::Neutral]
                .into_iter()
                .find_map(|s| {
                    self.miz
                        .get_group_by_name(idx, GroupKind::Any, s, pad_template)
                        .transpose()
                })
                .transpose()?;
            let mut pad = found
                .ok_or_else(|| anyhow!("no such template {pad_template}"))
                .context("getting the pad")?;
            pad.group = pad.group.deep_clone(self.lua.inner())?;
            pad.group.set("hidden", false)?;
            pad.group.set("lateActivation", false)?;
            let pad_unit = pad
                .group
                .units()
                .context("getting pad units")?
                .get(1)
                .context("getting pad unit")?;
            pad_unit.set_pos(pos).context("setting pad pos")?;
            pad.group.raw_set("name", name)?;
            pad.group.raw_set("groupId", mlua::Value::Nil)?;
            pad_unit.raw_set("name", name)?;
            pad_unit.raw_set("unitId", mlua::Value::Nil)?;
            // The mission editor keeps a heliport's dynamic-spawn switches
            // in its warehouse, not in the unit table cloned here; a
            // heliport static takes them in its own table (as MOOSE's
            // SPAWNSTATIC:InitFARP does).
            let category = pad_unit.raw_get::<Option<std::string::String>>("category")?;
            for (key, on) in pad_spawn_flags(category.as_deref()) {
                pad_unit
                    .raw_set(*key, *on)
                    .with_context(|| format!("setting pad {key}"))?;
            }
            drop(pad_unit);
            pad
        };
        self.spawn(pad).context("moving the pad")
    }

    pub fn spawn(&self, template: GroupInfo) -> Result<Spawned> {
        self.spawn_with_link(template, None)
    }

    /// Spawn a group/static with optional linking to a ship unit.
    /// If link_unit_id is provided and the template is a static object,
    /// the static will be linked to that ship and move with it.
    pub fn spawn_with_link(
        &self,
        template: GroupInfo,
        link_unit_name: Option<String>,
    ) -> Result<Spawned> {
        match GroupCategory::from_kind(template.category) {
            Some(category) => Ok(Spawned::Group(
                self.coalition
                    .add_group(template.country, category, template.group.clone())
                    .with_context(|| {
                        format_compact!("spawning group from template {:?}", template)
                    })?,
            )),
            None => {
                // static objects are not fed to addStaticObject as groups
                let unit: miz::Unit = template
                    .group
                    .units()
                    .context("getting static group units")?
                    .first()
                    .context("getting first unit in static group")?
                    .clone();
                // NOTE: linkUnit/linkOffset is NOT applied here. DCS's
                // linkOffset=true (x/y treated as an offset from the linked
                // unit) only appears to be honored for units placed in the
                // mission file at build time -- for objects spawned at
                // runtime via coalition.addStaticObject, DCS places the
                // object at the literal x/y we set, ignoring linkOffset.
                // Since the offset we'd compute here (crate_pos - carrier_pos)
                // is a small relative number, the object ended up spawning
                // near the map origin instead of on the ship (confirmed via
                // logs: the tracked live position matched the computed
                // offset exactly, not the intended world position). So we
                // just spawn at the already-correct absolute position
                // (already anchored near the carrier by the caller) and
                // accept that the crate won't track further ship movement,
                // rather than silently misplacing it.
                let _ = link_unit_name;
                let obj = self
                    .coalition
                    .add_static_object(template.country, unit)
                    .with_context(|| {
                        format_compact!(
                            "spawning static object from template {:?}",
                            template
                        )
                    })?;
                let oid = match &obj {
                    Static::Airbase(a) => a.object_id()?.erased(),
                    Static::Static(s) => s.object_id()?.erased(),
                };
                Ok(Spawned::Static(oid))
            }
        }
    }

    pub fn despawn(&self, perf: &mut PerfInner, name: Despawn) -> Result<()> {
        let ts = Utc::now();
        match name {
            Despawn::Group(oid) => {
                match dcso3::object::Object::get_instance(self.lua, &oid) {
                    Ok(obj) => {
                        match obj.as_unit() {
                            Ok(unit) => match unit.get_group() {
                                Ok(group) => group.destroy()?,
                                Err(e) => {
                                    info!("attempt to despawn unit without group {e:?}")
                                }
                            },
                            Err(_) => {
                                // oid is a Group, not a unit — destroy directly
                                if let Err(e) = obj.destroy() {
                                    info!(
                                        "attempt to despawn group directly failed: {e:?}"
                                    );
                                }
                            }
                        }
                    }
                    Err(e) => info!("attempt to despawn invalid object {e:?}"),
                }
                record_perf(&mut perf.despawn, ts);
                Ok(())
            }
            Despawn::GroupByName(name) => {
                match Group::get_by_name(self.lua, &name) {
                    Ok(group) => {
                        if let Err(e) = group.destroy() {
                            info!(
                                "attempt to despawn group by name '{}' failed: {e:?}",
                                name
                            );
                        }
                    }
                    Err(e) => {
                        info!("attempt to despawn unknown group by name '{}' {e:?}", name)
                    }
                }
                record_perf(&mut perf.despawn, ts);
                Ok(())
            }
            Despawn::Static(name) => {
                match dcso3::static_object::StaticObject::get_by_name(self.lua, &name) {
                    Ok(Static::Airbase(obj)) => obj.destroy()?,
                    Ok(Static::Static(obj)) => obj.destroy()?,
                    Err(e) => info!("attempt to despawn unknown static {} {}", name, e),
                }
                record_perf(&mut perf.despawn, ts);
                Ok(())
            }
            Despawn::StaticObject(oid) => {
                match dcso3::object::Object::get_instance(self.lua, &oid) {
                    Ok(obj) => obj.destroy()?,
                    Err(e) => info!("attempt to despawn static by oid {:?} {}", oid, e),
                }
                record_perf(&mut perf.despawn, ts);
                Ok(())
            }
            Despawn::Unit(oid) => {
                // Usually already gone with its group: nothing to say then.
                if let Ok(obj) = dcso3::object::Object::get_instance(self.lua, &oid)
                    && let Err(e) = obj.destroy()
                {
                    info!("attempt to despawn unit by oid {oid:?} failed: {e:?}");
                }
                record_perf(&mut perf.despawn, ts);
                Ok(())
            }
        }
    }

    /*
    pub fn remove_junk(&self, point: Vector2, radius: f64) -> Result<()> {
        let alt = Land::singleton(self.lua)?.get_height(LuaVec2(point))?;
        let point = LuaVec3(Vector3::new(point.x, alt, point.y));
        let vol = SearchVolume::Sphere { point, radius };
        World::singleton(self.lua)?.remove_junk(vol)?;
        Ok(())
    }
    */

    pub fn remove_scenery(&self, point: Vector2, radius: f64) -> Result<()> {
        let alt = Land::singleton(self.lua)?.get_height(LuaVec2(point))?;
        let point = LuaVec3(Vector3::new(point.x, alt, point.y));
        let vol = SearchVolume::Sphere { point, radius };
        World::singleton(self.lua)?.search_objects(
            ObjectCategory::Scenery,
            vol,
            Value::Nil,
            |_, o, _| {
                o.destroy()?;
                Ok(true)
            },
        )?;
        Ok(())
    }
}

/// What a FARP pad's unit table needs set for players to slot in there:
/// only a heliport static has them; a mobile pad (a ship) is left as it is.
fn pad_spawn_flags(category: Option<&str>) -> &'static [(&'static str, bool)] {
    match category {
        Some("Heliports") => &[("dynamicSpawn", true), ("allowHotStart", true)],
        _ => &[],
    }
}

/// The DCS name of the pad of the FARP called `farp` (objective id `id`):
/// its own, never its template's, and never reused by a later FARP of the
/// same name, whose pad might otherwise be removed in its place.
pub(crate) fn farp_pad_name(farp: &str, id: i64) -> std::string::String {
    format!("{farp} pad #{id}")
}

#[cfg(test)]
mod pad_tests {
    use super::{farp_pad_name, pad_spawn_flags};

    #[test]
    fn a_farp_pad_is_a_spawn_point_under_its_own_name() {
        let flags = pad_spawn_flags(Some("Heliports"));
        assert!(flags.contains(&("dynamicSpawn", true)));
        assert!(flags.contains(&("allowHotStart", true)));
        assert!(pad_spawn_flags(Some("Ships")).is_empty());
        assert!(pad_spawn_flags(None).is_empty());
        // never the template's name, and two FARPs that share an objective
        // name (one deleted, then another built) don't share a pad name
        let a = farp_pad_name("farp 37S 0", 41);
        let b = farp_pad_name("farp 37S 0", 57);
        assert_ne!(a, b);
        assert!(!a.starts_with("DEP"));
        assert_eq!(a, "farp 37S 0 pad #41");
    }
}
