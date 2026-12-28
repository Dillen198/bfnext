/*
Copyright 2024 Eric Stokes.

This file is part of dcso3.

dcso3 is free software: you can redistribute it and/or modify it under
the terms of the MIT License.

dcso3 is distributed in the hope that it will be useful, but WITHOUT
ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE.
*/

use super::{as_tbl, coalition::Side, controller::Controller, unit::Unit, String};
use crate::object::DcsOidExt;
use crate::{
    env::miz::{GroupId, GroupKind},
    object::{DcsObject, DcsOid, Object},
    simple_enum, wrapped_table, LuaEnv, MizLua, Sequence,
};
use anyhow::Result;
use mlua::{prelude::*, Value};
use serde_derive::Serialize;
use std::{marker::PhantomData, ops::Deref};

simple_enum!(GroupCategory, u8, [
    Airplane => 0,
    Helicopter => 1,
    Ground => 2,
    Ship => 3,
    Train => 4
]);

impl GroupCategory {
    pub fn from_kind(k: GroupKind) -> Option<Self> {
        match k {
            GroupKind::Any | GroupKind::Static => None,
            GroupKind::Plane => Some(Self::Airplane),
            GroupKind::Helicopter => Some(Self::Helicopter),
            GroupKind::Vehicle => Some(Self::Ground),
            GroupKind::Ship => Some(Self::Ship),
        }
    }
}

#[derive(Debug, Clone, Serialize)]
pub enum Owner {
    Contested,
    Side(Side),
}

impl FromLua for Owner {
    fn from_lua(value: Value, lua: &Lua) -> LuaResult<Self> {
        match i64::from_lua(value.clone(), lua)? {
            3 => Ok(Self::Contested),
            _ => Ok(Owner::Side(Side::from_lua(value, lua)?)),
        }
    }
}

wrapped_table!(Group, Some("Group"));

impl Group {
    pub fn get_by_name(lua: MizLua, name: &str) -> Result<Group> {
        let globals = lua.inner().globals();
        let class = as_tbl("Group", None, globals.raw_get("Group")?)?;
        // DCS answers nil for a group it doesn't have (every unit dead or
        // removed): that is the group gone, not a failed lookup.
        let g: Value = class.call_function("getByName", name)?;
        if g.is_nil() {
            return Err(crate::Gone(format!("{} does not exist", name)).into());
        }
        let g = Group::from_lua(g, lua.inner())?;
        // work around for dcs bug that can cause getByName to return
        // a group even though the group is dead
        if g.get_size()? == 0 {
            return Err(crate::Gone(format!("{} is dead", name)).into());
        }
        Ok(g)
    }

    pub fn is_exist(&self) -> Result<bool> {
        Ok(self.t.call_method("isExist", ())?)
    }

    pub fn destroy(self) -> Result<()> {
        Ok(self.t.call_method("destroy", ())?)
    }

    pub fn activate(&self) -> Result<()> {
        Ok(self.t.call_method("activate", ())?)
    }

    pub fn get_category(&self) -> Result<GroupCategory> {
        Ok(self.t.call_method("getCategory", ())?)
    }

    pub fn get_coalition(&self) -> Result<Owner> {
        Ok(self.t.call_method("getCoalition", ())?)
    }

    pub fn get_name(&self) -> Result<String> {
        Ok(self.t.call_method("getName", ())?)
    }

    pub fn id(&self) -> Result<GroupId> {
        Ok(self.t.call_method("getID", ())?)
    }

    pub fn get_size(&self) -> Result<i64> {
        Ok(self.t.call_method("getSize", ())?)
    }

    pub fn get_initial_size(&self) -> Result<i64> {
        Ok(self.t.call_method("getInitialSize", ())?)
    }

    pub fn get_unit(&self, index: usize) -> Result<Unit> {
        Ok(self.t.call_method("getUnit", index)?)
    }

    pub fn get_units(&self) -> Result<Sequence<Unit>> {
        Ok(self.t.call_method("getUnits", ())?)
    }

    pub fn get_controller(&self) -> Result<Controller> {
        Ok(self.t.call_method("getController", ())?)
    }

    pub fn enable_emission(&self, on: bool) -> Result<()> {
        Ok(self.t.call_method("enableEmission", on)?)
    }

    pub fn as_object(&self) -> Result<Object> {
        Ok(Object::from_lua(Value::Table(self.t.clone()), &self.lua)?)
    }
}

#[derive(Debug, Clone)]
pub struct ClassGroup;

impl DcsObject for Group {
    type Class = ClassGroup;

    fn get_instance(lua: MizLua, id: &DcsOid<Self::Class>) -> Result<Self> {
        let t = lua.inner().create_table()?;
        t.set_metatable(Some(lua.inner().globals().raw_get(&**id.class)?));
        t.raw_set("id_", id.id)?;
        let t = Group { t, lua: lua.inner().clone() };
        if !t.is_exist()? {
            return Err(crate::Gone(format!("{} is an invalid group", id.id)).into());
        }
        // work around for dcs bug that can cause isExist to return
        // true even though the group is dead
        if t.get_size()? == 0 {
            return Err(crate::Gone(format!("{} is dead", id.id)).into());
        }
        Ok(t)
    }

    fn get_instance_dyn<T>(lua: MizLua, id: &DcsOid<T>) -> Result<Self> {
        id.check_implements(lua, "Group")?;
        let id = DcsOid { id: id.id, class: id.class.clone(), t: PhantomData };
        Self::get_instance(lua, &id)
    }

    fn change_instance(self, id: &DcsOid<Self::Class>) -> Result<Self> {
        self.raw_set("id_", id.id)?;
        if !self.is_exist()? {
            return Err(crate::Gone(format!("{} is an invalid group", id.id)).into());
        }
        // work around for dcs bug that can cause isExist to return
        // true even though the group is dead
        if self.get_size()? == 0 {
            return Err(crate::Gone(format!("{} is dead", id.id)).into());
        }
        Ok(self)
    }

    fn change_instance_dyn<T>(self, id: &DcsOid<T>) -> Result<Self> {
        id.check_implements(MizLua(&self.lua), "Group")?;
        self.t.raw_set("id_", id.id)?;
        if !self.is_exist()? {
            return Err(crate::Gone(format!("{} is an invalid group", id.id)).into());
        }
        // work around for dcs bug that can cause isExist to return
        // true even though the group is dead
        if self.get_size()? == 0 {
            return Err(crate::Gone(format!("{} is dead", id.id)).into());
        }
        Ok(self)
    }
}

#[cfg(test)]
mod gone_tests {
    use super::*;
    use crate::is_gone;

    /// A `Group` class the way DCS defines one, whose `getByName` runs `body`.
    fn lookup(body: &str) -> Result<Group> {
        let lua = Lua::new();
        lua.load(format!(
            "Group = {{ className_ = 'Group' }}
             Group.__index = Group
             function Group.getSize(self) return self.size end
             function Group.getByName(name) {body} end"
        ))
        .exec()
        .unwrap();
        Group::get_by_name(MizLua(&lua), "@synthetic:872")
    }

    #[test]
    fn nil_from_get_by_name_is_gone() {
        assert!(lookup("return setmetatable({ size = 2 }, Group)").is_ok());
        // DCS says so: no such group, or one with nothing left in it
        assert!(is_gone(&lookup("return nil").unwrap_err()));
        assert!(is_gone(
            &lookup("return setmetatable({ size = 0 }, Group)").unwrap_err()
        ));
        // DCS fails to answer: nothing is known about the group
        let e = lookup("error('broken')").unwrap_err();
        assert!(!is_gone(&e), "{e:?}");
    }
}
