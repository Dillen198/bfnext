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

//! The server's half of the cockpit panel's carrier tow (bfcockpit's DECK
//! tab, `bfcockpit/net/src/deck.rs` for the client's half).
//!
//! A player's own DCS moves their aircraft, but an elevator it works moves
//! only on that player's screen. So the panel also asks the server, with a
//! chat line nobody sees (`-cockpitdeck ...`, swallowed in
//! onPlayerTrySendChat like the panel's key): the server works the same
//! elevator, which every client then sees, and spawns the tow tractor.
//!
//! - `lower <i>`: lower elevator `i` (from 0) of the carrier under the player
//!   and keep it down. DCS's own deck crew sends a lowered elevator back up,
//!   so the command is re-sent every half second while the hold lasts; the
//!   panel renews it every few seconds, and it lapses `HOLD_SECS` after the
//!   last renewal (the player crashed, left, or the panel stopped).
//! - `raise <i>`: end the hold and raise it.
//! - `tug on` / `tug off`: an AS32-31A static in front of the player's nose.
//!   DCS won't put a static in the hangar (unlinked it drops to the seabed,
//!   linked to the ship it sits on the flight deck), so it is spawned
//!   unlinked and the player's own panel lifts it onto the hangar floor in
//!   front of them, as the BetteraircraftCarrier mod does.
//!
//! The elevator calls are woShip's own, exported by Transport.dll (the same
//! table as the client's deck.rs). The carrier is found with
//! viObjectManager::GetBoxList around the player's unit and recognised by its
//! vtable; it is looked up again every second before a hold touches it.

use crate::Context;
use dcso3::{LuaEnv, MizLua, net::PlayerId};
use log::{info, warn};
use std::{
    sync::Mutex,
    time::{Duration, Instant},
};

/// The chat command the panel sends deck requests with.
pub(crate) const DECK_CMD: &str = "-cockpitdeck ";

/// How long a lowered elevator is held after the panel last asked.
const HOLD_SECS: u64 = 20;
/// How often a held elevator is told to stay down.
const RESEND: Duration = Duration::from_millis(500);
/// Requests waiting for the next timed tick, at most.
const MAX_QUEUE: usize = 32;
/// The longest a tug stays without the panel asking again.
const TUG_SECS: u64 = 30 * 60;
/// Metres around the player a carrier is looked for.
const SEARCH: f32 = 400.;

#[derive(Debug, Clone, PartialEq)]
enum Req {
    Lower(i32),
    Raise(i32),
    TugOn,
    TugOff,
}

fn parse(s: &str) -> Option<Req> {
    let mut w = s.split_whitespace();
    let r = match (w.next()?, w.next()) {
        ("lower", Some(i)) => Req::Lower(i.parse().ok().filter(|i| (0..4).contains(i))?),
        ("raise", Some(i)) => Req::Raise(i.parse().ok().filter(|i| (0..4).contains(i))?),
        ("tug", Some("on")) => Req::TugOn,
        ("tug", Some("off")) => Req::TugOff,
        _ => return None,
    };
    if w.next().is_some() {
        return None;
    }
    Some(r)
}

struct Hold {
    player: PlayerId,
    ship: usize,
    idx: i32,
    until: Instant,
    sent: Instant,
    /// When the ship was last found where we left it.
    seen: Instant,
}

struct Tug {
    player: PlayerId,
    name: String,
    until: Instant,
}

#[derive(Default)]
struct State {
    queue: Vec<(PlayerId, Req)>,
    holds: Vec<Hold>,
    tugs: Vec<Tug>,
    checked: Option<Instant>,
}

static STATE: Mutex<Option<State>> = Mutex::new(None);

fn with<R>(f: impl FnOnce(&mut State) -> R) -> R {
    let mut g = STATE.lock().unwrap_or_else(|e| e.into_inner());
    f(g.get_or_insert_with(State::default))
}

/// A `-cockpitdeck` line from `id`: queued for the next timed tick, since
/// nothing may be spawned from inside a DCS callback.
pub(crate) fn request(id: PlayerId, line: &str) {
    match parse(line) {
        None => warn!("deck: player {id:?} sent a malformed request {line:?}"),
        Some(r) => with(|s| {
            if s.queue.len() < MAX_QUEUE && !s.queue.contains(&(id, r.clone())) {
                s.queue.push((id, r))
            }
        }),
    }
}

/// Where the player `name` is: unit name, point, heading (radians), country.
const FIND_PLAYER: &str = r#"
local name = ...
for _, side in pairs(coalition.side) do
    for _, u in ipairs(coalition.getPlayers(side) or {}) do
        if u:getPlayerName() == name then
            local p = u:getPosition()
            return u:getName(), p.p.x, p.p.y, p.p.z, math.atan2(p.x.z, p.x.x), u:getCountry()
        end
    end
end
return nil
"#;

const SPAWN_TUG: &str = r#"
local tug, country, x, z, hdg = ...
local old = StaticObject.getByName(tug)
if old then old:destroy() end
coalition.addStaticObject(country, {
    name = tug, type = "AS32-31A", category = "ADEquipment",
    x = x, y = z, heading = hdg, dead = false,
})
"#;

const REMOVE_TUG: &str = r#"
local tug = ...
local s = StaticObject.getByName(tug)
if s then s:destroy() end
"#;

struct Where {
    p: [f64; 3],
    heading: f64,
    country: i64,
}

fn find_player(lua: MizLua, name: &str) -> anyhow::Result<Option<Where>> {
    let r: (
        Option<String>,
        Option<f64>,
        Option<f64>,
        Option<f64>,
        Option<f64>,
        Option<i64>,
    ) = lua.inner().load(FIND_PLAYER).call(name)?;
    Ok(match r {
        (Some(_), Some(x), Some(y), Some(z), Some(h), Some(c)) => {
            Some(Where { p: [x, y, z], heading: h, country: c })
        }
        _ => None,
    })
}

fn tug_name(id: PlayerId) -> String {
    format!("FE deck tug {id}")
}

/// Run the queued requests and keep the holds' ships honest. From the timed
/// events, once a second.
pub(crate) fn tick(ctx: &mut Context, lua: MizLua) {
    let queue = with(|s| std::mem::take(&mut s.queue));
    let now = Instant::now();
    for (id, req) in queue {
        let Some(name) = ctx.connected.get(&id).map(|i| i.name.clone()) else { continue };
        let at = match find_player(lua, name.as_str()) {
            Ok(Some(w)) => w,
            Ok(None) => {
                warn!("deck: {name} asked for {req:?} but isn't in a unit");
                continue;
            }
            Err(e) => {
                warn!("deck: finding {name}: {e:?}");
                continue;
            }
        };
        match req {
            Req::Lower(i) | Req::Raise(i) => match native::carrier_near(at.p) {
                Err(e) => warn!("deck: {name} asked for elevator {i}: {e}"),
                Ok(ship) => {
                    let lower = matches!(req, Req::Lower(_));
                    with(|s| {
                        s.holds.retain(|h| !(h.ship == ship && h.idx == i));
                        if lower {
                            s.holds.push(Hold {
                                player: id,
                                ship,
                                idx: i,
                                until: now + Duration::from_secs(HOLD_SECS),
                                sent: now - RESEND,
                                seen: now,
                            })
                        }
                    });
                    match native::command(ship, i, if lower { 1 } else { 2 }) {
                        Ok(()) => info!(
                            "deck: elevator {i} {} for {name}",
                            if lower { "lowered" } else { "raised" }
                        ),
                        Err(e) => warn!("deck: elevator {i} for {name}: {e}"),
                    }
                }
            },
            Req::TugOn => {
                let tug = tug_name(id);
                let r: mlua::Result<()> = lua.inner().load(SPAWN_TUG).call((
                    tug.as_str(),
                    at.country,
                    at.p[0],
                    at.p[2],
                    at.heading,
                ));
                match r {
                    Ok(()) => {
                        info!("deck: tug for {name}");
                        with(|s| {
                            s.tugs.retain(|t| t.player != id);
                            s.tugs.push(Tug {
                                player: id,
                                name: tug,
                                until: now + Duration::from_secs(TUG_SECS),
                            })
                        })
                    }
                    Err(e) => warn!("deck: spawning a tug for {name}: {e:?}"),
                }
            }
            Req::TugOff => {
                remove_tug(lua, &tug_name(id));
                with(|s| s.tugs.retain(|t| t.player != id));
            }
        }
    }
    // Every few seconds: holds whose ship has gone, whose time is up or
    // whose player has left; tugs likewise.
    let due = with(|s| {
        let due = s.checked.is_none_or(|t| now - t >= Duration::from_secs(1));
        if due {
            s.checked = Some(now);
        }
        due
    });
    if !due {
        return;
    }
    let holds: Vec<(usize, i32, PlayerId)> =
        with(|s| s.holds.iter().map(|h| (h.ship, h.idx, h.player)).collect());
    for (ship, idx, player) in holds {
        let still = ctx
            .connected
            .get(&player)
            .and_then(|i| find_player(lua, i.name.as_str()).ok().flatten())
            .and_then(|w| native::carrier_near(w.p).ok())
            == Some(ship);
        with(|s| {
            for h in s.holds.iter_mut().filter(|h| h.ship == ship && h.idx == idx) {
                if still {
                    h.seen = now;
                }
            }
        });
        if !still {
            info!("deck: elevator {idx} hold dropped: its player or ship is gone");
            with(|s| s.holds.retain(|h| !(h.ship == ship && h.idx == idx)));
        }
    }
    let lapsed: Vec<(usize, i32)> = with(|s| {
        let l =
            s.holds.iter().filter(|h| h.until <= now).map(|h| (h.ship, h.idx)).collect();
        s.holds.retain(|h| h.until > now);
        l
    });
    for (ship, idx) in lapsed {
        info!("deck: elevator {idx} hold lapsed, raising it");
        let _ = native::command(ship, idx, 2);
    }
    let tugs: Vec<(PlayerId, String, bool)> = with(|s| {
        s.tugs.iter().map(|t| (t.player, t.name.clone(), t.until <= now)).collect()
    });
    for (player, name, expired) in tugs {
        let gone = ctx
            .connected
            .get(&player)
            .map(|i| find_player(lua, i.name.as_str()).ok().flatten().is_none())
            .unwrap_or(true);
        if expired || gone {
            remove_tug(lua, &name);
            with(|s| s.tugs.retain(|t| t.name != name));
        }
    }
}

fn remove_tug(lua: MizLua, name: &str) {
    let r: mlua::Result<()> = lua.inner().load(REMOVE_TUG).call(name);
    if let Err(e) = r {
        warn!("deck: removing {name}: {e:?}")
    }
}

/// Keep held elevators down. From onSimulationFrame: cheap, and only while
/// a hold lasts.
pub(crate) fn frame() {
    let now = Instant::now();
    let due: Vec<(usize, i32)> = {
        let mut g = STATE.lock().unwrap_or_else(|e| e.into_inner());
        let Some(s) = g.as_mut() else { return };
        s.holds
            .iter_mut()
            // a ship not confirmed for a few seconds isn't touched
            .filter(|h| now - h.sent >= RESEND && now - h.seen < Duration::from_secs(3))
            .map(|h| {
                h.sent = now;
                (h.ship, h.idx)
            })
            .collect()
    };
    for (ship, idx) in due {
        let _ = native::command(ship, idx, 1);
    }
}

#[cfg(windows)]
mod native {
    use std::{
        ffi::{CString, c_char, c_void},
        sync::OnceLock,
    };

    #[repr(C)]
    struct MemoryBasicInformation {
        base: *mut c_void,
        alloc_base: *mut c_void,
        alloc_protect: u32,
        partition: u16,
        region: usize,
        state: u32,
        protect: u32,
        kind: u32,
    }

    unsafe extern "system" {
        fn GetModuleHandleA(name: *const c_char) -> *mut c_void;
        fn GetProcAddress(module: *mut c_void, name: *const c_char) -> *mut c_void;
        fn VirtualQuery(
            addr: *const c_void,
            buf: *mut MemoryBasicInformation,
            len: usize,
        ) -> usize;
    }

    fn readable(addr: usize, len: usize) -> bool {
        if addr == 0 {
            return false;
        }
        let mut mbi = std::mem::MaybeUninit::<MemoryBasicInformation>::zeroed();
        // SAFETY: VirtualQuery only fills the buffer it is given.
        let n = unsafe {
            VirtualQuery(
                addr as *const c_void,
                mbi.as_mut_ptr(),
                std::mem::size_of::<MemoryBasicInformation>(),
            )
        };
        if n == 0 {
            return false;
        }
        // SAFETY: VirtualQuery returned non-zero, so it filled mbi.
        let mbi = unsafe { mbi.assume_init() };
        mbi.state == 0x1000
            && mbi.protect & (0x01 | 0x100) == 0
            && mbi.protect != 0
            && addr + len <= mbi.base as usize + mbi.region
    }

    #[repr(C)]
    struct Vec3f {
        x: f32,
        y: f32,
        z: f32,
    }
    type BoxListFn = unsafe extern "C" fn(
        *mut c_void,
        *const Vec3f,
        *const Vec3f,
        *mut *mut c_void,
        i32,
        u32,
    ) -> i32;
    type ElevCmdFn = unsafe extern "C" fn(*mut c_void, i32, i32);
    type ShipFloatFn = unsafe extern "C" fn(*mut c_void) -> f32;

    struct Api {
        manager: usize,
        box_list: BoxListFn,
        ship_vt: usize,
        elev_cmd: ElevCmdFn,
        length: ShipFloatFn,
    }

    fn sym(dll: &std::ffi::CStr, name: &str) -> Result<usize, String> {
        // SAFETY: a NUL-terminated name; only looks up a loaded module.
        let m = unsafe { GetModuleHandleA(dll.as_ptr()) };
        if m.is_null() {
            return Err(format!("{} is not loaded", dll.to_string_lossy()));
        }
        let c = CString::new(name).map_err(|e| e.to_string())?;
        // SAFETY: c is NUL-terminated; m is a loaded module's handle.
        let p = unsafe { GetProcAddress(m, c.as_ptr()) } as usize;
        if p == 0 {
            Err(format!("{} has no {name}", dll.to_string_lossy()))
        } else {
            Ok(p)
        }
    }

    fn resolve() -> Result<Api, String> {
        let manager = sym(c"edObjects.dll", "?instance@viObjectManager@@2PEAV1@EA")?;
        let box_list = sym(
            c"edObjects.dll",
            "?GetBoxList@viObjectManager@@QEAAHAEBVVec3f@osg@@0PEAPEAVviObject@@HI@Z",
        )?;
        let ship_vt = sym(c"Transport.dll", "??_7woShip@@6BviObject@@@")?;
        let elev_cmd = sym(c"Transport.dll", "?setElevatorCommand@woShip@@QEAAXHH@Z")?;
        let length = sym(c"Transport.dll", "?getShipLength@woShip@@QEBAMXZ")?;
        // SAFETY: each is the export its mangled name describes; on x64 a
        // member function is the C ABI with `this` first.
        unsafe {
            use std::mem::transmute as tm;
            Ok(Api {
                manager,
                box_list: tm::<usize, BoxListFn>(box_list),
                ship_vt,
                elev_cmd: tm::<usize, ElevCmdFn>(elev_cmd),
                length: tm::<usize, ShipFloatFn>(length),
            })
        }
    }

    fn api() -> Result<&'static Api, String> {
        static API: OnceLock<Result<Api, String>> = OnceLock::new();
        API.get_or_init(resolve).as_ref().map_err(Clone::clone)
    }

    fn is_ship(a: &Api, obj: usize) -> bool {
        // SAFETY: read only after checking it is readable.
        readable(obj, 8) && unsafe { *(obj as *const usize) } == a.ship_vt
    }

    /// The carrier (a ship over 300 m long) within SEARCH of `p`.
    pub(super) fn carrier_near(p: [f64; 3]) -> Result<usize, String> {
        let a = api()?;
        if !readable(a.manager, 8) {
            return Err("viObjectManager is not readable".into());
        }
        // SAFETY: checked readable just above.
        let m = unsafe { *(a.manager as *const *mut c_void) };
        if m.is_null() {
            return Err("no viObjectManager".into());
        }
        let r = super::SEARCH;
        let (x, y, z) = (p[0] as f32, p[1] as f32, p[2] as f32);
        let lo = Vec3f { x: x - r, y: y - r, z: z - r };
        let hi = Vec3f { x: x + r, y: y + r, z: z + r };
        const MAX: usize = 512;
        let mut out = vec![std::ptr::null_mut::<c_void>(); MAX];
        for flags in [u32::MAX, 0] {
            // SAFETY: the corners live for the call; `out` has room for MAX.
            let n =
                unsafe { (a.box_list)(m, &lo, &hi, out.as_mut_ptr(), MAX as i32, flags) };
            let n = n.clamp(0, MAX as i32) as usize;
            let found: Vec<usize> = out[..n]
                .iter()
                .map(|p| *p as usize)
                .filter(|&o| is_ship(a, o))
                // SAFETY: a woShip, by its vtable.
                .filter(|&o| unsafe { (a.length)(o as *mut c_void) } >= 300.)
                .collect();
            match found.as_slice() {
                [one] => return Ok(*one),
                [] => (),
                _ => return Err(format!("{} carriers within {r} m", found.len())),
            }
        }
        Err(format!("no carrier within {r} m"))
    }

    pub(super) fn command(ship: usize, idx: i32, cmd: i32) -> Result<(), String> {
        let a = api()?;
        if !(0..4).contains(&idx) || !(0..=2).contains(&cmd) {
            return Err("bad elevator command".into());
        }
        if !is_ship(a, ship) {
            return Err("the ship is gone".into());
        }
        // SAFETY: a woShip, by its vtable; index and command in range.
        unsafe { (a.elev_cmd)(ship as *mut c_void, idx, cmd) };
        Ok(())
    }
}

#[cfg(not(windows))]
mod native {
    pub(super) fn carrier_near(_: [f64; 3]) -> Result<usize, String> {
        Err("Windows only".into())
    }
    pub(super) fn command(_: usize, _: i32, _: i32) -> Result<(), String> {
        Err("Windows only".into())
    }
}

#[cfg(test)]
mod tests {
    use super::{Req, parse};

    #[test]
    fn parses_requests() {
        assert_eq!(parse("lower 0"), Some(Req::Lower(0)));
        assert_eq!(parse(" raise 3 "), Some(Req::Raise(3)));
        assert_eq!(parse("tug on"), Some(Req::TugOn));
        assert_eq!(parse("tug off"), Some(Req::TugOff));
        assert_eq!(parse("lower 4"), None);
        assert_eq!(parse("lower -1"), None);
        assert_eq!(parse("lower"), None);
        assert_eq!(parse("lower 1 2"), None);
        assert_eq!(parse("tug maybe"), None);
        assert_eq!(parse(""), None);
    }
}
