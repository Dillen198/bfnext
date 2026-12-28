//! Moving the player's own aircraft on a carrier deck: the mover for an
//! automatic tow (hangar -> elevator -> parking spot).
//!
//! Only the DCS that owns an aircraft can move it; a server script can't. DCS
//! has no documented way for a mod to do it either (the SDK in
//! `DCS World\API` covers cockpit parameters, draw arguments and a module's
//! own flight model), so this calls functions WorldGeneral.dll exports by
//! name. The DLL's code is packed on disk and is never read: everything here
//! comes from its export table, resolved at run time with GetProcAddress, so
//! there are no hard-coded addresses or offsets to go stale with a DCS patch.
//!
//! | export | what it is |
//! |---|---|
//! | `?globalWorldManager@@3PEAVWorldManager@@EA` | `WorldManager*` global |
//! | `?HumanPtr@WorldManager@@QEAAPEAVMovingObject@@_N@Z` | `MovingObject* WorldManager::HumanPtr(bool)`: our own aircraft |
//! | `?Position@MovingObject@@UEAAAEBV?$wPosition3@M@@XZ` | `virtual const wPosition3<float>& Position()` |
//! | `?ForcePosition@MovingObject@@UEAAXAEBV?$wPosition3@N@@@Z` | `virtual void ForcePosition(const wPosition3<double>&)` |
//! | `??_7MovingObject@@6BviObject@@@` | MovingObject's vtable |
//! | edObjects `?instance@viObjectManager@@2PEAV1@EA` | `viObjectManager*` global |
//! | edObjects `?GetBoxList@viObjectManager@@QEAAHAEBVVec3f@osg@@0PEAPEAVviObject@@HI@Z` | `int GetBoxList(const Vec3f&, const Vec3f&, viObject**, int, unsigned)`: objects in a box |
//! | Transport `??_7woShip@@6BviObject@@@` | woShip's vtable: how a ship is recognised |
//! | Transport `?getElevatorState@woShip@@QEAAHH@Z`, `?setElevatorCommand@woShip@@QEAAXHH@Z`, `?getElevatorY@woShip@@QEAAMH@Z` | the carrier's elevators, numbered from 0; command 1 lowers, 2 raises |
//! | Transport `?getLevelDeck@woShip@@QEBAMXZ`, `?getShipLength@woShip@@QEBAMXZ` | deck height and length |
//!
//! The carrier is found by asking viObjectManager for the objects around us
//! and taking the one whose vtable is woShip's. `probe` first checks that the
//! same search finds our own aircraft at the pointer HumanPtr gave, which
//! confirms the search's arguments and that an object's viObject part is at
//! its start; until it does, the carrier calls refuse. That elevators count
//! from 0 and that 1 lowers and 2 raises is how the BetteraircraftCarrier
//! mod's server DLL calls them.
//!
//! `Position` and `ForcePosition` are virtual, and the aircraft class may
//! override them, so they are called through the aircraft's own vtable. The
//! slot numbers come from finding the two exported functions in
//! MovingObject's vtable at run time.
//!
//! Nothing is assumed that isn't checked first. `probe` compares what
//! `Position` returns with the position DCS's Export API gives Lua
//! (`LoGetSelfData().Position.p`) and refuses unless it is four unit,
//! orthogonal axes and a point within 2 m of it: that checks both the slot and
//! the `wPosition3` layout (a 4x4 matrix: the x, y and z axes, then the
//! point, each followed by 0 or 1; see `WPos`). `place` works only
//! for the aircraft that passed `probe`, and never moves it more than
//! `MAX_STEP` metres in one call, so it can't be used to teleport.
//!
//! ```lua
//! local deck = require('bfcockpit_net').deck
//! local r = deck.probe(p.x, p.y, p.z)   -- r.ok, r.why, r.overridden, r.d ...
//! local m = deck.pose()                  -- 12 numbers: x, y, z axes, point
//! deck.place(m)                          -- true, or nil and why
//! deck.relocate(m)                       -- once per probe, up to 400 m: into the hangar
//! local c = deck.carrier()               -- c.pose, c.length, c.deck, c.typ, c.dist
//! local state, y = deck.elevator(i)      -- i from 0
//! deck.set_elevator(i, cmd)              -- cmd 0 stop, 1 lower, 2 raise
//! deck.others_near(x, y, z, r)           -- objects but us and ships within r m
//! deck.find_tug(x, z, below_y, r)        -- the server's tug, under the sea below us
//! deck.place_tug(m)                      -- move it (within 60 m of us)
//! deck.drop_tug()                        -- forget it
//! ```
//!
//! The tow tractor is a static the server spawns (bflib's deck.rs); DCS drops
//! an unlinked static to the seabed, so `place_tug` lifts it into the hangar
//! on our screen, as the BetteraircraftCarrier mod does. It is moved only if
//! its class uses MovingObject's own Position and ForcePosition, and only
//! after it is found again where it was last put.

use mlua::prelude::*;

/// The farthest `place` moves the aircraft in one call, metres. A tow moves
/// well under a metre a frame.
pub(crate) const MAX_STEP: f64 = 3.0;
/// The farthest `relocate` moves it: from anywhere on the deck to a hangar
/// spot.
pub(crate) const MAX_RELOCATE: f64 = 400.0;
/// How far from us a carrier is looked for, metres.
const CARRIER_RANGE: f32 = 600.0;
/// Elevators a carrier may have; indexes stay below this.
const MAX_ELEVATORS: i32 = 4;
/// How far the probed point may be from the Export API's, metres: the
/// default, for its own-ship data, and the most a caller may ask for (the
/// camera, when a server doesn't export own-ship data).
const PROBE_TOLERANCE: f64 = 2.0;
const PROBE_TOLERANCE_MAX: f64 = 25.0;
/// Entries of MovingObject's vtable searched for the two slots.
const VTABLE_SCAN: usize = 600;

/// A pose as DCS keeps it: the x (forward), y (up) and z (right) axes, then
/// the point, each three numbers.
pub(crate) type Pose = [f64; 12];

/// How DCS keeps a `wPosition3<T>`: a 4x4 matrix, row by row -- the x, y
/// and z axes each with a 0 after them, then the point with a 1 (found in
/// DCS: reading it as twelve packed numbers gave a third axis 0.645 long).
pub(crate) type WPos = [f64; 16];

/// The matrix as DCS keeps it, from our twelve numbers.
pub(crate) fn to_wpos(m: &Pose) -> WPos {
    let mut w = [0f64; 16];
    for row in 0..4 {
        w[4 * row..4 * row + 3].copy_from_slice(&m[3 * row..3 * row + 3]);
    }
    w[15] = 1.;
    w
}

/// Our twelve numbers from DCS's matrix, if its fourth column is 0, 0, 0, 1:
/// anything else means the layout isn't the one we think.
pub(crate) fn from_wpos(w: &WPos) -> Result<Pose, String> {
    let col = [w[3], w[7], w[11], w[15]];
    if col[..3].iter().any(|v| v.abs() > 1e-3) || (col[3] - 1.).abs() > 1e-3 {
        return Err(format!(
            "not a 4x4 position (fourth column {:.3} {:.3} {:.3} {:.3})",
            col[0], col[1], col[2], col[3]
        ));
    }
    let mut m = [0f64; 12];
    for row in 0..4 {
        m[3 * row..3 * row + 3].copy_from_slice(&w[4 * row..4 * row + 3]);
    }
    Ok(m)
}

/// The index of `target` in `vtable`.
pub(crate) fn find_slot(vtable: &[usize], target: usize) -> Option<usize> {
    vtable.iter().position(|&e| e == target)
}

fn dot(a: &[f64], b: &[f64]) -> f64 {
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}

/// Whether `m` reads as a pose: three unit, orthogonal axes, and a point
/// within `tol` metres of `p`. Returns the distance from `p`.
pub(crate) fn check_pose(m: &Pose, p: [f64; 3], tol: f64) -> Result<f64, String> {
    if m.iter().any(|v| !v.is_finite()) {
        return Err("not finite".into());
    }
    let axes = [&m[0..3], &m[3..6], &m[6..9]];
    for (i, a) in axes.iter().enumerate() {
        let n = dot(a, a).sqrt();
        if (n - 1.).abs() > 0.05 {
            return Err(format!("axis {i} has length {n:.3}"));
        }
    }
    for (i, j) in [(0, 1), (0, 2), (1, 2)] {
        let d = dot(axes[i], axes[j]);
        if d.abs() > 0.05 {
            return Err(format!("axes {i} and {j} are not orthogonal ({d:.3})"));
        }
    }
    let d =
        ((m[9] - p[0]).powi(2) + (m[10] - p[1]).powi(2) + (m[11] - p[2]).powi(2)).sqrt();
    if d > tol {
        return Err(format!("point is {d:.1} m from the Export API's"));
    }
    Ok(d)
}

/// How far `to` moves the point of `from`, metres.
pub(crate) fn step(from: &Pose, to: &Pose) -> f64 {
    ((to[9] - from[9]).powi(2)
        + (to[10] - from[10]).powi(2)
        + (to[11] - from[11]).powi(2))
    .sqrt()
}

#[cfg(windows)]
mod native {
    use super::{find_slot, Pose, VTABLE_SCAN};
    use std::ffi::{c_char, c_void, CString};
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Mutex, OnceLock};

    #[repr(C)]
    struct MemoryBasicInformation {
        base: *mut c_void,
        alloc_base: *mut c_void,
        alloc_protect: u32,
        partition: u16,
        region: usize,
        state: u32,
        protect: u32,
        typ: u32,
    }

    #[link(name = "kernel32")]
    extern "system" {
        fn GetModuleHandleA(name: *const c_char) -> *mut c_void;
        fn GetProcAddress(module: *mut c_void, name: *const c_char) -> *const c_void;
        fn VirtualQuery(
            addr: *const c_void,
            buf: *mut MemoryBasicInformation,
            len: usize,
        ) -> usize;
        fn GetModuleHandleExW(
            flags: u32,
            addr: *const u16,
            module: *mut *mut c_void,
        ) -> i32;
    }

    const MEM_COMMIT: u32 = 0x1000;
    const PAGE_NOACCESS: u32 = 0x01;
    const PAGE_GUARD: u32 = 0x100;
    const FROM_ADDRESS: u32 = 0x4;
    const UNCHANGED_REFCOUNT: u32 = 0x2;

    /// `len` bytes at `addr` are committed, readable memory.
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
        mbi.state == MEM_COMMIT
            && mbi.protect & (PAGE_NOACCESS | PAGE_GUARD) == 0
            && mbi.protect != 0
            && addr + len <= mbi.base as usize + mbi.region
    }

    /// `addr` is inside a loaded module (code, not the heap).
    fn in_module(addr: usize) -> bool {
        let mut m = std::ptr::null_mut();
        // SAFETY: FROM_ADDRESS takes any address; UNCHANGED_REFCOUNT means
        // nothing to release.
        unsafe {
            GetModuleHandleExW(
                FROM_ADDRESS | UNCHANGED_REFCOUNT,
                addr as *const u16,
                &mut m,
            ) != 0
        }
    }

    type HumanPtrFn = unsafe extern "C" fn(*mut c_void, bool) -> *mut c_void;
    type PositionFn = unsafe extern "C" fn(*mut c_void) -> *const f32;
    type ForceFn = unsafe extern "C" fn(*mut c_void, *const f64);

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
    type ElevStateFn = unsafe extern "C" fn(*mut c_void, i32) -> i32;
    type ElevCmdFn = unsafe extern "C" fn(*mut c_void, i32, i32);
    type ElevYFn = unsafe extern "C" fn(*mut c_void, i32) -> f32;
    type ShipFloatFn = unsafe extern "C" fn(*mut c_void) -> f32;
    type ShipIntFn = unsafe extern "C" fn(*mut c_void) -> i32;
    type ChocksFn = unsafe extern "C" fn(*mut c_void, i32, bool);
    type TypeFn = unsafe extern "C" fn(*mut c_void) -> *const u8;

    struct Api {
        world_manager: usize,
        human_ptr: HumanPtrFn,
        force: usize,
        position: usize,
        force_slot: usize,
        /// Every slot holding MovingObject's Position: `Position()` and
        /// `Position(double)` are one function in MovingObject, so both
        /// slots match, but an aircraft overrides them apart. The probe
        /// keeps the one that gives our point (POS_SLOT).
        pos_slots: Vec<usize>,
    }

    /// The Position slot the probe confirmed; usize::MAX = none yet.
    static POS_SLOT: AtomicUsize = AtomicUsize::new(usize::MAX);

    fn pos_slot() -> Result<usize, String> {
        match POS_SLOT.load(Ordering::Relaxed) {
            usize::MAX => Err("not probed".into()),
            s => Ok(s),
        }
    }

    /// What finding and working a carrier needs. Optional: without it the
    /// aircraft can still be moved.
    struct ShipApi {
        manager: usize,
        box_list: BoxListFn,
        ship_vt: usize,
        elev_state: ElevStateFn,
        elev_cmd: ElevCmdFn,
        elev_y: ElevYFn,
        level_deck: ShipFloatFn,
        length: ShipFloatFn,
        typ: TypeFn,
        /// `woShip::getNumParking` and `SetWheelchocksFlag(int, bool)`:
        /// the carrier's own chocks and chains, by parking spot. Optional.
        chocks: Option<(ShipIntFn, ChocksFn)>,
    }

    fn module(name: &std::ffi::CStr) -> Result<*mut c_void, String> {
        // SAFETY: a NUL-terminated name; only looks up an already-loaded module.
        let m = unsafe { GetModuleHandleA(name.as_ptr()) };
        if m.is_null() {
            Err(format!("{} is not loaded", name.to_string_lossy()))
        } else {
            Ok(m)
        }
    }

    fn sym(module: *mut c_void, dll: &str, name: &str) -> Result<usize, String> {
        let c = CString::new(name).map_err(|e| e.to_string())?;
        // SAFETY: c is NUL-terminated; module is a loaded module's handle.
        let p = unsafe { GetProcAddress(module, c.as_ptr()) } as usize;
        if p == 0 {
            Err(format!("{dll} has no {name}"))
        } else {
            Ok(p)
        }
    }

    /// A vtable's entries, up to the first that isn't code.
    fn vtable_entries(vt: usize) -> Vec<usize> {
        let mut entries = Vec::with_capacity(VTABLE_SCAN);
        for i in 0..VTABLE_SCAN {
            let at = vt + 8 * i;
            if !readable(at, 8) {
                break;
            }
            // SAFETY: checked readable just above.
            let e = unsafe { *(at as *const usize) };
            if !in_module(e) {
                break;
            }
            entries.push(e);
        }
        entries
    }

    fn resolve() -> Result<Api, String> {
        let wg = module(c"WorldGeneral.dll")?;
        let s = |n: &str| sym(wg, "WorldGeneral.dll", n);
        let world_manager = s("?globalWorldManager@@3PEAVWorldManager@@EA")?;
        let human_ptr = s("?HumanPtr@WorldManager@@QEAAPEAVMovingObject@@_N@Z")?;
        let position = s("?Position@MovingObject@@UEAAAEBV?$wPosition3@M@@XZ")?;
        let force = s("?ForcePosition@MovingObject@@UEAAXAEBV?$wPosition3@N@@@Z")?;
        let entries = vtable_entries(s("??_7MovingObject@@6BviObject@@@")?);
        let force_slot = find_slot(&entries, force).ok_or_else(|| {
            format!(
                "ForcePosition is not in MovingObject's vtable ({} entries)",
                entries.len()
            )
        })?;
        let forces = entries.iter().filter(|&&e| e == force).count();
        if forces != 1 {
            return Err(format!(
                "ForcePosition is in MovingObject's vtable {forces} times"
            ));
        }
        let pos_slots: Vec<usize> =
            (0..entries.len()).filter(|&i| entries[i] == position).collect();
        if pos_slots.is_empty() || pos_slots.len() > 4 {
            return Err(format!(
                "Position is in MovingObject's vtable {} times ({} entries)",
                pos_slots.len(),
                entries.len()
            ));
        }
        // SAFETY: GetProcAddress found this export; its mangled name is the
        // signature `MovingObject* WorldManager::HumanPtr(bool)`, and on x64
        // a member function is the C ABI with `this` first.
        let human_ptr = unsafe { std::mem::transmute::<usize, HumanPtrFn>(human_ptr) };
        Ok(Api { world_manager, human_ptr, force, position, force_slot, pos_slots })
    }

    fn resolve_ship() -> Result<ShipApi, String> {
        let ed = module(c"edObjects.dll")?;
        let tr = module(c"Transport.dll")?;
        let wg = module(c"WorldGeneral.dll")?;
        let e = |n: &str| sym(ed, "edObjects.dll", n);
        let t = |n: &str| sym(tr, "Transport.dll", n);
        let manager = e("?instance@viObjectManager@@2PEAV1@EA")?;
        let box_list =
            e("?GetBoxList@viObjectManager@@QEAAHAEBVVec3f@osg@@0PEAPEAVviObject@@HI@Z")?;
        let ship_vt = t("??_7woShip@@6BviObject@@@")?;
        let elev_state = t("?getElevatorState@woShip@@QEAAHH@Z")?;
        let elev_cmd = t("?setElevatorCommand@woShip@@QEAAXHH@Z")?;
        let elev_y = t("?getElevatorY@woShip@@QEAAMH@Z")?;
        let level_deck = t("?getLevelDeck@woShip@@QEBAMXZ")?;
        let length = t("?getShipLength@woShip@@QEBAMXZ")?;
        let typ = sym(wg, "WorldGeneral.dll", "?Type@MovingObject@@QEBAAEBVwsType@@XZ")?;
        let chocks = t("?getNumParking@woShip@@QEBAHXZ")
            .and_then(|n| Ok((n, t("?SetWheelchocksFlag@woShip@@QEAAXH_N@Z")?)))
            .ok();
        // SAFETY: each is the export its mangled name describes (see the
        // table at the top); on x64 a member function is the C ABI with
        // `this` first, and a float comes back in xmm0 as it does for C.
        unsafe {
            use std::mem::transmute as tm;
            Ok(ShipApi {
                manager,
                box_list: tm::<usize, BoxListFn>(box_list),
                ship_vt,
                elev_state: tm::<usize, ElevStateFn>(elev_state),
                elev_cmd: tm::<usize, ElevCmdFn>(elev_cmd),
                elev_y: tm::<usize, ElevYFn>(elev_y),
                level_deck: tm::<usize, ShipFloatFn>(level_deck),
                length: tm::<usize, ShipFloatFn>(length),
                typ: tm::<usize, TypeFn>(typ),
                chocks: chocks
                    .map(|(n, f)| (tm::<usize, ShipIntFn>(n), tm::<usize, ChocksFn>(f))),
            })
        }
    }

    fn api() -> Result<&'static Api, String> {
        static API: OnceLock<Result<Api, String>> = OnceLock::new();
        API.get_or_init(resolve).as_ref().map_err(Clone::clone)
    }

    fn ship_api() -> Result<&'static ShipApi, String> {
        static API: OnceLock<Result<ShipApi, String>> = OnceLock::new();
        API.get_or_init(resolve_ship).as_ref().map_err(Clone::clone)
    }

    /// What `probe` established, for the calls after it.
    struct Probed {
        /// The aircraft that passed, so `place` moves only that one.
        obj: usize,
        /// The flags GetBoxList found our aircraft with; None = the carrier
        /// calls refuse.
        box_flags: Option<u32>,
        /// `relocate` has been used.
        relocated: bool,
    }
    static PROBED: Mutex<Option<Probed>> = Mutex::new(None);

    fn probed_state() -> std::sync::MutexGuard<'static, Option<Probed>> {
        PROBED.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Our own aircraft and its vtable's entries at the two slots.
    struct Human {
        obj: *mut c_void,
        force: usize,
        position: usize,
    }

    /// The object HumanPtr(flag) gives, if it is readable.
    fn human_obj(api: &Api, flag: bool) -> Result<*mut c_void, String> {
        if !readable(api.world_manager, 8) {
            return Err("globalWorldManager is not readable".into());
        }
        // SAFETY: checked readable just above.
        let wm = unsafe { *(api.world_manager as *const *mut c_void) };
        if wm.is_null() {
            return Err("no world".into());
        }
        // SAFETY: wm is the live WorldManager; HumanPtr only looks up the
        // player's object.
        let obj = unsafe { (api.human_ptr)(wm, flag) };
        if obj.is_null() || !readable(obj as usize, 8) {
            return Err("no aircraft of ours".into());
        }
        Ok(obj)
    }

    /// Our aircraft, with the Position slot the probe confirmed.
    fn human(api: &Api, flag: bool) -> Result<Human, String> {
        let obj = human_obj(api, flag)?;
        let (force, position) = slots(api, obj as usize)?;
        Ok(Human { obj, force, position })
    }

    /// The entry at `slot` of `obj`'s vtable, if it is code.
    fn entry_at(obj: usize, slot: usize) -> Result<usize, String> {
        // SAFETY: the caller checked obj is readable for 8 bytes.
        let vt = unsafe { *(obj as *const usize) };
        if !readable(vt + 8 * slot, 8) {
            return Err("its vtable is not readable".into());
        }
        // SAFETY: checked readable just above.
        let e = unsafe { *((vt + 8 * slot) as *const usize) };
        if !in_module(e) {
            return Err("its vtable doesn't point at code".into());
        }
        Ok(e)
    }

    /// The ForcePosition and (confirmed) Position entries of `obj`'s vtable.
    fn slots(api: &Api, obj: usize) -> Result<(usize, usize), String> {
        Ok((entry_at(obj, api.force_slot)?, entry_at(obj, pos_slot()?)?))
    }

    fn read_pose_of(obj: *mut c_void, position: usize) -> Result<Pose, String> {
        // SAFETY: `position` is the object's own Position() from its vtable,
        // at the slot where MovingObject keeps Position().
        let p = unsafe {
            let f = std::mem::transmute::<usize, PositionFn>(position);
            f(obj)
        };
        if !readable(p as usize, 16 * 4) {
            return Err("Position() returned unreadable memory".into());
        }
        let mut w = [0f64; 16];
        for (i, v) in w.iter_mut().enumerate() {
            // SAFETY: 16 floats were checked readable above.
            *v = f64::from(unsafe { *p.add(i) });
        }
        super::from_wpos(&w)
    }

    fn read_pose(h: &Human) -> Result<Pose, String> {
        read_pose_of(h.obj, h.position)
    }

    /// `n` bytes at `addr` in hex, or "unreadable".
    fn hex(addr: usize, n: usize) -> String {
        if !readable(addr, n) {
            return "unreadable".into();
        }
        // SAFETY: checked readable just above.
        let b = unsafe { std::slice::from_raw_parts(addr as *const u8, n) };
        b.iter().map(|x| format!("{x:02x}")).collect::<Vec<_>>().join(" ")
    }

    /// `n` floats at `p`, or "unreadable".
    fn floats(p: usize, n: usize) -> String {
        if !readable(p, 4 * n) {
            return "unreadable".into();
        }
        (0..n)
            // SAFETY: n floats were checked readable above.
            .map(|i| format!("{:.3}", unsafe { *(p as *const f32).add(i) }))
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// How much of `max` bytes from `addr` can be read, in 256-byte steps.
    fn readable_len(addr: usize, max: usize) -> usize {
        let mut n = 0;
        while n < max && readable(addr + n, 256) {
            n += 256;
        }
        n
    }

    /// Everything known about where DCS keeps our aircraft's position, for
    /// the log: Position()'s sixteen numbers and its code, the other
    /// position getters' code, and every copy of a point near `p` (x and z within
    /// 5 m) in the object's first 16 KB, in floats and doubles. Reads only,
    /// apart from Position(), which probe calls too.
    pub(super) fn dump(p: [f64; 3]) -> Vec<String> {
        let mut out = Vec::new();
        let api = match api() {
            Ok(a) => a,
            Err(e) => return vec![e],
        };
        let wg = match module(c"WorldGeneral.dll") {
            Ok(m) => m,
            Err(e) => return vec![e],
        };
        let entries = sym(wg, "WorldGeneral.dll", "??_7MovingObject@@6BviObject@@@")
            .map(vtable_entries)
            .unwrap_or_default();
        let slot_of = |name: &str| {
            sym(wg, "WorldGeneral.dll", name).ok().and_then(|f| find_slot(&entries, f))
        };
        let get_pos = slot_of("?GetPosition@MovingObject@@UEAAAEBV?$wPosition3@M@@XZ");
        let get_point = slot_of("?GetPoint@MovingObject@@UEAA?AVVec3d@osg@@XZ");
        out.push(format!(
            "slots: ForcePosition {} Position {:?} GetPosition {get_pos:?} GetPoint {get_point:?} ({} entries)",
            api.force_slot,
            api.pos_slots,
            entries.len()
        ));
        out.push(format!(
            "MovingObject's Position code {}; ForcePosition code {}",
            hex(api.position, 16),
            hex(api.force, 16)
        ));
        let mut seen = Vec::new();
        for flag in [false, true] {
            let obj = match human_obj(api, flag) {
                Ok(o) => o as usize,
                Err(e) => {
                    out.push(format!("HumanPtr({flag}): {e}"));
                    continue;
                }
            };
            if seen.contains(&obj) {
                out.push(format!("HumanPtr({flag}): the same object"));
                continue;
            }
            seen.push(obj);
            match entry_at(obj, api.force_slot) {
                Ok(f) => out.push(format!(
                    "HumanPtr({flag}): own ForcePosition {}; its code {}",
                    f == api.force,
                    hex(f, 16)
                )),
                Err(e) => out.push(format!("HumanPtr({flag}): ForcePosition {e}")),
            }
            for &slot in &api.pos_slots {
                let position = match entry_at(obj, slot) {
                    Ok(f) => f,
                    Err(e) => {
                        out.push(format!("  slot {slot}: {e}"));
                        continue;
                    }
                };
                // SAFETY: the object's own entry at a Position slot; the
                // probe calls these too.
                let m = unsafe {
                    std::mem::transmute::<usize, PositionFn>(position)(obj as *mut c_void)
                };
                out.push(format!(
                    "  slot {slot}: own {} code {} -> object+{:#x}: {}",
                    position == api.position,
                    hex(position, 16),
                    (m as usize).wrapping_sub(obj),
                    floats(m as usize, 16)
                ));
            }
            // Only their code is read: calling GetPosition crashed DCS
            // (it isn't a plain getter).
            for (name, slot) in [("GetPosition", get_pos), ("GetPoint", get_point)] {
                if let Some(f) = slot.and_then(|s| entry_at(obj, s).ok()) {
                    out.push(format!("  {name} code {}", hex(f, 32)));
                }
            }
            out.push(format!("  floats at +0x160: {}", floats(obj + 0x160, 40)));
            let len = readable_len(obj, 0x4000);
            let near = |x: f64, z: f64| (x - p[0]).abs() < 5. && (z - p[2]).abs() < 5.;
            let mut hits = Vec::new();
            let mut off = 0;
            while off + 12 <= len && hits.len() < 24 {
                // SAFETY: off + 12 is within the readable span.
                let f = |i: usize| unsafe { *((obj + off + 4 * i) as *const f32) } as f64;
                if near(f(0), f(2)) {
                    hits.push(format!(
                        "f32+{off:#x}={:.2},{:.2},{:.2}",
                        f(0),
                        f(1),
                        f(2)
                    ));
                }
                if off % 8 == 0 && off + 24 <= len {
                    // SAFETY: off + 24 is within the readable span.
                    let d = |i: usize| unsafe { *((obj + off + 8 * i) as *const f64) };
                    if near(d(0), d(2)) {
                        hits.push(format!(
                            "f64+{off:#x}={:.2},{:.2},{:.2}",
                            d(0),
                            d(1),
                            d(2)
                        ));
                    }
                }
                off += 4;
            }
            out.push(format!(
                "  copies of our point in {len:#x} bytes: {}",
                hits.join(" ")
            ));
        }
        out
    }

    /// The objects GetBoxList gives for a cube `r` around `c`.
    fn box_list(
        s: &ShipApi,
        c: [f64; 3],
        r: f32,
        flags: u32,
    ) -> Result<Vec<usize>, String> {
        if !readable(s.manager, 8) {
            return Err("viObjectManager is not readable".into());
        }
        // SAFETY: checked readable just above.
        let m = unsafe { *(s.manager as *const *mut c_void) };
        if m.is_null() {
            return Err("no viObjectManager".into());
        }
        let (x, y, z) = (c[0] as f32, c[1] as f32, c[2] as f32);
        let a = Vec3f { x: x - r, y: y - r, z: z - r };
        let b = Vec3f { x: x + r, y: y + r, z: z + r };
        box_corners(s, m, &a, &b, flags)
    }

    fn box_corners(
        s: &ShipApi,
        m: *mut c_void,
        a: &Vec3f,
        b: &Vec3f,
        flags: u32,
    ) -> Result<Vec<usize>, String> {
        const MAX: usize = 512;
        let mut out = vec![std::ptr::null_mut::<c_void>(); MAX];
        // SAFETY: the corners live for the call; `out` has room for MAX
        // pointers, which is the count passed.
        let n = unsafe { (s.box_list)(m, a, b, out.as_mut_ptr(), MAX as i32, flags) };
        let n = n.clamp(0, MAX as i32) as usize;
        Ok(out[..n].iter().map(|p| *p as usize).filter(|&p| p != 0).collect())
    }

    pub(super) struct Probe {
        pub ok: bool,
        pub why: String,
        pub overridden: bool,
        pub force_slot: usize,
        pub pos_slot: usize,
        pub d: f64,
        pub flag: bool,
        pub box_ok: bool,
        pub box_why: String,
        pub box_n: usize,
        /// Where the first candidate HumanPtr gave says it is, even when it
        /// didn't pass: to see what went wrong.
        pub seen: Option<[f64; 3]>,
    }

    pub(super) fn probe(p: [f64; 3], tol: f64) -> Probe {
        let mut r = Probe {
            ok: false,
            why: String::new(),
            overridden: false,
            force_slot: 0,
            pos_slot: 0,
            d: f64::NAN,
            flag: false,
            box_ok: false,
            box_why: String::new(),
            box_n: 0,
            seen: None,
        };
        *probed_state() = None;
        let api = match api() {
            Ok(a) => a,
            Err(e) => {
                r.why = e;
                return r;
            }
        };
        r.force_slot = api.force_slot;
        POS_SLOT.store(usize::MAX, Ordering::Relaxed);
        // What HumanPtr's bool means isn't known: try both, and each slot
        // that may be Position(): the one without a time gives our point.
        let mut why = Vec::new();
        let mut found = None;
        'search: for flag in [false, true] {
            let obj = match human_obj(api, flag) {
                Ok(o) => o,
                Err(e) => {
                    why.push(format!("HumanPtr({flag}): {e}"));
                    continue;
                }
            };
            for &slot in &api.pos_slots {
                let checked = entry_at(obj as usize, slot).and_then(|position| {
                    let m = read_pose_of(obj, position)?;
                    r.seen.get_or_insert([m[9], m[10], m[11]]);
                    let d = super::check_pose(&m, p, tol)?;
                    let force = entry_at(obj as usize, api.force_slot)?;
                    Ok((Human { obj, force, position }, d))
                });
                match checked {
                    Ok((h, d)) => {
                        r.flag = flag;
                        r.d = d;
                        r.pos_slot = slot;
                        r.overridden = h.force != api.force || h.position != api.position;
                        POS_SLOT.store(slot, Ordering::Relaxed);
                        found = Some(h);
                        break 'search;
                    }
                    Err(e) => why.push(format!("HumanPtr({flag}) slot {slot}: {e}")),
                }
            }
        }
        let Some(h) = found else {
            r.why = why.join("; ");
            return r;
        };
        r.ok = true;
        // Does the object search find us where HumanPtr says we are?
        let mut box_flags = None;
        match ship_api() {
            Err(e) => r.box_why = e,
            Ok(s) => {
                for flags in [u32::MAX, 0] {
                    match box_list(s, p, 50., flags) {
                        Err(e) => {
                            r.box_why = e;
                            break;
                        }
                        Ok(list) => {
                            r.box_n = list.len();
                            if list.contains(&(h.obj as usize)) {
                                box_flags = Some(flags);
                                break;
                            }
                            r.box_why = format!(
                                "the object search ({} objects, flags {flags:#x}) doesn't have our aircraft",
                                list.len()
                            );
                        }
                    }
                }
            }
        }
        r.box_ok = box_flags.is_some();
        if r.box_ok {
            r.box_why.clear();
        }
        *probed_state() =
            Some(Probed { obj: h.obj as usize, box_flags, relocated: false });
        r
    }

    fn probed(api: &Api) -> Result<Human, String> {
        let want = probed_state().as_ref().map(|p| p.obj).ok_or("not probed")?;
        for flag in [false, true] {
            if let Ok(h) = human(api, flag) {
                if h.obj as usize == want {
                    return Ok(h);
                }
            }
        }
        Err("not the aircraft that was probed".into())
    }

    pub(super) fn pose() -> Result<Pose, String> {
        let api = api()?;
        read_pose(&probed(api)?)
    }

    fn force(h: &Human, to: &Pose) {
        // SAFETY: `force` is the aircraft's own ForcePosition from its
        // vtable; `to` is twelve doubles, the wPosition3<double> layout that
        // probe checked in its float form.
        unsafe {
            let f = std::mem::transmute::<usize, ForceFn>(h.force);
            let w = super::to_wpos(to);
            f(h.obj, w.as_ptr());
        }
    }

    pub(super) fn place(to: &Pose) -> Result<(), String> {
        let api = api()?;
        let h = probed(api)?;
        let from = read_pose(&h)?;
        let s = super::step(&from, to);
        if !(s <= super::MAX_STEP) {
            return Err(format!("a {s:.1} m step is more than {} m", super::MAX_STEP));
        }
        super::check_pose(to, [to[9], to[10], to[11]], super::PROBE_TOLERANCE)?;
        force(&h, to);
        Ok(())
    }

    pub(super) fn relocate(to: &Pose) -> Result<(), String> {
        let api = api()?;
        let h = probed(api)?;
        if probed_state().as_ref().is_some_and(|p| p.relocated) {
            return Err("already relocated once since the probe".into());
        }
        let from = read_pose(&h)?;
        let s = super::step(&from, to);
        if !(s <= super::MAX_RELOCATE) {
            return Err(format!(
                "a {s:.0} m move is more than {} m",
                super::MAX_RELOCATE
            ));
        }
        let c = nearest_carrier([from[9], from[10], from[11]])?;
        let ds = super::step(&c.pose, to);
        if !(ds <= c.length as f64) {
            return Err(format!("the target is {ds:.0} m from the carrier"));
        }
        super::check_pose(to, [to[9], to[10], to[11]], super::PROBE_TOLERANCE)?;
        force(&h, to);
        if let Some(p) = probed_state().as_mut() {
            p.relocated = true;
        }
        Ok(())
    }

    pub(super) struct Carrier {
        obj: usize,
        pub pose: Pose,
        pub length: f32,
        pub deck: f32,
        pub typ: String,
        pub dist: f64,
    }

    fn nearest_carrier(p: [f64; 3]) -> Result<Carrier, String> {
        let api = api()?;
        let s = ship_api()?;
        let flags = probed_state()
            .as_ref()
            .ok_or("not probed")?
            .box_flags
            .ok_or("the object search wasn't confirmed by the probe")?;
        let mut best: Option<Carrier> = None;
        for obj in box_list(s, p, super::CARRIER_RANGE, flags)? {
            if !readable(obj, 8) {
                continue;
            }
            // SAFETY: checked readable just above.
            if unsafe { *(obj as *const usize) } != s.ship_vt {
                continue;
            }
            let Ok((_, position)) = slots(api, obj) else { continue };
            let Ok(pose) = read_pose_of(obj as *mut c_void, position) else { continue };
            if super::check_pose(
                &pose,
                [pose[9], pose[10], pose[11]],
                super::PROBE_TOLERANCE,
            )
            .is_err()
            {
                continue;
            }
            let dist = ((pose[9] - p[0]).powi(2) + (pose[11] - p[2]).powi(2)).sqrt();
            if best.as_ref().is_some_and(|b| b.dist <= dist) {
                continue;
            }
            let ship = obj as *mut c_void;
            // SAFETY: obj is a woShip (its vtable is woShip's), so these
            // woShip and MovingObject members apply to it.
            let (length, deck, t) =
                unsafe { ((s.length)(ship), (s.level_deck)(ship), (s.typ)(ship)) };
            let typ = if readable(t as usize, 8) {
                // SAFETY: 8 bytes checked readable just above.
                let b = unsafe { std::slice::from_raw_parts(t, 8) };
                b.iter().map(|x| format!("{x:02x}")).collect::<String>()
            } else {
                String::new()
            };
            best = Some(Carrier { obj, pose, length, deck, typ, dist });
        }
        best.ok_or_else(|| format!("no ship within {} m", super::CARRIER_RANGE))
    }

    pub(super) fn carrier() -> Result<Carrier, String> {
        let p = pose()?;
        nearest_carrier([p[9], p[10], p[11]])
    }

    /// How many objects other than our aircraft and ships have their point
    /// within `r` metres of `c`: is a parking stand taken?
    pub(super) fn others_near(c: [f64; 3], r: f64) -> Result<usize, String> {
        let api = api()?;
        let s = ship_api()?;
        let (me, flags) = {
            let st = probed_state();
            let p = st.as_ref().ok_or("not probed")?;
            (p.obj, p.box_flags.ok_or("the object search wasn't confirmed by the probe")?)
        };
        let r = r.clamp(1., 50.);
        let mut n = 0;
        for obj in box_list(s, c, r as f32, flags)? {
            if obj == me || !readable(obj, 8) {
                continue;
            }
            // SAFETY: checked readable just above.
            if unsafe { *(obj as *const usize) } == s.ship_vt {
                continue;
            }
            let Ok((_, position)) = slots(api, obj) else { continue };
            let Ok(pose) = read_pose_of(obj as *mut c_void, position) else { continue };
            let d = ((pose[9] - c[0]).powi(2)
                + (pose[10] - c[1]).powi(2)
                + (pose[11] - c[2]).powi(2))
            .sqrt();
            if pose.iter().all(|v| v.is_finite()) && d <= r {
                n += 1;
            }
        }
        Ok(n)
    }

    /// The tow tractor the server spawned for us: a static it couldn't put
    /// in the hangar, so it lies under the sea below us until `place_tug`
    /// brings it up. `last` is where we last put it, to find it again.
    struct TugObj {
        obj: usize,
        last: [f64; 3],
    }
    static TUG: Mutex<Option<TugObj>> = Mutex::new(None);

    fn tug_state() -> std::sync::MutexGuard<'static, Option<TugObj>> {
        TUG.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Moved only if its class uses MovingObject's own Position and
    /// ForcePosition: anything else is refused rather than called.
    fn plain_mover(api: &Api, obj: usize) -> bool {
        readable(obj, 8)
            && slots(api, obj).is_ok_and(|(f, p)| f == api.force && p == api.position)
    }

    fn objects_in(lo: [f64; 3], hi: [f64; 3]) -> Result<Vec<usize>, String> {
        let s = ship_api()?;
        let flags = probed_state()
            .as_ref()
            .ok_or("not probed")?
            .box_flags
            .ok_or("the object search wasn't confirmed by the probe")?;
        if !readable(s.manager, 8) {
            return Err("viObjectManager is not readable".into());
        }
        // SAFETY: checked readable just above.
        let m = unsafe { *(s.manager as *const *mut c_void) };
        if m.is_null() {
            return Err("no viObjectManager".into());
        }
        let a = Vec3f { x: lo[0] as f32, y: lo[1] as f32, z: lo[2] as f32 };
        let b = Vec3f { x: hi[0] as f32, y: hi[1] as f32, z: hi[2] as f32 };
        box_corners(s, m, &a, &b, flags)
    }

    /// Look for our tug: a plain MovingObject within `r` metres of (x, z)
    /// across, anywhere below `below_y` (under the sea). Returns how far it
    /// is across from (x, z).
    pub(super) fn find_tug(x: f64, z: f64, below_y: f64, r: f64) -> Result<f64, String> {
        let api = api()?;
        let s = ship_api()?;
        let me = probed_state().as_ref().map(|p| p.obj).ok_or("not probed")?;
        let r = r.clamp(1., 50.);
        let mut best: Option<(usize, f64, [f64; 3])> = None;
        for obj in objects_in([x - r, -12000., z - r], [x + r, below_y, z + r])? {
            if obj == me || !readable(obj, 8) {
                continue;
            }
            // SAFETY: checked readable just above.
            if unsafe { *(obj as *const usize) } == s.ship_vt || !plain_mover(api, obj) {
                continue;
            }
            let Ok(pose) = read_pose_of(obj as *mut c_void, api.position) else {
                continue;
            };
            if super::check_pose(
                &pose,
                [pose[9], pose[10], pose[11]],
                super::PROBE_TOLERANCE,
            )
            .is_err()
                || pose[10] > below_y
            {
                continue;
            }
            let d = ((pose[9] - x).powi(2) + (pose[11] - z).powi(2)).sqrt();
            if best.is_none_or(|b| d < b.1) {
                best = Some((obj, d, [pose[9], pose[10], pose[11]]));
            }
        }
        let (obj, d, last) = best.ok_or("no tug below us")?;
        *tug_state() = Some(TugObj { obj, last });
        Ok(d)
    }

    /// Put our tug at `to`, which must be within 60 m of our aircraft. The
    /// tug is looked for again where it was last put first, so one the server
    /// has since removed is never touched.
    pub(super) fn place_tug(to: &Pose) -> Result<(), String> {
        let api = api()?;
        let h = probed(api)?;
        let me = read_pose(&h)?;
        super::check_pose(to, [me[9], me[10], me[11]], 60.)?;
        let mut st = tug_state();
        let t = st.as_mut().ok_or("no tug")?;
        let l = t.last;
        let still = objects_in(
            [l[0] - 3., l[1] - 3., l[2] - 3.],
            [l[0] + 3., l[1] + 3., l[2] + 3.],
        )?
        .contains(&t.obj);
        if !still || !plain_mover(api, t.obj) {
            *st = None;
            return Err("the tug is gone".into());
        }
        // SAFETY: a live object with MovingObject's own ForcePosition (just
        // checked); `to` is twelve doubles, a wPosition3<double>.
        unsafe {
            let f = std::mem::transmute::<usize, ForceFn>(api.force);
            let w = super::to_wpos(to);
            f(t.obj as *mut c_void, w.as_ptr());
        }
        t.last = [to[9], to[10], to[11]];
        Ok(())
    }

    pub(super) fn drop_tug() {
        *tug_state() = None;
    }

    fn elevator_index(i: i32) -> Result<i32, String> {
        if (0..super::MAX_ELEVATORS).contains(&i) {
            Ok(i)
        } else {
            Err(format!("elevator {i} is not 0..{}", super::MAX_ELEVATORS - 1))
        }
    }

    pub(super) fn elevator(i: i32) -> Result<(i32, f32), String> {
        let i = elevator_index(i)?;
        let s = ship_api()?;
        let c = carrier()?;
        let ship = c.obj as *mut c_void;
        // SAFETY: c.obj is a woShip; i is within the elevators a carrier has.
        Ok(unsafe { ((s.elev_state)(ship, i), (s.elev_y)(ship, i)) })
    }

    /// Sets the carrier's chocks flag on every parking spot (this client's
    /// view only); how many spots it has.
    pub(super) fn ship_chocks(on: bool) -> Result<i32, String> {
        let s = ship_api()?;
        let (num, set) = s.chocks.ok_or("Transport.dll has no SetWheelchocksFlag")?;
        let c = carrier()?;
        let ship = c.obj as *mut c_void;
        // SAFETY: c.obj is a woShip; getNumParking is a const getter.
        let n = unsafe { num(ship) };
        if !(1..=200).contains(&n) {
            return Err(format!("the carrier says it has {n} parking spots"));
        }
        for i in 0..n {
            // SAFETY: c.obj is a woShip and i is one of its parking spots.
            unsafe { set(ship, i, on) };
        }
        Ok(n)
    }

    pub(super) fn set_elevator(i: i32, cmd: i32) -> Result<(), String> {
        let i = elevator_index(i)?;
        if !(0..=2).contains(&cmd) {
            return Err(format!("command {cmd} is not 0, 1 or 2"));
        }
        let s = ship_api()?;
        let c = carrier()?;
        // SAFETY: c.obj is a woShip; i and cmd are in range.
        unsafe { (s.elev_cmd)(c.obj as *mut c_void, i, cmd) };
        Ok(())
    }
}

#[cfg(not(windows))]
mod native {
    use super::Pose;
    pub(super) struct Probe {
        pub ok: bool,
        pub why: String,
        pub overridden: bool,
        pub force_slot: usize,
        pub pos_slot: usize,
        pub d: f64,
        pub flag: bool,
        pub box_ok: bool,
        pub box_why: String,
        pub box_n: usize,
        pub seen: Option<[f64; 3]>,
    }
    pub(super) struct Carrier {
        pub pose: Pose,
        pub length: f32,
        pub deck: f32,
        pub typ: String,
        pub dist: f64,
    }
    const NO: &str = "Windows only";
    pub(super) fn probe(_: [f64; 3], _: f64) -> Probe {
        Probe {
            ok: false,
            why: NO.into(),
            overridden: false,
            force_slot: 0,
            pos_slot: 0,
            d: f64::NAN,
            flag: false,
            box_ok: false,
            box_why: NO.into(),
            box_n: 0,
            seen: None,
        }
    }
    pub(super) fn pose() -> Result<Pose, String> {
        Err(NO.into())
    }
    pub(super) fn place(_: &Pose) -> Result<(), String> {
        Err(NO.into())
    }
    pub(super) fn relocate(_: &Pose) -> Result<(), String> {
        Err(NO.into())
    }
    pub(super) fn carrier() -> Result<Carrier, String> {
        Err(NO.into())
    }
    pub(super) fn others_near(_: [f64; 3], _: f64) -> Result<usize, String> {
        Err(NO.into())
    }
    pub(super) fn find_tug(_: f64, _: f64, _: f64, _: f64) -> Result<f64, String> {
        Err(NO.into())
    }
    pub(super) fn place_tug(_: &Pose) -> Result<(), String> {
        Err(NO.into())
    }
    pub(super) fn drop_tug() {}
    pub(super) fn dump(_: [f64; 3]) -> Vec<String> {
        vec![NO.into()]
    }
    pub(super) fn elevator(_: i32) -> Result<(i32, f32), String> {
        Err(NO.into())
    }
    pub(super) fn set_elevator(_: i32, _: i32) -> Result<(), String> {
        Err(NO.into())
    }
    pub(super) fn ship_chocks(_: bool) -> Result<i32, String> {
        Err(NO.into())
    }
}

fn lua_probe(
    lua: &Lua,
    (x, y, z, tol): (f64, f64, f64, Option<f64>),
) -> LuaResult<LuaTable> {
    let tol = tol
        .filter(|t| t.is_finite())
        .unwrap_or(PROBE_TOLERANCE)
        .clamp(PROBE_TOLERANCE, PROBE_TOLERANCE_MAX);
    let r = native::probe([x, y, z], tol);
    let t = lua.create_table()?;
    t.set("ok", r.ok)?;
    t.set("why", r.why)?;
    t.set("overridden", r.overridden)?;
    t.set("force_slot", r.force_slot)?;
    t.set("pos_slot", r.pos_slot)?;
    t.set("d", r.d)?;
    t.set("flag", r.flag)?;
    t.set("box_ok", r.box_ok)?;
    t.set("box_why", r.box_why)?;
    t.set("box_n", r.box_n)?;
    if let Some(p) = r.seen {
        t.set("seen", lua.create_sequence_from(p)?)?;
    }
    Ok(t)
}

fn lua_pose(lua: &Lua, (): ()) -> LuaResult<(LuaValue, Option<String>)> {
    match native::pose() {
        Ok(m) => Ok((LuaValue::Table(lua.create_sequence_from(m)?), None)),
        Err(e) => Ok((LuaValue::Nil, Some(e))),
    }
}

fn pose_arg(t: &LuaTable) -> LuaResult<Result<Pose, String>> {
    let mut m = [0f64; 12];
    for (i, v) in m.iter_mut().enumerate() {
        match t.raw_get::<Option<f64>>(i + 1)? {
            Some(n) => *v = n,
            None => return Ok(Err(format!("entry {} is not a number", i + 1))),
        }
    }
    Ok(Ok(m))
}

fn done(r: Result<(), String>) -> (Option<bool>, Option<String>) {
    match r {
        Ok(()) => (Some(true), None),
        Err(e) => (None, Some(e)),
    }
}

fn lua_place(_: &Lua, t: LuaTable) -> LuaResult<(Option<bool>, Option<String>)> {
    Ok(done(pose_arg(&t)?.and_then(|m| native::place(&m))))
}

fn lua_relocate(_: &Lua, t: LuaTable) -> LuaResult<(Option<bool>, Option<String>)> {
    Ok(done(pose_arg(&t)?.and_then(|m| native::relocate(&m))))
}

fn lua_carrier(lua: &Lua, (): ()) -> LuaResult<(LuaValue, Option<String>)> {
    match native::carrier() {
        Ok(c) => {
            let t = lua.create_table()?;
            t.set("pose", lua.create_sequence_from(c.pose)?)?;
            t.set("length", c.length)?;
            t.set("deck", c.deck)?;
            t.set("typ", c.typ)?;
            t.set("dist", c.dist)?;
            Ok((LuaValue::Table(t), None))
        }
        Err(e) => Ok((LuaValue::Nil, Some(e))),
    }
}

fn lua_others_near(
    _: &Lua,
    (x, y, z, r): (f64, f64, f64, f64),
) -> LuaResult<(Option<usize>, Option<String>)> {
    Ok(match native::others_near([x, y, z], r) {
        Ok(n) => (Some(n), None),
        Err(e) => (None, Some(e)),
    })
}

fn lua_find_tug(
    _: &Lua,
    (x, z, below, r): (f64, f64, f64, f64),
) -> LuaResult<(Option<f64>, Option<String>)> {
    Ok(match native::find_tug(x, z, below, r) {
        Ok(d) => (Some(d), None),
        Err(e) => (None, Some(e)),
    })
}

fn lua_place_tug(_: &Lua, t: LuaTable) -> LuaResult<(Option<bool>, Option<String>)> {
    Ok(done(pose_arg(&t)?.and_then(|m| native::place_tug(&m))))
}

fn lua_elevator(
    _: &Lua,
    i: i32,
) -> LuaResult<(Option<i32>, Option<f32>, Option<String>)> {
    Ok(match native::elevator(i) {
        Ok((state, y)) => (Some(state), Some(y), None),
        Err(e) => (None, None, Some(e)),
    })
}

fn lua_set_elevator(
    _: &Lua,
    (i, cmd): (i32, i32),
) -> LuaResult<(Option<bool>, Option<String>)> {
    Ok(done(native::set_elevator(i, cmd)))
}

pub(crate) fn module(lua: &Lua) -> LuaResult<LuaTable> {
    let m = lua.create_table()?;
    m.set("probe", lua.create_function(lua_probe)?)?;
    m.set("pose", lua.create_function(lua_pose)?)?;
    m.set("place", lua.create_function(lua_place)?)?;
    m.set("relocate", lua.create_function(lua_relocate)?)?;
    m.set("carrier", lua.create_function(lua_carrier)?)?;
    m.set("elevator", lua.create_function(lua_elevator)?)?;
    m.set("others_near", lua.create_function(lua_others_near)?)?;
    m.set("find_tug", lua.create_function(lua_find_tug)?)?;
    m.set("place_tug", lua.create_function(lua_place_tug)?)?;
    m.set(
        "drop_tug",
        lua.create_function(|_, ()| {
            native::drop_tug();
            Ok(())
        })?,
    )?;
    m.set("set_elevator", lua.create_function(lua_set_elevator)?)?;
    m.set(
        "ship_chocks",
        lua.create_function(|_, on: bool| {
            Ok(match native::ship_chocks(on) {
                Ok(n) => (Some(n), None),
                Err(e) => (None, Some(e)),
            })
        })?,
    )?;
    m.set(
        "dump",
        lua.create_function(|lua, (x, y, z): (f64, f64, f64)| {
            lua.create_sequence_from(native::dump([x, y, z]))
        })?,
    )?;
    m.set("max_step", MAX_STEP)?;
    Ok(m)
}

#[cfg(test)]
mod tests {
    use super::*;

    const LEVEL: Pose = [1., 0., 0., 0., 1., 0., 0., 0., 1., 100., 20., -50.];

    #[test]
    fn finds_slots() {
        assert_eq!(find_slot(&[5, 7, 9], 9), Some(2));
        assert_eq!(find_slot(&[5, 7, 9], 4), None);
    }

    #[test]
    fn wpos_round_trips_and_checks_its_fourth_column() {
        let w = to_wpos(&LEVEL);
        assert_eq!((w[3], w[7], w[11], w[15]), (0., 0., 0., 1.));
        assert_eq!(&w[12..15], &LEVEL[9..12]);
        assert_eq!(from_wpos(&w).unwrap(), LEVEL);
        // twelve packed numbers read as a matrix: refused
        let mut packed = [0f64; 16];
        packed[..12].copy_from_slice(&LEVEL);
        assert!(from_wpos(&packed).is_err());
    }

    #[test]
    fn accepts_a_level_pose_near_the_point() {
        assert!(check_pose(&LEVEL, [100.5, 20., -50.], PROBE_TOLERANCE).is_ok());
        // turned 30 degrees about the vertical
        let (s, c) = (30f64.to_radians().sin(), 30f64.to_radians().cos());
        let m = [c, 0., s, 0., 1., 0., -s, 0., c, 0., 0., 0.];
        assert!(check_pose(&m, [0., 0., 0.], PROBE_TOLERANCE).is_ok());
    }

    #[test]
    fn rejects_what_is_not_a_pose() {
        assert!(
            check_pose(&LEVEL, [110., 20., -50.], PROBE_TOLERANCE).is_err(),
            "too far"
        );
        let mut long = LEVEL;
        long[0] = 2.;
        assert!(
            check_pose(&long, [100., 20., -50.], PROBE_TOLERANCE).is_err(),
            "not unit"
        );
        let mut skew = LEVEL;
        skew[3] = 0.5;
        skew[4] = 0.866;
        assert!(
            check_pose(&skew, [100., 20., -50.], PROBE_TOLERANCE).is_err(),
            "not orthogonal"
        );
        // the point first, then the axes: what a wrong layout guess reads as
        let swapped = [100., 20., -50., 1., 0., 0., 0., 1., 0., 0., 0., 1.];
        assert!(check_pose(&swapped, [100., 20., -50.], PROBE_TOLERANCE).is_err());
        let mut nan = LEVEL;
        nan[5] = f64::NAN;
        assert!(check_pose(&nan, [100., 20., -50.], PROBE_TOLERANCE).is_err());
    }

    #[test]
    fn measures_steps() {
        let mut to = LEVEL;
        to[9] += 3.;
        to[11] += 4.;
        assert!((step(&LEVEL, &to) - 5.).abs() < 1e-9);
    }
}
