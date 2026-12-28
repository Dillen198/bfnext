use crate::db_id;
use crate::progression::XpEvent;
use anyhow::{anyhow, bail, Context, Result};
use arrayvec::ArrayVec;
use bfprotocols::{
    cfg::{Cfg, LifeType, UnitTag, UnitTags, Vehicle},
    db::{
        group::GroupId,
        objective::{ObjectiveId, ObjectiveKind},
    },
    perf::PerfInner,
    shots::{Dead, Who},
    stats::{AirOobStat, DetectionSource, EnId, Pos, Stat, StoryEventStat, WarWillStat},
};
use chrono::prelude::*;
use dcso3::{
    coalition::Side,
    coord::LLPos,
    net::{SlotId, Ucid},
    perf::{HistogramSer, PerfInner as ApiPerfInner},
    warehouse::LiquidType,
    String,
};
use enumflags2::BitFlags;
use log::{debug, error, info, warn};
use netidx::{path::Path as NetidxPath, subscriber::Subscriber};
use netidx_archive::{
    config::file::Config as ArchiveFileCfg,
    logfile_collection::{ArchiveCollectionReader, ArchiveIndex},
};

use serde::{Deserialize, Serialize};
use smallvec::SmallVec;
use std::{
    collections::{Bound, HashMap, HashSet, VecDeque},
    io::{Read as IoRead, Write as IoWrite},
    ops::Deref,
    path::{Path, PathBuf},
    str::FromStr,
    sync::{
        atomic::{AtomicBool, Ordering},
        Arc, Mutex as StdMutex, RwLock,
    },
    time::Duration,
};
use tokio::{sync::broadcast, task};
use uuid::Uuid;
use yats::Db;
use yats::Tree;

use crate::instance::{InstanceCfg, InstanceId, Registry};
use crate::scan_stats::ScanTimer;

db_id!(KillId);
db_id!(RoundId);
db_id!(SortieId);
db_id!(CaptureId);
db_id!(DeployId);

/// A recorded capture event -- who took an objective and for which side,
/// as opposed to objective_captures which only tracks a running count with
/// no attribution or timeline. Lets API consumers (e.g. the Discord live
/// capture alert) show who actually did it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct CaptureRecord {
    pub(crate) time: DateTime<Utc>,
    pub(crate) objective_name: std::string::String,
    pub(crate) side: Side,
    pub(crate) by: SmallVec<[Ucid; 1]>,
}

/// A recorded deploy event -- who deployed what, from which aircraft (if
/// known), and by which method (air drop vs. manual unpack). Distinct from
/// the plain `deploys` counter on Aggregates, which has no attribution or
/// timeline; backs the pilot profile's deploy log.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct DeployRecord {
    pub(crate) time: DateTime<Utc>,
    pub(crate) by: Ucid,
    pub(crate) deployable: std::string::String,
    pub(crate) aircraft: Option<std::string::String>,
    pub(crate) method: Option<std::string::String>,
}

/// A round over time -- see `round_report`. Built on read, never stored.
#[derive(Debug, Clone, Serialize)]
pub(crate) struct RoundReport {
    pub(crate) start: DateTime<Utc>,
    pub(crate) end: Option<DateTime<Utc>>,
    pub(crate) winner: Option<std::string::String>,
    pub(crate) bucket_secs: i64,
    pub(crate) objectives: u32,
    pub(crate) buckets: Vec<ReportBucket>,
    pub(crate) contested: Vec<ContestedObjective>,
}

#[derive(Debug, Clone, Default, Serialize)]
pub(crate) struct ReportBucket {
    /// Bucket start.
    pub(crate) t: DateTime<Utc>,
    pub(crate) blue_air: u32,
    pub(crate) blue_ground: u32,
    pub(crate) red_air: u32,
    pub(crate) red_ground: u32,
    pub(crate) blue_caps: u32,
    pub(crate) red_caps: u32,
    /// Objectives held at the bucket's end.
    pub(crate) blue_held: u32,
    pub(crate) red_held: u32,
    pub(crate) neutral_held: u32,
}

#[derive(Debug, Clone, Serialize)]
pub(crate) struct ContestedObjective {
    pub(crate) name: std::string::String,
    pub(crate) captures: u32,
}

/// One sortie with the combat and logistics that happened during it -- see
/// `pilot_sortie_stats`. Built on read, never stored.
#[derive(Debug, Clone, Serialize)]
pub(crate) struct SortieStats {
    pub(crate) round_id: RoundId,
    pub(crate) sortie_id: SortieId,
    pub(crate) aircraft: std::string::String,
    pub(crate) takeoff: DateTime<Utc>,
    pub(crate) land: Option<DateTime<Utc>>,
    /// Takeoff to landing, or to death when the pilot never landed. Zero
    /// when neither is known.
    pub(crate) duration_secs: i64,
    pub(crate) landed: bool,
    /// "landed" | "killed" (shot down) | "lost" (died with no shooter: crash,
    /// collision, ejection) | "no_landing" (despawned, disconnected, or the
    /// round ended with them airborne).
    pub(crate) outcome: &'static str,
    pub(crate) air_kills: u32,
    pub(crate) ground_kills: u32,
    /// Shots this pilot fired *at targets that died*. DCS shot events reach
    /// bfdb only inside a kill record, so a miss on a target that survived is
    /// not counted anywhere.
    pub(crate) shots: u32,
    pub(crate) hits: u32,
    pub(crate) kills: Vec<SortieKill>,
    pub(crate) weapons: Vec<SortieWeapon>,
    pub(crate) death: Option<SortieDeath>,
    pub(crate) deploys: Vec<SortieDeploy>,
}

#[derive(Debug, Clone, Serialize)]
pub(crate) struct SortieKill {
    pub(crate) time: DateTime<Utc>,
    pub(crate) victim_ucid: Option<std::string::String>,
    pub(crate) victim_name: Option<std::string::String>,
    pub(crate) victim_side: std::string::String,
    pub(crate) target_type: std::string::String,
    pub(crate) weapon: Option<std::string::String>,
    pub(crate) air: bool,
}

#[derive(Debug, Clone, Serialize)]
pub(crate) struct SortieWeapon {
    pub(crate) weapon: std::string::String,
    pub(crate) shots: u32,
    pub(crate) hits: u32,
    pub(crate) kills: u32,
}

#[derive(Debug, Clone, Serialize)]
pub(crate) struct SortieDeath {
    pub(crate) time: DateTime<Utc>,
    pub(crate) killer_ucid: Option<std::string::String>,
    pub(crate) killer_name: Option<std::string::String>,
    pub(crate) killer_side: Option<std::string::String>,
    pub(crate) killer_type: Option<std::string::String>,
    pub(crate) weapon: Option<std::string::String>,
    pub(crate) teamkill: bool,
}

#[derive(Debug, Clone, Serialize)]
pub(crate) struct SortieDeploy {
    pub(crate) time: DateTime<Utc>,
    pub(crate) deployable: std::string::String,
    pub(crate) method: Option<std::string::String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct BanRecord {
    pub(crate) name: std::string::String,
    pub(crate) banned_at: DateTime<Utc>,
    pub(crate) until: Option<DateTime<Utc>>,
    pub(crate) reason: std::string::String,
}

// ── Wiki (bfwiki) types ───────────────────────────────────────────────

/// A single wiki page, keyed by slug (e.g. "gameplay/objectives") in the
/// `wiki_pages` tree. `section`/`order` drive the sidebar grouping in
/// bfwiki -- there's no separate "page tree" structure, just these two
/// fields sorted client-side.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct WikiPage {
    pub(crate) title: std::string::String,
    pub(crate) section: std::string::String,
    pub(crate) order: i32,
    pub(crate) content: std::string::String,
    pub(crate) updated_at: DateTime<Utc>,
    pub(crate) updated_by: std::string::String,
}

/// An uploaded image (screenshot etc.), keyed by a generated Uuid in the
/// `wiki_images` tree and referenced from page Markdown as
/// `/api/wiki/images/<uuid>`. Content-addressed by nothing in particular --
/// just an opaque id -- since these are inserted once and never edited.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct WikiImage {
    pub(crate) content_type: std::string::String,
    pub(crate) data: Vec<u8>,
    pub(crate) uploaded_at: DateTime<Utc>,
    pub(crate) uploaded_by: std::string::String,
}

impl WikiImage {
    /// One of the SVG diagrams compiled into this binary from
    /// `bfdb/seed_wiki/images/`. Only those are served as `image/svg+xml`: an
    /// upload is never stored as SVG (uploads are sniffed to raster formats),
    /// but rows from before sniffing may claim anything, so both the type and
    /// the seed origin must match.
    pub(crate) fn is_seed_svg(&self) -> bool {
        self.uploaded_by == "seed" && self.content_type == "image/svg+xml"
    }
}

/// Content type of a compiled-in seed image: the drawn diagrams are SVG, the
/// screenshots JPEG.
fn seed_image_type(data: &[u8]) -> &'static str {
    if data.starts_with(b"<svg") || data.starts_with(b"<?xml") {
        "image/svg+xml"
    } else {
        "image/jpeg"
    }
}

// ── Recon intel (TARPS) types ─────────────────────────────────────────

/// One reconnaissance capture (a TARPS photo) contributed through the
/// dashboard. Keyed by `(RoundId, Uuid)` in `intel_captures` -- the intel
/// picture is per-round and per-coalition, and wiped by a campaign reset.
/// `side` is snapshotted at upload time so a pilot who later switches
/// coalitions doesn't drag their old photos across with them.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct IntelCapture {
    pub(crate) round: RoundId,
    pub(crate) side: Side,     // Blue | Red -- owning coalition
    pub(crate) image_id: Uuid, // -> intel_images
    pub(crate) uploaded_by: std::string::String, // session discord_id
    pub(crate) uploaded_by_name: std::string::String, // pilot display name (best effort)
    pub(crate) uploaded_at: DateTime<Utc>,
    pub(crate) captured_at: Option<DateTime<Utc>>, // from the filename, if present
    pub(crate) filename: std::string::String,
    /// false -> the filename couldn't be parsed for coordinates; the client
    /// must drop this capture on the map manually before it renders.
    pub(crate) placed: bool,
    pub(crate) lat: f64,
    pub(crate) lon: f64,
    pub(crate) alt_ft: Option<f64>,
    pub(crate) heading_deg: Option<f64>,
    pub(crate) pitch_deg: Option<f64>,
    pub(crate) roll_deg: Option<f64>,
    /// Opaque manual-nudge state set by the client (Phase 2 warp editor).
    /// Persisted verbatim so edits survive reload; bfdb never interprets it.
    pub(crate) adjust: Option<IntelAdjust>,
    pub(crate) note: Option<std::string::String>,
}

/// Manual alignment set by the client's warp editor. `corners`, when present,
/// are the 4 ground corners (TL, TR, BR, BL as `[lat, lon]`) the photo should
/// be pinned to, overriding the automatic pinhole projection entirely.
/// `opacity` (0..1) lets stacked photos be peeled apart. bfdb stores these
/// verbatim -- all warp math lives in the client.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct IntelAdjust {
    pub(crate) corners: Option<[[f64; 2]; 4]>,
    pub(crate) opacity: Option<f64>,
}

/// One piece of map markup drawn on the recon picture (freehand line, shape,
/// or text). Coalition-shared, per-round, wiped on reset. bfdb stores the
/// geometry verbatim -- `points` are `[lat, lon]` pairs whose meaning depends
/// on `kind` (pencil: the path; line: two ends; rect/circle: two defining
/// points; x/text: a single anchor).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct IntelMarkup {
    pub(crate) round: RoundId,
    pub(crate) side: Side,
    pub(crate) kind: std::string::String,
    pub(crate) points: Vec<[f64; 2]>,
    pub(crate) color: std::string::String,
    pub(crate) width: f64,
    pub(crate) text: Option<std::string::String>,
    pub(crate) by: std::string::String, // discord_id
    pub(crate) by_name: std::string::String,
    pub(crate) at: DateTime<Utc>,
}

/// Index row for an uploaded recon photo, keyed by `IntelCapture.image_id`
/// in `intel_images`. `data` holds the bytes when they live in the DB;
/// `None` means the bytes are a file at `<intel_dir>/<image_id>` on disk
/// (see `--intel-dir`). Served only to same-coalition viewers.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct IntelImage {
    pub(crate) content_type: std::string::String,
    pub(crate) data: Option<Vec<u8>>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct WeatherSnapshot {
    pub(crate) temp_c: f64,
    pub(crate) wind_speed_kts: f64,
    pub(crate) wind_from_deg: f64,
    pub(crate) cloud_base_m: f64,
    pub(crate) qnh_hpa: f64,
    pub(crate) cloud_density: Option<u8>,
    pub(crate) visibility_m: Option<f64>,
}

// ── Auth / session types ─────────────────────────────────────────────

/// CSRF state for one in-flight Discord OAuth login, plus which frontend
/// origin initiated it (so the callback can send the browser back to the
/// right site -- bfweb/bfsite/bfwiki are all separate origins now, not
/// embedded in bfdb, so a bare "/" redirect only ever lands on bfdb itself).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct OAuthState {
    pub(crate) expires: DateTime<Utc>,
    pub(crate) return_to: Option<std::string::String>,
}

/// A logged-in browser session, as stored in `auth_sessions_h`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct SessionData {
    pub(crate) discord_id: std::string::String,
    pub(crate) username: std::string::String,
    pub(crate) avatar: Option<std::string::String>,
    pub(crate) is_admin: bool,
    pub(crate) expires: DateTime<Utc>,
    /// `crate::admin::Role` bits. A full admin has every one; a player none.
    /// (Rows of the old `auth_sessions` tree predate this field -- see
    /// `LegacySessionData`.)
    pub(crate) roles: u8,
}

/// The layout of the pre-hash `auth_sessions` tree, keyed by the raw cookie
/// id. Read once, at startup, to move each row into `auth_sessions_h`.
#[derive(Debug, Clone, Serialize, Deserialize)]
struct LegacySessionData {
    discord_id: std::string::String,
    username: std::string::String,
    avatar: Option<std::string::String>,
    is_admin: bool,
    expires: DateTime<Utc>,
}

/// Sessions are keyed by this digest of the cookie id, never the id itself:
/// the database, and every backup of it, then holds nothing a browser could
/// present as a cookie.
pub(crate) fn session_key(id: Uuid) -> [u8; 32] {
    let mut buf = Vec::with_capacity(32);
    buf.extend_from_slice(b"bfdb-session-v1\0");
    buf.extend_from_slice(id.as_bytes());
    crate::websec::sha256(&buf)
}

/// One admin action in the audit log.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct AuditEntry {
    pub(crate) at: DateTime<Utc>,
    /// Discord id, or `local:<user>` for the password login.
    pub(crate) who: std::string::String,
    pub(crate) username: std::string::String,
    pub(crate) action: std::string::String,
    pub(crate) target: Option<std::string::String>,
    pub(crate) instance: Option<std::string::String>,
}

/// The audit log keeps at most this many rows; the oldest go first.
pub(crate) const AUDIT_KEEP: usize = 50_000;

/// Trees a backup leaves out: live credentials. Restoring a backup just
/// means everyone logs in again.
pub(crate) const BACKUP_EXCLUDED_TREES: &[&str] =
    &["auth_sessions", "auth_sessions_h", "auth_states"];

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct TrailPoint {
    pub(crate) unit_id: std::string::String,
    pub(crate) lat: f64,
    pub(crate) lon: f64,
    pub(crate) alt: f64,
    pub(crate) hdg: f64,
    pub(crate) ts: i64,
}

#[derive(Debug, Clone, Copy, Default, Serialize, Deserialize)]
pub(crate) struct Aggregates {
    pub(crate) air_kills: u32,
    pub(crate) ground_kills: u32,
    pub(crate) captures: u32,
    pub(crate) repairs: u32,
    pub(crate) supply_transfers: u32,
    pub(crate) troops: u32,
    pub(crate) farps: u32,
    pub(crate) deploys: u32,
    pub(crate) actions: u32,
    pub(crate) deaths: u32,
    pub(crate) hours: f32,
    pub(crate) donated_points: u32,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Pilot {
    pub(crate) name: ArrayVec<String, 8>,
    pub(crate) total: Aggregates,
    pub(crate) token: ArrayVec<Uuid, 4>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct PilotRoundInfo {
    pub(crate) points: i32,
    pub(crate) side: (DateTime<Utc>, Side),
    pub(crate) slot: Option<Slot>,
    pub(crate) lives: ArrayVec<(LifeType, DateTime<Utc>, u8), 5>,
    pub(crate) connected: Option<(DateTime<Utc>, String)>,
}

impl Default for PilotRoundInfo {
    fn default() -> Self {
        Self {
            points: 0,
            side: (Utc::now(), Side::Neutral),
            slot: None,
            lives: ArrayVec::new(),
            connected: None,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Sortie {
    pub(crate) vehicle: Vehicle,
    pub(crate) takeoff: DateTime<Utc>,
    pub(crate) land: Option<DateTime<Utc>>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Slot {
    pub(crate) id: SlotId,
    pub(crate) time: DateTime<Utc>,
    pub(crate) vehicle: Option<Vehicle>,
    pub(crate) sortie: Option<SortieId>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Unit {
    pub(crate) group: Option<GroupId>,
    pub(crate) owner: Side,
    pub(crate) typ: Vehicle,
    pub(crate) tags: UnitTags,
    pub(crate) pos: Pos,
    pub(crate) dead: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Objective {
    pub(crate) name: String,
    pub(crate) pos: LLPos,
    pub(crate) kind: ObjectiveKind,
    pub(crate) by: Option<Ucid>,
    pub(crate) owner: Side,
    pub(crate) last_change: DateTime<Utc>,
    pub(crate) health: u8,
    pub(crate) logi: u8,
    pub(crate) supply: u8,
    pub(crate) fuel: u8,
}

/// The `aggregates` vehicle key for a pilot who has no aircraft of their own
/// when they score: a Combined Arms slot, or (for deployed-AI kills and the
/// like) spectators, no slot at all, or a slot not yet born.
fn off_slot_vehicle(slot: Option<SlotId>) -> Vehicle {
    match slot {
        Some(
            SlotId::ArtilleryCommander(..)
            | SlotId::ForwardObserver(..)
            | SlotId::Observer(..),
        ) => Vehicle::from("Combined Arms"),
        Some(SlotId::Instructor(..)) => Vehicle::from("Game Master"),
        _ => Vehicle::from("Off slot"),
    }
}

#[derive(Clone)]
struct Pilots {
    pilots: Tree<Ucid, Pilot>,
    aggregates: Tree<(Ucid, Vehicle, RoundId), Aggregates>,
    by_name: Tree<String, ArrayVec<Ucid, 8>>,
    by_token: Tree<Uuid, Ucid>,
    sortie: Tree<(Ucid, RoundId, SortieId), Sortie>,
    round_info: Tree<(Ucid, RoundId), PilotRoundInfo>,
}

impl Pilots {
    fn new(db: &Db) -> Result<Self> {
        Ok(Self {
            pilots: Tree::open(db, "pilots")?,
            aggregates: Tree::open(db, "aggregates")?,
            by_name: Tree::open(db, "by_name")?,
            by_token: Tree::open(db, "by_token")?,
            sortie: Tree::open(db, "sortie")?,
            round_info: Tree::open(db, "pilot_round_info")?,
        })
    }

    fn with_pilot<F: FnMut(&mut Pilot)>(&self, k: Ucid, mut f: F) -> Result<()> {
        self.pilots
            .fetch_and_update(&k, |o| match o {
                None => None,
                Some(mut p) => {
                    f(&mut p);
                    Some(p)
                }
            })?
            .ok_or_else(|| anyhow!("pilot {k:?} is missing"))?;
        Ok(())
    }

    fn with_aggregates<F: FnMut(&mut Aggregates)>(
        &self,
        k: (Ucid, Vehicle, RoundId),
        mut f: F,
    ) -> Result<()> {
        self.aggregates.fetch_and_update(&k, |a| {
            let mut a = a.unwrap_or_default();
            f(&mut a);
            Some(a)
        })?;
        Ok(())
    }

    /// Credit a pilot for something that happened in `round`.
    ///
    /// `f` updates their **lifetime** total, `g` the per-round, per-vehicle
    /// aggregate. `lifetime` is false for a round on a non-public (test)
    /// instance: the per-round row is still written -- so an admin looking at
    /// that server's round still sees real numbers -- but the lifetime total
    /// is left alone, which is what keeps the public leaderboard and pilot
    /// profiles free of test-server activity.
    ///
    /// The aggregate row is keyed by the vehicle the pilot is slotted in. A
    /// pilot with no aircraft -- a Combined Arms commander, whose kills come
    /// from the ground units they drive or command, or anyone whose deployed
    /// AI scores while they are in spectators or between slots -- goes under
    /// a stand-in vehicle (`off_slot_vehicle`). Those used to be dropped from
    /// the round entirely: the kill counted on the all-time leaderboard
    /// (`Pilot.total`) but never in that round's rankings or rundown.
    ///
    /// Rounds ingested before that fix still lack those rows, which is why
    /// the purge path subtracts rather than re-sums (see
    /// `subtract_rounds_from_totals`). `Pilot.total` IS the public total.
    fn with_pilot_and_aggregates<F, G>(
        &self,
        ucid: Ucid,
        round: RoundId,
        lifetime: bool,
        f: F,
        g: G,
    ) -> Result<()>
    where
        F: FnMut(&mut Pilot),
        G: FnMut(&mut Aggregates),
    {
        // The all-zero ucid is "no player": groups nobody deployed (ground
        // war formations, AI commander spawns) carried it, and their kills
        // landed on a pilot named "00000000000000000000000000000000".
        if ucid == Ucid::default() {
            return Ok(());
        }
        let slot = self.round_info.get(&(ucid, round))?.and_then(|ri| ri.slot);
        let vehicle = match slot {
            Some(Slot { vehicle: Some(v), .. }) => v,
            slot => off_slot_vehicle(slot.map(|s| s.id)),
        };
        if lifetime {
            self.with_pilot(ucid, f)?;
        }
        self.with_aggregates((ucid, vehicle, round), g)
    }

    fn with_pilot_round_info<F>(&self, ucid: Ucid, round: RoundId, mut f: F) -> Result<()>
    where
        F: FnMut(&mut PilotRoundInfo),
    {
        self.round_info.fetch_and_update(&(ucid, round), |ri| {
            let mut ri = ri.unwrap_or_default();
            f(&mut ri);
            Some(ri)
        })?;
        Ok(())
    }

    fn with_sortie<F>(&self, k: (Ucid, RoundId, SortieId), mut f: F) -> Result<()>
    where
        F: FnMut(&mut Sortie),
    {
        self.sortie
            .fetch_and_update(&k, |s| match s {
                None => None,
                Some(mut s) => {
                    f(&mut s);
                    Some(s)
                }
            })?
            .ok_or_else(|| anyhow!("sortie {k:?} is missing"))?;
        Ok(())
    }

    fn saw_pilot(&self, id: Ucid, name: String) -> Result<()> {
        self.pilots.fetch_and_update(&id, |pilot| match pilot {
            None => Some(Pilot {
                name: ArrayVec::from_iter([name.clone()]),
                total: Aggregates::default(),
                token: ArrayVec::new(),
            }),
            Some(mut pilot) => {
                match pilot.name.iter().enumerate().find(|(_, n)| name == **n) {
                    Some((i, _)) => {
                        let last = pilot.name.len() - 1;
                        pilot.name.swap(i, last);
                        Some(pilot)
                    }
                    None => {
                        if pilot.name.is_full() {
                            let _ = pilot.name.pop_at(0);
                        }
                        pilot.name.push(name.clone());
                        Some(pilot)
                    }
                }
            }
        })?;
        self.by_name.update_and_fetch(&name, |ids| match ids {
            None => Some(ArrayVec::from_iter([id])),
            Some(mut ids) if !ids.contains(&id) => {
                if ids.is_full() {
                    ids.pop_at(0);
                }
                ids.push(id);
                Some(ids)
            }
            Some(ids) => Some(ids),
        })?;
        Ok(())
    }
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub(crate) struct Round {
    pub(crate) start: DateTime<Utc>,
    pub(crate) end: Option<DateTime<Utc>>,
    pub(crate) winner: Option<Side>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct SessionEnd {
    pub(crate) time: DateTime<Utc>,
    pub(crate) frame: HistogramSer,
    pub(crate) api: ApiPerfInner,
    pub(crate) engine: PerfInner,
}

/// One unit type out of a harvested snapshot. Mirrors `bflib::unitdb::UnitInfo`
/// over JSON deliberately: bfdb must still be able to read old snapshots after
/// the engine's struct grows a field, so unknown keys are ignored and every
/// known one is optional.
#[derive(Debug, Clone, Default, Serialize, Deserialize, PartialEq)]
pub(crate) struct UnitDbEntry {
    #[serde(default)]
    pub(crate) display_name: Option<std::string::String>,
    #[serde(default)]
    pub(crate) category: Option<std::string::String>,
    #[serde(default)]
    pub(crate) attributes: Vec<std::string::String>,
    #[serde(default)]
    pub(crate) threat_range_m: Option<f64>,
    #[serde(default)]
    pub(crate) threat_range_min_m: Option<f64>,
    #[serde(default)]
    pub(crate) detection_range_m: Option<f64>,
    #[serde(default)]
    pub(crate) max_target_detection_range_m: Option<f64>,
}

/// A unit range database as harvested from one DCS install.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub(crate) struct UnitDbSnapshot {
    #[serde(default)]
    pub(crate) dcs_version: Option<std::string::String>,
    #[serde(default)]
    pub(crate) harvested_at: Option<std::string::String>,
    #[serde(default)]
    pub(crate) by_type: HashMap<std::string::String, UnitDbEntry>,
}

/// What happened to one unit type between two snapshots.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(crate) enum UnitDbChange {
    Added {
        typ: std::string::String,
        display_name: Option<std::string::String>,
        threat_range_m: Option<f64>,
        detection_range_m: Option<f64>,
    },
    Removed {
        typ: std::string::String,
        display_name: Option<std::string::String>,
    },
    /// A range moved. This is the one that matters: it means a unit the
    /// campaign is balanced around now shoots or sees further than it did.
    RangeChanged {
        typ: std::string::String,
        display_name: Option<std::string::String>,
        field: &'static str,
        from: Option<f64>,
        to: Option<f64>,
    },
}

/// A `cfg.artillery.units` entry that disagrees with the harvested DCS values.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct StaleOverride {
    pub(crate) typ: std::string::String,
    pub(crate) cfg_max_range_m: f64,
    pub(crate) cfg_min_range_m: f64,
    pub(crate) dcs_max_range_m: Option<f64>,
    pub(crate) dcs_min_range_m: Option<f64>,
}

/// Compare two snapshots. Only range fields are compared -- display names and
/// attributes churn across DCS patches for reasons nobody needs paging about.
pub(crate) fn diff_unit_db(
    old: &UnitDbSnapshot,
    new: &UnitDbSnapshot,
) -> Vec<UnitDbChange> {
    let mut out = vec![];
    for (typ, n) in &new.by_type {
        match old.by_type.get(typ) {
            None => out.push(UnitDbChange::Added {
                typ: typ.clone(),
                display_name: n.display_name.clone(),
                threat_range_m: n.threat_range_m,
                detection_range_m: n.detection_range_m,
            }),
            Some(o) => {
                let fields: [(&'static str, Option<f64>, Option<f64>); 3] = [
                    ("threat_range_m", o.threat_range_m, n.threat_range_m),
                    ("threat_range_min_m", o.threat_range_min_m, n.threat_range_min_m),
                    ("detection_range_m", o.detection_range_m, n.detection_range_m),
                ];
                for (field, from, to) in fields {
                    if from != to {
                        out.push(UnitDbChange::RangeChanged {
                            typ: typ.clone(),
                            display_name: n.display_name.clone(),
                            field,
                            from,
                            to,
                        });
                    }
                }
            }
        }
    }
    for (typ, o) in &old.by_type {
        if !new.by_type.contains_key(typ) {
            out.push(UnitDbChange::Removed {
                typ: typ.clone(),
                display_name: o.display_name.clone(),
            });
        }
    }
    out.sort_by_key(|c| match c {
        UnitDbChange::Added { typ, .. }
        | UnitDbChange::Removed { typ, .. }
        | UnitDbChange::RangeChanged { typ, .. } => typ.clone(),
    });
    out
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Session {
    pub(crate) stop_time: Option<DateTime<Utc>>,
    pub(crate) end: Option<SessionEnd>,
    pub(crate) cfg: Cfg,
}

/// A session as stored in `session_v2`. The engine `Cfg` goes in as JSON:
/// everywhere else here it is positional bincode, so every field the engine
/// config gained made every older session record unreadable -- 68 of them on
/// the live box, re-reported by four readers every minute. JSON takes added
/// fields (serde defaults) and ignores removed ones.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct SessionRec {
    stop_time: Option<DateTime<Utc>>,
    end: Option<SessionEnd>,
    cfg_json: std::string::String,
}

pub(crate) type Scenario = String;

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub(crate) enum GroupKind {
    Deployed {
        name: String,
        by: Ucid,
    },
    Troop {
        name: String,
        by: Ucid,
    },
    Action {
        name: String,
        by: Ucid,
    },
    #[default]
    Objective,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub(crate) struct Group {
    pub(crate) owner: Side,
    pub(crate) units: SmallVec<[EnId; 16]>,
    pub(crate) kind: GroupKind,
}

#[derive(Debug, Clone)]
struct StatCtxInner {
    /// Whether this round's activity counts towards lifetime pilot totals --
    /// false for a round on an instance with `public: false` or on a training
    /// range (`InstanceCfg::counts_toward_totals`). Resolved once when the
    /// round context is established rather than per stat.
    public: bool,
    sortie: Scenario,
    round: RoundId,
    seq: DateTime<Utc>,
}

#[derive(Debug, Clone, Default)]
struct StatCtx(Option<StatCtxInner>);

impl StatCtx {
    fn get_mut(&mut self) -> Result<&mut StatCtxInner> {
        match &mut self.0 {
            Some(t) => Ok(t),
            None => bail!("expected to see NewSession before stats"),
        }
    }
}

/// Everything that is per-DCS-server rather than per-database.
///
/// One of these exists for each entry in the `--instances` file (or exactly one,
/// id [`DEFAULT_INSTANCE`], for a legacy single-server bfdb). It owns that
/// server's netidx subscription, its own copy of the ingestion loops' live
/// state, and its own engine-log ring buffers -- so two DCS servers fronted by
/// the same bfdb never share a sortie, a log stream or a weather snapshot.
///
/// Anything *persisted* stays on [`StatsDbInner`]: rounds are tagged with an
/// [`InstanceId`] in the `round_instance` tree rather than being stored in
/// separate per-instance trees, which keeps a pre-multi-instance DB readable
/// (an untagged round belongs to the default instance).
pub(crate) struct InstanceState {
    /// Last /api/health engine probe: when, whether it answered, and why not.
    /// Shared so many dashboard tabs cost one RPC, not one each.
    pub(crate) health_cache: tokio::sync::Mutex<
        Option<(std::time::Instant, bool, Option<std::string::String>)>,
    >,
    /// Static config this instance was started with.
    pub(crate) cfg: Arc<InstanceCfg>,
    /// `cfg.id`, pre-shared for cheap cloning into keys and log lines.
    pub(crate) id: InstanceId,
    #[allow(dead_code)]
    subscriber: Option<Subscriber>,
    /// `cfg.base` -- the netidx base this instance's bflib publishes under.
    base: Option<NetidxPath>,
    /// Per-instance `sortie` hint from the config file. Used only until the
    /// resolver says otherwise -- see `discovered_sortie` and `live_sortie`.
    sortie_override: Option<Scenario>,
    /// The sortie bflib is ACTUALLY publishing under right now, read from the
    /// netidx resolver by `sortie_discovery_loop`.
    ///
    /// This is the only authoritative source. The other two candidates are
    /// both names of things that merely tend to coincide with it:
    ///   * `sortie_override` is what somebody typed in `instances.json`, and
    ///   * `current_sortie` is the name the *round* was opened under, which is
    ///     frozen at campaign start -- rename the .miz mid-campaign and the
    ///     engine moves to the new path while the round keeps the old name.
    ///
    /// Either being wrong pointed every live subscription at a path nothing
    /// publishes, so every RPC timed out and the dashboard fell back to what
    /// the DB already had: a live server showing hours-old data.
    discovered_sortie: StdMutex<Option<Scenario>>,
    stats_dir: Option<PathBuf>,
    stats_jsonl: Option<PathBuf>,
    /// The sortie name of this instance's currently/most-recently active round,
    /// learned from Stat::NewRound. bflib publishes its engine log and RPC procs
    /// under `<netidx_base>/<sortie>/...` (see bflib/src/bg/mod.rs), so this
    /// must be appended to `base` before subscribing -- a bare `base` path
    /// will never resolve.
    current_sortie: StdMutex<Option<Scenario>>,
    /// Engine-unreachable breaker: consecutive failed RPCs, and when the
    /// breaker last let a probe through.
    ///
    /// Every live RPC caller bounds its own call with a multi-second timeout
    /// and falls back to persisted data. That is right when the engine is
    /// merely slow, but when it is *gone* each of those timeouts is paid in
    /// full on every request: /api/objectives alone then takes 8s to answer,
    /// which is what made switching the dashboard's server selector sit on the
    /// old theatre's map for ten seconds before redrawing. Once enough calls in
    /// a row have failed, fail the rest instantly and let one probe through
    /// periodically to notice the engine coming back.
    rpc_failures: StdMutex<(u32, Option<std::time::Instant>)>,
    /// Per procedure: when a late reply was last logged, the worst since,
    /// and how many (`note_slow_rpc`).
    slow_rpcs: StdMutex<
        std::collections::HashMap<
            std::string::String,
            (Option<std::time::Instant>, std::time::Duration, u32),
        >,
    >,
    /// Subscribed engine RPC procedures, keyed by (sortie, proc name).
    ///
    /// `Proc::new` performs a resolver lookup and a subscription handshake, and
    /// dropping the `Proc` unsubscribes again -- so calling it per RPC, as
    /// `call_engine_rpc` used to, paid a full subscribe/unsubscribe round trip
    /// for every single query. That is what made `query-tacmap` flap in and out
    /// of its 6s timeout thousands of times an hour while the engine itself sat
    /// at a healthy 16ms frame time, and it is the source of most of the netidx
    /// connection churn in both logs. The client `Proc` is `Arc`-backed and
    /// `Clone`, i.e. built to be held, so hold it.
    ///
    /// Keyed by sortie as well as name because the path embeds it: a mission
    /// restart under a new sortie simply populates new entries rather than
    /// reusing a stale subscription.
    engine_procs: tokio::sync::Mutex<
        HashMap<(Scenario, std::string::String), netidx_protocols::rpc::client::Proc>,
    >,
    latest_weather: RwLock<Option<WeatherSnapshot>>,
    /// Live bflib engine log for this instance, streamed over netidx from its
    /// running DCS mission (distinct from bfdb's own process log).
    engine_log_tx: broadcast::Sender<std::string::String>,
    engine_log_history: StdMutex<VecDeque<std::string::String>>,
    /// Subset of engine_log_history matching an ERROR/WARN level tag -- kept
    /// separately so the admin dashboard can show a short, high-signal error
    /// feed without the client having to filter the full (much larger,
    /// frequently-scrolling) log history itself.
    engine_error_history: StdMutex<VecDeque<std::string::String>>,
    /// Set by `POST /api/admin/rebuild-stats`. This instance's JSONL reader
    /// loop notices it on its next tick, wipes the derived trees and re-ingests
    /// its `stats.jsonl` from the top.
    jsonl_reset: AtomicBool,
    /// The newest stat ingested for this instance: (its timestamp, when bfdb
    /// read it). `None` until the first one arrives this run.
    pub(crate) last_stat: StdMutex<Option<(DateTime<Utc>, DateTime<Utc>)>>,
    /// The engine's latest air-refuelling cues (`<base>/<sortie>/aar-cues`)
    /// and when they arrived, for the cockpit plugin's director-light
    /// overlay (`/api/cockpit/aar`).
    pub(crate) aar_cues:
        StdMutex<Option<(bfprotocols::aar::AarCues, std::time::Instant)>>,
}

impl InstanceState {
    fn new(cfg: Arc<InstanceCfg>, subscriber: Option<Subscriber>) -> Self {
        let id: InstanceId = Arc::from(cfg.id.as_str());
        if let Some(s) = &cfg.sortie {
            log::info!("[{id}] live engine subscriptions pinned to sortie {s:?}");
        }
        Self {
            id,
            subscriber,
            base: cfg.base.clone(),
            sortie_override: cfg.sortie.as_deref().map(Scenario::from),
            discovered_sortie: StdMutex::new(None),
            rpc_failures: StdMutex::new((0, None)),
            slow_rpcs: StdMutex::new(Default::default()),
            stats_dir: cfg.stats_dir.clone(),
            stats_jsonl: cfg.stats_jsonl.clone(),
            current_sortie: StdMutex::new(None),
            engine_procs: tokio::sync::Mutex::new(HashMap::new()),
            latest_weather: RwLock::new(None),
            engine_log_tx: broadcast::channel(1024).0,
            engine_log_history: StdMutex::new(VecDeque::new()),
            engine_error_history: StdMutex::new(VecDeque::new()),
            jsonl_reset: AtomicBool::new(false),
            last_stat: StdMutex::new(None),
            aar_cues: StdMutex::new(None),
            health_cache: tokio::sync::Mutex::new(None),
            cfg,
        }
    }

    /// The live sortie as a plain String, for JSON responses.
    pub(crate) fn live_sortie_public(&self) -> Option<std::string::String> {
        self.live_sortie().map(|s| s.to_string())
    }

    /// Whether an engine RPC may go out now, per the unreachable breaker. A
    /// `false` means the caller should fail immediately rather than wait out
    /// its own timeout against an engine that is not answering anything.
    fn rpc_allowed(&self) -> bool {
        let mut g = self.rpc_failures.lock().unwrap();
        if g.0 < RPC_FAIL_THRESHOLD {
            return true;
        }
        match g.1 {
            Some(last)
                if last.elapsed() < std::time::Duration::from_secs(RPC_PROBE_SECS) =>
            {
                false
            }
            _ => {
                g.1 = Some(std::time::Instant::now());
                true
            }
        }
    }

    /// The breaker is open: enough calls in a row went unanswered.
    /// Log a late reply, once a minute per procedure, with the worst seen.
    fn note_slow_rpc(&self, proc_name: &str, took: std::time::Duration) {
        let mut g = self.slow_rpcs.lock().unwrap();
        let e = g.entry(proc_name.to_string()).or_insert((
            None,
            std::time::Duration::ZERO,
            0,
        ));
        e.1 = e.1.max(took);
        e.2 += 1;
        if e.0.is_none_or(|t: std::time::Instant| {
            t.elapsed() >= std::time::Duration::from_secs(60)
        }) {
            warn!(
                "[{}] engine slow: {proc_name} answered after {} ms ({} slow replies, worst {} ms, since the last report)",
                self.id,
                took.as_millis(),
                e.2,
                e.1.as_millis()
            );
            *e = (Some(std::time::Instant::now()), std::time::Duration::ZERO, 0);
        }
    }

    fn breaker_open(&self) -> bool {
        self.rpc_failures.lock().unwrap().0 >= RPC_FAIL_THRESHOLD
    }

    /// Record how a call went. Any *reply* counts as reachable, including one
    /// carrying a logical error from bflib -- the breaker is about transport,
    /// not about whether the engine liked the arguments.
    fn note_rpc_result(&self, reached: bool) {
        let mut g = self.rpc_failures.lock().unwrap();
        if reached {
            if g.0 >= RPC_FAIL_THRESHOLD {
                info!("[{}] engine RPCs answering again", self.id);
            }
            *g = (0, None);
        } else {
            g.0 = g.0.saturating_add(1);
            if g.0 == RPC_FAIL_THRESHOLD {
                warn!(
                    "[{}] {} engine RPCs in a row went unanswered -- failing further calls \
                     immediately (one probe every {}s) so the dashboard stops waiting on them",
                    self.id, RPC_FAIL_THRESHOLD, RPC_PROBE_SECS
                );
            } else if g.0 > RPC_FAIL_THRESHOLD {
                // Once open, only the probes land here (one per RPC_PROBE_SECS),
                // so this is a reminder every ~5 minutes while it stays down,
                // then hourly.
                let probes = g.0 - RPC_FAIL_THRESHOLD;
                let down = probes as u64 * RPC_PROBE_SECS;
                let every =
                    (crate::logs::outage_repeat_secs(down, 300) / RPC_PROBE_SECS).max(1);
                if (probes as u64).is_multiple_of(every) {
                    warn!(
                        "[{}] engine RPCs still unanswered (~{}m, breaker open)",
                        self.id,
                        down / 60
                    );
                }
            }
        }
    }

    /// The sortie to point live subscriptions at, or `None` while the mission
    /// hasn't reported in yet.
    fn live_sortie(&self) -> Option<Scenario> {
        self.discovered_sortie
            .lock()
            .unwrap()
            .clone()
            .or_else(|| self.sortie_override.clone())
            .or_else(|| self.current_sortie.lock().unwrap().clone())
    }
}

#[derive(Clone)]
pub(crate) struct StatsDbInner {
    /// Every DCS server instance this bfdb fronts, in configured order.
    instances: Registry,
    /// Runtime state per instance, keyed by `InstanceCfg::id`.
    states: Arc<HashMap<InstanceId, Arc<InstanceState>>>,

    db: Db,
    pilots: Pilots,
    /// XP, levels and challenges (`crate::progression`).
    progress: crate::progression::Progression,
    squadrons: crate::squadrons::Squadrons,
    /// The Planner's coalition-shared routes (`crate::flightplans`).
    flight_plans: crate::flightplans::FlightPlans,
    /// Sorties with flight callsigns for the voice GCI (`crate::ato`).
    ato: crate::ato::Ato,
    seq: Tree<(Scenario, RoundId), DateTime<Utc>>,
    round: Tree<(Scenario, RoundId), Round>,
    /// Pre-`session_v2` records (bincode `Cfg`). Moved over at startup where
    /// they still decode; the rest are ignored -- see `migrate_legacy_sessions`.
    session: Tree<(RoundId, DateTime<Utc>), Session>,
    session_v2: Tree<(RoundId, DateTime<Utc>), SessionRec>,
    kills: Tree<(EnId, RoundId, KillId), Dead>,
    shared_kills: Tree<KillId, SmallVec<[EnId; 2]>>,
    /// Content key for a kill -- (round, victim, death time in millis). Guards
    /// `record_kill` against the same `Stat::Kill` being applied twice (archive
    /// re-read after a restart before the round context is re-primed, a
    /// publisher retry, etc.), which otherwise mints a second KillId and shows
    /// the kill twice in the feed / a pilot's list.
    kill_seen: Tree<(RoundId, EnId, i64), KillId>,
    /// Idempotency key for a sortie -- (round, pilot, takeoff time in millis).
    /// Same rationale as `kill_seen`: a redelivered `Stat::Takeoff` otherwise
    /// mints a second SortieId and shows a phantom extra sortie (and, once its
    /// matching `Stat::Land` is likewise replayed, double-credits flight hours).
    sortie_seen: Tree<(RoundId, Ucid, i64), SortieId>,
    /// Idempotency key for a deploy -- (round, deployed group). A redelivered
    /// `Stat::DeployGroup` otherwise mints a second DeployId, doubling the row
    /// in the pilot deploy log and the `deploys` counter.
    deploy_seen: Tree<(RoundId, GroupId), DeployId>,
    units: Tree<(RoundId, EnId), Unit>,
    groups: Tree<(RoundId, GroupId), Group>,
    detected: Tree<(RoundId, EnId), BitFlags<DetectionSource, u8>>,
    objectives: Tree<(RoundId, ObjectiveId), Objective>,
    equipment: Tree<(RoundId, ObjectiveId, String), u32>,
    liquids: Tree<(RoundId, ObjectiveId, LiquidType), u32>,
    /// Which instance a round belongs to. Written by `new_round`; a round with
    /// no entry predates multi-instance support and is treated as the default
    /// instance's (see `round_instance_of`). This is how every round-scoped
    /// query -- kills, sorties, objectives, captures -- gets filtered per DCS
    /// server without changing any existing bincode record layout.
    round_instance: Tree<RoundId, std::string::String>,
    /// Names admins gave rounds on the Rounds page. A round without one is
    /// shown by its scenario. Not derived from the stats stream, but keyed by
    /// `RoundId`, so a rebuild (which mints new ids) drops them.
    round_names: Tree<RoundId, std::string::String>,
    /// Byte offset of the last line consumed from each instance's
    /// `stats_jsonl`, persisted so a bfdb restart resumes there instead of
    /// re-reading the whole file from the top and re-applying every stat (which
    /// inflated every counter that has no idempotency guard -- captures,
    /// points, repairs, troops, ...). Keyed by instance id. Rewound by
    /// `rebuild_stats_from_archive`. Supersedes the pre-multi-instance
    /// `jsonl_cursor` tree, whose single `0u8` entry is migrated into this one
    /// under the default instance at startup.
    jsonl_cursor: Tree<std::string::String, u64>,
    /// Where each instance's JSONL reader is, with a fingerprint of the file
    /// the offset belongs to, so it can follow the engine's rotation of
    /// `stats.jsonl` (see `JsonlCursor`). Supersedes `jsonl_cursor`, which is
    /// still written (offset only) for an older bfdb and read when this tree
    /// has no entry.
    jsonl_file_cursor: Tree<std::string::String, JsonlCursor>,
    /// The old single-server JSONL cursor, kept only long enough to migrate it.
    legacy_jsonl_cursor: Tree<u8, u64>,
    // Auth
    /// Pre-hash sessions keyed by the raw cookie id; emptied into
    /// `auth_sessions` at startup (`migrate_session_keys`).
    legacy_auth_sessions: Tree<Uuid, LegacySessionData>,
    /// Sessions keyed by `session_key(cookie id)`.
    auth_sessions: Tree<[u8; 32], SessionData>,
    auth_states: Tree<Uuid, OAuthState>,
    // Trail history
    trail_points: Tree<(RoundId, std::string::String, i64), (f64, f64, f64, f64)>,
    // Capture counts per objective per round
    objective_captures: Tree<(RoundId, ObjectiveId), u32>,
    // Capture events (who, what, when) per round -- see CaptureRecord
    captures: Tree<(RoundId, CaptureId), CaptureRecord>,
    // Deploy events, keyed pilot-first (unlike captures) for efficient
    // per-pilot scans -- see DeployRecord and pilot_deploys_for.
    deploys: Tree<(Ucid, RoundId, DeployId), DeployRecord>,
    // Aircraft sortie counts per round: (RoundId, vehicle_type) -> (sortie_count, total_hours_f32)
    aircraft_sorties: Tree<(RoundId, std::string::String), (u32, f32)>,
    // Admin-managed ban list (bfdb-native, separate from bflib's cfg.banned)
    admin_bans: Tree<Ucid, BanRecord>,
    /// Admin actions, keyed (unix micros, random) so they sort by time.
    admin_audit: Tree<(i64, u32), AuditEntry>,
    // Daily war news, keyed (RoundId, "YYYY-MM-DD"). Generated from the
    // event stream by news.rs; see that module for why it is stored rather
    // than computed per request (the trend comparisons and the
    // anti-repetition cooldown both read yesterday's digests).
    /// Daily war-diary digests, stored as JSON rather than as a typed value.
    ///
    /// Deliberate: yats encodes values with positional bincode, so adding a
    /// field to `NewsDigest` makes every row an older build wrote undecodable
    /// -- and `#[serde(default)]` does not save you, because bincode has no
    /// field names to miss. This type is the newest and most-iterated thing in
    /// bfdb; it WILL grow fields. JSON costs a little space and makes a new
    /// field a non-event.
    news: Tree<(RoundId, std::string::String), std::string::String>,
    /// DCS's own kill events from the bot (`crate::dcs_kills`), keyed (round,
    /// unix micros). JSON for the same reason `news` is.
    dcs_kills: Tree<(RoundId, i64), std::string::String>,
    /// War-diary pictures (`news_image.rs`), keyed (instance id, round, day).
    /// The state is JSON for the same reason `news` is; the bytes sit apart so
    /// listing a day's state never drags a few MB of PNG through the decoder.
    news_image_meta:
        Tree<(std::string::String, RoundId, std::string::String), std::string::String>,
    news_image_data: Tree<(std::string::String, RoundId, std::string::String), Vec<u8>>,
    /// Image calls made per (instance id or "*" for all, UTC day) -- the
    /// daily cost caps.
    news_image_count: Tree<(std::string::String, std::string::String), u32>,
    // bfwiki content, keyed by page slug (e.g. "gameplay/objectives")
    wiki_pages: Tree<std::string::String, WikiPage>,
    /// Pages an admin deleted: slug -> (when, by whom). Seeding skips them.
    wiki_tombstones: Tree<std::string::String, (DateTime<Utc>, std::string::String)>,
    /// Admins' commander overrides, keyed by ucid. The value is a JSON
    /// `command::GrantRecord`, not bincode, so the record can grow without
    /// breaking the tree (see the bincode schema notes).
    commander_grants: Tree<std::string::String, std::string::String>,
    /// Every side's combat log for every round (`Stat::CombatLog`). Key:
    /// zero-padded "<round>:<unix nanos>" so a round's lines sort by time
    /// and a new round starts an empty log; the value is a JSON
    /// `CombatLogLine` (not bincode, so the line can grow).
    combat_log: Tree<std::string::String, std::string::String>,
    /// The latest war will per round (`Stat::WarWill`), as JSON
    /// `WarWillStat` (not bincode, so it can grow). A new round starts
    /// without one.
    war_will: Tree<RoundId, std::string::String>,
    /// The story events fired per round (`Stat::StoryEvent`), oldest first,
    /// as a JSON array of `StoryEventStat`. A new round starts with none.
    story: Tree<RoundId, std::string::String>,
    /// The latest air order of battle per round (`Stat::AirOrderOfBattle`),
    /// as JSON `AirOobStat`. A new round starts without one.
    air_oob: Tree<RoundId, std::string::String>,
    // bfwiki uploaded images (screenshots etc.), keyed by generated Uuid
    wiki_images: Tree<Uuid, WikiImage>,
    // Recon intel (TARPS) captures, keyed (RoundId, capture Uuid). Per-round,
    // per-coalition; wiped by reset_campaign_data.
    intel_captures: Tree<(RoundId, Uuid), IntelCapture>,
    // Recon intel photo index, keyed by IntelCapture.image_id. The bytes are
    // inline unless `intel_dir` is set, in which case they're files on disk.
    intel_images: Tree<Uuid, IntelImage>,
    // Coalition-shared map markup on the recon picture, keyed (RoundId, Uuid).
    intel_markup: Tree<(RoundId, Uuid), IntelMarkup>,
    // When set (--intel-dir), recon photos are stored as files here rather
    // than as blobs in the DB. Set once at startup via set_intel_dir.
    intel_dir: Arc<RwLock<Option<PathBuf>>>,
    // Timestamp of the last stats-archive batch fully processed by each
    // instance's background_loop, persisted so a restart resumes from there
    // instead of replaying the entire historical archive from the beginning
    // every time (see background_loop -- a corrupted/duplicate-spammed archive
    // segment otherwise gets re-read in full on every single bfdb startup).
    // Keyed by instance id; supersedes the single-entry `legacy_replay_cursor`,
    // which is migrated into it at startup.
    replay_cursor: Tree<std::string::String, DateTime<Utc>>,
    /// The old single-server archive cursor, kept only long enough to migrate it.
    legacy_replay_cursor: Tree<u8, DateTime<Utc>>,
    // Unit range databases harvested from the running DCS install, keyed
    // (instance id, DCS version). Stored as the raw JSON the engine sent
    // rather than a bincode struct: these are snapshots we diff across DCS
    // updates and want to still be readable if the struct changes shape.
    unit_db: Tree<(std::string::String, std::string::String), std::string::String>,
    // Most recently harvested DCS version per instance. Not derivable from
    // `unit_db`'s key order -- "2.9.3.100" sorts after "2.9.29.27468".
    unit_db_latest: Tree<std::string::String, std::string::String>,
    /// Database-wide bookkeeping. Holds `schema_version` (see
    /// `SCHEMA_VERSION`): the hook a future layout change migrates from.
    meta: Tree<std::string::String, u32>,
}

/// The layout of every typed tree in this database, as of this build.
///
/// yats stores values as positional bincode, so a changed field layout in any
/// persisted type makes every existing row unreadable. Nothing wraps those
/// values in a version tag (and nothing should start to -- that would itself
/// be the breaking change). Instead the whole database carries one number in
/// the `meta` tree. Bump this when a migration is added, and make the
/// migration run when the stored number is lower; see bfdb/README.md.
pub(crate) const SCHEMA_VERSION: u32 = 1;
const SCHEMA_VERSION_KEY: &str = "schema_version";

// Kept deliberately large: the dashboard's Engine Log viewer only shows a
// tail, but `GET /api/logs/engine` (the token-gated plain-text endpoint used
// for remote debugging) needs enough backlog to cover a full contested-base
// fight or a slow leak -- ~20k lines is a few MB of Strings.
const ENGINE_LOG_HISTORY_CAP: usize = 20_000;
const ENGINE_ERROR_HISTORY_CAP: usize = 4_000;
/// How often each instance re-asks the netidx resolver where its engine is
/// publishing. Two cheap list calls; the point is to notice a mission reload
/// within a few seconds, not to poll hard.
const SORTIE_DISCOVERY_SECS: u64 = 10;
/// Consecutive unanswered engine RPCs before `InstanceState`'s breaker opens.
/// Low enough that a genuinely dead engine is recognised within one poll
/// cycle, high enough that a single slow frame does not trip it.
const RPC_FAIL_THRESHOLD: u32 = 3;
/// How often the open breaker lets one call through to see if the engine is
/// back. Matches the sortie-discovery poll.
const RPC_PROBE_SECS: u64 = 10;
/// Every procedure bfrange publishes (bfrange/src/bg.rs). A range instance is
/// asked for nothing else.
const RANGE_PROCS: &[&str] = &[
    "query-range",
    "query-range-catalog",
    "query-weapons",
    "range-spawn",
    "range-despawn",
    "range-reset-station",
    // the spoken ATC (milatc): the radar picture, and its commands back
    "query-atc",
    "range-atc",
];

/// How long an instance's `stats.jsonl` may go without growing before the
/// reader says so, and how often it repeats itself afterwards. Long enough
/// that an empty server at 4am does not spam the log, short enough that a
/// misconfigured instance is obvious within one session.
const JSONL_QUIET_WARN_SECS: u64 = 900;

/// Where an instance's JSONL reader is: a byte offset into one particular
/// file, and a fingerprint of that file so the reader can find it again
/// after the engine rotates `stats.jsonl` (renames it to
/// `stats-<timestamp>.jsonl` and starts a new one). Persisted in
/// `jsonl_cursor_v3`; `fp` is `None` for a cursor carried over from the
/// offset-only `jsonl_cursor_v2`, or until the live file has a first line.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct JsonlCursor {
    pub(crate) pos: u64,
    pub(crate) fp: Option<u64>,
}

/// What one step of the JSONL reader did.
#[derive(Debug)]
enum JsonlStepKind {
    /// The live file could not be opened.
    Missing(std::string::String),
    /// Caught up with the live file, nothing new.
    Idle,
    /// The file the cursor pointed into is gone and the live file is not it
    /// (deleted and recreated, truncated, restored from a copy): starting
    /// the live file over from the top.
    Replaced { len: u64 },
    /// New bytes from the live file.
    Read,
    /// Finished a rotated file and moved on to the next one.
    Rotated { from: PathBuf },
}

/// One step of the JSONL reader: the stats to apply and the cursor to persist
/// once they are applied.
#[derive(Debug)]
struct JsonlStep {
    kind: JsonlStepKind,
    stats: Vec<(DateTime<Utc>, Stat)>,
    next: JsonlCursor,
    /// Moved to another file: step again right away instead of waiting.
    more: bool,
}

/// FNV-1a over the first line of a stats JSONL file. The first line is a
/// whole record with its timestamp, so this tells one file from another
/// across a rename. (A hand-rolled hash because it is persisted:
/// `DefaultHasher` is not guaranteed stable between Rust releases.) `None`
/// until the file has a complete first line.
fn jsonl_fingerprint(path: &Path) -> std::io::Result<Option<u64>> {
    use std::io::BufRead;
    let file = std::fs::File::open(path)?;
    let mut reader = std::io::BufReader::new(file).take(64 * 1024);
    let mut line = Vec::new();
    reader.read_until(b'\n', &mut line)?;
    if line.last() != Some(&b'\n') {
        return Ok(None);
    }
    let mut h: u64 = 0xcbf2_9ce4_8422_2325;
    for b in line {
        h ^= b as u64;
        h = h.wrapping_mul(0x0000_0100_0000_01b3);
    }
    Ok(Some(h))
}

/// The rotated copies of `live` (`stats.jsonl` -> `stats-*.jsonl` in the same
/// directory), oldest first. The engine names them by UTC timestamp, so name
/// order is age order.
fn rotated_jsonl_files(live: &Path) -> Vec<PathBuf> {
    let (Some(dir), Some(stem), Some(ext)) = (
        live.parent(),
        live.file_stem().and_then(|s| s.to_str()),
        live.extension().and_then(|s| s.to_str()),
    ) else {
        return vec![];
    };
    let prefix = format!("{stem}-");
    let suffix = format!(".{ext}");
    let dir = if dir.as_os_str().is_empty() { Path::new(".") } else { dir };
    let mut files: Vec<PathBuf> = match std::fs::read_dir(dir) {
        Ok(rd) => rd
            .filter_map(|e| e.ok())
            .filter(|e| {
                e.file_name()
                    .to_str()
                    .is_some_and(|n| n.starts_with(&prefix) && n.ends_with(&suffix))
            })
            .map(|e| e.path())
            .collect(),
        Err(_) => vec![],
    };
    files.sort();
    files
}

/// Where to start reading when there is no cursor at all (a new database,
/// or a rebuild): the oldest rotated file with anything in it, else the live
/// file from the top.
fn jsonl_start_cursor(live: &Path) -> JsonlCursor {
    for f in rotated_jsonl_files(live) {
        if let Ok(Some(fp)) = jsonl_fingerprint(&f) {
            return JsonlCursor { pos: 0, fp: Some(fp) };
        }
    }
    JsonlCursor::default()
}

/// The cursor for the first file after `after` (a rotated file) that has a
/// first line: the next rotated file, else the live file from the top.
fn jsonl_cursor_after(live: &Path, after: &Path) -> JsonlCursor {
    for f in rotated_jsonl_files(live).into_iter().filter(|f| f.as_path() > after) {
        if let Ok(Some(fp)) = jsonl_fingerprint(&f) {
            return JsonlCursor { pos: 0, fp: Some(fp) };
        }
    }
    JsonlCursor::default()
}

/// The most stats one reader step hands back. A `(DateTime, Stat)` is about
/// 4.6 KB, and a step used to collect everything from the cursor to the end
/// of the file: on a server whose cursor was far behind (16.7 million stats
/// queued, Dec 19) that one Vec grew to 78 GB, the doubling to 156 GB
/// failed, and bfdb aborted ("memory allocation of 156229435392 bytes
/// failed") before the cursor was ever saved -- so every restart re-read the
/// same stretch and died the same way. Capped, each batch is applied and its
/// cursor persisted before the next is read.
const JSONL_BATCH: usize = 10_000;

/// Parse the complete lines of `path` from byte `pos`, at most `max` stats.
/// Returns the offset after the last line consumed, the stats, and whether
/// it stopped at `max` (more is waiting). Lines that won't parse are
/// counted, reported once, and skipped.
fn read_jsonl_lines(
    inst: &dyn std::fmt::Display,
    path: &Path,
    pos: u64,
    max: usize,
) -> Result<(u64, Vec<(DateTime<Utc>, Stat)>, bool)> {
    use std::io::{BufRead, Seek};
    let file = std::fs::File::open(path)?;
    let mut reader = std::io::BufReader::new(file);
    reader.seek(std::io::SeekFrom::Start(pos))?;
    let mut line = std::string::String::new();
    let mut new_pos = pos;
    let mut stats = Vec::new();
    // Bad lines arrive in runs, not one at a time: a torn write (the engine
    // hard-killed mid-append) leaves one truncated record followed by a
    // stretch of fragments, and logging each one produced 151 consecutive
    // ERROR lines from a single startup read. Count them and report once per
    // pass, keeping the first reason -- which is the one that says what
    // actually happened.
    let mut unparsed = 0u64;
    let mut first_unparsed: Option<std::string::String> = None;
    let mut undecodable = 0u64;
    let mut first_undecodable: Option<std::string::String> = None;
    let mut full = false;
    while reader.read_line(&mut line)? > 0 {
        // A last line with no newline is one the engine is still writing.
        // Leave the cursor before it and read it whole next pass -- advancing
        // past it split a record in two, and both halves were dropped as
        // unparseable (413 stats lost across four restarts, Sept 22-24).
        if !line.ends_with('\n') {
            break;
        }
        new_pos = reader.stream_position()?;
        let trimmed = line.trim();
        if trimmed.is_empty() {
            line.clear();
            continue;
        }
        match serde_json::from_str::<serde_json::Value>(trimmed) {
            Ok(val) => {
                let ts_str = val.get("ts").and_then(|v| v.as_str()).unwrap_or("");
                let ts = ts_str.parse::<DateTime<Utc>>().unwrap_or_else(|_| Utc::now());
                if let Some(stat_val) = val.get("stat") {
                    match serde_json::from_value::<Stat>(stat_val.clone()) {
                        Ok(st) => stats.push((ts, st)),
                        Err(e) => {
                            undecodable += 1;
                            if first_undecodable.is_none() {
                                let preview: std::string::String =
                                    trimmed.chars().take(200).collect();
                                first_undecodable = Some(format!("{e}, raw: {preview}"));
                            }
                        }
                    }
                }
            }
            Err(e) => {
                unparsed += 1;
                if first_unparsed.is_none() {
                    first_unparsed = Some(format!("{e}"));
                }
            }
        }
        line.clear();
        if stats.len() >= max {
            full = true;
            break;
        }
    }
    if let Some(first) = first_unparsed {
        error!(
            "[{inst}] skipped {unparsed} unparsable JSONL line(s) in {path:?} (torn or \
             truncated -- the records themselves are lost, the cursor moves past them); \
             first: {first}"
        );
    }
    if let Some(first) = first_undecodable {
        error!(
            "[{inst}] skipped {undecodable} JSONL line(s) in {path:?} that parsed but are not \
             a known Stat (bflib/bfdb schema mismatch); first: {first}"
        );
    }
    Ok((new_pos, stats, full))
}

/// One step of the JSONL reader from `cur`, following the engine's rotation
/// of `live`: if the file the cursor points into has been renamed, read the
/// rest of it, then every newer rotated file, then the live file from the
/// top -- nothing lost, nothing read twice.
fn jsonl_step(
    inst: &dyn std::fmt::Display,
    live: &Path,
    cur: JsonlCursor,
) -> Result<JsonlStep> {
    fn step(
        kind: JsonlStepKind,
        stats: Vec<(DateTime<Utc>, Stat)>,
        next: JsonlCursor,
        more: bool,
    ) -> Result<JsonlStep> {
        Ok(JsonlStep { kind, stats, next, more })
    }
    let live_len = std::fs::metadata(live).ok().map(|md| md.len());
    let live_fp = match live_len {
        Some(_) => jsonl_fingerprint(live).unwrap_or(None),
        None => None,
    };
    // Which file does the cursor point into? `None` is the live file.
    let rotated: Option<PathBuf> = match cur.fp {
        Some(fp) if live_fp == Some(fp) => None,
        Some(fp) => {
            match rotated_jsonl_files(live)
                .into_iter()
                .find(|f| jsonl_fingerprint(f).ok().flatten() == Some(fp))
            {
                Some(f) => Some(f),
                None => {
                    return match live_len {
                        None => step(
                            JsonlStepKind::Missing("no such file".into()),
                            vec![],
                            cur,
                            false,
                        ),
                        Some(len) => step(
                            JsonlStepKind::Replaced { len },
                            vec![],
                            JsonlCursor::default(),
                            true,
                        ),
                    };
                }
            }
        }
        None => {
            let Some(len) = live_len else {
                return step(
                    JsonlStepKind::Missing("no such file".into()),
                    vec![],
                    cur,
                    false,
                );
            };
            if cur.pos > len {
                // An offset-only cursor (from before rotation existed) past
                // the end of the live file: the file it pointed into is most
                // likely the newest rotated copy at least that long.
                match rotated_jsonl_files(live).into_iter().rev().find(|f| {
                    std::fs::metadata(f).map(|m| m.len() >= cur.pos).unwrap_or(false)
                }) {
                    Some(f) => Some(f),
                    None => {
                        return step(
                            JsonlStepKind::Replaced { len },
                            vec![],
                            JsonlCursor::default(),
                            true,
                        );
                    }
                }
            } else {
                None
            }
        }
    };
    match rotated {
        Some(file) => {
            // A rotated file is final: read it to the end and move on. A last
            // line without a newline is a torn record and is lost.
            let (pos, stats, full) = read_jsonl_lines(inst, &file, cur.pos, JSONL_BATCH)?;
            if full {
                // Stay in this rotated file; the next step carries on from
                // `pos`. Its own fingerprint, so an offset-only cursor (no
                // fp) is not taken for one into the live file next time.
                let fp = jsonl_fingerprint(&file).ok().flatten().or(cur.fp);
                return step(JsonlStepKind::Read, stats, JsonlCursor { pos, fp }, true);
            }
            let len = std::fs::metadata(&file).map(|m| m.len()).unwrap_or(pos);
            if pos < len {
                warn!(
                    "[{inst}] {file:?} ends in {} byte(s) of a torn record, skipped",
                    len - pos
                );
            }
            let next = jsonl_cursor_after(live, &file);
            step(JsonlStepKind::Rotated { from: file }, stats, next, true)
        }
        None => {
            let len = live_len.unwrap_or(0);
            // The fingerprint is adopted as soon as the live file has a
            // complete first line.
            let fp = cur.fp.or(live_fp);
            if len < cur.pos {
                // the same file, shorter than before: truncated in place
                return step(
                    JsonlStepKind::Replaced { len },
                    vec![],
                    JsonlCursor::default(),
                    true,
                );
            }
            if len == cur.pos {
                return step(
                    JsonlStepKind::Idle,
                    vec![],
                    JsonlCursor { pos: cur.pos, fp },
                    false,
                );
            }
            let (pos, stats, full) = read_jsonl_lines(inst, live, cur.pos, JSONL_BATCH)?;
            step(JsonlStepKind::Read, stats, JsonlCursor { pos, fp }, full)
        }
    }
}

/// Drop guard that reports an engine RPC's fate to the instance's breaker.
/// Dropped without `reached` being set means the caller's timeout fired and
/// took the whole future with it, i.e. the engine never replied.
#[derive(Clone, Copy, PartialEq, Eq)]
enum RpcGuard {
    /// Failures count toward the breaker, and the breaker can refuse it.
    Counted,
    /// A procedure the engine may not publish: failures don't count, but an
    /// open breaker still refuses it.
    Optional,
    /// Someone is waiting on it: never refused, failures don't count.
    Patient,
}

/// A reply this slow is logged (once a minute per procedure).
const SLOW_RPC: std::time::Duration = std::time::Duration::from_secs(3);

struct RpcOutcome<'a> {
    inst: &'a InstanceState,
    reached: bool,
    /// Whether a failure counts toward the breaker (see
    /// `call_engine_rpc_optional`). A reply always counts.
    counted: bool,
}

impl Drop for RpcOutcome<'_> {
    fn drop(&mut self) {
        if self.reached || self.counted {
            self.inst.note_rpc_result(self.reached);
        }
    }
}

/// Matches the `[ERROR]`/`[WARN]`/`[WARNING]` level tags bflib's engine log
/// lines carry -- mirrors ENGINE_LOG_LEVEL_RE in the fowlengine Discord plugin
/// so the dashboard's error feed and the Discord alert relay agree on what
/// counts as noteworthy.
fn is_engine_error_line(line: &str) -> bool {
    let upper = line.to_ascii_uppercase();
    upper.contains("[ERROR]") || upper.contains("[WARN]") || upper.contains("[WARNING]")
}

pub(crate) struct StatsDb(Arc<StatsDbInner>);

impl Clone for StatsDb {
    fn clone(&self) -> Self {
        Self(Arc::clone(&self.0))
    }
}

/// Copy a file that may be locked by another process (e.g., DCS holding an exclusive lock).
/// On Windows, uses CreateFileW with FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE.
fn copy_locked_file(src: &Path, dst: &Path) -> std::io::Result<()> {
    #[cfg(windows)]
    {
        use std::os::windows::ffi::OsStrExt;
        use std::os::windows::io::FromRawHandle;
        extern "system" {
            fn CreateFileW(
                lpFileName: *const u16,
                dwDesiredAccess: u32,
                dwShareMode: u32,
                lpSecurityAttributes: *mut u8,
                dwCreationDisposition: u32,
                dwFlagsAndAttributes: u32,
                hTemplateFile: *mut u8,
            ) -> isize;
        }
        const GENERIC_READ: u32 = 0x80000000;
        const FILE_SHARE_READ: u32 = 1;
        const FILE_SHARE_WRITE: u32 = 2;
        const FILE_SHARE_DELETE: u32 = 4;
        const OPEN_EXISTING: u32 = 3;
        const INVALID_HANDLE_VALUE: isize = -1;

        let wide_path: Vec<u16> =
            src.as_os_str().encode_wide().chain(std::iter::once(0)).collect();
        // SAFETY: `wide_path` is NUL-terminated and outlives the call; the
        // optional pointer arguments are null, which CreateFileW allows.
        let handle = unsafe {
            CreateFileW(
                wide_path.as_ptr(),
                GENERIC_READ,
                FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                std::ptr::null_mut(),
                OPEN_EXISTING,
                0,
                std::ptr::null_mut(),
            )
        };
        if handle == INVALID_HANDLE_VALUE {
            return Err(std::io::Error::last_os_error());
        }
        // SAFETY: `handle` is a valid file handle that nothing else owns, so
        // the `File` may take it over and close it.
        let mut src_file =
            unsafe { std::fs::File::from_raw_handle(handle as *mut std::ffi::c_void) };
        let mut buf = Vec::new();
        src_file.read_to_end(&mut buf)?;
        let mut dst_file = std::fs::File::create(dst)?;
        dst_file.write_all(&buf)?;
        Ok(())
    }
    #[cfg(not(windows))]
    {
        std::fs::copy(src, dst)?;
        Ok(())
    }
}

/// One combat-log line as bfdb keeps it (`StatsDb::combat_log`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct CombatLogLine {
    /// Unix seconds.
    pub(crate) at: i64,
    pub(crate) side: std::string::String,
    pub(crate) kind: std::string::String,
    pub(crate) text: std::string::String,
    #[serde(default)]
    pub(crate) pos: Option<[f64; 2]>,
    #[serde(default)]
    pub(crate) formation: Option<u32>,
}

/// Fixed width, so keys sort by round, then time.
fn combat_log_key(round: RoundId, nanos: i64) -> std::string::String {
    format!("{:020}:{:020}", round.0, nanos.max(0))
}

/// The first and last keys one round's combat log can have (inclusive).
/// Keys are bincode strings, length first, so a shorter prefix would not do.
fn combat_log_bounds(round: RoundId) -> (std::string::String, std::string::String) {
    (combat_log_key(round, 0), combat_log_key(round, i64::MAX))
}

fn stat_variant_name(s: &Stat) -> &'static str {
    match s {
        Stat::NewRound { .. } => "NewRound",
        Stat::RoundEnd { .. } => "RoundEnd",
        Stat::SessionStart { .. } => "SessionStart",
        Stat::SessionEnd { .. } => "SessionEnd",
        Stat::Objective { .. } => "Objective",
        Stat::ObjectiveDestroyed { .. } => "ObjectiveDestroyed",
        Stat::ObjectiveHealth { .. } => "ObjectiveHealth",
        Stat::ObjectiveSupply { .. } => "ObjectiveSupply",
        Stat::Capture { .. } => "Capture",
        Stat::Repair { .. } => "Repair",
        Stat::SupplyTransfer { .. } => "SupplyTransfer",
        Stat::Kill(_) => "Kill",
        Stat::Unit { .. } => "Unit",
        Stat::Position { .. } => "Position",
        Stat::Detected { .. } => "Detected",
        Stat::EquipmentInventory { .. } => "EquipmentInventory",
        Stat::LiquidInventory { .. } => "LiquidInventory",
        Stat::Action { .. } => "Action",
        Stat::DeployTroop { .. } => "DeployTroop",
        Stat::DeployGroup { .. } => "DeployGroup",
        Stat::DeployFarp { .. } => "DeployFarp",
        Stat::Register { .. } => "Register",
        Stat::Sideswitch { .. } => "Sideswitch",
        Stat::Connect { .. } => "Connect",
        Stat::Disconnect { .. } => "Disconnect",
        Stat::Slot { .. } => "Slot",
        Stat::Deslot { .. } => "Deslot",
        Stat::GroupDeleted { .. } => "GroupDeleted",
        Stat::Takeoff { .. } => "Takeoff",
        Stat::Land { .. } => "Land",
        Stat::Life { .. } => "Life",
        Stat::Points { .. } => "Points",
        Stat::PointsTransfer { .. } => "PointsTransfer",
        Stat::PointsTransferToObjective { .. } => "PointsTransferToObjective",
        Stat::Bind { .. } => "Bind",
        Stat::ConvoyDestroyed { .. } => "ConvoyDestroyed",
        Stat::CampaignEvent { .. } => "CampaignEvent",
        Stat::PilotXp { .. } => "PilotXp",
        Stat::AirRouteDelivered { .. } => "AirRouteDelivered",
        Stat::AirRouteDestroyed { .. } => "AirRouteDestroyed",
        Stat::SeaRouteDelivered { .. } => "SeaRouteDelivered",
        Stat::SeaRouteDestroyed { .. } => "SeaRouteDestroyed",
        Stat::Weather { .. } => "Weather",
        Stat::GciPicture(_) => "GciPicture",
        Stat::CombatLog { .. } => "CombatLog",
        Stat::WarWill(_) => "WarWill",
        Stat::StoryEvent(_) => "StoryEvent",
        Stat::AirOrderOfBattle(_) => "AirOrderOfBattle",
    }
}

impl Deref for StatsDb {
    type Target = StatsDbInner;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl StatsDb {
    /// Open the database and start one ingestion pipeline per configured
    /// instance.
    ///
    /// `subscribers` holds one netidx Subscriber per distinct client config,
    /// keyed by the instances' `netidx_config` (`None` = the default config).
    /// Instances that share a resolver share its subscriber -- a Subscriber
    /// multiplexes any number of paths, and they are kept apart by their
    /// distinct `base` paths. It is empty in offline mode (no instance has a
    /// `base`).
    ///
    /// The storage engine is the one `--storage` picked (`crate::storage`),
    /// sled unless an operator chose otherwise.
    pub(crate) fn new<P: AsRef<Path>>(
        subscribers: &HashMap<Option<PathBuf>, Subscriber>,
        db: P,
        instances: Registry,
    ) -> Result<Self> {
        Self::new_on(subscribers, db, instances, crate::storage::selected())
    }

    /// `new` on a given storage engine.
    pub(crate) fn new_on<P: AsRef<Path>>(
        subscribers: &HashMap<Option<PathBuf>, Subscriber>,
        db: P,
        instances: Registry,
        backend: crate::storage::Backend,
    ) -> Result<Self> {
        let db = crate::storage::open(db.as_ref(), backend)?;
        for cfg in instances.all() {
            log::info!(
                "instance {:?} ({}): base={} sortie={} jsonl={} archive={} export_port={}",
                cfg.id,
                cfg.label(),
                cfg.base.as_ref().map(|b| format!("{b}")).unwrap_or_else(|| "-".into()),
                cfg.sortie.clone().unwrap_or_else(|| "auto".into()),
                cfg.stats_jsonl.as_ref().map(|p| p.display().to_string()).unwrap_or_else(|| "-".into()),
                cfg.stats_dir.as_ref().map(|p| p.display().to_string()).unwrap_or_else(|| "-".into()),
                cfg.export_port.map(|p| p.to_string()).unwrap_or_else(|| "-".into()),
            );
        }
        let t = Self::open_trees(subscribers, db, instances)?;
        t.check_schema_version()?;
        t.migrate_legacy_cursors()?;
        t.migrate_legacy_sessions()?;
        t.migrate_session_keys()?;
        t.seed_wiki_if_empty()?;
        t.seed_wiki_images_if_empty()?;
        t.close_stale_open_rounds()?;
        for st in t.0.states.values() {
            let _t = t.clone();
            let _st = st.clone();
            task::spawn(async move {
                if let Err(e) = _t.background_loop(_st.clone()).await {
                    error!("[{}] background task failed {e:?}", _st.id)
                }
            });
            if st.base.is_some() {
                let _t = t.clone();
                let _st = st.clone();
                task::spawn(async move {
                    if let Err(e) = _t.sortie_discovery_loop(_st.clone()).await {
                        error!("[{}] sortie discovery failed {e:?}", _st.id)
                    }
                });
                let _t = t.clone();
                let _st = st.clone();
                task::spawn(async move {
                    if let Err(e) = _t.engine_log_loop(_st.clone()).await {
                        error!("[{}] engine log subscription failed {e:?}", _st.id)
                    }
                });
                let _st = st.clone();
                task::spawn(async move {
                    if let Err(e) = Self::aar_cues_loop(_st.clone()).await {
                        error!("[{}] aar-cues subscription failed {e:?}", _st.id)
                    }
                });
            }
        }
        if t.0.states.values().all(|s| s.base.is_none()) {
            info!("running in offline mode (no instance has a netidx base)");
        }
        Ok(t)
    }

    /// Re-encode every typed tree of `db` into its engine's value codec (see
    /// `yats::Tree::reencode`), or with `check_only` just decode every row,
    /// for `--migrate-storage`. Opens the trees with their types and nothing
    /// else: no migrations, no seeding, no background tasks.
    pub(crate) fn reencode_store(
        db: &Db,
        check_only: bool,
    ) -> Result<Vec<(std::string::String, yats::ReencodeStats)>> {
        let cfg: InstanceCfg = serde_json::from_value(serde_json::json!({
            "id": crate::instance::DEFAULT_INSTANCE,
        }))?;
        let _trees =
            Self::open_trees(&HashMap::new(), db.clone(), Registry::single(cfg))?;
        db.reencode_all(check_only)
    }

    /// Open every tree, and nothing more.
    fn open_trees(
        subscribers: &HashMap<Option<PathBuf>, Subscriber>,
        db: Db,
        instances: Registry,
    ) -> Result<Self> {
        let states: HashMap<InstanceId, Arc<InstanceState>> = instances
            .all()
            .iter()
            .map(|cfg| {
                let st = Arc::new(InstanceState::new(
                    cfg.clone(),
                    // Only hand a subscriber to instances that actually have
                    // a live engine to talk to.
                    cfg.base
                        .as_ref()
                        .and_then(|_| subscribers.get(&cfg.netidx_config).cloned()),
                ));
                (st.id.clone(), st)
            })
            .collect();
        Ok(Self(Arc::new(StatsDbInner {
            instances: instances.clone(),
            states: Arc::new(states),
            db: db.clone(),
            pilots: Pilots::new(&db)?,
            progress: crate::progression::Progression::new(&db)?,
            squadrons: crate::squadrons::Squadrons::new(&db)?,
            flight_plans: crate::flightplans::FlightPlans::new(&db)?,
            ato: crate::ato::Ato::new(&db)?,
            seq: Tree::open(&db, "seq")?,
            round: Tree::open(&db, "round")?,
            session: Tree::open(&db, "session")?,
            session_v2: Tree::open(&db, "session_v2")?,
            kills: Tree::open(&db, "kills")?,
            shared_kills: Tree::open(&db, "shared_kills")?,
            kill_seen: Tree::open(&db, "kill_seen")?,
            sortie_seen: Tree::open(&db, "sortie_seen")?,
            deploy_seen: Tree::open(&db, "deploy_seen")?,
            units: Tree::open(&db, "units")?,
            groups: Tree::open(&db, "groups")?,
            detected: Tree::open(&db, "detected")?,
            objectives: Tree::open(&db, "objectives")?,
            equipment: Tree::open(&db, "equipment")?,
            liquids: Tree::open(&db, "liquids")?,
            round_instance: Tree::open(&db, "round_instance")?,
            round_names: Tree::open(&db, "round_names")?,
            jsonl_cursor: Tree::open(&db, "jsonl_cursor_v2")?,
            jsonl_file_cursor: Tree::open(&db, "jsonl_cursor_v3")?,
            legacy_jsonl_cursor: Tree::open(&db, "jsonl_cursor")?,
            legacy_auth_sessions: Tree::open(&db, "auth_sessions")?,
            auth_sessions: Tree::open(&db, "auth_sessions_h")?,
            auth_states: Tree::open(&db, "auth_states")?,
            trail_points: Tree::open(&db, "trail_points")?,
            objective_captures: Tree::open(&db, "objective_captures")?,
            captures: Tree::open(&db, "captures")?,
            deploys: Tree::open(&db, "deploys")?,
            aircraft_sorties: Tree::open(&db, "aircraft_sorties")?,
            admin_bans: Tree::open(&db, "admin_bans")?,
            admin_audit: Tree::open(&db, "admin_audit")?,
            // Named apart from the original bincode `news` tree: rows written
            // before the switch cannot be read as JSON, and silently dropping
            // them is better than a decode error on every pass. The old tree is
            // left alone and ages out -- at most 120 days of small records.
            news: Tree::open(&db, "news_json")?,
            dcs_kills: Tree::open(&db, "dcs_kills")?,
            news_image_meta: Tree::open(&db, "news_image_meta")?,
            news_image_data: Tree::open(&db, "news_image_data")?,
            news_image_count: Tree::open(&db, "news_image_count")?,
            wiki_pages: Tree::open(&db, "wiki_pages")?,
            wiki_tombstones: Tree::open(&db, "wiki_tombstones")?,
            commander_grants: Tree::open(&db, "commander_grants")?,
            combat_log: Tree::open(&db, "combat_log")?,
            war_will: Tree::open(&db, "war_will")?,
            story: Tree::open(&db, "story")?,
            air_oob: Tree::open(&db, "air_oob")?,
            wiki_images: Tree::open(&db, "wiki_images")?,
            intel_captures: Tree::open(&db, "intel_captures")?,
            intel_images: Tree::open(&db, "intel_images")?,
            intel_markup: Tree::open(&db, "intel_markup")?,
            intel_dir: Arc::new(RwLock::new(None)),
            replay_cursor: Tree::open(&db, "replay_cursor_v2")?,
            legacy_replay_cursor: Tree::open(&db, "replay_cursor")?,
            unit_db: Tree::open(&db, "unit_db")?,
            unit_db_latest: Tree::open(&db, "unit_db_latest")?,
            meta: Tree::open(&db, "meta")?,
        })))
    }

    /// Move the pre-multi-instance single-entry cursors into the per-instance
    /// trees under the default instance id, once. Without this, an upgraded
    /// bfdb would see an empty cursor and re-ingest the entire stats history
    /// from the top -- exactly the round-fragmentation/duplicate-kill problem
    /// the cursors were added to fix.
    /// Record the schema version on first run, and refuse to run against a
    /// database written by a *newer* build -- its rows would be misread, not
    /// merely unreadable. Older-than-current is where future migrations hook
    /// in; there are none yet.
    fn check_schema_version(&self) -> Result<()> {
        let key = SCHEMA_VERSION_KEY.to_string();
        match self.0.meta.get(&key)? {
            None => {
                info!("stats database schema version {SCHEMA_VERSION} (first recorded)");
                self.0.meta.insert(&key, &SCHEMA_VERSION)?;
            }
            Some(v) if v > SCHEMA_VERSION => bail!(
                "this stats database has schema version {v}, but this bfdb only understands up \
                 to {SCHEMA_VERSION} -- it was written by a newer bfdb; run that one (or restore \
                 a backup taken before the upgrade)"
            ),
            Some(v) if v < SCHEMA_VERSION => {
                // No migrations exist yet; a future one goes here, then:
                self.0.meta.insert(&key, &SCHEMA_VERSION)?;
            }
            Some(_) => debug!("stats database schema version {SCHEMA_VERSION}"),
        }
        Ok(())
    }

    /// Move legacy session records into `session_v2`. A record written by a
    /// build whose `Cfg` had a different layout can't be decoded by any build
    /// since; it is left where it is, reported once here, and never read again
    /// (it only ever fed the perf history).
    fn migrate_legacy_sessions(&self) -> Result<()> {
        let keys: Vec<(RoundId, DateTime<Utc>)> =
            self.session.iter().keys_only().filter_map(|k| k.ok()).collect();
        let (mut moved, mut unreadable) = (0usize, 0usize);
        for k in keys {
            match self.session.get(&k) {
                Ok(Some(s)) => {
                    self.put_engine_session(&k, &s)?;
                    moved += 1;
                }
                Ok(None) => (),
                Err(_) => unreadable += 1,
            }
        }
        if moved > 0 {
            info!("moved {moved} session record(s) to session_v2 (engine config stored as JSON)");
        }
        if unreadable > 0 {
            info!(
                "{unreadable} session record(s) written by older builds can't be read by this one; \
                 ignoring them (only their perf history is lost)"
            );
        }
        Ok(())
    }

    /// Rekey every session still stored under its raw cookie id (written by
    /// a bfdb from before `session_key`) by the digest, so the cookies keep
    /// working and the plain ids leave the database. Expired rows and rows
    /// that no longer decode are just dropped.
    fn migrate_session_keys(&self) -> Result<()> {
        let keys: Vec<Uuid> =
            self.legacy_auth_sessions.iter().keys_only().filter_map(|k| k.ok()).collect();
        let now = Utc::now();
        let mut moved = 0usize;
        for id in keys {
            if let Ok(Some(s)) = self.legacy_auth_sessions.get(&id) {
                if s.expires > now {
                    let roles = if s.is_admin { crate::admin::Role::ALL } else { 0 };
                    self.auth_sessions.insert(
                        &session_key(id),
                        &SessionData {
                            discord_id: s.discord_id,
                            username: s.username,
                            avatar: s.avatar,
                            is_admin: s.is_admin,
                            expires: s.expires,
                            roles,
                        },
                    )?;
                    moved += 1;
                }
            }
            self.legacy_auth_sessions.delete(&id)?;
        }
        if moved > 0 {
            info!("rekeyed {moved} login session(s) by digest; the raw session ids are gone from the database");
        }
        Ok(())
    }

    fn migrate_legacy_cursors(&self) -> Result<()> {
        let default = self.0.instances.default_id().to_string();
        if let Some(pos) = self.0.legacy_jsonl_cursor.get(&0u8)? {
            if self.0.jsonl_cursor.get(&default)?.is_none() {
                info!("migrating legacy JSONL cursor (offset {pos}) to instance {default:?}");
                self.0.jsonl_cursor.insert(&default, &pos)?;
            }
            self.0.legacy_jsonl_cursor.remove(&0u8)?;
        }
        if let Some(ts) = self.0.legacy_replay_cursor.get(&0u8)? {
            if self.0.replay_cursor.get(&default)?.is_none() {
                info!("migrating legacy archive replay cursor ({ts}) to instance {default:?}");
                self.0.replay_cursor.insert(&default, &ts)?;
            }
            self.0.legacy_replay_cursor.remove(&0u8)?;
        }
        Ok(())
    }

    /// Exactly one round is ever legitimately open at a time *per instance*.
    /// Older builds could leave extras open: a placeholder round fabricated
    /// from a SessionStart that replayed without its NewRound (it took the last
    /// segment of the netidx base, e.g. "campaign" from "/local/fowl/campaign",
    /// as a stand-in sortie name), or -- worse -- the *real* round, which the
    /// previous name-based cleanup here closed on every restart whenever the
    /// genuine sortie happened to be named the same as that last path segment
    /// (the documented default is netidx_base "/local/fowl/campaign" + sortie
    /// "campaign"). Each time it closed the live round, the next SessionStart
    /// forked a brand-new one, so a single long campaign fragmented into dozens
    /// of near-identical rounds in the dashboard.
    ///
    /// Name-blind fix: per instance, keep only the newest open round (by start
    /// time) and close any older opens so they stop shadowing round selection.
    /// The survivor is whatever is actually live, regardless of its name.
    fn close_stale_open_rounds(&self) -> Result<()> {
        let mut open_by_instance: HashMap<InstanceId, Vec<(Scenario, RoundId, Round)>> =
            HashMap::new();
        for r in self.round.iter() {
            let ((s, rid), rd) = r?;
            if rd.end.is_some() {
                continue;
            }
            let inst = self.round_instance_of(rid);
            open_by_instance.entry(inst).or_default().push((s, rid, rd));
        }
        for (inst, mut open) in open_by_instance {
            open.sort_by(|a, b| a.2.start.cmp(&b.2.start).then(a.1.cmp(&b.1)));
            let keep = open.pop();
            for (s, rid, mut rd) in open {
                warn!(
                    "[{inst}] closing stale open round {rid:?} (scenario {s:?}) -- only the newest open round is kept"
                );
                rd.end = Some(chrono::Utc::now());
                let _ = self.round.insert(&(s, rid), &rd)?;
            }
            // Prime current_sortie from the surviving open round. On restart
            // the archive replay resumes from replay_cursor and may never
            // re-witness the NewRound/SessionStart that started this round, so
            // without this the engine log/RPC subscriptions would wait forever
            // for a sortie that already exists.
            if let (Some((sortie, _, _)), Some(st)) = (keep, self.0.states.get(&inst)) {
                info!("[{inst}] resuming with active round sortie={sortie:?}");
                *st.current_sortie.lock().unwrap() = Some(sortie);
            }
        }
        Ok(())
    }

    // ── instance accessors ────────────────────────────────────────────────

    /// Every instance this bfdb fronts, in configured order.
    pub(crate) fn instances(&self) -> &Registry {
        &self.0.instances
    }

    /// The underlying database (sled or redb, see `crate::storage`), for
    /// modules that keep their own raw trees beside the typed ones here (the
    /// training range, `range/`). Named for what it used to be: callers here
    /// and in main.rs still say `db.sled()`.
    pub(crate) fn sled(&self) -> &Db {
        &self.0.db
    }

    /// Runtime state for one instance id, or the default instance's when the
    /// id is unknown to us (which can only happen for a round tagged with an
    /// instance that has since been removed from the config).
    pub(crate) fn state(&self, id: &InstanceId) -> Arc<InstanceState> {
        self.0
            .states
            .get(id)
            .or_else(|| self.0.states.get(self.0.instances.default_id()))
            .expect("registry always has its default instance")
            .clone()
    }

    /// Resolve a `?instance=` query value to that instance's runtime state.
    pub(crate) fn resolve_state(
        &self,
        requested: Option<&str>,
    ) -> Result<Arc<InstanceState>> {
        let cfg = self.0.instances.resolve(requested)?;
        let id: InstanceId = Arc::from(cfg.id.as_str());
        Ok(self.state(&id))
    }

    /// Which instance owns a round. Rounds written before multi-instance
    /// support carry no tag and belong to the default instance.
    pub(crate) fn round_instance_of(&self, round: RoundId) -> InstanceId {
        match self.round_instance.get(&round) {
            Ok(Some(id)) => Arc::from(id.as_str()),
            _ => self.0.instances.default_id().clone(),
        }
    }

    /// Each round's number on its own server, counted from 1 in start order:
    /// the number players see. A `RoundId` comes from sled's id generator,
    /// shared with everything else in the database and advanced in blocks of
    /// a million across restarts, so the ids read 0, then 108000656. They
    /// stay the key for every query; this is only what they are called.
    pub(crate) fn round_numbers(
        &self,
    ) -> Result<std::collections::HashMap<RoundId, u32>> {
        let mut by_inst: std::collections::HashMap<
            InstanceId,
            Vec<(DateTime<Utc>, RoundId)>,
        > = std::collections::HashMap::new();
        for r in self.round.iter() {
            let ((_, rid), round) = r?;
            by_inst
                .entry(self.round_instance_of(rid))
                .or_default()
                .push((round.start, rid));
        }
        let mut out = std::collections::HashMap::new();
        for (_, mut rounds) in by_inst {
            rounds.sort();
            for (n, (_, rid)) in rounds.into_iter().enumerate() {
                out.insert(rid, n as u32 + 1);
            }
        }
        Ok(out)
    }

    /// One round's number on its server; see `round_numbers`.
    pub(crate) fn round_number(&self, round: RoundId) -> Option<u32> {
        self.round_numbers().ok()?.get(&round).copied()
    }

    /// The rounds that count towards the public, all-time picture: those
    /// belonging to an instance with `public: true`.
    ///
    /// `None` means "every round" -- returned whenever no instance is marked
    /// private, so the usual single-purpose deployment never pays for the
    /// filtering (and keeps using the pre-aggregated pilot totals).
    pub(crate) fn public_rounds(&self) -> Result<Option<HashSet<RoundId>>> {
        if !self.0.instances.has_private() {
            return Ok(None);
        }
        let private: HashSet<InstanceId> = self
            .0
            .instances
            .all()
            .iter()
            .filter(|i| !i.counts_toward_totals())
            .map(|i| InstanceId::from(i.id.as_str()))
            .collect();
        let mut out = HashSet::new();
        for r in self.round.iter() {
            let ((_, rid), _) = r?;
            if !private.contains(&self.round_instance_of(rid)) {
                out.insert(rid);
            }
        }
        Ok(Some(out))
    }

    /// Every round id belonging to `inst`. Used to filter the round-scoped
    /// stats trees, which are keyed by RoundId and carry no instance of their
    /// own. Cheap: the round tree holds one entry per campaign round, not per
    /// event.
    pub(crate) fn rounds_of(&self, inst: &InstanceId) -> Result<HashSet<RoundId>> {
        let mut out = HashSet::new();
        for r in self.round.iter() {
            let ((_, rid), _) = r?;
            if &self.round_instance_of(rid) == inst {
                out.insert(rid);
            }
        }
        Ok(out)
    }
    /// Ask the netidx resolver which sortie bflib is *actually* publishing
    /// under, and keep `discovered_sortie` pointed at it.
    ///
    /// bflib publishes at `<netidx_base>/<sortie>/{log,stats,api/*}`, where
    /// `<sortie>` comes from the loaded .miz. bfdb used to guess that name --
    /// from the `sortie` field of `instances.json`, or from the scenario name
    /// of the open round. Both drift: the first is hand-typed (it is easy to
    /// put the campaign's display name there, "Modern", rather than the miz's
    /// "ODFv2"), and the second is frozen at campaign start, so renaming the
    /// .miz moves the engine without moving the round. Either way every
    /// subscription lands on a path nothing publishes, every RPC times out,
    /// and the dashboard silently serves whatever the DB last stored -- a live
    /// server showing hours-old data with nothing in the UI saying so.
    ///
    /// The resolver knows the real answer, so ask it rather than guessing.
    async fn sortie_discovery_loop(self, inst: Arc<InstanceState>) -> Result<()> {
        let (subscriber, base) = match (&inst.subscriber, &inst.base) {
            (Some(s), Some(b)) => (s.clone(), b.clone()),
            _ => return Ok(()),
        };
        let resolver = subscriber.resolver();
        // Only complain about a given disagreement once, so a misconfigured
        // instance says so clearly at startup instead of once every poll.
        let mut complained: Option<Scenario> = None;
        let mut absent_since: Option<std::time::Instant> = None;
        let mut absent_warned: Option<std::time::Instant> = None;
        loop {
            match Self::discover_sortie(&resolver, &base).await {
                Ok(Some(found)) => {
                    absent_since = None;
                    absent_warned = None;
                    let changed = {
                        let mut cur = inst.discovered_sortie.lock().unwrap();
                        if cur.as_ref() == Some(&found) {
                            false
                        } else {
                            *cur = Some(found.clone());
                            true
                        }
                    };
                    if changed {
                        info!(
                            "[{}] live engine found at {} (sortie {:?})",
                            inst.id,
                            base.append(&found),
                            found.as_str()
                        );
                        complained = None;
                    }
                    if complained.as_ref() != Some(&found) {
                        if let Some(pinned) = &inst.sortie_override {
                            if pinned != &found {
                                warn!(
                                    "[{}] configured sortie {:?} is not what the engine publishes \
                                     ({:?}) -- using {:?}. Fix `sortie` in the instances file, or \
                                     drop it: it is only a hint now.",
                                    inst.id,
                                    pinned.as_str(),
                                    found.as_str(),
                                    found.as_str()
                                );
                                complained = Some(found.clone());
                            }
                        }
                    }
                }
                Ok(None) => {
                    // Mission loading, DCS restarting, or the resolver has not
                    // heard from it yet. Keep the last known sortie: dropping
                    // it would make every RPC fail with "no active sortie"
                    // during a routine mission reload.
                    let since = *absent_since.get_or_insert_with(std::time::Instant::now);
                    let down = since.elapsed().as_secs();
                    let every = crate::logs::outage_repeat_secs(down, 300);
                    if down > 300
                        && absent_warned.is_none_or(|t| t.elapsed().as_secs() > every)
                        && inst.discovered_sortie.lock().unwrap().is_none()
                    {
                        warn!(
                            "[{}] nothing is publishing under {} -- bflib is not running, or its \
                             `netidx_base` does not match this instance's `base`",
                            inst.id, base
                        );
                        absent_warned = Some(std::time::Instant::now());
                    }
                }
                Err(e) => debug!("[{}] sortie discovery failed: {e:?}", inst.id),
            }
            tokio::time::sleep(std::time::Duration::from_secs(SORTIE_DISCOVERY_SECS))
                .await;
        }
    }

    /// The one child of `base` that looks like a running bflib: it has an
    /// `api` subtree, where the RPC procs live. `None` when nothing does.
    async fn discover_sortie(
        resolver: &netidx::resolver_client::ResolverRead,
        base: &NetidxPath,
    ) -> Result<Option<Scenario>> {
        let children = resolver.list(base.clone()).await?;
        let mut found: Option<Scenario> = None;
        for child in children.iter() {
            let Some(name) = NetidxPath::basename(child) else { continue };
            let Ok(sub) = resolver.list(child.clone()).await else { continue };
            if !sub.iter().any(|p| NetidxPath::basename(p) == Some("api")) {
                continue;
            }
            match &found {
                // Two live publishers under one base means two DCS servers
                // share a `netidx_base`, which crosses their stats and RPCs.
                // Registry::new rejects that within one bfdb; it can still
                // happen against a base bfdb does not own, so say so and keep
                // the first rather than flapping between them.
                Some(first) => warn!(
                    "{} has more than one live sortie ({:?} and {:?}) -- two missions are \
                     publishing under the same netidx_base; using {:?}",
                    base,
                    first.as_str(),
                    name,
                    first.as_str()
                ),
                None => found = Some(Scenario::from(name)),
            }
        }
        Ok(found)
    }

    /// A live subscription to the running bflib engine's log stream,
    /// published over netidx at `<base>/<sortie>/log` by `bflib::bg::logpub`
    /// (bflib appends its mission sortie name to `netidx_base` before
    /// publishing anything -- see `Task::CfgLoaded` in bflib/src/bg/mod.rs).
    /// No-op if bfdb wasn't started with --base. Each update from the
    /// publisher is one log line (logpub sends every line on its own, and a
    /// new subscriber the file's tail line by line), so every update is
    /// forwarded whole. It used to be taken for the whole log so far and
    /// sliced from the previous update's length: that cut the front off
    /// every line longer than the one before, and panicked when the cut
    /// fell inside a multi-byte character such as '→'. Waits for the sortie to become known via
    /// Stat::NewRound, and resubscribes if it changes (new mission/round).
    async fn engine_log_loop(self, inst: Arc<InstanceState>) -> Result<()> {
        use futures::{channel::mpsc, StreamExt};
        use netidx::publisher::Value;
        use netidx::subscriber::{Event, UpdatesFlags};

        let (subscriber, base) = match (&inst.subscriber, &inst.base) {
            (Some(s), Some(b)) => (s.clone(), b.clone()),
            _ => return Ok(()),
        };
        loop {
            let sortie = loop {
                if let Some(s) = inst.live_sortie() {
                    break s;
                }
                tokio::time::sleep(std::time::Duration::from_secs(1)).await;
            };
            let dval = subscriber.subscribe(base.append(&sortie).append("log"));
            let (tx, mut rx) = mpsc::channel(10);
            dval.updates(UpdatesFlags::empty(), tx);
            while let Some(batch) = rx.next().await {
                // Resubscribe when the live sortie moves (new mission/round,
                // or discovery correcting a wrong configured name).
                if inst.live_sortie().as_ref() != Some(&sortie) {
                    break;
                }
                for (_id, ev) in batch.iter() {
                    let Event::Update(Value::String(chars)) = ev else { continue };
                    let full: &str = chars.as_ref();
                    for line in full.lines().filter(|l| !l.is_empty()) {
                        let line = std::string::String::from(line);
                        let mut hist = inst.engine_log_history.lock().unwrap();
                        if hist.len() >= ENGINE_LOG_HISTORY_CAP {
                            hist.pop_front();
                        }
                        hist.push_back(line.clone());
                        drop(hist);
                        if is_engine_error_line(&line) {
                            let mut errs = inst.engine_error_history.lock().unwrap();
                            if errs.len() >= ENGINE_ERROR_HISTORY_CAP {
                                errs.pop_front();
                            }
                            errs.push_back(line.clone());
                        }
                        let _ = inst.engine_log_tx.send(line);
                    }
                }
            }
            // The subscription ended without the sortie changing: the engine
            // restarted or reloaded the mission. Pause and resubscribe rather
            // than giving up on the log for the rest of the process's life.
            if inst.live_sortie().as_ref() == Some(&sortie) {
                tokio::time::sleep(std::time::Duration::from_secs(5)).await;
            }
        }
    }

    /// Keep `inst.aar_cues` current from the engine's `<base>/<sortie>/aar-cues`
    /// (bflib's and bfrange's director-light cues, about five updates a
    /// second while anyone is behind a tanker). Resubscribes when the sortie
    /// moves or the engine restarts, like `engine_log_loop`.
    async fn aar_cues_loop(inst: Arc<InstanceState>) -> Result<()> {
        use futures::{channel::mpsc, StreamExt};
        use netidx::publisher::Value;
        use netidx::subscriber::{Event, UpdatesFlags};

        let (subscriber, base) = match (&inst.subscriber, &inst.base) {
            (Some(s), Some(b)) => (s.clone(), b.clone()),
            _ => return Ok(()),
        };
        loop {
            let sortie = loop {
                if let Some(s) = inst.live_sortie() {
                    break s;
                }
                tokio::time::sleep(std::time::Duration::from_secs(1)).await;
            };
            let dval = subscriber.subscribe(base.append(&sortie).append("aar-cues"));
            let (tx, mut rx) = mpsc::channel(10);
            dval.updates(UpdatesFlags::empty(), tx);
            let mut bad_logged = false;
            while let Some(batch) = rx.next().await {
                if inst.live_sortie().as_ref() != Some(&sortie) {
                    break;
                }
                // only the newest update in a batch matters
                let Some(json) = batch.iter().rev().find_map(|(_, ev)| match ev {
                    Event::Update(Value::String(s)) => Some(s.clone()),
                    _ => None,
                }) else {
                    continue;
                };
                match serde_json::from_str::<bfprotocols::aar::AarCues>(&json) {
                    Ok(c) => {
                        *inst.aar_cues.lock().unwrap_or_else(|e| e.into_inner()) =
                            Some((c, std::time::Instant::now()));
                    }
                    Err(e) if !bad_logged => {
                        bad_logged = true;
                        log::warn!(
                            "[{}] unreadable aar-cues from the engine: {e}",
                            inst.id
                        );
                    }
                    Err(_) => (),
                }
            }
            *inst.aar_cues.lock().unwrap_or_else(|e| e.into_inner()) = None;
            if inst.live_sortie().as_ref() == Some(&sortie) {
                tokio::time::sleep(std::time::Duration::from_secs(5)).await;
            }
        }
    }

    /// Subscribe to the live engine log stream, plus a snapshot of recent
    /// history for a newly-connected client to catch up with.
    pub(crate) fn engine_log_subscribe(
        &self,
        inst: &InstanceState,
    ) -> (broadcast::Receiver<std::string::String>, Vec<std::string::String>) {
        let rx = inst.engine_log_tx.subscribe();
        let hist = inst.engine_log_history.lock().unwrap().iter().cloned().collect();
        (rx, hist)
    }

    /// Recent ERROR/WARN lines from the engine log, oldest first -- backs the
    /// admin dashboard's error feed (see api_admin_engine_errors in main.rs).
    pub(crate) fn engine_error_snapshot(
        &self,
        inst: &InstanceState,
    ) -> Vec<std::string::String> {
        inst.engine_error_history.lock().unwrap().iter().cloned().collect()
    }

    /// Full in-memory engine-log backlog, oldest first (cap
    /// `ENGINE_LOG_HISTORY_CAP`). Backs `GET /api/logs/engine`.
    pub(crate) fn engine_log_snapshot(
        &self,
        inst: &InstanceState,
    ) -> Vec<std::string::String> {
        inst.engine_log_history.lock().unwrap().iter().cloned().collect()
    }

    /// Call one of bflib's netidx RPC procs (published under
    /// `<base>/<sortie>/api/<name>`, see bflib/src/bg/rpcs.rs -- bflib
    /// appends its mission sortie name to `netidx_base` before publishing,
    /// same as the engine log) and return its raw reply. Errors if bfdb
    /// wasn't started with --base (netidx disabled) or if the mission isn't
    /// running / hasn't published a sortie yet.
    ///
    /// A successful RPC call still returns `Ok` even when the *engine* reported
    /// a logical error (bflib replies with `Value::Error` in that case, per its
    /// `reply_err!` macro) -- callers should check the returned Value's variant.
    pub(crate) async fn call_engine_rpc(
        &self,
        inst: &InstanceState,
        proc_name: &str,
        args: Vec<(&str, netidx::publisher::Value)>,
    ) -> Result<netidx::publisher::Value> {
        self.call_engine_rpc_inner(inst, proc_name, args, RpcGuard::Counted).await
    }

    /// `call_engine_rpc` for a procedure the running engine may not publish
    /// yet -- a feature newer than the bflib.dll on the server. Calling a
    /// procedure nobody publishes waits out the caller's timeout exactly like
    /// a dead engine, so counting it would open the breaker for *every*
    /// engine call on the instance while a page that polls it is open (Oct 1:
    /// the GROUND COMMAND page did this to vs2, still on the old DLL). Its
    /// failures are not counted; a reply still closes the breaker.
    pub(crate) async fn call_engine_rpc_optional(
        &self,
        inst: &InstanceState,
        proc_name: &str,
        args: Vec<(&str, netidx::publisher::Value)>,
    ) -> Result<netidx::publisher::Value> {
        self.call_engine_rpc_inner(inst, proc_name, args, RpcGuard::Optional).await
    }

    /// `call_engine_rpc_optional` that goes through even while the breaker is
    /// open. For a person waiting on an answer from a page they are acting
    /// in (the command map and its orders): the breaker opens on timeouts
    /// from the background pollers, and on a busy engine (vs1, Oct 7) those
    /// time out while it still answers in a few seconds -- so the breaker
    /// was refusing commanders' orders the engine would have carried out.
    pub(crate) async fn call_engine_rpc_patient(
        &self,
        inst: &InstanceState,
        proc_name: &str,
        args: Vec<(&str, netidx::publisher::Value)>,
    ) -> Result<netidx::publisher::Value> {
        self.call_engine_rpc_inner(inst, proc_name, args, RpcGuard::Patient).await
    }

    async fn call_engine_rpc_inner(
        &self,
        inst: &InstanceState,
        proc_name: &str,
        args: Vec<(&str, netidx::publisher::Value)>,
        guard_kind: RpcGuard,
    ) -> Result<netidx::publisher::Value> {
        use netidx_protocols::rpc::client::Proc;
        // A campaign route that lands on a range (a request with no
        // ?instance= on a range-only box, where the range is the default)
        // would wait out its timeout on a procedure bfrange never publishes,
        // and three of those open the breaker for the range's own calls too.
        if inst.cfg.is_range() && !RANGE_PROCS.contains(&proc_name) {
            bail!(
                "instance {:?} is a training range: it has no {proc_name}",
                inst.cfg.id
            );
        }
        let (subscriber, base) = match (&inst.subscriber, &inst.base) {
            (Some(s), Some(b)) => (s, b),
            _ => bail!("instance {:?} has no netidx base configured", inst.cfg.id),
        };
        let sortie = inst.live_sortie().ok_or_else(|| {
            anyhow!(
                "instance {:?}: no active sortie yet (mission has not reported in)",
                inst.cfg.id
            )
        })?;
        // An optional call must not spend the open breaker's probe: the
        // probe is how the instance finds out its engine is back, and a
        // procedure the engine doesn't publish would waste it every time.
        let allowed = match guard_kind {
            RpcGuard::Counted => inst.rpc_allowed(),
            RpcGuard::Optional => !inst.breaker_open(),
            RpcGuard::Patient => true,
        };
        if !allowed {
            bail!(
                "instance {:?}: engine not answering (breaker open, retrying every {}s)",
                inst.cfg.id,
                RPC_PROBE_SECS
            );
        }
        // Reuse the subscription; only pay for it the first time this sortie
        // calls this procedure. Cloning the Proc out of the map keeps the lock
        // held for the lookup only, not for the call itself -- two pollers
        // (blue and red) must not serialise behind each other's RPC.
        let key = (sortie.clone(), std::string::String::from(proc_name));
        let proc = {
            let mut procs = inst.engine_procs.lock().await;
            match procs.get(&key) {
                Some(p) => p.clone(),
                None => {
                    let path = base.append(&sortie).append("api").append(proc_name);
                    let p = Proc::new(subscriber, path)?;
                    procs.insert(key, p.clone());
                    p
                }
            }
        };
        // A timed-out caller does not cancel `proc.call`, it drops the whole
        // future -- so the outcome has to be recorded from a guard that runs on
        // drop, not from the code after the await (which never runs).
        let mut guard =
            RpcOutcome { inst, reached: false, counted: guard_kind == RpcGuard::Counted };
        let started = std::time::Instant::now();
        let res = proc.call(args).await;
        // A reply carrying bflib's own error still means the engine is there;
        // a transport error does not.
        guard.reached = res.is_ok();
        // Late but answered: the callers' timeouts only show the calls that
        // gave up, never how slow the ones that made it were.
        let took = started.elapsed();
        if res.is_ok() && took >= SLOW_RPC {
            inst.note_slow_rpc(proc_name, took);
        }
        res
    }

    async fn background_loop(self, inst: Arc<InstanceState>) -> Result<()> {
        // If stats_jsonl is configured, use the JSONL reader instead of archive
        if let Some(jsonl_path) = inst.stats_jsonl.clone() {
            return self.jsonl_loop(inst, jsonl_path).await;
        }

        use arcstr::ArcStr;
        use netidx::subscriber::Event;
        use netidx_archive::logfile::BatchItem;
        use tokio::time;

        let stats_dir = match &inst.stats_dir {
            Some(d) => d.clone(),
            None => return Ok(()), // no archive configured
        };
        let inst_key = inst.id.to_string();

        let shard: ArcStr = "0".into();
        let mut archive_cfg = ArchiveFileCfg::default();
        archive_cfg.archive_directory = stats_dir;
        archive_cfg.archive_cmds = None;
        let archive_cfg =
            Arc::new(netidx_archive::config::Config::try_from(archive_cfg)?);

        let head_path =
            archive_cfg.archive_directory().join(shard.as_str()).join("current");
        let head_copy_path =
            archive_cfg.archive_directory().join(shard.as_str()).join("current_copy");
        // Resume from wherever we last left off instead of always replaying
        // the entire historical archive from the beginning -- see
        // replay_cursor's doc comment on StatsDbInner.
        let resume_from = self.0.replay_cursor.get(&inst_key)?;
        if let Some(ts) = resume_from {
            info!("[{}] resuming stats archive replay after {ts}", inst.id);
        }

        let mut ctx = StatCtx::default();
        let mut timer = time::interval(Duration::from_secs(5));
        let mut total_batches = 0u64;
        let mut total_items = 0u64;
        let mut last_seen_ts: Option<DateTime<Utc>> = resume_from;

        loop {
            timer.tick().await;
            // ArchiveCollectionReader caches its head-file DataSource the
            // first time it's derived and never refreshes it from later
            // set_head() calls (see ArchiveCollectionReader::source /
            // apply_read in netidx-archive) -- so reusing one reader across
            // ticks means it silently stops seeing new data the moment it
            // first catches up to the head file's end, forever, even though
            // bflib keeps appending. Building a fresh reader every tick,
            // seeded from our own persisted/tracked position, sidesteps that
            // by forcing a correct re-derivation from the current head
            // snapshot each time.
            let new_index =
                task::block_in_place(|| ArchiveIndex::new(&archive_cfg, &shard)).ok();
            let new_head = task::block_in_place(|| {
                match copy_locked_file(&head_path, &head_copy_path) {
                    Ok(()) => {
                        netidx_archive::logfile::ArchiveReader::open(&head_copy_path).ok()
                    }
                    Err(_) => {
                        netidx_archive::logfile::ArchiveReader::open(&head_path).ok()
                    }
                }
            });
            let Some(new_index) = new_index else { continue };
            let start_bound = match last_seen_ts {
                Some(ts) => Bound::Excluded(ts),
                None => Bound::Unbounded,
            };
            let mut reader = ArchiveCollectionReader::new(
                new_index,
                archive_cfg.clone(),
                shard.clone(),
                new_head,
                start_bound,
                Bound::Unbounded,
            );
            // Cap batches drained per tick and yield back to the runtime in
            // between -- a large backlog (e.g. replaying a big historical
            // archive on startup) would otherwise monopolize this worker
            // thread inside back-to-back block_in_place calls and starve the
            // warp HTTP handlers (e.g. /api/objectives), which is what made
            // external pollers like the Discord bot's FowlEngine plugin see
            // request timeouts while bfdb was catching up.
            const MAX_BATCHES_PER_TICK: u32 = 2_000;
            let mut batches_this_tick = 0u32;
            loop {
                if batches_this_tick >= MAX_BATCHES_PER_TICK {
                    break;
                }
                batches_this_tick += 1;
                let batch = task::block_in_place(|| reader.read_next(None));
                match batch {
                    Err(e) => {
                        // "no data source available" just means the head
                        // file copy transiently failed to open this tick
                        // (e.g. raced a write) with no unread historical
                        // files to fall back to -- expected and self-heals
                        // next tick, not worth error-level noise.
                        if e.to_string().contains("no data source available") {
                            debug!("archive read: nothing available this tick ({e})");
                        } else {
                            error!("archive read error: {e:?}");
                        }
                        break;
                    }
                    Ok(None) => break, // caught up to end of available historical files
                    Ok(Some((ts, items))) => {
                        total_batches += 1;
                        total_items += items.len() as u64;
                        // Coarser cadence past the first 100k batches so a
                        // large backlog (e.g. a corrupted archive segment
                        // full of duplicate records) doesn't blow the log
                        // file up while it's replayed.
                        let log_every =
                            if total_batches <= 100_000 { 100 } else { 50_000 };
                        if total_batches <= 5 || total_batches.is_multiple_of(log_every) {
                            info!("batch #{total_batches} ts={ts} items={} (total_items={total_items})", items.len());
                        }
                        last_seen_ts = Some(ts);
                        // ArchiveCollectionReader::read_next does NOT advance
                        // its own cursor -- per its docs it reads "without
                        // changing the cursor position." Without this, every
                        // call re-reads the same batch forever and this loop
                        // never terminates (this was the actual cause of the
                        // runaway duplicate-record replay we hit -- there was
                        // never any corrupted/duplicated archive data, just
                        // one record being read over and over).
                        reader.position_mut().set_current(ts);
                        for BatchItem(path_id, ev) in items.iter() {
                            if let Event::Update(v) = ev {
                                let s = match v {
                                    netidx::publisher::Value::String(s) => s.clone(),
                                    other => {
                                        if total_batches <= 5 {
                                            info!("  non-string value type for path_id={path_id:?}: {other:?}");
                                        }
                                        continue;
                                    }
                                };
                                if total_batches <= 3 {
                                    let preview: std::string::String =
                                        s.chars().take(100).collect();
                                    info!("  raw[path_id={path_id:?}]: {preview}");
                                }
                                let st: Stat = match serde_json::from_str::<Stat>(&s) {
                                    Ok(s) => s,
                                    Err(e) => {
                                        let preview: std::string::String =
                                            s.chars().take(200).collect();
                                        error!("failed to deserialize stat: {e}, raw: {preview}");
                                        continue;
                                    }
                                };
                                if total_batches <= 10
                                    || total_batches.is_multiple_of(100)
                                {
                                    info!(
                                        "adding stat variant={}",
                                        stat_variant_name(&st)
                                    );
                                }
                                if let Err(e) = task::block_in_place(|| {
                                    self.add_stat(&inst, &mut ctx, ts, st)
                                }) {
                                    error!("[{}] failed to add stat {e:?}", inst.id)
                                }
                            }
                        }
                    }
                }
            }
            // Persist how far we've gotten so a restart resumes here instead
            // of replaying the whole archive from scratch.
            if let Some(ts) = last_seen_ts {
                if let Err(e) = self.0.replay_cursor.insert(&inst_key, &ts) {
                    error!("failed to save replay cursor: {e:?}");
                }
            }
        }
    }

    /// The persisted reader position for `inst_key`: the fingerprinted
    /// cursor if there is one, else an offset-only cursor from
    /// `jsonl_cursor_v2`, else the start of the oldest file.
    fn load_jsonl_cursor(
        &self,
        inst_key: &std::string::String,
        live: &Path,
    ) -> Result<JsonlCursor> {
        if let Some(cur) = self.0.jsonl_file_cursor.get(inst_key)? {
            return Ok(cur);
        }
        Ok(match self.0.jsonl_cursor.get(inst_key)? {
            Some(pos) if pos > 0 => JsonlCursor { pos, fp: None },
            _ => jsonl_start_cursor(live),
        })
    }

    /// Persist the reader position. The offset also goes to
    /// `jsonl_cursor_v2`, which is what an older bfdb reads.
    fn store_jsonl_cursor(
        &self,
        inst_key: &std::string::String,
        cur: &JsonlCursor,
    ) -> Result<()> {
        self.0.jsonl_file_cursor.insert(inst_key, cur)?;
        self.0.jsonl_cursor.insert(inst_key, &cur.pos)?;
        Ok(())
    }

    /// Read stats from a JSONL file (one JSON object per line), following the
    /// engine's rotation of it (see `jsonl_step`).
    async fn jsonl_loop(
        self,
        inst: Arc<InstanceState>,
        jsonl_path: PathBuf,
    ) -> Result<()> {
        use tokio::time;

        let inst_key = inst.id.to_string();
        let mut ctx = StatCtx::default();
        let mut timer = time::interval(Duration::from_secs(5));
        let mut cur = self.load_jsonl_cursor(&inst_key, &jsonl_path)?;

        // Resume ctx from whatever round is still open, so stats that land
        // before the next SessionStart (e.g. after a bfdb-only restart) still
        // get attributed instead of being dropped as "no NewSession before
        // stats".
        if cur.pos > 0 {
            if let Ok(rounds) = self.latest_rounds_for(&inst.id) {
                if let Some((sortie, round, _)) =
                    rounds.into_iter().find(|(_, _, r)| r.end.is_none())
                {
                    if let Ok(Some(seq)) = self.seq.get(&(sortie.clone(), round)) {
                        ctx.0 = Some(StatCtxInner {
                            public: inst.cfg.counts_toward_totals(),
                            sortie,
                            round,
                            seq,
                        });
                    }
                }
            }
        }

        info!(
            "[{}] starting JSONL reader from {jsonl_path:?} at offset {} ({})",
            inst.id,
            cur.pos,
            if cur.fp.is_some() { "fingerprinted" } else { "offset only" }
        );

        // Say out loud what this instance is actually reading and how that
        // compares to the cursor. When a server shows no new data the answer
        // is usually right here: a file that does not exist, or one that is no
        // bigger than the offset we resume from.
        match std::fs::metadata(&jsonl_path) {
            Ok(md) => {
                let len = md.len();
                let age = md
                    .modified()
                    .ok()
                    .and_then(|m| std::time::SystemTime::now().duration_since(m).ok())
                    .map(|d| format!("{}m ago", d.as_secs() / 60))
                    .unwrap_or_else(|| "unknown".into());
                info!(
                    "[{}] {jsonl_path:?} is {len} bytes, last written {age}; {} rotated \
                     cop(y/ies) beside it",
                    inst.id,
                    rotated_jsonl_files(&jsonl_path).len()
                );
            }
            Err(e) => warn!(
                "[{}] {jsonl_path:?} does not exist ({e}) -- nothing will be ingested for this \
                 instance until its engine writes there. `stats_jsonl` must point at that DCS \
                 server's own Saved Games folder.",
                inst.id
            ),
        }

        // A file that never grows used to be completely silent: the reader
        // swallowed both "missing" and "cursor at EOF" without a word, so an
        // instance whose engine writes somewhere else simply stopped showing
        // new data with nothing in the log to say why.
        let mut quiet_since = std::time::Instant::now();
        let mut last_quiet_warn: Option<std::time::Instant> = None;
        // Steps taken without waiting for the timer (moving through rotated
        // files); bounded so a pathological directory can't spin forever.
        let mut chained = 0u32;

        loop {
            if chained == 0 || chained >= 64 {
                chained = 0;
                timer.tick().await;
            }

            // Live rebuild requested (POST /api/admin/rebuild-stats): wipe the
            // derived trees and start reading over from the top -- the oldest
            // rotated file first. Done here, in the loop thread, so it can't
            // interleave with add_stat.
            if inst.jsonl_reset.swap(false, Ordering::SeqCst) {
                warn!(
                    "[{}] jsonl rebuild requested -- wiping derived stats and re-ingesting {jsonl_path:?} \
                     (and its rotated copies) from the start",
                    inst.id
                );
                if let Err(e) = task::block_in_place(|| self.wipe_stats_derived_trees()) {
                    error!(
                        "[{}] jsonl rebuild: wipe failed ({e:?}) -- aborting rebuild, keeping current data",
                        inst.id
                    );
                } else {
                    cur = jsonl_start_cursor(&jsonl_path);
                    let _ = self.store_jsonl_cursor(&inst_key, &cur);
                    *inst.current_sortie.lock().unwrap() = None;
                    ctx = StatCtx::default();
                }
            }

            let read_result =
                task::block_in_place(|| jsonl_step(&inst.id, &jsonl_path, cur));
            let quiet_for = quiet_since.elapsed().as_secs();
            // Say it once, then at most once every JSONL_QUIET_WARN_SECS, and
            // hourly once it has been an hour.
            let every = crate::logs::outage_repeat_secs(quiet_for, JSONL_QUIET_WARN_SECS);
            let warn_due = last_quiet_warn.is_none_or(|t| t.elapsed().as_secs() >= every);
            let step = match read_result {
                Ok(step) => step,
                Err(e) => {
                    error!("[{}] JSONL read error: {e:?}", inst.id);
                    chained = 0;
                    continue;
                }
            };
            chained = if step.more { chained + 1 } else { 0 };
            match &step.kind {
                JsonlStepKind::Missing(e) => {
                    if warn_due {
                        last_quiet_warn = Some(std::time::Instant::now());
                        warn!(
                            "[{}] cannot read {jsonl_path:?} ({e}) -- no stats ingested for this \
                             instance in {}m. Its engine writes stats.jsonl under its own Saved \
                             Games folder; check `stats_jsonl` in the instances file.",
                            inst.id,
                            quiet_for / 60
                        );
                    }
                }
                JsonlStepKind::Idle => {
                    if quiet_for >= JSONL_QUIET_WARN_SECS && warn_due {
                        last_quiet_warn = Some(std::time::Instant::now());
                        warn!(
                            "[{}] {jsonl_path:?} has not grown in {}m (stuck at {} bytes) \
                             -- this instance's engine is not writing stats there, so everything \
                             round-scoped on the dashboard stays as it is. Either that DCS server \
                             is down, or `stats_jsonl` points at another instance's folder.",
                            inst.id,
                            quiet_for / 60,
                            cur.pos
                        );
                    }
                }
                JsonlStepKind::Replaced { len } => {
                    // The file we were reading is gone and the live file is a
                    // different one: deleted and recreated by a log cleanup, a
                    // fresh server install, a restore from a copy. Without
                    // this the cursor sat past EOF forever and the instance
                    // went dark with nothing in the log -- exactly the "server
                    // 2 shows no live data" failure. Re-read from the top;
                    // repeated kills are caught by `kill_seen`.
                    warn!(
                        "[{}] {jsonl_path:?} ({len} bytes) is not the file the cursor (offset {}) \
                         was in, and no rotated copy matches -- re-reading it from the start",
                        inst.id,
                        cur.pos
                    );
                    quiet_since = std::time::Instant::now();
                    last_quiet_warn = None;
                }
                JsonlStepKind::Rotated { from } => {
                    info!("[{}] finished rotated stats file {from:?}", inst.id);
                    quiet_since = std::time::Instant::now();
                    last_quiet_warn = None;
                }
                JsonlStepKind::Read => {
                    quiet_since = std::time::Instant::now();
                    last_quiet_warn = None;
                }
            }
            if !step.stats.is_empty() {
                let count = step.stats.len();
                for (ts, st) in step.stats {
                    if let Err(e) =
                        task::block_in_place(|| self.add_stat(&inst, &mut ctx, ts, st))
                    {
                        warn!("[{}] failed to add stat from JSONL: {e:?}", inst.id);
                    }
                }
                // Every few seconds on a live server: over a third of the
                // whole log at info. Debug only.
                debug!(
                    "[{}] processed {count} stats from JSONL (pos {} -> {})",
                    inst.id, cur.pos, step.next.pos
                );
            }
            if step.next != cur {
                if let Err(e) = self.store_jsonl_cursor(&inst_key, &step.next) {
                    error!("failed to persist JSONL cursor: {e:?}");
                }
            }
            cur = step.next;
        }
    }

    fn new_round(
        &self,
        inst: &InstanceState,
        ctx: &mut StatCtx,
        start: DateTime<Utc>,
        sortie: String,
        seqnum: DateTime<Utc>,
    ) -> Result<()> {
        let id = RoundId::new(&self.db)?;
        let key = (sortie.clone(), id);
        let r = Round { start, end: None, winner: None };
        info!("[{}] new_round: inserting round id={id:?} sortie={sortie:?}", inst.id);
        self.seq.insert(&key, &seqnum)?;
        self.round.insert(&key, &r)?;
        // Tag the round with the DCS server it belongs to. Every round-scoped
        // query filters through this -- see `round_instance_of`.
        self.round_instance.insert(&id, &inst.id.to_string())?;
        info!("new_round: round inserted successfully");
        *inst.current_sortie.lock().unwrap() = Some(sortie.clone());
        ctx.0 = Some(StatCtxInner {
            public: inst.cfg.counts_toward_totals(),
            sortie,
            round: id,
            seq: seqnum,
        });
        Ok(())
    }

    fn round_end(
        &self,
        ctx: &mut StatCtx,
        time: DateTime<Utc>,
        winner: Option<Side>,
    ) -> Result<()> {
        let inner = ctx.get_mut()?;
        let key = (inner.sortie.clone(), inner.round);
        let mut round =
            self.round.get(&key)?.ok_or_else(|| anyhow!("round not found"))?;
        round.end = Some(time);
        round.winner = winner;
        let _ = self.round.insert(&key, &round)?;
        ctx.0 = None;
        Ok(())
    }

    fn with_objective<F: FnMut(&mut Objective)>(
        &self,
        k: (RoundId, ObjectiveId),
        mut f: F,
    ) -> Result<()> {
        self.objectives
            .fetch_and_update(&k, |o| match o {
                None => None,
                Some(mut o) => {
                    f(&mut o);
                    Some(o)
                }
            })?
            .ok_or_else(|| anyhow!("objective {k:?} is missing"))?;
        Ok(())
    }

    fn with_group<F: FnMut(&mut Group)>(
        &self,
        k: (RoundId, GroupId),
        mut f: F,
    ) -> Result<()> {
        self.groups
            .fetch_and_update(&k, |g| match g {
                None => None,
                Some(mut g) => {
                    f(&mut g);
                    Some(g)
                }
            })?
            .ok_or_else(|| anyhow!("group {k:?} is missing"))?;
        Ok(())
    }

    fn with_unit<F: FnMut(&mut Unit)>(&self, k: (RoundId, EnId), mut f: F) -> Result<()> {
        self.units
            .fetch_and_update(&k, |g| match g {
                None => None,
                Some(mut u) => {
                    f(&mut u);
                    Some(u)
                }
            })?
            .ok_or_else(|| anyhow!("unit {k:?} is missing"))?;
        Ok(())
    }

    fn with_shared_kills<F: FnMut(&mut SmallVec<[EnId; 2]>)>(
        &self,
        k: KillId,
        mut f: F,
    ) -> Result<()> {
        self.shared_kills.update_and_fetch(&k, |sk| {
            let mut sk = sk.unwrap_or_default();
            f(&mut sk);
            Some(sk)
        })?;
        Ok(())
    }

    fn record_kill(&self, ctx: &mut StatCtxInner, dead: Dead) -> Result<()> {
        // Idempotency guard: one real kill = one (round, victim, death-time)
        // triple. If we've already recorded this exact kill, a redelivery is in
        // play (archive re-read, publisher retry) -- bail before minting a
        // second KillId that would double it in every kill view.
        let victim_enid = match &dead.victim {
            Who::Player { ucid, .. } => EnId::Player(*ucid),
            Who::AI { uid, .. } => EnId::Unit(*uid),
        };
        let dedup_key = (ctx.round, victim_enid, dead.time.timestamp_millis());
        if self.kill_seen.get(&dedup_key)?.is_some() {
            return Ok(());
        }
        let kid = KillId::new(&self.db)?;
        self.kill_seen.insert(&dedup_key, &kid)?;
        let air = match &dead.victim {
            Who::Player { ucid, .. } => {
                self.pilots.with_pilot_and_aggregates(
                    *ucid,
                    ctx.round,
                    ctx.public,
                    |p| p.total.deaths += 1,
                    |a| a.deaths += 1,
                )?;
                true
            }
            Who::AI { uid, .. } => {
                let tags = self
                    .units
                    .get(&(ctx.round, EnId::Unit(*uid)))?
                    .map(|u| u.tags)
                    .unwrap_or_default();
                tags.contains(UnitTag::Aircraft) || tags.contains(UnitTag::Helicopter)
            }
        };
        let any_hit = dead.shots.iter().any(|s| s.hit);
        let up = |a: &mut Aggregates| {
            if air {
                a.air_kills += 1
            } else {
                a.ground_kills += 1
            }
        };
        // A single kill can carry many qualifying shots (e.g. every round in a
        // cannon burst, or several missiles that all register as hits) — credit
        // each shooter's air/ground kill count at most once per kill, not once
        // per shot, or one kill inflates the stat by the shot count.
        let mut credited: SmallVec<[EnId; 2]> = SmallVec::new();
        for shot in dead.shots.iter() {
            if any_hit && !shot.hit {
                continue;
            }
            let enid = match &shot.shooter {
                Who::AI { ucid: None, uid, .. } => EnId::Unit(*uid),
                Who::Player { ucid, .. } | Who::AI { ucid: Some(ucid), .. } => {
                    if !credited.contains(&EnId::Player(*ucid)) {
                        self.pilots.with_pilot_and_aggregates(
                            *ucid,
                            ctx.round,
                            ctx.public,
                            |p| up(&mut p.total),
                            |a| up(a),
                        )?;
                        // No XP for a teamkill.
                        if ctx.public && shot.shooter.side() != dead.victim.side() {
                            let ev = match (&dead.victim, air) {
                                (Who::Player { .. }, _) => XpEvent::PlayerKill,
                                (_, true) => XpEvent::AiAirKill,
                                (_, false) => XpEvent::AiGroundKill,
                            };
                            self.award_xp(*ucid, ev, dead.time)?;
                        }
                    }
                    EnId::Player(*ucid)
                }
            };
            if !credited.contains(&enid) {
                credited.push(enid);
            }
            self.kills.insert(&(enid, ctx.round, kid), &dead)?;
            self.with_shared_kills(kid, |sk| {
                if !sk.contains(&enid) {
                    sk.push(enid)
                }
            })?;
        }
        Ok(())
    }

    /// Score `ev` and credit what it paid to the pilot's squadron.
    fn award_xp(&self, ucid: Ucid, ev: XpEvent, ts: DateTime<Utc>) -> Result<u64> {
        let gained = self.progress.award(ucid, ev, ts)?;
        self.squadrons.add_xp(&ucid, gained, ts)?;
        Ok(gained)
    }

    /// A pilot's XP, level, challenges, achievements and squadron.
    pub(crate) fn pilot_progression(&self, ucid: &Ucid) -> Result<serde_json::Value> {
        let total = self.pilots.pilots.get(ucid)?.map(|p| p.total).unwrap_or_default();
        let mut v = self.progress.report(ucid, &total, Utc::now())?;
        v["squadron"] = serde_json::json!(self.squadrons.of(ucid)?);
        Ok(v)
    }

    pub(crate) fn squadrons(&self) -> &crate::squadrons::Squadrons {
        &self.squadrons
    }

    pub(crate) fn flight_plans(&self) -> &crate::flightplans::FlightPlans {
        &self.flight_plans
    }

    pub(crate) fn ato(&self) -> &crate::ato::Ato {
        &self.ato
    }

    /// The pilot card PNG (`crate::pilot_card`).
    pub(crate) fn pilot_card_png(&self, ucid: &Ucid) -> Result<Option<Vec<u8>>> {
        let Some(pilot) = self.pilots.pilots.get(ucid)? else { return Ok(None) };
        let name = pilot.name.last().map(|n| n.to_string()).unwrap_or_default();
        let xp = self.progress.xp_of(ucid)?;
        let squadron = self.squadrons.of(ucid)?;
        let report = self.progress.report(ucid, &pilot.total, Utc::now())?;
        let badges = report["achievements"]
            .as_array()
            .map(|a| a.iter().filter(|x| x["tier"].as_u64().unwrap_or(0) > 0).count())
            .unwrap_or(0);
        let svg = crate::pilot_card::svg(&crate::pilot_card::CardInput {
            name: &name,
            squadron: squadron.as_deref(),
            level: crate::progression::level_of(xp),
            xp,
            total: &pilot.total,
            badges,
        });
        Ok(Some(crate::range::cards::png(&svg)?))
    }

    /// The `n` pilots with the most XP: (ucid, name, xp, level).
    pub(crate) fn xp_leaderboard(
        &self,
        n: usize,
    ) -> Result<Vec<(Ucid, String, u64, u64)>> {
        let mut out = vec![];
        for (ucid, xp, level) in self.progress.top(n)? {
            let name = self
                .pilots
                .pilots
                .get(&ucid)?
                .and_then(|p| p.name.last().cloned())
                .unwrap_or_default();
            out.push((ucid, name, xp, level));
        }
        Ok(out)
    }

    /// Get all pilots with their aggregate stats, sorted by total kills descending.
    /// If `round` is Some, only stats from that round are included; otherwise all-time.
    pub(crate) fn pilot_leaderboard(
        &self,
        round: Option<RoundId>,
    ) -> Result<Vec<(Ucid, String, Aggregates)>> {
        match round {
            None => {
                // All-time: use pre-aggregated totals. These are already the
                // *public* totals -- a non-public (test) instance's rounds
                // never touch `Pilot.total` (see with_pilot_and_aggregates).
                let mut entries = Vec::new();
                for r in self.pilots.pilots.iter() {
                    let (ucid, pilot) = r?;
                    // Rows the all-zero "no player" ucid earned before it
                    // was filtered out at ingest.
                    if ucid == Ucid::default() {
                        continue;
                    }
                    let name = pilot.name.last().cloned().unwrap_or_default();
                    entries.push((ucid, name, pilot.total));
                }
                entries.sort_by(|a, b| {
                    (b.2.air_kills + b.2.ground_kills)
                        .cmp(&(a.2.air_kills + a.2.ground_kills))
                });
                Ok(entries)
            }
            Some(rid) => {
                // Per-round: sum aggregates tree entries for this round across all vehicles
                let mut map: std::collections::HashMap<Ucid, Aggregates> =
                    std::collections::HashMap::new();
                for r in self.pilots.aggregates.iter() {
                    let ((ucid, _vehicle, round_id), agg) = r?;
                    if round_id != rid || ucid == Ucid::default() {
                        continue;
                    }
                    let e = map.entry(ucid).or_default();
                    e.air_kills += agg.air_kills;
                    e.ground_kills += agg.ground_kills;
                    e.captures += agg.captures;
                    e.repairs += agg.repairs;
                    e.supply_transfers += agg.supply_transfers;
                    e.troops += agg.troops;
                    e.farps += agg.farps;
                    e.deploys += agg.deploys;
                    e.actions += agg.actions;
                    e.deaths += agg.deaths;
                    e.hours += agg.hours;
                    e.donated_points += agg.donated_points;
                }
                let mut entries: Vec<(Ucid, String, Aggregates)> = map
                    .into_iter()
                    .map(|(ucid, agg)| {
                        let name = self
                            .pilots
                            .pilots
                            .get(&ucid)
                            .ok()
                            .flatten()
                            .and_then(|p| p.name.last().cloned())
                            .unwrap_or_default();
                        (ucid, name, agg)
                    })
                    .collect();
                entries.sort_by(|a, b| {
                    (b.2.air_kills + b.2.ground_kills)
                        .cmp(&(a.2.air_kills + a.2.ground_kills))
                });
                Ok(entries)
            }
        }
    }

    /// Get all pilot UCIDs and their most recent names (all-time, for name resolution)
    /// Latest known display name for a pilot, if we've ever seen them.
    pub(crate) fn pilot_name(&self, ucid: &Ucid) -> Option<std::string::String> {
        self.pilots
            .pilots
            .get(ucid)
            .ok()
            .flatten()
            .and_then(|p| p.name.last().map(|s| s.to_string()))
    }

    /// Every display name a pilot has flown under, newest last.
    pub(crate) fn pilot_names(&self, ucid: &Ucid) -> Vec<std::string::String> {
        self.pilots
            .pilots
            .get(ucid)
            .ok()
            .flatten()
            .map(|p| p.name.iter().map(|s| s.to_string()).collect())
            .unwrap_or_default()
    }

    /// The pilots that have used exactly this display name.
    pub(crate) fn ucids_by_name(&self, name: &str) -> Vec<Ucid> {
        self.pilots
            .by_name
            .get(&String::from(name))
            .ok()
            .flatten()
            .map(|ids| ids.to_vec())
            .unwrap_or_default()
    }

    pub(crate) fn all_pilot_names(&self) -> Result<Vec<(Ucid, String)>> {
        let mut entries = Vec::new();
        for r in self.pilots.pilots.iter() {
            let (ucid, pilot) = r?;
            let name = pilot.name.last().cloned().unwrap_or_default();
            entries.push((ucid, name));
        }
        Ok(entries)
    }

    /// Get the latest round for each scenario
    /// Pilot points for active round, sorted descending
    pub(crate) fn pilot_points(
        &self,
        round: RoundId,
    ) -> Result<Vec<(std::string::String, i32, std::string::String)>> {
        // Returns Vec<(name, points, side)>
        let mut result = Vec::new();
        for r in self.pilots.round_info.iter() {
            let ((ucid, rid), ri) = r?;
            if rid != round {
                continue;
            }
            if ri.points == 0 {
                continue;
            }
            let name = self
                .pilots
                .pilots
                .get(&ucid)?
                .and_then(|p| p.name.last().map(|s| s.to_string()))
                .unwrap_or_default();
            let side = format!("{:?}", ri.side.1);
            result.push((name, ri.points, side));
        }
        result.sort_by_key(|a| std::cmp::Reverse(a.1));
        Ok(result)
    }

    /// Most captured objectives for a round, sorted by capture count desc
    pub(crate) fn most_captured(
        &self,
        round: RoundId,
    ) -> Result<Vec<(std::string::String, u32)>> {
        // Returns Vec<(objective_name, capture_count)>
        let mut result = Vec::new();
        for r in self.objective_captures.scan_prefix(&round)? {
            let ((_, oid), count) = r?;
            // Look up objective name
            let name = self
                .objectives
                .get(&(round, oid))?
                .map(|o| o.name.to_string())
                .unwrap_or_else(|| format!("{:?}", oid));
            result.push((name, count));
        }
        result.sort_by_key(|a| std::cmp::Reverse(a.1));
        Ok(result)
    }

    /// Recent capture events for a round, newest first, with pilot
    /// attribution -- distinct from most_captured, which is just a count.
    /// Every stored digest for a round, newest day first.
    ///
    /// `news.rs` needs the history for two different reasons: the "is this
    /// unusual?" comparisons, and the cooldown that stops the same story
    /// leading two days running.
    pub(crate) fn news_history(
        &self,
        round: RoundId,
        limit: usize,
    ) -> Result<Vec<crate::news::NewsDigest>> {
        let mut out: Vec<crate::news::NewsDigest> = Vec::new();
        for r in self.news.iter() {
            // Skip anything that will not decode rather than failing the whole
            // history for one bad row; the generator rewrites any day it cannot
            // read back.
            let Ok(((rid, _day), raw)) = r else { continue };
            if rid != round {
                continue;
            }
            match serde_json::from_str::<crate::news::NewsDigest>(&raw) {
                Ok(d) => out.push(d),
                Err(e) => warn!("news: dropping an unreadable digest: {e}"),
            }
        }
        out.sort_by(|a, b| b.day.cmp(&a.day));
        out.truncate(limit);
        Ok(out)
    }

    /// Store DCS's kill events for `round`. A kill already stored (the bot
    /// sending a batch again after a failed post) is not stored twice.
    /// Returns how many were new.
    pub(crate) fn add_dcs_kills(
        &self,
        round: RoundId,
        kills: &[crate::dcs_kills::DcsKill],
    ) -> Result<usize> {
        let mut added = 0;
        'kills: for k in kills {
            let json = serde_json::to_string(k)?;
            let mut key = k.time.timestamp_micros();
            while let Some(old) = self.dcs_kills.get(&(round, key))? {
                if old == json {
                    continue 'kills;
                }
                key += 1;
            }
            self.dcs_kills.insert(&(round, key), &json)?;
            added += 1;
        }
        Ok(added)
    }

    /// DCS's kill events for `round`, oldest first.
    pub(crate) fn dcs_kills(
        &self,
        round: RoundId,
    ) -> Result<Vec<crate::dcs_kills::DcsKill>> {
        let mut out = Vec::new();
        for r in self.dcs_kills.scan_prefix(&round)? {
            let (_, json) = r?;
            // a record a later build can't read is skipped, not an error
            if let Ok(k) = serde_json::from_str(&json) {
                out.push(k);
            }
        }
        Ok(out)
    }

    pub(crate) fn news_put(
        &self,
        round: RoundId,
        digest: &crate::news::NewsDigest,
    ) -> Result<()> {
        let json = serde_json::to_string(digest)?;
        self.news.insert(&(round, digest.day.clone()), &json)?;
        Ok(())
    }

    pub(crate) fn news_get(
        &self,
        round: RoundId,
        day: &str,
    ) -> Result<Option<crate::news::NewsDigest>> {
        // A day that cannot be read back is treated as absent, so the generator
        // rewrites it. Returning the error instead would abort the whole tick
        // on the first stale row and the diary would never recover.
        Ok(match self.news.get(&(round, day.to_string()))? {
            Some(raw) => match serde_json::from_str(&raw) {
                Ok(d) => Some(d),
                Err(e) => {
                    warn!("news: {day} is unreadable, rewriting it: {e}");
                    None
                }
            },
            None => None,
        })
    }

    /// A war-diary picture's state, if one was ever attempted. An unreadable
    /// row reads as absent (the generator then simply tries again).
    pub(crate) fn news_image_meta(
        &self,
        inst: &str,
        round: RoundId,
        day: &str,
    ) -> Result<Option<crate::news_image::ImageMeta>> {
        Ok(self
            .news_image_meta
            .get(&(inst.to_string(), round, day.to_string()))?
            .and_then(|raw| serde_json::from_str(&raw).ok()))
    }

    pub(crate) fn news_image_meta_put(
        &self,
        inst: &str,
        round: RoundId,
        day: &str,
        meta: &crate::news_image::ImageMeta,
    ) -> Result<()> {
        let json = serde_json::to_string(meta)?;
        self.news_image_meta
            .insert(&(inst.to_string(), round, day.to_string()), &json)?;
        Ok(())
    }

    /// Store a picture and its state together. Bytes first: a crash between
    /// the two leaves bytes nobody points at, never state pointing at nothing.
    pub(crate) fn news_image_put(
        &self,
        inst: &str,
        round: RoundId,
        day: &str,
        bytes: &[u8],
        meta: &crate::news_image::ImageMeta,
    ) -> Result<()> {
        self.news_image_data
            .insert(&(inst.to_string(), round, day.to_string()), &bytes.to_vec())?;
        self.news_image_meta_put(inst, round, day, meta)
    }

    pub(crate) fn news_image_get(
        &self,
        inst: &str,
        round: RoundId,
        day: &str,
    ) -> Result<Option<Vec<u8>>> {
        self.news_image_data.get(&(inst.to_string(), round, day.to_string()))
    }

    pub(crate) fn news_image_count(&self, scope: &str, day: &str) -> Result<u32> {
        Ok(self.news_image_count.get(&(scope.to_string(), day.to_string()))?.unwrap_or(0))
    }

    pub(crate) fn news_image_count_bump(&self, scope: &str, day: &str) -> Result<()> {
        let key = (scope.to_string(), day.to_string());
        let n = self.news_image_count.get(&key)?.unwrap_or(0);
        self.news_image_count.insert(&key, &n.saturating_add(1))?;
        Ok(())
    }

    pub(crate) fn recent_captures(
        &self,
        round: RoundId,
        limit: usize,
    ) -> Result<Vec<CaptureRecord>> {
        let mut result = Vec::new();
        for r in self.captures.scan_prefix(&round)?.rev() {
            let (_, mut rec) = r?;
            // Records saved before ingest dropped the "no player" ucid.
            rec.by.retain(|u| *u != Ucid::default());
            result.push(rec);
            if result.len() >= limit {
                break;
            }
        }
        Ok(result)
    }

    /// Aircraft usage stats for a round, sorted by sortie count desc
    pub(crate) fn aircraft_usage(
        &self,
        round: RoundId,
    ) -> Result<Vec<(std::string::String, u32, f32)>> {
        // Returns Vec<(vehicle_type, sortie_count, total_hours)>
        let mut result = Vec::new();
        for r in self.aircraft_sorties.scan_prefix(&round)? {
            let ((_, vehicle), (count, hours)) = r?;
            result.push((vehicle, count, hours));
        }
        result.sort_by_key(|a| std::cmp::Reverse(a.1));
        Ok(result)
    }

    /// Get connected pilots for a round with name, side, and current aircraft type
    pub(crate) fn connected_pilots(
        &self,
        round: RoundId,
    ) -> Result<
        Vec<(
            std::string::String,
            std::string::String,
            Side,
            Option<std::string::String>,
        )>,
    > {
        // Returns Vec<(ucid, name, side, aircraft_type)> for currently connected pilots
        let mut result = Vec::new();
        for r in self.pilots.round_info.iter() {
            let ((ucid, rid), ri) = r?;
            if rid != round {
                continue;
            }
            if ri.connected.is_none() {
                continue;
            }
            let name = self
                .pilots
                .pilots
                .get(&ucid)?
                .and_then(|p| p.name.last().map(|s| s.to_string()))
                .unwrap_or_default();
            let aircraft = ri.slot.and_then(|s| s.vehicle).map(|v| format!("{}", v));
            result.push((ucid.to_string(), name, ri.side.1, aircraft));
        }
        result.sort_by(|a, b| a.2.cmp(&b.2).then(a.1.cmp(&b.1)));
        Ok(result)
    }

    /// Count registered pilots per side and online pilots for a round
    pub(crate) fn pilot_side_counts(
        &self,
        round: RoundId,
    ) -> Result<(u32, u32, u32, u32)> {
        // Returns (blue_registered, red_registered, blue_online, red_online)
        let mut blue_reg = 0u32;
        let mut red_reg = 0u32;
        let mut blue_online = 0u32;
        let mut red_online = 0u32;
        for r in self.pilots.round_info.iter() {
            let ((_, rid), ri) = r?;
            if rid != round {
                continue;
            }
            match ri.side.1 {
                Side::Blue => {
                    blue_reg += 1;
                    if ri.connected.is_some() {
                        blue_online += 1;
                    }
                }
                Side::Red => {
                    red_reg += 1;
                    if ri.connected.is_some() {
                        red_online += 1;
                    }
                }
                _ => {}
            }
        }
        Ok((blue_reg, red_reg, blue_online, red_online))
    }

    pub(crate) fn latest_weather(&self, inst: &InstanceState) -> Option<WeatherSnapshot> {
        inst.latest_weather.read().ok()?.clone()
    }

    /// The latest war will of `round` (`Stat::WarWill`), if the engine has
    /// sent one: None with `war_will` off.
    pub(crate) fn war_will(&self, round: RoundId) -> Option<WarWillStat> {
        let json = self.war_will.get(&round).ok()??;
        serde_json::from_str(&json).ok()
    }

    /// The story events fired in `round` (`Stat::StoryEvent`), oldest
    /// first; None when none has fired (or `story` is off).
    pub(crate) fn story_events(&self, round: RoundId) -> Option<Vec<StoryEventStat>> {
        let json = self.story.get(&round).ok()??;
        serde_json::from_str(&json).ok()
    }

    /// The latest air order of battle of `round` (`Stat::AirOrderOfBattle`),
    /// if the engine has sent one: None with `ai_air_stock` off.
    pub(crate) fn air_oob(&self, round: RoundId) -> Option<AirOobStat> {
        let json = self.air_oob.get(&round).ok()??;
        serde_json::from_str(&json).ok()
    }

    /// The most recent session's `Cfg`, or `None` if no session record can be
    /// read at all.
    ///
    /// Walks newest-first and stops at the first record that decodes. The two
    /// callers only ever wanted the newest cfg, but both used to walk the whole
    /// tree forwards and keep overwriting -- so every ancient record written
    /// before a schema change was deserialized, failed, and logged, on every
    /// startup, from two places. Reading backwards makes those records cost
    /// nothing and say nothing, because nothing needs them.
    /// Every `session` key, oldest first by the session's start time --
    /// optionally only one round's.
    ///
    /// The key is `(RoundId, DateTime<Utc>)`, and yats stores the DateTime as
    /// an RFC3339 string behind a u64 length prefix. Its fractional seconds
    /// vary in length, so the byte order sled keeps is "shorter strings first",
    /// not time order: `.iter().rev()` / `.next_back()` could hand back an
    /// older session than the newest. Sessions are few (one per mission
    /// start), so read the keys -- never the values, which may not decode --
    /// and sort them properly. The on-disk format is unchanged.
    fn get_engine_session(
        &self,
        k: &(RoundId, DateTime<Utc>),
    ) -> Result<Option<Session>> {
        match self.session_v2.get(k)? {
            None => Ok(None),
            Some(r) => Ok(Some(Session {
                stop_time: r.stop_time,
                end: r.end,
                cfg: serde_json::from_str(&r.cfg_json)
                    .context("decoding a session's engine config")?,
            })),
        }
    }

    fn put_engine_session(
        &self,
        k: &(RoundId, DateTime<Utc>),
        s: &Session,
    ) -> Result<()> {
        let rec = SessionRec {
            stop_time: s.stop_time,
            end: s.end.clone(),
            cfg_json: serde_json::to_string(&s.cfg)
                .context("encoding a session's engine config")?,
        };
        self.session_v2.insert(k, &rec)?;
        // a migrated legacy copy would otherwise linger in the old tree
        self.session.delete(k)?;
        Ok(())
    }

    fn session_keys_by_time(
        &self,
        round: Option<RoundId>,
    ) -> Result<Vec<(RoundId, DateTime<Utc>)>> {
        let iter = match round {
            Some(r) => self.session_v2.scan_prefix(&r)?,
            None => self.session_v2.iter(),
        };
        let mut keys: Vec<(RoundId, DateTime<Utc>)> =
            iter.keys_only().filter_map(|k| k.ok()).collect();
        keys.sort_by(|a, b| a.1.cmp(&b.1).then(a.0.cmp(&b.0)));
        Ok(keys)
    }

    pub(crate) fn latest_session_cfg(&self, who: &str) -> Option<Cfg> {
        let mut skipped = 0u64;
        // Newest by the timestamp in the key, not by key order -- see
        // `session_keys_by_time`.
        let keys = self.session_keys_by_time(None).ok()?;
        for k in keys.iter().rev() {
            match self.get_engine_session(k) {
                Ok(None) => continue,
                Ok(Some(s)) => {
                    if skipped > 0 {
                        log::warn!(
                            "{who}: skipped {skipped} unreadable session record(s) before \
                             finding a readable one (written by an incompatible build)"
                        );
                    }
                    return Some(s.cfg);
                }
                Err(_) => skipped += 1,
            }
        }
        if skipped > 0 {
            log::warn!("{who}: no readable session record at all ({skipped} tried)");
        }
        None
    }

    pub(crate) fn latest_session_end(&self) -> Result<Option<SessionEnd>> {
        // Walk all sessions, newest last, return the most recent one that has a SessionEnd.
        // Skip individual records that fail to deserialize (e.g. written by an
        // older/incompatible build, or left partially-written by an unclean
        // shutdown) instead of letting one bad entry permanently break
        // /api/admin/perf for every session that comes after it.
        let mut latest: Option<SessionEnd> = None;
        let mut skipped = 0u64;
        let mut first_err: Option<std::string::String> = None;
        // Newest first by the timestamp in the key (key order is not time
        // order -- see `session_keys_by_time`); the first readable session
        // with an end is the answer.
        for k in self.session_keys_by_time(None)?.iter().rev() {
            let session = match self.get_engine_session(k) {
                Ok(Some(session)) => session,
                Ok(None) => continue,
                Err(e) => {
                    // Old records fail in runs, not singly -- one schema change
                    // makes every session written before it undecodable, and
                    // four different readers each walked the whole tree and
                    // logged every one. Count them and say it once.
                    skipped += 1;
                    if first_err.is_none() {
                        first_err = Some(format!("{e:?}"));
                    }
                    continue;
                }
            };
            if let Some(end) = session.end {
                latest = Some(end);
                break;
            }
        }
        if let Some(first) = first_err {
            log::warn!(
                "latest_session_end: skipped {skipped} unreadable session record(s) \
                 (written by an incompatible build); first: {first}"
            );
        }
        Ok(latest)
    }

    // ── Admin ban management ─────────────────────────────────────────────────

    pub(crate) fn ban_player(&self, ucid: Ucid, record: BanRecord) -> Result<()> {
        self.admin_bans.insert(&ucid, &record)?;
        Ok(())
    }

    pub(crate) fn unban_player(&self, ucid: &Ucid) -> Result<bool> {
        let had = self.admin_bans.remove(ucid)?.is_some();
        Ok(had)
    }

    pub(crate) fn list_admin_bans(&self) -> Result<Vec<(Ucid, BanRecord)>> {
        let mut out = Vec::new();
        for r in self.admin_bans.iter() {
            let (ucid, rec) = r?;
            out.push((ucid, rec));
        }
        Ok(out)
    }

    /// Bans recorded by bflib in the latest session's Cfg (read-only mirror)
    pub(crate) fn session_bans_from_cfg(
        &self,
    ) -> Result<Vec<(Ucid, std::string::String, Option<DateTime<Utc>>)>> {
        // Skip records that fail to deserialize (e.g. written by an older/
        // incompatible build) instead of letting one bad entry break this
        // for every session that comes after it -- see latest_session_end.
        let latest_cfg = self.latest_session_cfg("session_bans_from_cfg");
        let mut out = Vec::new();
        if let Some(cfg) = latest_cfg {
            for (ucid, (until, name)) in &cfg.banned {
                out.push((*ucid, name.to_string(), *until));
            }
        }
        Ok(out)
    }

    // ── DCS unit range database snapshots ────────────────────────────────────

    /// Store a snapshot harvested by the engine. Returns the previous version
    /// when this one is different, i.e. "DCS changed under us, go diff".
    pub(crate) fn store_unit_db(
        &self,
        inst: &str,
        version: &str,
        json: &str,
    ) -> Result<Option<std::string::String>> {
        let key = (inst.to_string(), version.to_string());
        self.unit_db.insert(&key, &json.to_string())?;
        let prev = self.unit_db_latest.get(&inst.to_string())?;
        self.unit_db_latest.insert(&inst.to_string(), &version.to_string())?;
        Ok(prev.filter(|p| p != version))
    }

    pub(crate) fn unit_db_json(
        &self,
        inst: &str,
        version: &str,
    ) -> Result<Option<std::string::String>> {
        self.unit_db.get(&(inst.to_string(), version.to_string()))
    }

    pub(crate) fn unit_db_latest(
        &self,
        inst: &str,
    ) -> Result<Option<(std::string::String, std::string::String)>> {
        let Some(version) = self.unit_db_latest.get(&inst.to_string())? else {
            return Ok(None);
        };
        match self.unit_db_json(inst, &version)? {
            Some(json) => Ok(Some((version, json))),
            None => Ok(None),
        }
    }

    /// Artillery ranges in the campaign config that no longer agree with what
    /// DCS says. An entry in `cfg.artillery.units` overrides the harvest, so a
    /// disagreement is either a patch worth absorbing or an override worth
    /// keeping -- but it should never be a surprise.
    pub(crate) fn unit_db_stale_overrides(
        &self,
        inst: &str,
    ) -> Result<Vec<StaleOverride>> {
        let Some((_, json)) = self.unit_db_latest(inst)? else {
            return Ok(vec![]);
        };
        let snap: UnitDbSnapshot = serde_json::from_str(&json)?;
        let latest_cfg = self.latest_session_cfg("unit_db_stale_overrides");
        let Some(art) = latest_cfg.and_then(|c| c.artillery) else {
            return Ok(vec![]);
        };
        let mut out = vec![];
        for (typ, over) in &art.units {
            let Some(info) = snap.by_type.get(typ.as_str()) else {
                out.push(StaleOverride {
                    typ: typ.to_string(),
                    cfg_max_range_m: over.max_range_m,
                    cfg_min_range_m: over.min_range_m,
                    dcs_max_range_m: None,
                    dcs_min_range_m: None,
                });
                continue;
            };
            let dcs_max = info.threat_range_m;
            let dcs_min = info.threat_range_min_m.unwrap_or(0.0);
            if dcs_max != Some(over.max_range_m) || dcs_min != over.min_range_m {
                out.push(StaleOverride {
                    typ: typ.to_string(),
                    cfg_max_range_m: over.max_range_m,
                    cfg_min_range_m: over.min_range_m,
                    dcs_max_range_m: dcs_max,
                    dcs_min_range_m: info.threat_range_min_m,
                });
            }
        }
        out.sort_by(|a, b| a.typ.cmp(&b.typ));
        Ok(out)
    }

    // ── bfwiki content management ────────────────────────────────────────────

    pub(crate) fn wiki_get_page(&self, slug: &str) -> Result<Option<WikiPage>> {
        self.wiki_pages.get(&slug.to_string())
    }

    /// `side`'s combat log for `round`, newest first: at most `limit` lines
    /// from before `before` (unix nanos; None = now). The round's whole log
    /// is kept until the campaign resets.
    pub(crate) fn combat_log(
        &self,
        round: RoundId,
        side: &str,
        before: Option<i64>,
        limit: usize,
    ) -> Result<Vec<(i64, CombatLogLine)>> {
        let lo = combat_log_key(round, 0);
        let hi = combat_log_key(round, before.unwrap_or(i64::MAX));
        let mut out = vec![];
        for r in self.combat_log.range(lo..hi)?.rev() {
            let (k, v) = r?;
            let Ok(line) = serde_json::from_str::<CombatLogLine>(&v) else { continue };
            if !line.side.eq_ignore_ascii_case(side) {
                continue;
            }
            let ns =
                k.rsplit(':').next().and_then(|n| n.parse::<i64>().ok()).unwrap_or(0);
            out.push((ns, line));
            if out.len() >= limit {
                break;
            }
        }
        Ok(out)
    }

    /// Every admin commander override, by pilot. A record that no longer
    /// parses is skipped (and logged), not fatal.
    pub(crate) fn commander_grants(
        &self,
    ) -> Result<HashMap<Ucid, crate::command::GrantRecord>> {
        let mut out = HashMap::new();
        for r in self.commander_grants.iter() {
            let (k, v) = r?;
            match (
                k.parse::<Ucid>(),
                serde_json::from_str::<crate::command::GrantRecord>(&v),
            ) {
                (Ok(u), Ok(g)) => {
                    out.insert(u, g);
                }
                _ => log::warn!("commander_grants: skipping unreadable record for {k}"),
            }
        }
        Ok(out)
    }

    /// Set (Some) or clear (None) an admin's override for one pilot.
    pub(crate) fn set_commander_grant(
        &self,
        ucid: &Ucid,
        rec: Option<&crate::command::GrantRecord>,
    ) -> Result<()> {
        let key = ucid.to_string();
        match rec {
            Some(r) => {
                self.commander_grants.insert(&key, &serde_json::to_string(r)?)?;
            }
            None => {
                self.commander_grants.remove(&key)?;
            }
        }
        Ok(())
    }

    /// All pages, sorted by (section, order) -- the order bfwiki's sidebar
    /// renders them in.
    pub(crate) fn wiki_list_pages(&self) -> Result<Vec<(std::string::String, WikiPage)>> {
        let mut out = Vec::new();
        for r in self.wiki_pages.iter() {
            let (slug, page) = r?;
            out.push((slug, page));
        }
        // Sections read top-to-bottom in a deliberate order, not alphabetically
        // ("Advanced Topics" would otherwise sort before "Introduction"). Any
        // section an admin types that isn't in this built-in list just falls
        // in after the known ones, alphabetically among themselves.
        fn section_rank(section: &str) -> i32 {
            match section {
                "Introduction" => 0,
                "Getting Started" => 1,
                "Playbooks" => 2,
                "Core Gameplay" => 3,
                "F10 Menu Systems" => 4,
                "Advanced Topics" => 5,
                "Reference" => 6,
                "Training Range" => 7,
                _ => 100,
            }
        }
        out.sort_by(|(_, a), (_, b)| {
            section_rank(&a.section)
                .cmp(&section_rank(&b.section))
                .then(a.section.cmp(&b.section))
                .then(a.order.cmp(&b.order))
        });
        Ok(out)
    }

    pub(crate) fn wiki_save_page(&self, slug: &str, page: WikiPage) -> Result<()> {
        self.wiki_pages.insert(&slug.to_string(), &page)?;
        // saving a page again brings a deleted one back for good
        self.wiki_tombstones.delete(&slug.to_string())?;
        Ok(())
    }

    /// Delete a page and remember that it was deleted, so the seed content
    /// does not put a built-in page back on the next start.
    pub(crate) fn wiki_delete_page(&self, slug: &str, by: &str) -> Result<bool> {
        self.wiki_tombstones.insert(&slug.to_string(), &(Utc::now(), by.to_string()))?;
        Ok(self.wiki_pages.remove(&slug.to_string())?.is_some())
    }

    pub(crate) fn wiki_save_image(&self, id: Uuid, image: WikiImage) -> Result<()> {
        self.wiki_images.insert(&id, &image)?;
        Ok(())
    }

    pub(crate) fn wiki_get_image(&self, id: &Uuid) -> Result<Option<WikiImage>> {
        self.wiki_images.get(id)
    }

    // ── Recon intel (TARPS) ─────────────────────────────────────────────────

    /// The coalition a pilot belongs to this campaign, for the recon-intel
    /// gate. Prefers the active round's registration, then falls back to the
    /// most recent Blue/Red side the pilot held in *any* round on record.
    ///
    /// The campaign-level "locked to one coalition until reset" lock lives in
    /// bflib's game DB, not here -- bfdb only learns a pilot's side from the
    /// `Register`/`Sideswitch` stats bflib emits when they connect to the
    /// server, and each mission restart opens a fresh round. But
    /// `reset_campaign_data` wipes `round_info`, so "any round still on
    /// record" == "this campaign", which is the same lock. Without this
    /// fallback a registered pilot who simply hasn't rejoined the server
    /// since the last restart would be walled out of their own coalition's
    /// intel.
    pub(crate) fn pilot_current_side(
        &self,
        inst: &InstanceId,
        ucid: &Ucid,
    ) -> Result<Option<Side>> {
        let active = self.active_round_id(inst)?;
        let mut best: Option<(DateTime<Utc>, Side)> = None;
        for r in self.pilots.round_info.scan_prefix(ucid)? {
            let ((_, rid), ri) = r?;
            if !matches!(ri.side.1, Side::Blue | Side::Red) {
                continue;
            }
            if Some(rid) == active {
                return Ok(Some(ri.side.1));
            }
            // Only this instance's rounds count. Two servers run two separate
            // wars: a pilot who flies Red on one must not be handed Red's
            // intel on the other just because that was their latest side.
            if &self.round_instance_of(rid) != inst {
                continue;
            }
            if best.is_none_or(|(t, _)| ri.side.0 > t) {
                best = Some(ri.side);
            }
        }
        Ok(best.map(|(_, s)| s))
    }

    /// Every pilot's campaign coalition for one instance, in a single pass.
    ///
    /// Same rule as [`Self::pilot_current_side`] -- the active round's
    /// registration wins, otherwise the most recent Blue/Red side on record --
    /// but computed for the whole roster at once, because the Discord
    /// coalition-role sync asks for all of them every few minutes and would
    /// otherwise do one prefix scan per pilot.
    pub(crate) fn all_pilot_sides(&self, inst: &InstanceId) -> Result<Vec<(Ucid, Side)>> {
        let active = self.active_round_id(inst)?;
        // ucid -> (is it the active round's registration?, when, side)
        let mut best: HashMap<Ucid, (bool, DateTime<Utc>, Side)> = HashMap::new();
        // Resolved once per round rather than per row.
        let mut mine: HashMap<RoundId, bool> = HashMap::new();
        for r in self.pilots.round_info.iter() {
            let ((ucid, rid), ri) = r?;
            if !matches!(ri.side.1, Side::Blue | Side::Red) {
                continue;
            }
            // Same per-instance rule as pilot_current_side.
            if !*mine.entry(rid).or_insert_with(|| &self.round_instance_of(rid) == inst) {
                continue;
            }
            let is_active = active.is_some() && Some(rid) == active;
            match best.get(&ucid) {
                // An active-round registration is never superseded, and only
                // another active-round row may replace one.
                Some((true, _, _)) if !is_active => continue,
                Some((was_active, t, _))
                    if *was_active == is_active && ri.side.0 <= *t =>
                {
                    continue
                }
                _ => {}
            }
            best.insert(ucid, (is_active, ri.side.0, ri.side.1));
        }
        Ok(best.into_iter().map(|(u, (_, _, s))| (u, s)).collect())
    }

    /// The active round id for one instance, if any.
    pub(crate) fn active_round_id(&self, inst: &InstanceId) -> Result<Option<RoundId>> {
        Ok(self
            .latest_rounds_for(inst)?
            .into_iter()
            .find(|(_, _, r)| r.end.is_none())
            .map(|(_, rid, _)| rid))
    }

    /// All intel captures for `round`, optionally filtered to one `side`.
    /// Also opportunistically drops captures from any *other* round so a
    /// mission restart leaves no stale imagery behind.
    pub(crate) fn intel_list(
        &self,
        round: RoundId,
        side: Option<Side>,
    ) -> Result<Vec<(Uuid, IntelCapture)>> {
        let mut stale: Vec<(RoundId, Uuid)> = Vec::new();
        let mut out = Vec::new();
        for r in self.intel_captures.iter() {
            let ((rid, id), cap) = r?;
            if rid != round {
                stale.push((rid, id));
                continue;
            }
            if let Some(s) = side {
                if cap.side != s {
                    continue;
                }
            }
            out.push((id, cap));
        }
        for (rid, id) in stale {
            if let Some(cap) = self.intel_captures.remove(&(rid, id))? {
                self.intel_remove_image(&cap.image_id)?;
            }
        }
        out.sort_by_key(|(_, c)| c.captured_at.unwrap_or(c.uploaded_at));
        Ok(out)
    }

    /// Look up a capture by its id alone (scanning rounds) -- the image and
    /// adjust/delete endpoints only carry the capture id, not the round.
    pub(crate) fn intel_get_by_id(&self, id: &Uuid) -> Result<Option<IntelCapture>> {
        for r in self.intel_captures.iter() {
            let ((_, cid), cap) = r?;
            if cid == *id {
                return Ok(Some(cap));
            }
        }
        Ok(None)
    }

    /// `(captures for side, of those uploaded by uploader)` this round -- the
    /// two upload quotas, from one pass.
    pub(crate) fn intel_counts(
        &self,
        round: RoundId,
        side: Side,
        uploader: &str,
    ) -> Result<(usize, usize)> {
        let caps = self.intel_list(round, Some(side))?;
        let mine = caps.iter().filter(|(_, c)| c.uploaded_by == uploader).count();
        Ok((caps.len(), mine))
    }

    pub(crate) fn intel_put(&self, id: Uuid, cap: IntelCapture) -> Result<()> {
        self.intel_captures.insert(&(cap.round, id), &cap)?;
        Ok(())
    }

    /// Current on-disk photo directory, if `--intel-dir` was set.
    pub(crate) fn intel_dir(&self) -> Option<PathBuf> {
        self.intel_dir.read().ok().and_then(|g| g.clone())
    }

    /// Point recon-photo storage at a directory on disk (creating it), or
    /// `None` to keep photos as blobs in the DB. Called once at startup.
    pub(crate) fn set_intel_dir(&self, dir: Option<PathBuf>) -> Result<()> {
        if let Some(d) = &dir {
            std::fs::create_dir_all(d)
                .with_context(|| format!("creating --intel-dir {}", d.display()))?;
        }
        *self.intel_dir.write().unwrap() = dir;
        Ok(())
    }

    pub(crate) fn intel_put_image(
        &self,
        id: Uuid,
        content_type: std::string::String,
        bytes: Vec<u8>,
    ) -> Result<()> {
        let row = match self.intel_dir() {
            Some(dir) => {
                std::fs::create_dir_all(&dir)?;
                std::fs::write(dir.join(id.to_string()), &bytes).with_context(|| {
                    format!("writing intel image {id} to {}", dir.display())
                })?;
                IntelImage { content_type, data: None }
            }
            None => IntelImage { content_type, data: Some(bytes) },
        };
        self.intel_images.insert(&id, &row)?;
        Ok(())
    }

    /// Resolve an image to `(content_type, bytes)`, reading from disk if it
    /// was stored there.
    pub(crate) fn intel_get_image(
        &self,
        id: &Uuid,
    ) -> Result<Option<(std::string::String, Vec<u8>)>> {
        let Some(row) = self.intel_images.get(id)? else { return Ok(None) };
        let bytes = match row.data {
            Some(b) => b,
            None => {
                let dir = self.intel_dir().ok_or_else(|| {
                    anyhow!("intel image {id} is on disk but --intel-dir is not set")
                })?;
                std::fs::read(dir.join(id.to_string())).with_context(|| {
                    format!("reading intel image {id} from {}", dir.display())
                })?
            }
        };
        Ok(Some((row.content_type, bytes)))
    }

    /// Drop an image row and its on-disk file, if any. Best effort on the file.
    fn intel_remove_image(&self, image_id: &Uuid) -> Result<()> {
        if let Some(row) = self.intel_images.remove(image_id)? {
            if row.data.is_none() {
                if let Some(dir) = self.intel_dir() {
                    let _ = std::fs::remove_file(dir.join(image_id.to_string()));
                }
            }
        }
        Ok(())
    }

    pub(crate) fn intel_delete(&self, round: RoundId, id: &Uuid) -> Result<bool> {
        match self.intel_captures.remove(&(round, *id))? {
            Some(cap) => {
                self.intel_remove_image(&cap.image_id)?;
                Ok(true)
            }
            None => Ok(false),
        }
    }

    /// Purge only the recon intel belonging to `rounds` -- the per-instance
    /// counterpart of `intel_purge_all`, used when one server's campaign is
    /// reset while another's keeps running.
    pub(crate) fn intel_purge_all_for(&self, rounds: &HashSet<RoundId>) -> Result<()> {
        if rounds.is_empty() {
            return Ok(());
        }
        let dead: Vec<((RoundId, Uuid), IntelCapture)> = self
            .intel_captures
            .iter()
            .filter_map(|r| r.ok())
            .filter(|((rid, _), _)| rounds.contains(rid))
            .collect();
        for (key, cap) in dead {
            self.intel_remove_image(&cap.image_id)?;
            self.intel_captures.remove(&key)?;
        }
        let markup: Vec<(RoundId, Uuid)> = self
            .intel_markup
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(rid, _)| rounds.contains(rid))
            .collect();
        for k in markup {
            self.intel_markup.remove(&k)?;
        }
        Ok(())
    }

    pub(crate) fn intel_purge_all(&self) -> Result<()> {
        // Remove on-disk files before clearing the index.
        for r in self.intel_images.iter() {
            let (id, row) = r?;
            if row.data.is_none() {
                if let Some(dir) = self.intel_dir() {
                    let _ = std::fs::remove_file(dir.join(id.to_string()));
                }
            }
        }
        self.intel_captures.clear()?;
        self.intel_images.clear()?;
        self.intel_markup.clear()?;
        Ok(())
    }

    // ── Recon intel markup ─────────────────────────────────────────────────

    pub(crate) fn intel_markup_list(
        &self,
        round: RoundId,
        side: Option<Side>,
    ) -> Result<Vec<(Uuid, IntelMarkup)>> {
        let mut out = Vec::new();
        for r in self.intel_markup.iter() {
            let ((rid, id), m) = r?;
            if rid != round {
                continue;
            }
            if let Some(s) = side {
                if m.side != s {
                    continue;
                }
            }
            out.push((id, m));
        }
        out.sort_by_key(|(_, m)| m.at);
        Ok(out)
    }

    pub(crate) fn intel_markup_put(&self, id: Uuid, m: IntelMarkup) -> Result<()> {
        self.intel_markup.insert(&(m.round, id), &m)?;
        Ok(())
    }

    /// Look up a markup item by id alone (scanning rounds).
    pub(crate) fn intel_markup_get(&self, id: &Uuid) -> Result<Option<IntelMarkup>> {
        for r in self.intel_markup.iter() {
            let ((_, mid), m) = r?;
            if mid == *id {
                return Ok(Some(m));
            }
        }
        Ok(None)
    }

    pub(crate) fn intel_markup_delete(&self, round: RoundId, id: &Uuid) -> Result<bool> {
        Ok(self.intel_markup.remove(&(round, *id))?.is_some())
    }

    /// JSON payload of the active round's markup (both coalitions) for the
    /// engine's F10-map feed. `None` when there's no active round.
    pub(crate) fn intel_marks_payload(
        &self,
        inst: &InstanceId,
    ) -> Result<Option<std::string::String>> {
        let Some(round) = self.active_round_id(inst)? else {
            return Ok(None);
        };
        let items = self.intel_markup_list(round, None)?;
        let marks: Vec<serde_json::Value> = items
            .iter()
            .map(|(id, m)| {
                serde_json::json!({
                    "id":      id.to_string(),
                    "side":    format!("{:?}", m.side),
                    "kind":    m.kind,
                    "points":  m.points,
                    "color":   m.color,
                    "by_name": m.by_name,
                })
            })
            .collect();
        Ok(Some(serde_json::json!({ "marks": marks }).to_string()))
    }

    /// Seed / refresh the built-in gameplay wiki content (compiled in from
    /// `bfdb/seed_wiki/`). A page is (re)written from the compiled-in source
    /// only when it is missing or still at its seed version (`updated_by ==
    /// "seed"`) -- once an admin edits a page through bfwiki its
    /// `updated_by` changes and it is never overwritten again. So a bfdb
    /// deploy carrying updated seed markdown pushes those updates to every
    /// page nobody has hand-edited, without clobbering admin edits or
    /// resurrecting admin-deleted pages that were themselves edited first.
    fn seed_wiki_if_empty(&self) -> Result<()> {
        let empty = self.wiki_pages.iter().next().is_none();
        if empty {
            info!("seeding bfwiki with default gameplay content");
        }
        let now = Utc::now();
        let seed: &[(&str, &str, &str, i32, &str)] = &[
            (
                "introduction",
                "What is Fowl Engine?",
                "Introduction",
                0,
                include_str!("../seed_wiki/introduction.md"),
            ),
            (
                "getting-started/welcome",
                "Welcome",
                "Getting Started",
                0,
                include_str!("../seed_wiki/getting-started/welcome.md"),
            ),
            (
                "getting-started/joining-team",
                "Joining a Team",
                "Getting Started",
                1,
                include_str!("../seed_wiki/getting-started/joining-team.md"),
            ),
            (
                "getting-started/hud-and-menus",
                "Understanding the Menus",
                "Getting Started",
                2,
                include_str!("../seed_wiki/getting-started/hud-and-menus.md"),
            ),
            (
                "getting-started/cockpit-overlay",
                "Vector Strike Cockpit: Panel & Wheel",
                "Getting Started",
                3,
                include_str!("../seed_wiki/getting-started/cockpit-overlay.md"),
            ),
            (
                "getting-started/radio-and-voice",
                "Talking on the Radio (SRS)",
                "Getting Started",
                4,
                include_str!("../seed_wiki/getting-started/radio-and-voice.md"),
            ),
            (
                "playbooks/first-sortie",
                "Your First Sortie",
                "Playbooks",
                0,
                include_str!("../seed_wiki/playbooks/first-sortie.md"),
            ),
            (
                "playbooks/reading-live-ops",
                "Reading the Live Ops Dashboard",
                "Playbooks",
                1,
                include_str!("../seed_wiki/playbooks/reading-live-ops.md"),
            ),
            (
                "playbooks/capturing-a-base",
                "Capturing a Base",
                "Playbooks",
                2,
                include_str!("../seed_wiki/playbooks/capturing-a-base.md"),
            ),
            (
                "playbooks/cas-with-jtac",
                "Flying CAS With a JTAC",
                "Playbooks",
                3,
                include_str!("../seed_wiki/playbooks/cas-with-jtac.md"),
            ),
            (
                "playbooks/running-crates",
                "Running Crates & Building a Base",
                "Playbooks",
                4,
                include_str!("../seed_wiki/playbooks/running-crates.md"),
            ),
            (
                "playbooks/calling-support",
                "Calling AWACS, Tankers & CAP",
                "Playbooks",
                5,
                include_str!("../seed_wiki/playbooks/calling-support.md"),
            ),
            (
                "playbooks/flight-replay",
                "Debriefing With Flight Replay",
                "Playbooks",
                6,
                include_str!("../seed_wiki/playbooks/flight-replay.md"),
            ),
            (
                "playbooks/mission-planner",
                "Mission Planner",
                "Playbooks",
                7,
                include_str!("../seed_wiki/playbooks/mission-planner.md"),
            ),
            (
                "gameplay/objectives",
                "Objectives",
                "Core Gameplay",
                0,
                include_str!("../seed_wiki/gameplay/objectives.md"),
            ),
            (
                "gameplay/reading-the-map",
                "Reading the F10 Map",
                "Core Gameplay",
                2,
                include_str!("../seed_wiki/gameplay/reading-the-map.md"),
            ),
            (
                "gameplay/capturing-objectives",
                "Capturing Objectives",
                "Core Gameplay",
                3,
                include_str!("../seed_wiki/gameplay/capturing-objectives.md"),
            ),
            (
                "gameplay/logistics",
                "Logistics & Supply",
                "Core Gameplay",
                4,
                include_str!("../seed_wiki/gameplay/logistics.md"),
            ),
            (
                "gameplay/points-and-lives",
                "Points and Lives",
                "Core Gameplay",
                6,
                include_str!("../seed_wiki/gameplay/points-and-lives.md"),
            ),
            (
                "gameplay/chat-commands",
                "Chat Commands",
                "Core Gameplay",
                18,
                include_str!("../seed_wiki/gameplay/chat-commands.md"),
            ),
            (
                "gameplay/gci",
                "Live GCI (AWACS Calls)",
                "Core Gameplay",
                14,
                include_str!("../seed_wiki/gameplay/gci.md"),
            ),
            (
                "gameplay/atc",
                "Military ATC (Airfield Controllers)",
                "Core Gameplay",
                20,
                include_str!("../seed_wiki/gameplay/atc.md"),
            ),
            (
                "gameplay/briefing",
                "The Auto-Generated Briefing",
                "Core Gameplay",
                12,
                include_str!("../seed_wiki/gameplay/briefing.md"),
            ),
            (
                "gameplay/comms-plan",
                "Comms Plan",
                "Core Gameplay",
                13,
                include_str!("../seed_wiki/gameplay/comms-plan.md"),
            ),
            (
                "gameplay/tasking-board",
                "The Tasking Board",
                "Core Gameplay",
                9,
                include_str!("../seed_wiki/gameplay/tasking-board.md"),
            ),
            (
                "gameplay/war-economy",
                "Materiel & the War Economy",
                "Core Gameplay",
                5,
                include_str!("../seed_wiki/gameplay/war-economy.md"),
            ),
            (
                "gameplay/navaids",
                "Navaids & Approaches",
                "Core Gameplay",
                15,
                include_str!("../seed_wiki/gameplay/navaids.md"),
            ),
            (
                "gameplay/weather",
                "Weather, ATIS & Time",
                "Core Gameplay",
                16,
                include_str!("../seed_wiki/gameplay/weather.md"),
            ),
            (
                "gameplay/carrier-ops",
                "Carrier Operations",
                "Core Gameplay",
                17,
                include_str!("../seed_wiki/gameplay/carrier-ops.md"),
            ),
            (
                "gameplay/your-task",
                "Your Task & Rookie Mode",
                "Core Gameplay",
                8,
                include_str!("../seed_wiki/gameplay/your-task.md"),
            ),
            (
                "gameplay/war-effort",
                "The War Effort Bar",
                "Core Gameplay",
                10,
                include_str!("../seed_wiki/gameplay/war-effort.md"),
            ),
            (
                "gameplay/progression",
                "XP, Levels & Squadrons",
                "Core Gameplay",
                7,
                include_str!("../seed_wiki/gameplay/progression.md"),
            ),
            (
                "gameplay/round-rules",
                "Rear Bases, Era Weapons & Round Length",
                "Core Gameplay",
                11,
                include_str!("../seed_wiki/gameplay/round-rules.md"),
            ),
            (
                "gameplay/war-diary",
                "The War Diary",
                "Core Gameplay",
                19,
                include_str!("../seed_wiki/gameplay/war-diary.md"),
            ),
            (
                "gameplay/objective-buildings",
                "Buildings at an Objective: What to Look For",
                "Core Gameplay",
                1,
                include_str!("../seed_wiki/gameplay/objective-buildings.md"),
            ),
            (
                "f10-menu/overview",
                "Overview",
                "F10 Menu Systems",
                0,
                include_str!("../seed_wiki/f10-menu/overview.md"),
            ),
            (
                "f10-menu/actions",
                "Actions Menu",
                "F10 Menu Systems",
                1,
                include_str!("../seed_wiki/f10-menu/actions.md"),
            ),
            (
                "f10-menu/jtac",
                "JTAC System",
                "F10 Menu Systems",
                2,
                include_str!("../seed_wiki/f10-menu/jtac.md"),
            ),
            (
                "f10-menu/cargo",
                "Cargo Operations",
                "F10 Menu Systems",
                3,
                include_str!("../seed_wiki/f10-menu/cargo.md"),
            ),
            (
                "f10-menu/troops",
                "Troop Transport",
                "F10 Menu Systems",
                4,
                include_str!("../seed_wiki/f10-menu/troops.md"),
            ),
            (
                "f10-menu/ewr",
                "GCI / EWR",
                "F10 Menu Systems",
                5,
                include_str!("../seed_wiki/f10-menu/ewr.md"),
            ),
            (
                "f10-menu/recon",
                "Reconnaissance",
                "F10 Menu Systems",
                6,
                include_str!("../seed_wiki/f10-menu/recon.md"),
            ),
            (
                "f10-menu/objectives",
                "Objectives Menu",
                "F10 Menu Systems",
                7,
                include_str!("../seed_wiki/f10-menu/objectives.md"),
            ),
            (
                "f10-menu/info",
                "Info Menu",
                "F10 Menu Systems",
                8,
                include_str!("../seed_wiki/f10-menu/info.md"),
            ),
            (
                "f10-menu/csar",
                "Combat Search & Rescue",
                "F10 Menu Systems",
                9,
                include_str!("../seed_wiki/f10-menu/csar.md"),
            ),
            (
                "advanced/artillery",
                "Artillery Missions",
                "Advanced Topics",
                2,
                include_str!("../seed_wiki/advanced/artillery.md"),
            ),
            (
                "advanced/alcm",
                "Air-Launched Cruise Missiles",
                "Advanced Topics",
                3,
                include_str!("../seed_wiki/advanced/alcm.md"),
            ),
            (
                "reference/chat-commands",
                "Chat Command List",
                "Reference",
                0,
                include_str!("../seed_wiki/reference/chat-commands.md"),
            ),
            (
                "reference/action-types",
                "Action Types",
                "Reference",
                1,
                include_str!("../seed_wiki/reference/action-types.md"),
            ),
            (
                "reference/deployables",
                "Deployable Units",
                "Reference",
                2,
                include_str!("../seed_wiki/reference/deployables.md"),
            ),
            (
                "reference/faq",
                "FAQ",
                "Reference",
                3,
                include_str!("../seed_wiki/reference/faq.md"),
            ),
            (
                "reference/aircraft-roster",
                "Aircraft Roster",
                "Reference",
                4,
                include_str!("../seed_wiki/reference/aircraft-roster.md"),
            ),
            (
                "reference/tips",
                "Tips & Best Practices",
                "Reference",
                5,
                include_str!("../seed_wiki/reference/tips.md"),
            ),
            (
                "reference/airfield-navaids",
                "Airfield Navaids",
                "Reference",
                6,
                include_str!("../seed_wiki/reference/airfield-navaids.md"),
            ),
            (
                "reference/changelog",
                "Changelog",
                "Reference",
                7,
                include_str!("../seed_wiki/reference/changelog.md"),
            ),
            (
                "range/overview",
                "The Training Range",
                "Training Range",
                0,
                include_str!("../seed_wiki/range/overview.md"),
            ),
            (
                "range/sectors",
                "Range Sectors and Airspace",
                "Training Range",
                1,
                include_str!("../seed_wiki/range/sectors.md"),
            ),
            (
                "range/bombing-and-strafing",
                "Bombing and Strafing",
                "Training Range",
                2,
                include_str!("../seed_wiki/range/bombing-and-strafing.md"),
            ),
            (
                "range/carrier-passes",
                "Carrier Passes and Landings",
                "Training Range",
                3,
                include_str!("../seed_wiki/range/carrier-passes.md"),
            ),
            (
                "range/refuelling",
                "Air-to-Air Refuelling",
                "Training Range",
                4,
                include_str!("../seed_wiki/range/refuelling.md"),
            ),
            (
                "range/missile-defence",
                "Missile Trainer, Threats and Air Combat",
                "Training Range",
                5,
                include_str!("../seed_wiki/range/missile-defence.md"),
            ),
            (
                "range/helicopters-and-ground",
                "Helicopters, Low Level and Ground",
                "Training Range",
                6,
                include_str!("../seed_wiki/range/helicopters-and-ground.md"),
            ),
            (
                "range/menus-and-commands",
                "Range Menus and Commands",
                "Training Range",
                7,
                include_str!("../seed_wiki/range/menus-and-commands.md"),
            ),
            (
                "range/results",
                "Range Results and Debriefs",
                "Training Range",
                8,
                include_str!("../seed_wiki/range/results.md"),
            ),
            (
                "advanced/c130-airdrop",
                "C-130 Hercules & Airdrop",
                "Advanced Topics",
                0,
                include_str!("../seed_wiki/advanced/c130-airdrop.md"),
            ),
            (
                "advanced/deployables-guide",
                "Deployables Guide",
                "Advanced Topics",
                1,
                include_str!("../seed_wiki/advanced/deployables-guide.md"),
            ),
            (
                "advanced/recon-intel-map",
                "Recon Intel Map (TARPS)",
                "Advanced Topics",
                6,
                include_str!("../seed_wiki/advanced/recon-intel-map.md"),
            ),
            (
                "advanced/helo-missions",
                "AI Helo Missions",
                "Advanced Topics",
                5,
                include_str!("../seed_wiki/advanced/helo-missions.md"),
            ),
            (
                "advanced/ai-opposition",
                "AI Opposition (CAP & Helo Patrols)",
                "Advanced Topics",
                11,
                include_str!("../seed_wiki/advanced/ai-opposition.md"),
            ),
            (
                "advanced/campaign-events",
                "Campaign Events: Barrages, Strikes & Ambushes",
                "Advanced Topics",
                12,
                include_str!("../seed_wiki/advanced/campaign-events.md"),
            ),
            (
                "advanced/air-life",
                "Wingmen, AI Packages & Civil Traffic",
                "Advanced Topics",
                13,
                include_str!("../seed_wiki/advanced/air-life.md"),
            ),
            (
                "advanced/modern-war",
                "Modern War: EW, Air Defence, Raids & Tempo",
                "Advanced Topics",
                10,
                include_str!("../seed_wiki/advanced/modern-war.md"),
            ),
            (
                "advanced/ground-war",
                "Ground War: Formations on the March",
                "Advanced Topics",
                7,
                include_str!("../seed_wiki/advanced/ground-war.md"),
            ),
            (
                "advanced/theatre-hq",
                "Theatre HQ: the AI Commander",
                "Advanced Topics",
                8,
                include_str!("../seed_wiki/advanced/theatre-hq.md"),
            ),
            (
                "advanced/command",
                "Command: the Commander's Map",
                "Advanced Topics",
                9,
                include_str!("../seed_wiki/advanced/command.md"),
            ),
            (
                "advanced/strike-missions",
                "AI Strike Missions",
                "Advanced Topics",
                4,
                include_str!("../seed_wiki/advanced/strike-missions.md"),
            ),
        ];
        let mut refreshed = 0u32;
        for (slug, title, section, order, content) in seed {
            // deleted by an admin: stays deleted
            if self.wiki_tombstones.contains_key(&slug.to_string())? {
                continue;
            }
            match self.wiki_pages.get(&slug.to_string())? {
                // admin-edited (or newer): leave it alone
                Some(existing) if existing.updated_by != "seed" => continue,
                // still at seed version and unchanged: nothing to do
                Some(existing)
                    if existing.content == *content
                        && existing.title == *title
                        && existing.section == *section
                        && existing.order == *order =>
                {
                    continue
                }
                Some(_) => refreshed += 1,
                None => {}
            }
            self.wiki_pages.insert(
                &slug.to_string(),
                &WikiPage {
                    title: title.to_string(),
                    section: section.to_string(),
                    order: *order,
                    content: content.to_string(),
                    updated_at: now,
                    updated_by: "seed".to_string(),
                },
            )?;
        }
        if refreshed > 0 {
            info!("refreshed {refreshed} un-edited bfwiki page(s) from updated seed content");
        }
        Ok(())
    }

    /// Seed the images referenced by the built-in gameplay wiki content
    /// (bfsite's marketing screenshots and the cockpit panel previews from
    /// bfcockpit/tools/wikipreviews.py). Fixed ids, so every deployment gets
    /// the same URLs the seed Markdown embeds. Any seed image that is missing
    /// is added -- so a deploy that brings new pages brings their pictures --
    /// and one already there is never replaced.
    fn seed_wiki_images_if_empty(&self) -> Result<()> {
        #[cfg(test)]
        if !SEED_IMAGES_IN_TESTS.with(|s| s.get()) {
            return Ok(());
        }
        let now = Utc::now();
        let seed: &[(&str, &[u8])] = &[
            (
                "cf08da53-e826-49b2-8b67-7ddded3cbb74",
                include_bytes!("../seed_wiki/images/server-browser.jpeg"),
            ),
            (
                "934a41dc-d2ad-4b52-8dfd-60cbdc4deb78",
                include_bytes!("../seed_wiki/images/objective-types.jpeg"),
            ),
            (
                "0ce0f6d9-ab3e-4f5b-87e3-799b0e2964cd",
                include_bytes!("../seed_wiki/images/patriot-site.jpeg"),
            ),
            (
                "f2ad53a9-2e98-4925-bced-de97267fc7e6",
                include_bytes!("../seed_wiki/images/carrier-group.jpeg"),
            ),
            (
                "f0af8d1d-8ae3-4a78-a361-27d14e55aa33",
                include_bytes!("../seed_wiki/images/csar-rescue.jpeg"),
            ),
            (
                "7d6453ff-8e35-4304-8a34-d61e680b7f83",
                include_bytes!("../seed_wiki/images/convoy-interdiction.jpeg"),
            ),
            (
                "1e34aa38-f253-4652-b725-c30cc1553a38",
                include_bytes!("../seed_wiki/images/nine-line-brief.jpeg"),
            ),
            (
                "76185372-d487-422b-a6ea-89de0da561d8",
                include_bytes!("../seed_wiki/images/c130-hero.jpeg"),
            ),
            (
                "61a90050-7359-4ada-b0c9-41f09dc26a34",
                include_bytes!("../seed_wiki/images/airdrop-parachute.jpeg"),
            ),
            (
                "fab0866b-a54d-4e0a-9647-d246a700d5a6",
                include_bytes!("../seed_wiki/images/lapes-extraction.jpeg"),
            ),
            (
                "3ce5c418-9d0b-429a-be7e-687032cb147f",
                include_bytes!("../seed_wiki/images/objective-capture.jpeg"),
            ),
            (
                "b7c7cf5d-7559-4a43-b97e-b304cc4d8ccb",
                include_bytes!("../seed_wiki/images/himars-strike.jpeg"),
            ),
            (
                "441295e3-48c3-4737-b308-e5f91812884c",
                include_bytes!("../seed_wiki/images/f10-menu-overview.jpeg"),
            ),
            (
                "ccf9a836-dfdb-4bf6-a6cd-1fb77a55ac9a",
                include_bytes!("../seed_wiki/images/actions-menu.jpeg"),
            ),
            (
                "fe035065-f175-4f73-babe-9681513a3b93",
                include_bytes!("../seed_wiki/images/cargo-menu.jpeg"),
            ),
            (
                "a645d067-42f4-4059-a31a-e2e5e378cfa0",
                include_bytes!("../seed_wiki/images/troop-transport.jpeg"),
            ),
            (
                "b68ad72b-f981-4957-986d-b301edcc4216",
                include_bytes!("../seed_wiki/images/ewr-report.jpeg"),
            ),
            (
                "7fc9ec2b-79a6-46d1-b61f-27dd1a313ee9",
                include_bytes!("../seed_wiki/images/alcm-strike.jpeg"),
            ),
            (
                "ed912e81-5a74-493c-a691-2bfff1541054",
                include_bytes!("../seed_wiki/images/kneeboard-hud.jpeg"),
            ),
            (
                "d7eee98b-0f14-4ed3-a1e0-3bf815ffde9a",
                include_bytes!("../seed_wiki/images/aircraft-roster.jpeg"),
            ),
            (
                "f5701fbb-6bec-4db2-b96b-7bd33d41880f",
                include_bytes!("../seed_wiki/images/sa22-pantsir.jpeg"),
            ),
            (
                "2ca24e67-39ef-4941-8713-3195728bd999",
                include_bytes!("../seed_wiki/images/cockpit-panel-menu.jpeg"),
            ),
            (
                "56eaa9cf-0803-4eae-9226-802ad10c2eeb",
                include_bytes!("../seed_wiki/images/cockpit-panel-cargo.jpeg"),
            ),
            (
                "de33e85d-f738-4cb7-b515-9fe24e15592e",
                include_bytes!("../seed_wiki/images/cockpit-panel-cargo-category.jpeg"),
            ),
            (
                "9171f745-71d3-44e9-93fc-4c91f11aa070",
                include_bytes!("../seed_wiki/images/cockpit-panel-status.jpeg"),
            ),
            (
                "9e5839e7-b4cc-46a0-a092-497663354263",
                include_bytes!("../seed_wiki/images/cockpit-panel-ewr.jpeg"),
            ),
            (
                "05732d53-90e8-402b-9e50-f333720a706b",
                include_bytes!("../seed_wiki/images/cockpit-panel-log.jpeg"),
            ),
            (
                "e260230b-1070-4e58-896a-cad801e27529",
                include_bytes!("../seed_wiki/images/cockpit-panel-wheel-editor.jpeg"),
            ),
            (
                "cb4d087b-8805-487e-a4ff-e1a95386dc24",
                include_bytes!("../seed_wiki/images/cockpit-wheel-arc.jpeg"),
            ),
            (
                "9d90d6b9-13b8-4052-8684-12d5c5605742",
                include_bytes!("../seed_wiki/images/cockpit-wheel-info.jpeg"),
            ),
            (
                "f7e01aaf-8460-48c5-a6dc-81ab6f36fb17",
                include_bytes!("../seed_wiki/images/cockpit-wheel-blue.jpeg"),
            ),
            (
                "e6ad2b68-688a-4002-8be6-02f83031c5fb",
                include_bytes!("../seed_wiki/images/cockpit-settings.jpeg"),
            ),
            (
                "da866270-2d36-4ebb-8582-49420aaa561a",
                include_bytes!("../seed_wiki/images/cockpit-icons.jpeg"),
            ),
            // Drawn diagrams (SVG). Stored as image/svg+xml, which only seed
            // rows can be (uploads are sniffed to raster formats), and served
            // as such by api_wiki_get_image.
            //
            // The objective-buildings-* ones are drawn illustrations standing
            // in for in-game screenshots (SHOTLIST.md). Images are served
            // immutable and never re-seeded, so a real screenshot goes in
            // under a NEW id (here and in objective-buildings.md).
            (
                "c772fdcf-ef17-4a95-8d69-4cca9a2298b3",
                include_bytes!("../seed_wiki/images/objective-buildings-f10-pins.svg"),
            ),
            (
                "1076c909-d162-42c1-af6a-cbfd0cec57f2",
                include_bytes!("../seed_wiki/images/objective-buildings-warehouse.svg"),
            ),
            (
                "ac9d7ea1-c739-4c4b-9901-bebdfdeee7c3",
                include_bytes!("../seed_wiki/images/objective-buildings-industrial.svg"),
            ),
            (
                "106369a9-2019-4c29-b7a3-36bb568e34ca",
                include_bytes!("../seed_wiki/images/objective-buildings-fuel.svg"),
            ),
            (
                "3df33ccf-08ac-4df1-b0b2-257650fdf76f",
                include_bytes!("../seed_wiki/images/objective-buildings-destroyed.svg"),
            ),
            (
                "bab0f39f-5eab-4196-a350-0832f2d996b5",
                include_bytes!(
                    "../seed_wiki/images/objective-buildings-command-center.svg"
                ),
            ),
            (
                "cba2754e-1658-4577-b0f4-49a73b4eafe6",
                include_bytes!("../seed_wiki/images/objective-buildings-farp.svg"),
            ),
            (
                "7eaf037f-a014-495e-90c6-46f3c0cd2d68",
                include_bytes!("../seed_wiki/images/objective-buildings-placed-logi.svg"),
            ),
            (
                "e886ee43-be86-4c7d-a64b-b7a4a294b910",
                include_bytes!("../seed_wiki/images/slot-entry-sequence.svg"),
            ),
            (
                "09871940-18cb-4c19-bcf3-dee1c0a051da",
                include_bytes!("../seed_wiki/images/capture-sequence.svg"),
            ),
            (
                "ffa68774-fadf-4d8c-a09b-dcb6814d6691",
                include_bytes!("../seed_wiki/images/objective-layout.svg"),
            ),
            (
                "5f3c8a2e-9b14-4d7e-a6c1-2e8f0b7d4c93",
                include_bytes!("../seed_wiki/images/points-flow.svg"),
            ),
            (
                "1ee94c78-dd03-4ba2-b1a2-20c1e89925fb",
                include_bytes!("../seed_wiki/images/tempo-cycle.svg"),
            ),
            (
                "e1203ac6-4ad6-411c-92eb-95288ed72b2d",
                include_bytes!("../seed_wiki/images/raid-timeline.svg"),
            ),
            (
                "3f6c2a91-8d4e-4b7a-9c15-62e0d8a4b7f3",
                include_bytes!("../seed_wiki/images/logistics-chain.svg"),
            ),
            (
                "a7d14e58-2c39-4f86-b0e2-91c5f3d76a28",
                include_bytes!("../seed_wiki/images/c130-airdrop-sequence.svg"),
            ),
            (
                "abcdcd8d-500e-453d-a7f6-07596af01c71",
                include_bytes!("../seed_wiki/images/jtac-see-vs-lase.svg"),
            ),
            (
                "ffcddaf8-6ac9-4e2a-85ee-489f2c984c20",
                include_bytes!("../seed_wiki/images/recon-pass-geometry.svg"),
            ),
            (
                "92c63a2f-7f9e-4ed5-80a6-9d141fd07b1f",
                include_bytes!("../seed_wiki/images/ground-war-front-line.svg"),
            ),
        ];
        let mut added = 0usize;
        for (id, data) in seed {
            let id = Uuid::parse_str(id)?;
            if self.wiki_images.get(&id)?.is_some() {
                continue;
            }
            added += 1;
            self.wiki_images.insert(
                &id,
                &WikiImage {
                    content_type: seed_image_type(data).to_string(),
                    data: data.to_vec(),
                    uploaded_at: now,
                    uploaded_by: "seed".to_string(),
                },
            )?;
        }
        if added > 0 {
            info!("seeded {added} bfwiki image(s)");
        }
        Ok(())
    }

    // ── Perf history ─────────────────────────────────────────────────────────

    pub(crate) fn session_perf_history(&self, limit: usize) -> Result<Vec<SessionEnd>> {
        // Skip records that fail to deserialize (e.g. written by an older/
        // incompatible build) instead of letting one bad entry break this
        // for every session that comes after it -- see latest_session_end.
        let mut ends: Vec<SessionEnd> = Vec::new();
        let mut skipped = 0u64;
        let mut first_err: Option<std::string::String> = None;
        // Oldest first by real start time, so "the last `limit`" really are
        // the newest (key order is not time order).
        for k in self.session_keys_by_time(None)? {
            let s = match self.get_engine_session(&k) {
                Ok(Some(v)) => v,
                Ok(None) => continue,
                Err(e) => {
                    skipped += 1;
                    if first_err.is_none() {
                        first_err = Some(format!("{e:?}"));
                    }
                    continue;
                }
            };
            if let Some(end) = s.end {
                ends.push(end);
            }
        }
        if let Some(first) = first_err {
            log::warn!(
                "session_perf_history: skipped {skipped} unreadable session record(s) \
                 (written by an incompatible build); first: {first}"
            );
        }
        if ends.len() > limit {
            ends.drain(0..ends.len() - limit);
        }
        Ok(ends)
    }

    pub(crate) fn active_session_stop(&self, round: RoundId) -> Option<DateTime<Utc>> {
        let newest = self.session_keys_by_time(Some(round)).ok()?.pop()?;
        self.get_engine_session(&newest).ok().flatten().and_then(|s| s.stop_time)
    }

    /// `latest_rounds` restricted to one DCS server instance. Two instances can
    /// legitimately run the same scenario name, so filtering by scenario alone
    /// is not enough -- the round tag is authoritative.
    pub(crate) fn latest_rounds_for(
        &self,
        inst: &InstanceId,
    ) -> Result<Vec<(Scenario, RoundId, Round)>> {
        self.latest_rounds_inner(Some(inst))
    }

    fn latest_rounds_inner(
        &self,
        inst: Option<&InstanceId>,
    ) -> Result<Vec<(Scenario, RoundId, Round)>> {
        let mut rounds = Vec::new();
        let mut seen_scenarios = std::collections::HashSet::new();
        // Scan all rounds, keep the latest per scenario
        for r in self.round.iter() {
            let ((scenario, rid), round) = r?;
            if let Some(inst) = inst {
                if &self.round_instance_of(rid) != inst {
                    continue;
                }
            }
            if !seen_scenarios.contains(&scenario) || round.end.is_none() {
                seen_scenarios.insert(scenario.clone());
                // Remove previous entry for this scenario if exists
                rounds.retain(|(s, _, _): &(Scenario, RoundId, Round)| s != &scenario);
                rounds.push((scenario, rid, round));
            }
        }
        Ok(rounds)
    }

    /// Every round ever recorded, not just the latest per scenario. Used for
    /// the round-history selector -- `latest_rounds` intentionally discards
    /// history and can't serve that purpose.
    pub(crate) fn all_rounds(&self) -> Result<Vec<(Scenario, RoundId, Round)>> {
        let mut rounds = Vec::new();
        for r in self.round.iter() {
            let ((scenario, rid), round) = r?;
            rounds.push((scenario, rid, round));
        }
        rounds.sort_by_key(|a| std::cmp::Reverse(a.2.start));
        Ok(rounds)
    }

    /// Get objectives for a given round
    pub(crate) fn objectives_for_round(
        &self,
        round: RoundId,
    ) -> Result<Vec<(ObjectiveId, Objective)>> {
        let mut objs = Vec::new();
        for r in self.objectives.scan_prefix(&round)? {
            let ((_, oid), obj) = r?;
            objs.push((oid, obj));
        }
        Ok(objs)
    }

    /// How a round went, bucketed over its length: kills and captures by
    /// side, and how many objectives each side held at the end of each
    /// bucket. Backs the per-round report on the Rounds page.
    ///
    /// Ownership over time is rebuilt from the capture log: bfdb keeps only
    /// each objective's current owner, so an objective's owner before its
    /// first recorded capture is taken to be the side that lost it (the
    /// opposite of the capturer). A base that started neutral is therefore
    /// counted as the loser's until it falls -- close, not exact.
    pub(crate) fn round_report(&self, rid: RoundId) -> Result<Option<RoundReport>> {
        let Some((_, _, round)) =
            self.all_rounds()?.into_iter().find(|(_, id, _)| *id == rid)
        else {
            return Ok(None);
        };
        let start = round.start;
        let end =
            round.end.unwrap_or_else(Utc::now).max(start + chrono::Duration::hours(1));
        let span = (end - start).num_seconds();
        let bucket_secs: i64 = if span <= 2 * 86400 {
            3600
        } else if span <= 14 * 86400 {
            6 * 3600
        } else {
            86400
        };
        let n = ((span + bucket_secs - 1) / bucket_secs).max(1) as usize;
        let idx = |t: DateTime<Utc>| {
            ((t - start).num_seconds() / bucket_secs).clamp(0, n as i64 - 1) as usize
        };
        let mut buckets: Vec<ReportBucket> = (0..n)
            .map(|i| ReportBucket {
                t: start + chrono::Duration::seconds(i as i64 * bucket_secs),
                ..Default::default()
            })
            .collect();

        // Kills, by the side of the credited shooter. The kills tree holds one
        // row per credited shooter, so dedupe by KillId.
        let mut seen: HashSet<KillId> = HashSet::new();
        let mut timer = ScanTimer::start("round_report kills");
        for r in self.kills.iter() {
            timer.row();
            let ((_, r_id, kid), dead) = r?;
            if r_id != rid || !seen.insert(kid) {
                continue;
            }
            let Some(shot) =
                dead.shots.iter().find(|s| s.hit).or_else(|| dead.shots.first())
            else {
                continue;
            };
            let air = self.victim_is_air(rid, &dead.victim)?;
            let b = &mut buckets[idx(dead.time)];
            match (shot.shooter.side(), air) {
                (Side::Blue, true) => b.blue_air += 1,
                (Side::Blue, false) => b.blue_ground += 1,
                (Side::Red, true) => b.red_air += 1,
                (Side::Red, false) => b.red_ground += 1,
                _ => (),
            }
        }
        drop(timer);

        // Captures, and ownership replayed through them.
        let mut caps: Vec<CaptureRecord> = Vec::new();
        for r in self.captures.scan_prefix(&rid)? {
            caps.push(r?.1);
        }
        caps.sort_by_key(|a| a.time);
        let opposite = |s: Side| match s {
            Side::Blue => Side::Red,
            Side::Red => Side::Blue,
            s => s,
        };
        let mut owner: HashMap<std::string::String, Side> = HashMap::new();
        for (_, o) in self.objectives_for_round(rid)? {
            owner.insert(o.name.to_string(), o.owner);
        }
        let mut contested: HashMap<std::string::String, u32> = HashMap::new();
        for c in &caps {
            *contested.entry(c.objective_name.clone()).or_default() += 1;
        }
        for c in caps.iter().rev() {
            // Walking backwards, the last write per objective is its first
            // capture: before it, the loser held it.
            if owner.contains_key(&c.objective_name) {
                owner.insert(c.objective_name.clone(), opposite(c.side));
            }
        }
        let mut next = 0;
        for (i, b) in buckets.iter_mut().enumerate() {
            let bucket_end =
                start + chrono::Duration::seconds((i as i64 + 1) * bucket_secs);
            while next < caps.len() && caps[next].time < bucket_end {
                let c = &caps[next];
                match c.side {
                    Side::Blue => b.blue_caps += 1,
                    Side::Red => b.red_caps += 1,
                    _ => (),
                }
                if let Some(o) = owner.get_mut(&c.objective_name) {
                    *o = c.side;
                }
                next += 1;
            }
            for s in owner.values() {
                match s {
                    Side::Blue => b.blue_held += 1,
                    Side::Red => b.red_held += 1,
                    _ => b.neutral_held += 1,
                }
            }
        }

        let mut contested: Vec<ContestedObjective> = contested
            .into_iter()
            .map(|(name, captures)| ContestedObjective { name, captures })
            .collect();
        contested.sort_by(|a, b| b.captures.cmp(&a.captures).then(a.name.cmp(&b.name)));
        contested.truncate(8);
        Ok(Some(RoundReport {
            start,
            end: round.end,
            winner: round.winner.map(|w| format!("{w:?}")),
            bucket_secs,
            objectives: owner.len() as u32,
            buckets,
            contested,
        }))
    }

    /// Get all detected, alive units for a given round
    pub(crate) fn detected_units_for_round(
        &self,
        round: RoundId,
    ) -> Result<Vec<(EnId, Unit, BitFlags<DetectionSource, u8>)>> {
        let mut results = Vec::new();
        for r in self.detected.scan_prefix(&round)? {
            let ((_, eid), flags) = r?;
            if flags.is_empty() {
                continue;
            }
            if let Some(unit) = self.units.get(&(round, eid))? {
                if !unit.dead {
                    results.push((eid, unit, flags));
                }
            }
        }
        Ok(results)
    }

    /// Get recent kills for a round (last N)
    /// A pilot's lifetime totals as the public sees them. Test-instance rounds
    /// are already excluded: they never reach `Pilot.total` in the first place
    /// (see `with_pilot_and_aggregates`).
    pub(crate) fn pilot_detail(
        &self,
        ucid: &Ucid,
    ) -> Result<Option<(String, Aggregates)>> {
        match self.pilots.pilots.get(ucid)? {
            None => Ok(None),
            Some(pilot) => {
                let name = pilot.name.last().cloned().unwrap_or_default();
                Ok(Some((name, pilot.total)))
            }
        }
    }

    /// All sorties for a pilot across all rounds, sorted chronologically
    pub(crate) fn pilot_sorties(
        &self,
        ucid: &Ucid,
    ) -> Result<Vec<(RoundId, SortieId, Sortie)>> {
        let mut result = Vec::new();
        for r in self.pilots.sortie.scan_prefix(ucid)? {
            let ((_, round_id, sortie_id), sortie) = r?;
            result.push((round_id, sortie_id, sortie));
        }
        // Sort chronologically
        result.sort_by_key(|a| a.2.takeoff);
        Ok(result)
    }

    /// Per-round aggregates for a pilot, enriched with scenario name
    pub(crate) fn pilot_round_breakdown(
        &self,
        ucid: &Ucid,
    ) -> Result<Vec<(Scenario, RoundId, Aggregates)>> {
        // Build a round_id → scenario lookup
        let mut rid_to_scenario: std::collections::HashMap<RoundId, Scenario> =
            std::collections::HashMap::new();
        for r in self.round.iter() {
            let ((scenario, rid), _) = r?;
            rid_to_scenario.insert(rid, scenario);
        }
        // Sum aggregates per round for this pilot
        let mut map: std::collections::HashMap<RoundId, Aggregates> =
            std::collections::HashMap::new();
        for r in self.pilots.aggregates.iter() {
            let ((u, _vehicle, round_id), agg) = r?;
            if u != *ucid {
                continue;
            }
            let e = map.entry(round_id).or_default();
            e.air_kills += agg.air_kills;
            e.ground_kills += agg.ground_kills;
            e.captures += agg.captures;
            e.repairs += agg.repairs;
            e.supply_transfers += agg.supply_transfers;
            e.troops += agg.troops;
            e.farps += agg.farps;
            e.deploys += agg.deploys;
            e.actions += agg.actions;
            e.deaths += agg.deaths;
            e.hours += agg.hours;
            e.donated_points += agg.donated_points;
        }
        let mut result: Vec<(Scenario, RoundId, Aggregates)> = map
            .into_iter()
            .map(|(rid, agg)| {
                let scenario = rid_to_scenario.get(&rid).cloned().unwrap_or_default();
                (scenario, rid, agg)
            })
            .collect();
        // Sort by round id ascending (oldest first)
        result.sort_by_key(|a| a.1);
        Ok(result)
    }

    /// All kills made by a specific pilot (killer = Player(ucid)), all rounds
    pub(crate) fn pilot_kills_for(&self, ucid: &Ucid) -> Result<Vec<(RoundId, Dead)>> {
        let prefix_key = EnId::Player(*ucid);
        let mut result = Vec::new();
        for r in self.kills.scan_prefix(&prefix_key)? {
            let ((_, round_id, _), dead) = r?;
            result.push((round_id, dead));
        }
        // Sort newest first
        result.sort_by_key(|a| std::cmp::Reverse(a.1.time));
        Ok(result)
    }

    /// All deploys done by a specific pilot, all rounds, newest first.
    pub(crate) fn pilot_deploys_for(
        &self,
        ucid: &Ucid,
    ) -> Result<Vec<(RoundId, DeployRecord)>> {
        let mut result = Vec::new();
        for r in self.deploys.scan_prefix(ucid)? {
            let ((_, round_id, _), rec) = r?;
            result.push((round_id, rec));
        }
        result.sort_by_key(|a| std::cmp::Reverse(a.1.time));
        Ok(result)
    }

    /// Every sortie a pilot flew, oldest first, with the kills, shots, death
    /// and deploys that happened during it.
    ///
    /// Nothing links a kill or a death to a sortie at ingest -- `Sortie` is
    /// just (vehicle, takeoff, land) -- so this attributes by time: an event
    /// belongs to the latest sortie of the same round that took off at or
    /// before it, if it falls before that sortie ended. A kill is timed by the
    /// pilot's own shot (when they fired), not by the death, so a missile that
    /// arrives after touchdown still counts. Only shots fired from the pilot's
    /// own aircraft count: kills by their deployed ground units are not part
    /// of any flight.
    pub(crate) fn pilot_sortie_stats(&self, ucid: &Ucid) -> Result<Vec<SortieStats>> {
        // A crash on touchdown can arrive just after the Land event.
        const DEATH_GRACE_SECS: i64 = 30;
        // Crates are unpacked on the ground after landing.
        const DEPLOY_GRACE_SECS: i64 = 30 * 60;
        // How long a sortie with no landing and no later takeoff stays open.
        const OPEN_SORTIE_SECS: i64 = 8 * 3600;

        struct Span {
            round: RoundId,
            takeoff: DateTime<Utc>,
            end: DateTime<Utc>,
            next: Option<DateTime<Utc>>,
        }
        type Tally = HashMap<std::string::String, (u32, u32, u32)>;

        let mut out: Vec<SortieStats> = self
            .pilot_sorties(ucid)?
            .into_iter()
            .map(|(round_id, sortie_id, s)| SortieStats {
                round_id,
                sortie_id,
                aircraft: s.vehicle.to_string(),
                takeoff: s.takeoff,
                land: s.land,
                duration_secs: s.land.map(|l| (l - s.takeoff).num_seconds()).unwrap_or(0),
                landed: s.land.is_some(),
                outcome: if s.land.is_some() { "landed" } else { "no_landing" },
                air_kills: 0,
                ground_kills: 0,
                shots: 0,
                hits: 0,
                kills: vec![],
                weapons: vec![],
                death: None,
                deploys: vec![],
            })
            .collect();
        let spans: Vec<Span> = out
            .iter()
            .enumerate()
            .map(|(i, s)| Span {
                round: s.round_id,
                takeoff: s.takeoff,
                end: s
                    .land
                    .unwrap_or(s.takeoff + chrono::Duration::seconds(OPEN_SORTIE_SECS)),
                next: out[i + 1..]
                    .iter()
                    .find(|o| o.round_id == s.round_id)
                    .map(|o| o.takeoff),
            })
            .collect();
        let locate = |round: RoundId, t: DateTime<Utc>, grace: i64| -> Option<usize> {
            let pp = spans.partition_point(|s| s.takeoff <= t);
            let i = (0..pp).rev().find(|&i| spans[i].round == round)?;
            let s = &spans[i];
            let mut limit = s.end + chrono::Duration::seconds(grace);
            if let Some(next) = s.next {
                limit = limit.min(next);
            }
            (t <= limit).then_some(i)
        };
        let weapon_of = |s: &bfprotocols::shots::Shot| -> Option<std::string::String> {
            s.weapon_name
                .as_ref()
                .map(|w| w.to_string())
                .filter(|w| !w.is_empty() && w != "nil")
        };
        let side_name = |w: &Who| format!("{:?}", w.side());
        let mut tallies: Vec<Tally> = vec![Tally::new(); out.len()];

        // Kills and the shots that made them.
        for (rid, dead) in self.pilot_kills_for(ucid)? {
            let mine: Vec<&bfprotocols::shots::Shot> = dead
                .shots
                .iter()
                .filter(
                    |s| matches!(&s.shooter, Who::Player { ucid: u, .. } if u == ucid),
                )
                .collect();
            if mine.is_empty() {
                continue;
            }
            for &s in &mine {
                let Some(i) = locate(rid, s.time, 0) else { continue };
                out[i].shots += 1;
                let e = tallies[i]
                    .entry(weapon_of(s).unwrap_or_else(|| "Unknown".into()))
                    .or_default();
                e.0 += 1;
                if s.hit {
                    out[i].hits += 1;
                    e.1 += 1;
                }
            }
            // Same crediting rule as `record_kill`: when anyone hit, only the
            // hitters get the kill.
            let any_hit = dead.shots.iter().any(|s| s.hit);
            let credited = mine.iter().find(|s| s.hit).or_else(|| {
                if any_hit {
                    None
                } else {
                    mine.first()
                }
            });
            let Some(&shot) = credited else { continue };
            let Some(i) = locate(rid, shot.time, 0) else { continue };
            let air = self.victim_is_air(rid, &dead.victim)?;
            if air {
                out[i].air_kills += 1;
            } else {
                out[i].ground_kills += 1;
            }
            let weapon = weapon_of(shot);
            tallies[i]
                .entry(weapon.clone().unwrap_or_else(|| "Unknown".into()))
                .or_default()
                .2 += 1;
            let victim_ucid = dead.victim.ucid().copied();
            out[i].kills.push(SortieKill {
                time: dead.time,
                victim_ucid: victim_ucid.map(|u| u.to_string()),
                victim_name: victim_ucid.and_then(|u| self.pilot_name(&u)),
                victim_side: side_name(&dead.victim),
                target_type: shot.target_typ.to_string(),
                weapon,
                air,
            });
        }

        // Deaths. `kill_seen` is keyed by victim, so this is a prefix scan per
        // round rather than a walk of the whole kills tree. A death with no
        // stored kill record had no shooter at all (crash, collision).
        let me = EnId::Player(*ucid);
        let rounds: std::collections::BTreeSet<RoundId> =
            out.iter().map(|o| o.round_id).collect();
        for rid in rounds {
            for r in self.kill_seen.scan_prefix(&(rid, me))? {
                let ((_, _, ms), kid) = r?;
                let Some(time) = DateTime::<Utc>::from_timestamp_millis(ms) else {
                    continue;
                };
                let Some(i) = locate(rid, time, DEATH_GRACE_SECS) else { continue };
                if out[i].death.is_some() {
                    continue;
                }
                let mut dead = None;
                for enid in self.shared_kills.get(&kid)?.unwrap_or_default() {
                    if let Some(d) = self.kills.get(&(enid, rid, kid))? {
                        dead = Some(d);
                        break;
                    }
                }
                let shot = dead.as_ref().and_then(|d| {
                    d.shots.iter().find(|s| s.hit).or_else(|| d.shots.first())
                });
                let killer_ucid = shot.and_then(|s| s.shooter.ucid().copied());
                let by_self = killer_ucid.as_ref() == Some(ucid);
                let teamkill = !by_self
                    && dead
                        .as_ref()
                        .zip(shot)
                        .is_some_and(|(d, s)| s.shooter.side() == d.victim.side());
                let o = &mut out[i];
                o.outcome = if shot.is_some() && !by_self { "killed" } else { "lost" };
                if o.land.is_none() {
                    o.duration_secs = (time - o.takeoff).num_seconds().max(0);
                }
                o.death = Some(SortieDeath {
                    time,
                    killer_ucid: killer_ucid.map(|u| u.to_string()),
                    killer_name: killer_ucid.and_then(|u| self.pilot_name(&u)),
                    killer_side: shot.map(|s| side_name(&s.shooter)),
                    killer_type: shot
                        .and_then(|s| s.shooter_typ.as_ref().map(|t| t.to_string())),
                    weapon: shot.and_then(weapon_of),
                    teamkill,
                });
            }
        }

        // Logistics flown on the sortie.
        for (rid, rec) in self.pilot_deploys_for(ucid)? {
            let Some(i) = locate(rid, rec.time, DEPLOY_GRACE_SECS) else { continue };
            out[i].deploys.push(SortieDeploy {
                time: rec.time,
                deployable: rec.deployable,
                method: rec.method,
            });
        }

        for (o, tally) in out.iter_mut().zip(tallies) {
            o.kills.sort_by_key(|a| a.time);
            o.deploys.sort_by_key(|a| a.time);
            o.weapons = tally
                .into_iter()
                .map(|(weapon, (shots, hits, kills))| SortieWeapon {
                    weapon,
                    shots,
                    hits,
                    kills,
                })
                .collect();
            o.weapons.sort_by(|a, b| b.kills.cmp(&a.kills).then(b.shots.cmp(&a.shots)));
        }
        Ok(out)
    }

    /// Rows in the trees `docs/plans/postgres-history.md` would copy. Walks
    /// each one (sled keeps no count), so not for a request.
    pub(crate) fn history_row_counts(&self) -> Vec<(&'static str, usize)> {
        vec![
            ("rounds", self.round.len()),
            ("kills", self.kills.len()),
            ("sorties", self.pilots.sortie.len()),
            ("captures", self.captures.len()),
            ("deploys", self.deploys.len()),
            ("pilot_rounds", self.pilots.aggregates.len()),
            ("pilots", self.pilots.pilots.len()),
            ("combat_log", self.combat_log.len()),
            ("dcs_kills", self.dcs_kills.len()),
        ]
    }

    pub(crate) fn recent_kills(&self, round: RoundId, limit: usize) -> Result<Vec<Dead>> {
        // The kills tree is keyed (killer EnId, round, KillId), so iterating it
        // (even reversed) orders by *killer*, not time -- a naive `.rev().take(n)`
        // returns only AI-made kills (EnId::Unit sorts after EnId::Player) and
        // never reaches player kills once the cap is hit. Collect the whole
        // round, dedupe multi-shooter kills by KillId, then sort by time.
        let mut seen: std::collections::HashSet<KillId> =
            std::collections::HashSet::new();
        let mut kills = Vec::new();
        let mut timer = ScanTimer::start("recent_kills");
        for r in self.kills.iter() {
            timer.row();
            let ((_, rid, kid), dead) = r?;
            if rid == round && seen.insert(kid) {
                kills.push(dead);
            }
        }
        drop(timer);
        kills.sort_by_key(|a| std::cmp::Reverse(a.time));
        kills.truncate(limit);
        Ok(kills)
    }

    /// Same classification record_kill uses for air_kills vs ground_kills:
    /// a player death always counts as air (players are always in aircraft),
    /// an AI death counts as air only if the unit is tagged Aircraft or
    /// Helicopter. Exposed separately so API consumers (e.g. the Discord
    /// kill-streak/achievement poller) can filter on the same definition
    /// instead of guessing from the raw DCS unit-type string.
    /// When a round opened, so "day N of the campaign" can be counted. The
    /// round tree is keyed by scenario as well as id, so this is a scan.
    pub(crate) fn round_start(&self, round: RoundId) -> Option<DateTime<Utc>> {
        for r in self.round.iter() {
            let Ok(((_scenario, rid), rd)) = r else { continue };
            if rid == round {
                return Some(rd.start);
            }
        }
        None
    }

    /// The tags the dead unit carried, for classifying a loss.
    ///
    /// The engine's own tags beat guessing from the DCS type string: a
    /// `Strela-1 9P31` is `SAM` here whatever its name looks like. Players are
    /// always in aircraft and carry no unit record, so they come back `None`
    /// and the caller falls back to the airframe type.
    pub(crate) fn victim_tags(&self, round: RoundId, victim: &Who) -> Option<UnitTags> {
        match victim {
            Who::Player { .. } => None,
            Who::AI { uid, .. } => {
                self.units.get(&(round, EnId::Unit(*uid))).ok().flatten().map(|u| u.tags)
            }
        }
    }

    pub(crate) fn victim_is_air(&self, round: RoundId, victim: &Who) -> Result<bool> {
        Ok(match victim {
            Who::Player { .. } => true,
            Who::AI { uid, .. } => {
                let tags = self
                    .units
                    .get(&(round, EnId::Unit(*uid)))?
                    .map(|u| u.tags)
                    .unwrap_or_default();
                tags.contains(UnitTag::Aircraft) || tags.contains(UnitTag::Helicopter)
            }
        })
    }

    /// The newest `seq` entry for `sortie` that belongs to `inst`.
    ///
    /// Two DCS instances fronted by the same bfdb can legitimately run missions
    /// with the same Sortie name, and `seq`/`round` are keyed by scenario name
    /// alone -- so a bare `scan_prefix(sortie).next_back()` would happily hand
    /// instance A the other server's round and then "end the stale open round"
    /// out from under it. Walking back to the newest entry tagged with our own
    /// instance keeps them apart without changing any stored key.
    fn last_seq_for(
        &self,
        inst: &InstanceState,
        sortie: &Scenario,
    ) -> Result<Option<(RoundId, DateTime<Utc>)>> {
        for r in self.seq.scan_prefix(sortie)?.rev() {
            let ((_, round), seq) = r?;
            if self.round_instance_of(round) == inst.id {
                return Ok(Some((round, seq)));
            }
        }
        Ok(None)
    }

    fn add_stat(
        &self,
        inst: &InstanceState,
        ctx: &mut StatCtx,
        time: DateTime<Utc>,
        stat: Stat,
    ) -> Result<()> {
        // For /api/health and /api/metrics: how far behind the engine the
        // stats picture is. The stat's own time, plus when we read it.
        if let Ok(mut g) = inst.last_stat.lock() {
            *g = Some((time, Utc::now()));
        }
        if let Some(ctx) = &ctx.0 {
            if time <= ctx.seq {
                return Ok(());
            }
        }
        if let Stat::NewRound { sortie } = &stat {
            ctx.0 = None; // reset on session restart so we re-attach or create a new round
            info!("[{}] processing NewRound sortie={sortie:?}", inst.id);
            match self.last_seq_for(inst, sortie)? {
                None => {
                    info!("NewRound: no existing seq, creating new round");
                    return self.new_round(inst, ctx, time, sortie.clone(), time);
                }
                Some((round, _seq)) => match self.round.get(&(sortie.clone(), round))? {
                    Some(r) if r.end.is_none() => {
                        info!("NewRound: ending stale open round {round:?}, creating new round");
                        let key = (sortie.clone(), round);
                        let mut stale = r;
                        stale.end = Some(time);
                        let _ = self.round.insert(&key, &stale)?;
                        return self.new_round(inst, ctx, time, sortie.clone(), time);
                    }
                    Some(_) => {
                        info!("NewRound: existing round is ended, creating new round");
                        return self.new_round(inst, ctx, time, sortie.clone(), time);
                    }
                    None => {
                        info!("NewRound: seq entry exists but round missing, creating new round");
                        return self.new_round(inst, ctx, time, sortie.clone(), time);
                    }
                },
            }
        }
        // If we see a SessionStart but have no round context, auto-create a round.
        // This happens when reading archives where the NewRound is in a locked/missing file.
        // Only do this when a real sortie can be derived from netidx_base --
        // new_round() unconditionally overwrites the *live* current_sortie
        // (used for real-time engine log/RPC subscriptions) as a side effect,
        // so fabricating a placeholder name here would silently redirect
        // live subscriptions onto a sortie that doesn't exist. Without a real
        // sortie, just skip: the caller below already handles "no round
        // context yet" by dropping the stat gracefully.
        if let Stat::SessionStart { cfg, .. } = &stat {
            if ctx.0.is_none() {
                // Prefer the real sortie already primed from the open round in
                // our DB (see the "resuming with active round" prime at startup).
                // `netidx_base` is the BASE, not `base/sortie` -- its last path
                // segment (e.g. "campaign" from "/local/fowl/campaign") is NOT a
                // sortie, and new_round() would clobber the live current_sortie
                // with it, silently redirecting RPC/log subscriptions to a path
                // that doesn't exist. Only fall back to that guess with nothing.
                let sortie = inst.current_sortie.lock().unwrap().clone().or_else(|| {
                    cfg.netidx_base.as_ref().map(|p| {
                        let s = format!("{p}");
                        String::from(s.rsplit('/').next().unwrap_or("unknown"))
                    })
                });
                match sortie {
                    Some(sortie) => {
                        // Reattach to the sortie's existing open round if there is
                        // one, instead of spawning a duplicate. A second round id
                        // fragments stats -- deploys/kills/health land in a round
                        // the dashboard never queries.
                        let open =
                            self.last_seq_for(inst, &sortie)?.and_then(|(round, seq)| {
                                match self.round.get(&(sortie.clone(), round)) {
                                    Ok(Some(r)) if r.end.is_none() => Some((round, seq)),
                                    _ => None,
                                }
                            });
                        match open {
                            Some((round, seq)) => {
                                info!(
                                    "[{}] SessionStart: reattaching to open round {round:?} for sortie {sortie:?}",
                                    inst.id
                                );
                                *inst.current_sortie.lock().unwrap() =
                                    Some(sortie.clone());
                                ctx.0 = Some(StatCtxInner {
                                    public: inst.cfg.counts_toward_totals(),
                                    sortie,
                                    round,
                                    seq,
                                });
                            }
                            None => {
                                info!(
                                    "[{}] auto-creating round from SessionStart, sortie={sortie:?}",
                                    inst.id
                                );
                                self.new_round(inst, ctx, time, sortie, time)?;
                            }
                        }
                    }
                    None => {
                        warn!("SessionStart with no round context and no sortie to derive -- skipping instead of fabricating a placeholder round");
                    }
                }
            }
        }
        if let Stat::RoundEnd { winner } = &stat {
            return self.round_end(ctx, time, *winner);
        }
        let ctx = match ctx.get_mut() {
            Ok(c) => c,
            Err(_) => return Ok(()), // no NewRound seen yet, skip
        };
        match stat {
            Stat::NewRound { .. } | Stat::RoundEnd { .. } => unreachable!(),
            Stat::SessionStart { stop, cfg } => {
                self.put_engine_session(
                    &(ctx.round, time),
                    &Session { cfg: (*cfg).clone(), stop_time: stop, end: None },
                )?;
                // A fresh engine session means no DCS client can possibly be
                // connected yet (they haven't done onPlayerTryConnect this
                // process). Clear any "connected" left over from a previous
                // run that ended without a clean Disconnect for every pilot
                // (crash, kill -9, abrupt DCS server shutdown) -- otherwise
                // the dashboard shows players online forever after a restart.
                let stale: Vec<Ucid> = self
                    .pilots
                    .round_info
                    .iter()
                    .filter_map(|r| r.ok())
                    .filter(|((_, rid), ri)| *rid == ctx.round && ri.connected.is_some())
                    .map(|((ucid, _), _)| ucid)
                    .collect();
                info!(
                    "SessionStart: clearing {} stale connected flag(s) in round {:?}",
                    stale.len(),
                    ctx.round
                );
                for ucid in stale {
                    self.pilots.with_pilot_round_info(ucid, ctx.round, |ri| {
                        ri.connected = None
                    })?;
                }
            }
            Stat::SessionEnd { api_perf, perf, frame } => {
                // The round's newest session by start time -- not the last
                // key, which can be an older one (see session_keys_by_time).
                let newest = self.session_keys_by_time(Some(ctx.round))?.pop();
                let current = match newest {
                    Some(k) => self.get_engine_session(&k)?.map(|s| (k, s)),
                    None => None,
                };
                match current {
                    None => bail!("no session for {} is in progress", ctx.sortie),
                    Some((k, mut session)) => {
                        session.end =
                            Some(SessionEnd { api: api_perf, engine: perf, frame, time });
                        self.put_engine_session(&k, &session)?;
                    }
                }
            }
            Stat::Objective { name, id, pos, owner, kind } => {
                // bflib re-emits Stat::Objective for every objective on a mission
                // reload. If we already have this objective in the current round,
                // keep its health/logi/supply/fuel rather than resetting to 100 --
                // a fresh ObjectiveHealth only follows when those values change,
                // so clobbering here left the tactical map stuck at 100%.
                let prev = self.objectives.get(&(ctx.round, id))?;
                let (health, logi, supply, fuel, last_change) = match &prev {
                    Some(o) => (o.health, o.logi, o.supply, o.fuel, o.last_change),
                    None => (100, 100, 100, 100, time),
                };
                self.objectives.insert(
                    &(ctx.round, id),
                    &Objective {
                        name,
                        pos,
                        kind,
                        owner,
                        by: None,
                        last_change,
                        health,
                        logi,
                        supply,
                        fuel,
                    },
                )?;
            }
            Stat::ObjectiveDestroyed { id } => {
                self.objectives.remove(&(ctx.round, id))?;
            }
            Stat::ObjectiveHealth { id, last_change, health, logi } => {
                self.with_objective((ctx.round, id), |o| {
                    o.last_change = last_change;
                    o.health = health;
                    o.logi = logi
                })?;
            }
            Stat::ObjectiveSupply { id, supply, fuel } => {
                self.with_objective((ctx.round, id), |o| {
                    o.supply = supply;
                    o.fuel = fuel
                })?;
            }
            Stat::Capture { id, mut by, side } => {
                // AI troops carry the all-zero "no player" ucid; a capture
                // they made is credited to nobody.
                by.retain(|u| *u != Ucid::default());
                let objective_name = self
                    .objectives
                    .get(&(ctx.round, id))?
                    .map(|o| o.name.to_string())
                    .unwrap_or_else(|| format!("{:?}", id));
                self.with_objective((ctx.round, id), |o| o.owner = side)?;
                // Track capture count per objective
                let cap_key = (ctx.round, id);
                let prev = self.objective_captures.get(&cap_key)?.unwrap_or(0);
                self.objective_captures.insert(&cap_key, &(prev + 1))?;
                // Record the event itself (who/what/when) -- objective_captures
                // above is just a running total with no attribution or timeline.
                let cid = CaptureId::new(&self.db)?;
                self.captures.insert(
                    &(ctx.round, cid),
                    &CaptureRecord { time, objective_name, side, by: by.clone() },
                )?;
                for ucid in by {
                    self.pilots.with_pilot_and_aggregates(
                        ucid,
                        ctx.round,
                        ctx.public,
                        |pilot| pilot.total.captures += 1,
                        |agg| agg.captures += 1,
                    )?;
                    if ctx.public {
                        self.award_xp(ucid, XpEvent::Capture, time)?;
                    }
                }
            }
            Stat::Repair { id: _, by } => {
                self.pilots.with_pilot_and_aggregates(
                    by,
                    ctx.round,
                    ctx.public,
                    |pilot| pilot.total.repairs += 1,
                    |agg| agg.repairs += 1,
                )?;
                if ctx.public {
                    self.award_xp(by, XpEvent::Repair, time)?;
                }
            }
            Stat::SupplyTransfer { from: _, to: _, by } => {
                self.pilots.with_pilot_and_aggregates(
                    by,
                    ctx.round,
                    ctx.public,
                    |pilot| pilot.total.supply_transfers += 1,
                    |agg| agg.supply_transfers += 1,
                )?;
                if ctx.public {
                    self.award_xp(by, XpEvent::Supply, time)?;
                }
            }
            Stat::EquipmentInventory { id, item, amount } => {
                self.equipment
                    .fetch_and_update(&(ctx.round, id, item), |_| Some(amount))?;
            }
            Stat::LiquidInventory { id, item, amount } => {
                self.liquids
                    .fetch_and_update(&(ctx.round, id, item), |_| Some(amount))?;
            }
            Stat::Action { by, gid, action } => {
                self.pilots.with_pilot_and_aggregates(
                    by,
                    ctx.round,
                    ctx.public,
                    |p| p.total.actions += 1,
                    |a| a.actions += 1,
                )?;
                if let Some(gid) = gid {
                    // Same race as DeployTroop below: the group row only exists
                    // once Stat::Unit reports the spawned units, and an action
                    // that spawns a group is logged before they appear. Tag it
                    // if it is there, but never throw away the whole stat --
                    // the pilot's action count above has already landed.
                    if let Err(e) = self.with_group((ctx.round, gid), |group| {
                        group.kind = GroupKind::Action { by, name: action.clone() }
                    }) {
                        debug!("Action: group {gid:?} not tracked yet ({e})");
                    }
                }
            }
            Stat::DeployTroop { by, troop, gid } => {
                self.pilots.with_pilot_and_aggregates(
                    by,
                    ctx.round,
                    ctx.public,
                    |p| p.total.troops += 1,
                    |a| a.troops += 1,
                )?;
                if ctx.public {
                    self.award_xp(by, XpEvent::Troops, time)?;
                }
                // The group row is created later (from Stat::Unit once the units
                // actually spawn in DCS -- the deploy is queued), so tag it if
                // present but never fail the whole stat over a missing row.
                if let Err(e) = self.with_group((ctx.round, gid), |group| {
                    group.kind = GroupKind::Troop { by, name: troop.clone() }
                }) {
                    debug!("DeployTroop: group {gid:?} not tracked yet ({e})");
                }
            }
            Stat::DeployGroup { by, gid, deployable, aircraft, method } => {
                // Idempotency guard -- see `deploy_seen`. One deployed group =
                // one (round, gid). A redelivered `Stat::DeployGroup` bails here
                // before bumping the counter or minting a second DeployId.
                if self.deploy_seen.get(&(ctx.round, gid))?.is_some() {
                    return Ok(());
                }
                self.pilots.with_pilot_and_aggregates(
                    by,
                    ctx.round,
                    ctx.public,
                    |p| p.total.deploys += 1,
                    |a| a.deploys += 1,
                )?;
                if ctx.public {
                    self.award_xp(by, XpEvent::Deploy, time)?;
                }
                // See DeployTroop above -- the group row may not exist yet.
                // Recording the deploy (counter + log) must not depend on it.
                if let Err(e) = self.with_group((ctx.round, gid), |group| {
                    group.kind = GroupKind::Deployed { by, name: deployable.clone() }
                }) {
                    debug!("DeployGroup: group {gid:?} not tracked yet ({e})");
                }
                let did = DeployId::new(&self.db)?;
                self.deploy_seen.insert(&(ctx.round, gid), &did)?;
                self.deploys.insert(
                    &(by, ctx.round, did),
                    &DeployRecord {
                        time,
                        by,
                        deployable: deployable.to_string(),
                        aircraft: aircraft.map(|a| a.to_string()),
                        method: method.map(|m| m.to_string()),
                    },
                )?;
            }
            Stat::DeployFarp { by, oid, deployable: _ } => {
                self.pilots.with_pilot_and_aggregates(
                    by,
                    ctx.round,
                    ctx.public,
                    |p| p.total.farps += 1,
                    |a| a.farps += 1,
                )?;
                if ctx.public {
                    self.award_xp(by, XpEvent::Farp, time)?;
                }
                self.with_objective((ctx.round, oid), |o| o.by = Some(by))?;
            }
            Stat::Register { name, id, side, initial_points } => {
                self.pilots.saw_pilot(id, name)?;
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| {
                    ri.side = (time, side);
                    ri.points = initial_points;
                })?;
            }
            Stat::Sideswitch { id, side } => {
                self.pilots
                    .with_pilot_round_info(id, ctx.round, |ri| ri.side = (time, side))?;
            }
            Stat::Connect { id, addr, name } => {
                self.pilots.saw_pilot(id, name)?;
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| {
                    ri.connected = Some((time, addr.clone()))
                })?;
            }
            Stat::Disconnect { id } => {
                self.pilots
                    .with_pilot_round_info(id, ctx.round, |ri| ri.connected = None)?;
            }
            Stat::Slot { id, slot, typ } => {
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| {
                    ri.slot = Some(Slot {
                        time,
                        id: slot,
                        vehicle: typ.as_ref().map(|u| u.typ.clone()),
                        sortie: None,
                    })
                })?;
            }
            Stat::Deslot { id } => {
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| ri.slot = None)?;
                self.units.remove(&(ctx.round, EnId::Player(id)))?;
            }
            Stat::Unit { id, gid, owner, typ, pos } => {
                self.units.fetch_and_update(&(ctx.round, id), |_| {
                    Some(Unit {
                        dead: false,
                        group: gid,
                        owner,
                        typ: typ.typ.clone(),
                        tags: typ.tags,
                        pos,
                    })
                })?;
                if let Some(gid) = gid {
                    self.groups.fetch_and_update(&(ctx.round, gid), |g| {
                        let mut g = g.unwrap_or_default();
                        g.owner = owner;
                        if !g.units.contains(&id) {
                            g.units.push(id);
                        }
                        Some(g)
                    })?;
                }
            }
            Stat::Position { id, pos } => {
                self.with_unit((ctx.round, id), |u| u.pos = pos)?;
            }
            Stat::GroupDeleted { id } => {
                if let Some(group) = self.groups.remove(&(ctx.round, id))? {
                    for uid in group.units {
                        self.units.remove(&(ctx.round, uid))?;
                    }
                }
            }
            Stat::Detected { id, detected, source } => {
                self.detected.update_and_fetch(&(ctx.round, id), |d| {
                    let mut d = d.unwrap_or_default();
                    if detected {
                        d.insert(source);
                    } else {
                        d.remove(source);
                    }
                    if d.is_empty() {
                        None
                    } else {
                        Some(d)
                    }
                })?;
            }
            Stat::Takeoff { id } => {
                // Idempotency guard -- see `sortie_seen`. `Stat::Takeoff` carries
                // no timestamp of its own, so a redelivery replays with the same
                // `time` (the archive batch stamp); (round, pilot, takeoff millis)
                // is a stable content key. Bail before minting a second SortieId.
                let dedup_key = (ctx.round, id, time.timestamp_millis());
                if self.sortie_seen.get(&dedup_key)?.is_some() {
                    return Ok(());
                }
                let sid = SortieId::new(&self.db)?;
                let mut vehicle = None;
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| {
                    if let Some(sl) = ri.slot.as_mut() {
                        sl.sortie = Some(sid);
                        vehicle = sl.vehicle.clone()
                    }
                })?;
                let vehicle =
                    vehicle.ok_or_else(|| anyhow!("{id} takeoff without slotting"))?;
                // Only commit the dedup key once the sortie is definitely going
                // to be recorded -- a "takeoff without slotting" bail above may
                // just be a replay running ahead of its `Stat::Slot`, and must
                // stay retryable.
                self.sortie_seen.insert(&dedup_key, &sid)?;
                // Track sortie count per aircraft type
                let ac_key = (ctx.round, vehicle.to_string());
                let (prev_cnt, prev_hrs) =
                    self.aircraft_sorties.get(&ac_key)?.unwrap_or((0, 0.0));
                self.aircraft_sorties.insert(&ac_key, &(prev_cnt + 1, prev_hrs))?;
                self.pilots.sortie.insert(
                    &(id, ctx.round, sid),
                    &Sortie { takeoff: time, land: None, vehicle },
                )?;
            }
            Stat::Land { id } => {
                let mut sid: Option<SortieId> = None;
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| {
                    if let Some(sl) = ri.slot.as_mut() {
                        sid = sl.sortie.take();
                    }
                })?;
                // No sortie parked in the slot: either a genuinely orphaned
                // landing, or -- now that `Stat::Takeoff` is deduped -- a
                // redelivered `Stat::Land` whose real partner already consumed
                // the slot. Neither is actionable and neither should credit
                // hours, so drop it quietly rather than failing the stat.
                let Some(sid) = sid else {
                    debug!(
                        "{id} landed with no active sortie -- orphan or replay, ignoring"
                    );
                    return Ok(());
                };
                // Belt and braces: if the parked sortie is somehow already
                // landed, a redelivery is in play -- don't credit hours twice.
                if self
                    .pilots
                    .sortie
                    .get(&(id, ctx.round, sid))?
                    .is_some_and(|s| s.land.is_some())
                {
                    return Ok(());
                }
                // Add flight hours to aircraft sortie totals
                let mut vehicle_str: Option<std::string::String> = None;
                self.pilots.with_sortie((id, ctx.round, sid), |s| {
                    s.land = Some(time);
                    vehicle_str = Some(s.vehicle.to_string());
                })?;
                if let Some(v) = vehicle_str {
                    let hours = (time
                        - self
                            .pilots
                            .sortie
                            .get(&(id, ctx.round, sid))?
                            .map(|s| s.takeoff)
                            .unwrap_or(time))
                    .num_seconds() as f32
                        / 3600.0;
                    let ac_key = (ctx.round, v);
                    let (cnt, prev_hrs) =
                        self.aircraft_sorties.get(&ac_key)?.unwrap_or((0, 0.0));
                    self.aircraft_sorties.insert(&ac_key, &(cnt, prev_hrs + hours))?;
                    // Also credit hours to pilot total and per-round aggregates
                    self.pilots.with_pilot_and_aggregates(
                        id,
                        ctx.round,
                        ctx.public,
                        |p| p.total.hours += hours,
                        |a| a.hours += hours,
                    )?;
                }
            }
            Stat::Life { id, lives } => {
                self.pilots.with_pilot_round_info(id, ctx.round, |ri| {
                    ri.lives.clear();
                    ri.lives
                        .extend(lives.into_iter().map(|(lt, (dt, n))| (*lt, *dt, *n)));
                })?;
            }
            Stat::Kill(dead) => self.record_kill(ctx, dead)?,
            Stat::Points { id, points, reason: _ } => {
                self.pilots
                    .with_pilot_round_info(id, ctx.round, |ri| ri.points += points)?;
            }
            Stat::PointsTransfer { from, to, points } => {
                self.pilots.with_pilot_round_info(from, ctx.round, |ri| {
                    ri.points -= points as i32
                })?;
                self.pilots.with_pilot_and_aggregates(
                    from,
                    ctx.round,
                    ctx.public,
                    |p| p.total.donated_points += points,
                    |a| a.donated_points += points,
                )?;
                self.pilots.with_pilot_round_info(to, ctx.round, |ri| {
                    ri.points += points as i32
                })?;
            }
            Stat::Bind { id, token } => {
                let token = Uuid::from_str(&token)?;
                let mut remove = None;
                self.pilots.with_pilot(id, |p| {
                    if p.token.is_full() {
                        remove = p.token.pop_at(0);
                    }
                    p.token.push(token)
                })?;
                self.pilots.by_token.insert(&token, &id)?;
                if let Some(token) = remove {
                    self.pilots.by_token.remove(&token)?;
                }
            }
            Stat::PointsTransferToObjective { from: _, to: _, points: _ } => {
                // Not currently tracked in database
            }
            Stat::Weather {
                temp_c,
                wind_speed_kts,
                wind_from_deg,
                cloud_base_m,
                qnh_hpa,
                cloud_density,
                visibility_m,
            } => {
                if let Ok(mut w) = inst.latest_weather.write() {
                    *w = Some(WeatherSnapshot {
                        temp_c,
                        wind_speed_kts,
                        wind_from_deg,
                        cloud_base_m,
                        qnh_hpa,
                        cloud_density,
                        visibility_m,
                    });
                }
            }
            Stat::CombatLog { side, kind, text, pos, formation } => {
                let key =
                    combat_log_key(ctx.round, time.timestamp_nanos_opt().unwrap_or(0));
                let line = CombatLogLine {
                    at: time.timestamp(),
                    side: format!("{side:?}"),
                    kind: kind.to_string(),
                    text: text.to_string(),
                    pos,
                    formation,
                };
                self.combat_log.insert(&key, &serde_json::to_string(&line)?)?;
            }
            Stat::WarWill(w) => {
                self.war_will.insert(&ctx.round, &serde_json::to_string(&w)?)?;
            }
            Stat::StoryEvent(e) => {
                let mut all = self.story_events(ctx.round).unwrap_or_default();
                // The same firing read twice (an archive replay) is kept once.
                if !all.iter().any(|o| o.id == e.id && o.time == e.time) {
                    all.push(e);
                    all.sort_by_key(|e| e.time);
                    self.story.insert(&ctx.round, &serde_json::to_string(&all)?)?;
                }
            }
            Stat::AirOrderOfBattle(o) => {
                self.air_oob.insert(&ctx.round, &serde_json::to_string(&o)?)?;
            }
            Stat::PilotXp { id, xp, reason: _ } => {
                if ctx.public {
                    self.award_xp(id, XpEvent::Bonus(xp), time)?;
                }
            }
            Stat::ConvoyDestroyed { .. }
            | Stat::CampaignEvent { .. }
            | Stat::AirRouteDelivered { .. }
            | Stat::AirRouteDestroyed { .. }
            | Stat::SeaRouteDelivered { .. }
            | Stat::SeaRouteDestroyed { .. }
            | Stat::GciPicture(_) => {
                // Future: track in dedicated tables
            }
        };
        self.seq.insert(&(ctx.sortie.clone(), ctx.round), &time)?;
        ctx.seq = time;
        Ok(())
    }

    // ── Auth session methods ─────────────────────────────────────────

    pub(crate) fn create_session(&self, id: Uuid, data: SessionData) -> Result<()> {
        self.auth_sessions.insert(&session_key(id), &data)?;
        Ok(())
    }

    pub(crate) fn get_session(&self, id: Uuid) -> Result<Option<SessionData>> {
        let k = session_key(id);
        match self.auth_sessions.get(&k)? {
            None => Ok(None),
            Some(s) if s.expires < Utc::now() => {
                let _ = self.auth_sessions.delete(&k);
                Ok(None)
            }
            Some(s) => Ok(Some(s)),
        }
    }

    pub(crate) fn delete_session(&self, id: Uuid) -> Result<()> {
        self.auth_sessions.delete(&session_key(id))?;
        Ok(())
    }

    pub(crate) fn store_oauth_state(
        &self,
        state: Uuid,
        return_to: Option<std::string::String>,
    ) -> Result<()> {
        let expires = Utc::now() + chrono::Duration::minutes(10);
        self.auth_states.insert(&state, &OAuthState { expires, return_to })?;
        Ok(())
    }

    /// Consumes the one-time state, returning the stored `return_to` (which
    /// may itself be `None`, if the login started without one) if it was
    /// valid and unexpired -- outer `None` means reject the callback outright.
    pub(crate) fn take_oauth_state(
        &self,
        state: Uuid,
    ) -> Result<Option<Option<std::string::String>>> {
        match self.auth_states.remove(&state)? {
            None => Ok(None),
            Some(s) if s.expires > Utc::now() => Ok(Some(s.return_to)),
            Some(_) => Ok(None),
        }
    }

    /// Every unexpired session. The data only: their ids are not stored.
    pub(crate) fn list_sessions(&self) -> Result<Vec<SessionData>> {
        let now = Utc::now();
        let mut out = Vec::new();
        for item in self.auth_sessions.iter() {
            let (_, data) = item?;
            if data.expires > now {
                out.push(data);
            }
        }
        Ok(out)
    }

    /// Drop expired auth sessions and OAuth login states. Both used to be
    /// removed only when that exact id was looked up again, so every abandoned
    /// login and every session nobody came back to stayed on disk forever.
    /// Rows that no longer decode are dropped too: nothing can ever read them.
    pub(crate) fn sweep_auth(&self) -> Result<(usize, usize)> {
        let now = Utc::now();
        let mut dead_sessions = Vec::new();
        for k in self.auth_sessions.iter().keys_only() {
            let Ok(k) = k else { continue };
            match self.auth_sessions.get(&k) {
                Ok(Some(s)) if s.expires > now => (),
                Ok(None) => (),
                _ => dead_sessions.push(k),
            }
        }
        let mut dead_states = Vec::new();
        for k in self.auth_states.iter().keys_only() {
            let Ok(k) = k else { continue };
            match self.auth_states.get(&k) {
                Ok(Some(s)) if s.expires > now => (),
                Ok(None) => (),
                _ => dead_states.push(k),
            }
        }
        for k in &dead_sessions {
            self.auth_sessions.delete(k)?;
        }
        for k in &dead_states {
            self.auth_states.remove(k)?;
        }
        Ok((dead_sessions.len(), dead_states.len()))
    }

    /// End sessions: every session (`discord_id == None`) or every session of
    /// one Discord user / local account. Returns how many were removed.
    pub(crate) fn revoke_sessions(&self, discord_id: Option<&str>) -> Result<usize> {
        let mut dead = Vec::new();
        for r in self.auth_sessions.iter() {
            let Ok((id, s)) = r else { continue };
            if discord_id.is_none_or(|d| s.discord_id == d) {
                dead.push(id);
            }
        }
        for id in &dead {
            self.auth_sessions.delete(id)?;
        }
        Ok(dead.len())
    }

    // ── Admin audit log ──────────────────────────────────────────────

    pub(crate) fn audit_put(&self, e: &AuditEntry) -> Result<()> {
        self.admin_audit
            .insert(&(e.at.timestamp_micros(), Uuid::new_v4().as_u128() as u32), e)?;
        Ok(())
    }

    /// Up to `limit` entries older than `before` (all of them without it),
    /// newest first.
    pub(crate) fn audit_list(
        &self,
        limit: usize,
        before: Option<DateTime<Utc>>,
    ) -> Result<Vec<AuditEntry>> {
        let end = before.map_or(i64::MAX, |b| b.timestamp_micros());
        let mut out = Vec::new();
        for r in self.admin_audit.range(..(end, 0u32))?.rev() {
            let (_, e) = r?;
            out.push(e);
            if out.len() >= limit {
                break;
            }
        }
        Ok(out)
    }

    /// Trim the audit log to `AUDIT_KEEP` rows. Returns how many went.
    pub(crate) fn audit_prune(&self) -> Result<usize> {
        let n = self.admin_audit.len();
        if n <= AUDIT_KEEP {
            return Ok(0);
        }
        let old: Vec<(i64, u32)> = self
            .admin_audit
            .iter()
            .keys_only()
            .take(n - AUDIT_KEEP)
            .filter_map(|k| k.ok())
            .collect();
        for k in &old {
            self.admin_audit.delete(k)?;
        }
        Ok(old.len())
    }

    /// How many OAuth login states are outstanding -- the per-IP limit on
    /// `/api/auth/login` keeps one client from filling the tree, this keeps
    /// all of them together from doing so.
    pub(crate) fn oauth_state_count(&self) -> usize {
        self.auth_states.len()
    }

    // ── Trail point methods ──────────────────────────────────────────

    /// Delete trail points older than `cutoff` (unix seconds). The API only
    /// serves the last half hour, but nothing ever removed a point, so the tree
    /// grew by one row per unit every ten seconds for the life of the DB.
    /// Keys only: the key carries the timestamp.
    pub(crate) fn prune_trail_points(&self, cutoff: i64) -> Result<usize> {
        let old: Vec<(RoundId, std::string::String, i64)> = self
            .trail_points
            .iter()
            .keys_only()
            .filter_map(|k| k.ok())
            .filter(|(_, _, ts)| *ts < cutoff)
            .collect();
        for k in &old {
            self.trail_points.remove(k)?;
        }
        Ok(old.len())
    }

    pub(crate) fn append_trail_point(
        &self,
        round_id: RoundId,
        unit_id: &str,
        ts: i64,
        lat: f64,
        lon: f64,
        alt: f64,
        hdg: f64,
    ) -> Result<()> {
        self.trail_points
            .insert(&(round_id, unit_id.to_owned(), ts), &(lat, lon, alt, hdg))?;
        Ok(())
    }

    pub(crate) fn get_trail_points(&self, round_id: RoundId) -> Result<Vec<TrailPoint>> {
        // Keep last 30 minutes of trail history
        let cutoff = Utc::now().timestamp() - 1800;
        let mut points = Vec::new();
        for item in
            self.trail_points.range((round_id, std::string::String::new(), cutoff)..)?
        {
            let ((rid, unit_id, ts), (lat, lon, alt, hdg)) = item?;
            if rid != round_id {
                break;
            }
            if ts >= cutoff {
                points.push(TrailPoint { unit_id, lat, lon, alt, hdg, ts });
            }
        }
        Ok(points)
    }

    /// Clear only the `session` tree (per-round Cfg snapshot + perf history),
    /// leaving rounds/kills/objectives/pilots untouched. Use this to recover
    /// from old `Session` records that predate a bincode-incompatible change
    /// to `Cfg`/`Deployable` (mid-struct field insertions break positional
    /// decoding for anything serialized under the old layout, surfacing as
    /// "string is not valid utf8" errors from /api/admin/perf and
    /// /api/admin/banned, which both read the latest session's Cfg).
    pub(crate) fn clear_stale_sessions(&self) -> Result<()> {
        self.session.clear()?;
        self.session_v2.clear()?;
        Ok(())
    }

    /// Wipe campaign data for one DCS server instance -- rounds, kills,
    /// objectives, pilot stats, trails, captures, sorties, weather -- while
    /// preserving auth sessions and Discord links so admins remain logged in
    /// and pilot linking is not lost.
    ///
    /// With a single instance configured this is the whole database (the
    /// original behaviour, and much cheaper than a per-round sweep). With
    /// several, only the named instance's rounds are purged, so resetting one
    /// server's campaign leaves the other's history intact.
    pub(crate) fn reset_campaign_data_for(&self, inst: &InstanceState) -> Result<()> {
        if self.0.instances.is_single() {
            return self.reset_campaign_data(inst);
        }
        let rounds = self.rounds_of(&inst.id)?;
        warn!(
            "[{}] resetting campaign: purging {} round(s), other instances untouched",
            inst.id,
            rounds.len()
        );
        self.purge_rounds(&rounds)?;
        self.intel_purge_all_for(&rounds)?;
        if let Ok(mut w) = inst.latest_weather.write() {
            *w = None;
        }
        Ok(())
    }

    /// Delete every trace of `rounds` from the round-scoped trees, then rebuild
    /// each pilot's lifetime totals by re-summing the aggregates that survived.
    /// `Aggregates` is a plain bag of additive counters, so a re-sum is exact.
    fn purge_rounds(&self, rounds: &HashSet<RoundId>) -> Result<()> {
        if rounds.is_empty() {
            return Ok(());
        }
        // Trees keyed (RoundId, ..) -- scan the round prefix directly.
        macro_rules! purge_prefixed {
            ($tree:expr) => {
                for round in rounds.iter() {
                    let keys: Vec<_> = $tree
                        .scan_prefix(round)?
                        .filter_map(|r| r.ok())
                        .map(|(k, _)| k)
                        .collect();
                    for k in keys {
                        $tree.remove(&k)?;
                    }
                }
            };
        }
        purge_prefixed!(self.session_v2);
        // legacy rows may not decode, so they go by key alone
        for round in rounds.iter() {
            let keys: Vec<_> = self
                .session
                .scan_prefix(round)?
                .keys_only()
                .filter_map(|k| k.ok())
                .collect();
            for k in keys {
                self.session.delete(&k)?;
            }
        }
        purge_prefixed!(self.kill_seen);
        purge_prefixed!(self.sortie_seen);
        purge_prefixed!(self.deploy_seen);
        purge_prefixed!(self.units);
        purge_prefixed!(self.groups);
        purge_prefixed!(self.detected);
        purge_prefixed!(self.objectives);
        purge_prefixed!(self.equipment);
        purge_prefixed!(self.liquids);
        purge_prefixed!(self.trail_points);
        purge_prefixed!(self.objective_captures);
        purge_prefixed!(self.captures);
        purge_prefixed!(self.aircraft_sorties);

        // Trees where RoundId is NOT the leading key component -- full scan.
        let mut dead_kill_ids: Vec<KillId> = Vec::new();
        let kill_keys: Vec<_> = self
            .kills
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, rid, _)| rounds.contains(rid))
            .collect();
        for k in kill_keys {
            dead_kill_ids.push(k.2);
            self.kills.remove(&k)?;
        }
        for kid in dead_kill_ids {
            self.shared_kills.remove(&kid)?;
        }
        let deploy_keys: Vec<_> = self
            .deploys
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, rid, _)| rounds.contains(rid))
            .collect();
        for k in deploy_keys {
            self.deploys.remove(&k)?;
        }
        // Before the aggregate rows go: they are what tells us how much of
        // each pilot's lifetime total came from these rounds. A private
        // instance's rounds never added to the totals, so they take nothing
        // back out.
        let counted: HashSet<RoundId> = match self.public_rounds()? {
            None => rounds.clone(),
            Some(public) => rounds.intersection(&public).copied().collect(),
        };
        self.subtract_rounds_from_totals(&counted)?;
        let agg_keys: Vec<_> = self
            .pilots
            .aggregates
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, _, rid)| rounds.contains(rid))
            .collect();
        for k in agg_keys {
            self.pilots.aggregates.remove(&k)?;
        }
        let sortie_keys: Vec<_> = self
            .pilots
            .sortie
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, rid, _)| rounds.contains(rid))
            .collect();
        for k in sortie_keys {
            self.pilots.sortie.remove(&k)?;
        }
        let ri_keys: Vec<_> = self
            .pilots
            .round_info
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, rid)| rounds.contains(rid))
            .collect();
        for k in ri_keys {
            self.pilots.round_info.remove(&k)?;
        }

        // Round bookkeeping itself.
        let seq_keys: Vec<_> = self
            .seq
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, rid)| rounds.contains(rid))
            .collect();
        for k in seq_keys {
            self.seq.remove(&k)?;
        }
        let round_keys: Vec<_> = self
            .round
            .iter()
            .filter_map(|r| r.ok())
            .map(|(k, _)| k)
            .filter(|(_, rid)| rounds.contains(rid))
            .collect();
        for k in round_keys {
            self.round.remove(&k)?;
        }
        for rid in rounds.iter() {
            self.round_instance.remove(rid)?;
            self.round_names.remove(rid)?;
        }
        self.purge_round_extras(rounds)?;

        Ok(())
    }

    /// The per-round trees `purge_rounds` once left behind: the war diary and
    /// its pictures, the combat log, war will, story and air order of battle.
    fn purge_round_extras(&self, rounds: &HashSet<RoundId>) -> Result<()> {
        for rid in rounds.iter() {
            let days: Vec<_> =
                self.news.scan_prefix(rid)?.keys_only().filter_map(|k| k.ok()).collect();
            for k in days {
                self.news.delete(&k)?;
            }
            let (lo, hi) = combat_log_bounds(*rid);
            let lines: Vec<_> = self
                .combat_log
                .range(lo..=hi)?
                .keys_only()
                .filter_map(|k| k.ok())
                .collect();
            for k in lines {
                self.combat_log.delete(&k)?;
            }
            self.war_will.delete(rid)?;
            self.story.delete(rid)?;
            self.air_oob.delete(rid)?;
        }
        let pics: Vec<_> = self
            .news_image_meta
            .iter()
            .keys_only()
            .filter_map(|k| k.ok())
            .filter(|(_, rid, _)| rounds.contains(rid))
            .collect();
        for k in pics {
            self.news_image_meta.delete(&k)?;
            self.news_image_data.delete(&k)?;
        }
        Ok(())
    }

    /// Deduct the purged rounds' contribution from each pilot's lifetime
    /// total, after a partial (per-instance) purge.
    ///
    /// Deliberately a subtraction and not a recompute-from-scratch: in rounds
    /// ingested before `off_slot_vehicle` existed, an `aggregates` row only
    /// exists for stats earned while the pilot was in a slot with a known
    /// vehicle, so re-summing the survivors would silently
    /// shrink every pilot's record by whatever was earned outside one. All
    /// counters saturate at zero, so an under-recorded round can leave a small
    /// residual -- much the better failure than deleting real history.
    fn subtract_rounds_from_totals(&self, rounds: &HashSet<RoundId>) -> Result<()> {
        let mut deltas: HashMap<Ucid, Aggregates> = HashMap::new();
        for r in self.pilots.aggregates.iter() {
            let ((ucid, _, rid), a) = r?;
            if !rounds.contains(&rid) {
                continue;
            }
            let t = deltas.entry(ucid).or_default();
            t.air_kills += a.air_kills;
            t.ground_kills += a.ground_kills;
            t.captures += a.captures;
            t.repairs += a.repairs;
            t.supply_transfers += a.supply_transfers;
            t.troops += a.troops;
            t.farps += a.farps;
            t.deploys += a.deploys;
            t.actions += a.actions;
            t.deaths += a.deaths;
            t.hours += a.hours;
            t.donated_points += a.donated_points;
        }
        for (ucid, d) in deltas {
            self.pilots.with_pilot(ucid, |p| {
                let t = &mut p.total;
                t.air_kills = t.air_kills.saturating_sub(d.air_kills);
                t.ground_kills = t.ground_kills.saturating_sub(d.ground_kills);
                t.captures = t.captures.saturating_sub(d.captures);
                t.repairs = t.repairs.saturating_sub(d.repairs);
                t.supply_transfers =
                    t.supply_transfers.saturating_sub(d.supply_transfers);
                t.troops = t.troops.saturating_sub(d.troops);
                t.farps = t.farps.saturating_sub(d.farps);
                t.deploys = t.deploys.saturating_sub(d.deploys);
                t.actions = t.actions.saturating_sub(d.actions);
                t.deaths = t.deaths.saturating_sub(d.deaths);
                t.hours = (t.hours - d.hours).max(0.0);
                t.donated_points = t.donated_points.saturating_sub(d.donated_points);
            })?;
        }
        Ok(())
    }

    /// The whole-database campaign wipe. Only reachable when this bfdb fronts a
    /// single instance -- see `reset_campaign_data_for`.
    fn reset_campaign_data(&self, inst: &InstanceState) -> Result<()> {
        // Pilot stat trees
        self.pilots.pilots.clear()?;
        self.pilots.aggregates.clear()?;
        self.pilots.by_name.clear()?;
        self.pilots.sortie.clear()?;
        self.pilots.round_info.clear()?;
        // Round / mission trees
        self.seq.clear()?;
        self.round.clear()?;
        self.session.clear()?;
        self.session_v2.clear()?;
        // Combat trees
        self.kills.clear()?;
        self.shared_kills.clear()?;
        self.units.clear()?;
        self.groups.clear()?;
        self.detected.clear()?;
        // Objectives
        self.objectives.clear()?;
        self.equipment.clear()?;
        self.liquids.clear()?;
        // Captures & sorties
        self.objective_captures.clear()?;
        self.aircraft_sorties.clear()?;
        // Idempotency keys -- meaningless once their rounds are gone
        self.kill_seen.clear()?;
        self.sortie_seen.clear()?;
        self.deploy_seen.clear()?;
        // Trails & weather
        self.trail_points.clear()?;
        self.round_instance.clear()?;
        self.round_names.clear()?;
        self.war_will.clear()?;
        self.story.clear()?;
        self.air_oob.clear()?;
        if let Ok(mut w) = inst.latest_weather.write() {
            *w = None;
        }
        // Recon intel (TARPS) -- per-round picture, gone on reset (incl. any
        // on-disk photo files)
        self.intel_purge_all()?;
        // auth_sessions, auth_states → preserved
        Ok(())
    }

    /// One-off maintenance for the `--rebuild-stats` flag. Wipes every tree that
    /// is *derived* from replaying the stats archive -- rounds, sessions, pilot
    /// stats, kills, sorties, deploys, objectives, trails -- and rewinds the
    /// replay cursor so the next startup re-ingests the whole archive from the
    /// beginning. Unlike `reset_campaign_data` this is not a campaign wipe: it
    /// exists to repair accumulated damage from redelivered stats (phantom
    /// duplicate sorties/kills/deploys and the inflated counters that came with
    /// them) by rebuilding from the source of truth with the idempotency guards
    /// now in place.
    ///
    /// Preserves everything the archive does NOT own: auth sessions, Discord
    /// links (`pilots.by_token`), the admin-managed ban list, wiki content, and
    /// recon intel (TARPS) photos and markup.
    ///
    /// Requires the full historical archive to still be present under
    /// `--stats-dir`; if older segments have been pruned, history before the
    /// oldest surviving segment will not come back.
    pub(crate) fn rebuild_stats_from_archive(&self) -> Result<()> {
        self.wipe_stats_derived_trees()?;
        // Rewind the replay so a normal restart re-ingests from the top --
        // both the netidx archive cursor and the stats.jsonl byte offset, for
        // every instance (a rebuild is inherently whole-database: the derived
        // trees are shared).
        self.replay_cursor.clear()?;
        self.jsonl_cursor.clear()?;
        self.jsonl_file_cursor.clear()?;
        for st in self.0.states.values() {
            *st.current_sortie.lock().unwrap() = None;
        }
        Ok(())
    }

    /// Clear every tree that is *derived* from replaying the stats stream
    /// (rounds, sessions, pilot stats, kills, sorties, deploys, objectives,
    /// trails). Does NOT touch replay position or anything the stream doesn't
    /// own (auth, Discord links, bans, wiki, recon intel). Shared by the
    /// `--rebuild-stats` flag and the live `/api/admin/rebuild-stats` path.
    fn wipe_stats_derived_trees(&self) -> Result<()> {
        self.pilots.pilots.clear()?;
        self.pilots.aggregates.clear()?;
        self.pilots.by_name.clear()?;
        self.pilots.sortie.clear()?;
        self.pilots.round_info.clear()?;
        self.seq.clear()?;
        self.round.clear()?;
        self.session.clear()?;
        self.session_v2.clear()?;
        self.kills.clear()?;
        self.shared_kills.clear()?;
        self.kill_seen.clear()?;
        self.units.clear()?;
        self.groups.clear()?;
        self.detected.clear()?;
        self.objectives.clear()?;
        self.equipment.clear()?;
        self.liquids.clear()?;
        self.objective_captures.clear()?;
        self.captures.clear()?;
        self.aircraft_sorties.clear()?;
        self.sortie_seen.clear()?;
        self.deploys.clear()?;
        self.deploy_seen.clear()?;
        self.trail_points.clear()?;
        self.round_instance.clear()?;
        self.round_names.clear()?;
        self.war_will.clear()?;
        self.story.clear()?;
        self.air_oob.clear()?;
        // XP is scored from the same replay, so it goes too or it doubles.
        // Squadron rosters stay; only their XP is zeroed.
        self.progress.clear()?;
        self.squadrons.reset_xp()?;
        for st in self.0.states.values() {
            if let Ok(mut w) = st.latest_weather.write() {
                *w = None;
            }
        }
        Ok(())
    }

    /// Queue an in-process stats rebuild: the JSONL reader loop wipes the
    /// derived trees and re-ingests `stats.jsonl` from offset 0 on its next
    /// tick. Returns an error in netidx-archive mode (no live reset there --
    /// use the `--rebuild-stats` flag). See `jsonl_reset`.
    ///
    /// The derived trees are shared across instances, so a rebuild rewinds and
    /// re-ingests *every* instance that reads a JSONL -- rebuilding only one
    /// would delete the others' data with nothing to replay it back from.
    pub(crate) fn request_jsonl_rebuild(&self) -> Result<()> {
        let readers: Vec<_> =
            self.0.states.values().filter(|st| st.stats_jsonl.is_some()).collect();
        if readers.is_empty() {
            bail!("no instance is reading from a stats.jsonl -- use the --rebuild-stats flag offline instead");
        }
        for st in readers {
            self.jsonl_cursor.insert(&st.id.to_string(), &0u64)?;
            self.jsonl_file_cursor.remove(&st.id.to_string())?;
            st.jsonl_reset.store(true, Ordering::SeqCst);
        }
        Ok(())
    }

    /// One-off maintenance for `--merge-rounds <sortie>`: collapse every round
    /// recorded under `sortie` into a single round, re-keying every
    /// round-scoped tree onto the earliest round's id.
    ///
    /// Repairs the fragmentation left by an older bug: bfdb used to close the
    /// live round on every restart whenever the sortie was named the same as
    /// the last path segment of `--base` (the documented default is
    /// netidx_base `/local/fowl/campaign` + sortie `campaign`), and the next
    /// `SessionStart` then forked a fresh round -- so one long campaign showed
    /// up as dozens of near-identical rounds in the dashboard. The startup
    /// sweep is now name-blind (see `StatsDb::new`), so this only has to clean
    /// up the rounds already on disk.
    ///
    /// Merge rules: counters that were split across the forks (per-pilot /
    /// per-vehicle aggregates, objective capture counts, aircraft sortie
    /// counts) are summed. The per-pilot round snapshot (points / side / slot
    /// / lives) keeps the newest fork's value. Everything else is re-keyed
    /// as-is; on a key collision the newest fork wins.
    ///
    /// Leaves the replay cursor, auth, Discord links, bans, wiki, weather and
    /// the stats archive itself untouched. Idempotent -- a sortie that already
    /// has a single round is a no-op.
    pub(crate) fn merge_rounds(&self, sortie: &str) -> Result<std::string::String> {
        let scenario = Scenario::from(sortie);

        let mut rounds: Vec<(RoundId, Round)> = self
            .round
            .scan_prefix(&scenario)?
            .collect::<Result<Vec<((Scenario, RoundId), Round)>>>()?
            .into_iter()
            .map(|((_, rid), rd)| (rid, rd))
            .collect();
        if rounds.is_empty() {
            bail!("no rounds recorded under sortie {sortie:?} -- check the exact name in GET /api/rounds");
        }
        rounds.sort_by(|a, b| a.1.start.cmp(&b.1.start).then(a.0.cmp(&b.0)));
        let canonical = rounds[0].0;
        if rounds.len() == 1 {
            return Ok(format!(
                "sortie {sortie:?} already has a single round (#{}); nothing to merge",
                canonical.0
            ));
        }
        let fork_ids: std::collections::HashSet<RoundId> =
            rounds.iter().skip(1).map(|(rid, _)| *rid).collect();
        let n_forks = fork_ids.len();

        // ── round / seq: collapse to one ────────────────────────────────
        let start = rounds.iter().map(|(_, r)| r.start).min().unwrap();
        let any_open = rounds.iter().any(|(_, r)| r.end.is_none());
        let end =
            if any_open { None } else { rounds.iter().filter_map(|(_, r)| r.end).max() };
        let winner = rounds.iter().rev().find_map(|(_, r)| r.winner);
        for (rid, _) in &rounds {
            self.round.remove(&(scenario.clone(), *rid))?;
            self.seq.remove(&(scenario.clone(), *rid))?;
        }
        self.round
            .insert(&(scenario.clone(), canonical), &Round { start, end, winner })?;
        self.seq.insert(&(scenario.clone(), canonical), &start)?;

        let moved = self.collapse_round_data(canonical, &fork_ids)?;
        Ok(format!(
            "merged {n_forks} fork round(s) into #{} for sortie {sortie:?} \
             ({moved} round-scoped rows re-keyed). Restart bfdb normally.",
            canonical.0
        ))
    }

    /// Re-key every round-scoped data tree so rows whose `RoundId` is in
    /// `fork_ids` move onto `canonical`. Summable counters (per-pilot/vehicle
    /// aggregates, objective capture counts, aircraft sortie counts) are
    /// summed; the per-pilot round snapshot keeps the newest fork's value;
    /// everything else is re-keyed as-is with the newest fork winning a key
    /// collision. Does NOT touch `round` / `seq` -- the caller owns those.
    /// Returns the number of rows moved.
    fn collapse_round_data(
        &self,
        canonical: RoundId,
        fork_ids: &std::collections::HashSet<RoundId>,
    ) -> Result<usize> {
        let touched = |rid: RoundId| rid == canonical || fork_ids.contains(&rid);
        let mut moved = 0usize;

        // ── pilots.aggregates (Ucid, Vehicle, RoundId): sum ─────────────
        for ((u, v, rid), agg) in self
            .pilots
            .aggregates
            .iter()
            .collect::<Result<Vec<((Ucid, Vehicle, RoundId), Aggregates)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.pilots.aggregates.remove(&(u, v.clone(), rid))?;
            self.pilots.aggregates.fetch_and_update(
                &(u, v.clone(), canonical),
                |cur| {
                    let mut c = cur.unwrap_or_default();
                    c.air_kills += agg.air_kills;
                    c.ground_kills += agg.ground_kills;
                    c.captures += agg.captures;
                    c.repairs += agg.repairs;
                    c.supply_transfers += agg.supply_transfers;
                    c.troops += agg.troops;
                    c.farps += agg.farps;
                    c.deploys += agg.deploys;
                    c.actions += agg.actions;
                    c.deaths += agg.deaths;
                    c.hours += agg.hours;
                    c.donated_points += agg.donated_points;
                    Some(c)
                },
            )?;
            moved += 1;
        }

        // ── pilots.round_info (Ucid, RoundId): newest fork wins per pilot ─
        {
            let all = self
                .pilots
                .round_info
                .iter()
                .collect::<Result<Vec<((Ucid, RoundId), PilotRoundInfo)>>>()?;
            let mut newest: std::collections::HashMap<Ucid, (RoundId, PilotRoundInfo)> =
                std::collections::HashMap::new();
            for ((u, rid), ri) in all {
                if !touched(rid) {
                    continue;
                }
                self.pilots.round_info.remove(&(u, rid))?;
                moved += 1;
                match newest.get(&u) {
                    Some((best, _)) if *best >= rid => {}
                    _ => {
                        newest.insert(u, (rid, ri));
                    }
                }
            }
            for (u, (_, ri)) in newest {
                self.pilots.round_info.insert(&(u, canonical), &ri)?;
            }
        }

        // ── pilots.sortie (Ucid, RoundId, SortieId): re-key (id unique) ──
        for ((u, rid, sid), s) in self
            .pilots
            .sortie
            .iter()
            .collect::<Result<Vec<((Ucid, RoundId, SortieId), Sortie)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.pilots.sortie.remove(&(u, rid, sid))?;
            self.pilots.sortie.insert(&(u, canonical, sid), &s)?;
            moved += 1;
        }

        // ── kills (EnId, RoundId, KillId): re-key (id unique) ───────────
        for ((en, rid, kid), dead) in
            self.kills.iter().collect::<Result<Vec<((EnId, RoundId, KillId), Dead)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.kills.remove(&(en, rid, kid))?;
            self.kills.insert(&(en, canonical, kid), &dead)?;
            moved += 1;
        }

        // ── deploys (Ucid, RoundId, DeployId): re-key (id unique) ───────
        for ((u, rid, did), rec) in self
            .deploys
            .iter()
            .collect::<Result<Vec<((Ucid, RoundId, DeployId), DeployRecord)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.deploys.remove(&(u, rid, did))?;
            self.deploys.insert(&(u, canonical, did), &rec)?;
            moved += 1;
        }

        // ── objective_captures (RoundId, ObjectiveId): sum ─────────────
        for ((rid, oid), count) in self
            .objective_captures
            .iter()
            .collect::<Result<Vec<((RoundId, ObjectiveId), u32)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.objective_captures.remove(&(rid, oid))?;
            self.objective_captures.fetch_and_update(&(canonical, oid), |cur| {
                Some(cur.unwrap_or(0) + count)
            })?;
            moved += 1;
        }

        // ── aircraft_sorties (RoundId, type): sum (count, hours) ───────
        for ((rid, ty), (cnt, hrs)) in self
            .aircraft_sorties
            .iter()
            .collect::<Result<Vec<((RoundId, std::string::String), (u32, f32))>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.aircraft_sorties.remove(&(rid, ty.clone()))?;
            self.aircraft_sorties.fetch_and_update(&(canonical, ty.clone()), |cur| {
                let (c, h) = cur.unwrap_or((0, 0.0));
                Some((c + cnt, h + hrs))
            })?;
            moved += 1;
        }

        // ── intel_captures / intel_markup: re-key + patch the value ────
        for ((rid, id), mut cap) in self
            .intel_captures
            .iter()
            .collect::<Result<Vec<((RoundId, Uuid), IntelCapture)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.intel_captures.remove(&(rid, id))?;
            cap.round = canonical;
            self.intel_captures.insert(&(canonical, id), &cap)?;
            moved += 1;
        }
        for ((rid, id), mut mk) in self
            .intel_markup
            .iter()
            .collect::<Result<Vec<((RoundId, Uuid), IntelMarkup)>>>()?
        {
            if !fork_ids.contains(&rid) {
                continue;
            }
            self.intel_markup.remove(&(rid, id))?;
            mk.round = canonical;
            self.intel_markup.insert(&(canonical, id), &mk)?;
            moved += 1;
        }

        // ── remaining (RoundId, …)-keyed trees: re-key, newest fork wins
        //    on collision (rows come back RoundId-ascending, so the highest
        //    fork id is written last) ───────────────────────────────────
        moved += rekey_round_first(&self.session_v2, canonical, fork_ids)?;
        moved += rekey_round_first(&self.deploy_seen, canonical, fork_ids)?;
        moved += rekey_round_first(&self.units, canonical, fork_ids)?;
        moved += rekey_round_first(&self.groups, canonical, fork_ids)?;
        moved += rekey_round_first(&self.detected, canonical, fork_ids)?;
        moved += rekey_round_first(&self.objectives, canonical, fork_ids)?;
        moved += rekey_round_first(&self.captures, canonical, fork_ids)?;
        moved += rekey_round_first3(&self.kill_seen, canonical, fork_ids)?;
        moved += rekey_round_first3(&self.sortie_seen, canonical, fork_ids)?;
        moved += rekey_round_first3(&self.equipment, canonical, fork_ids)?;
        moved += rekey_round_first3(&self.liquids, canonical, fork_ids)?;
        moved += rekey_round_first3(&self.trail_points, canonical, fork_ids)?;

        Ok(moved)
    }

    /// One-off maintenance: collapse **every** round id referenced anywhere in
    /// the stats DB into a single round. Unlike `merge_rounds`, this doesn't
    /// need a sortie name and also sweeps up "orphan" round ids that have kill
    /// / sortie / deploy rows but no `round`-tree entry at all (which is how
    /// the fork bug's later rounds show up -- "Round 48000000" with no
    /// scenario in the dashboard). Same merge rules as `merge_rounds`.
    ///
    /// `dry_run` reports what it would do and changes nothing. Safe to run
    /// against a live bfdb (used by `POST /api/admin/merge-rounds`), though
    /// quietest right after a mission restart.
    pub(crate) fn merge_all_rounds(&self, dry_run: bool) -> Result<std::string::String> {
        use std::collections::HashSet;
        let round_entries: Vec<(Scenario, RoundId, Round)> = self
            .round
            .iter()
            .collect::<Result<Vec<((Scenario, RoundId), Round)>>>()?
            .into_iter()
            .map(|((s, rid), rd)| (s, rid, rd))
            .collect();

        let round_tree_ids: HashSet<RoundId> =
            round_entries.iter().map(|(_, rid, _)| *rid).collect();
        let mut ids: HashSet<RoundId> = round_tree_ids.clone();
        for r in self.seq.iter() {
            ids.insert(r?.0 .1);
        }
        for r in self.pilots.aggregates.iter() {
            ids.insert(r?.0 .2);
        }
        for r in self.pilots.sortie.iter() {
            ids.insert(r?.0 .1);
        }
        for r in self.pilots.round_info.iter() {
            ids.insert(r?.0 .1);
        }
        for k in self.session_v2.iter().keys_only() {
            ids.insert(k?.0);
        }
        for r in self.kills.iter() {
            ids.insert(r?.0 .1);
        }
        for r in self.kill_seen.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.sortie_seen.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.deploy_seen.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.units.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.groups.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.detected.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.objectives.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.equipment.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.liquids.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.trail_points.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.objective_captures.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.captures.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.deploys.iter() {
            ids.insert(r?.0 .1);
        }
        for r in self.aircraft_sorties.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.intel_captures.iter() {
            ids.insert(r?.0 .0);
        }
        for r in self.intel_markup.iter() {
            ids.insert(r?.0 .0);
        }

        if ids.len() <= 1 {
            return Ok(format!(
                "nothing to merge -- {} round id(s) referenced on disk",
                ids.len()
            ));
        }

        // Canonical: prefer a still-open `round` entry (newest by start), then
        // the earliest-start entry, then just the lowest id seen anywhere.
        let canonical = round_entries
            .iter()
            .filter(|(_, _, r)| r.end.is_none())
            .max_by_key(|(_, _, r)| r.start)
            .map(|(_, rid, _)| *rid)
            .or_else(|| {
                round_entries
                    .iter()
                    .min_by_key(|(_, _, r)| r.start)
                    .map(|(_, rid, _)| *rid)
            })
            .unwrap_or_else(|| *ids.iter().min().unwrap());

        // Surviving scenario name: the canonical's own, else the most common
        // non-empty one, else "campaign".
        let scenario = round_entries
            .iter()
            .find(|(_, rid, _)| *rid == canonical)
            .map(|(s, _, _)| s.clone())
            .or_else(|| {
                let mut counts: std::collections::HashMap<Scenario, usize> =
                    std::collections::HashMap::new();
                for (s, _, _) in &round_entries {
                    if !s.as_str().is_empty() {
                        *counts.entry(s.clone()).or_insert(0) += 1;
                    }
                }
                counts.into_iter().max_by_key(|(_, n)| *n).map(|(s, _)| s)
            })
            .unwrap_or_else(|| Scenario::from("campaign"));

        let mut fork_ids: HashSet<RoundId> = ids.clone();
        fork_ids.remove(&canonical);

        let canon_entry = round_entries.iter().find(|(_, rid, _)| *rid == canonical);
        let start =
            round_entries.iter().map(|(_, _, r)| r.start).min().unwrap_or_else(Utc::now);
        // Keep the campaign open unless the canonical round is itself a
        // genuinely-ended round.
        let end = canon_entry.and_then(|(_, _, r)| r.end);
        let winner = canon_entry.and_then(|(_, _, r)| r.winner);

        if dry_run {
            let mut sorted: Vec<u64> = ids.iter().map(|r| r.0).collect();
            sorted.sort_unstable();
            let orphans = ids.iter().filter(|rid| !round_tree_ids.contains(rid)).count();
            return Ok(format!(
                "DRY RUN: {} round ids on disk ({} with no round-tree entry). \
                 Would merge {} of them into #{} (scenario {:?}), keeping it {}. \
                 ids: {:?}",
                ids.len(),
                orphans,
                fork_ids.len(),
                canonical.0,
                scenario.as_str(),
                if end.is_none() { "open" } else { "closed" },
                sorted,
            ));
        }

        // Wipe every round/seq entry, write one canonical row.
        for (s, rid, _) in &round_entries {
            self.round.remove(&(s.clone(), *rid))?;
        }
        for r in self
            .seq
            .iter()
            .collect::<Result<Vec<((Scenario, RoundId), DateTime<Utc>)>>>()?
        {
            self.seq.remove(&r.0)?;
        }
        self.round
            .insert(&(scenario.clone(), canonical), &Round { start, end, winner })?;
        self.seq.insert(&(scenario.clone(), canonical), &start)?;

        let moved = self.collapse_round_data(canonical, &fork_ids)?;
        Ok(format!(
            "merged {} round id(s) into #{} (scenario {:?}); {} round-scoped rows re-keyed. \
             Reload the dashboard.",
            fork_ids.len(),
            canonical.0,
            scenario.as_str(),
            moved
        ))
    }

    // ── One round at a time, from the Rounds page (admins) ──────────────────

    /// One round's `round`-tree entry, with the scenario it is keyed under.
    fn find_round(&self, rid: RoundId) -> Result<(Scenario, Round)> {
        self.all_rounds()?
            .into_iter()
            .find(|(_, id, _)| *id == rid)
            .map(|(s, _, r)| (s, r))
            .ok_or_else(|| anyhow!("no round {}", rid.0))
    }

    /// Every name admins have given a round.
    pub(crate) fn round_names(&self) -> Result<HashMap<RoundId, std::string::String>> {
        self.round_names.iter().collect()
    }

    /// Name a round, or with `None` (or a blank name) go back to its scenario.
    pub(crate) fn rename_round(
        &self,
        rid: RoundId,
        name: Option<&str>,
    ) -> Result<Option<std::string::String>> {
        self.find_round(rid)?;
        let name = name.map(|n| n.split_whitespace().collect::<Vec<_>>().join(" "));
        match name.filter(|n| !n.is_empty()) {
            Some(n) => {
                if n.chars().count() > ROUND_NAME_MAX {
                    bail!("a round name is at most {ROUND_NAME_MAX} characters");
                }
                self.round_names.insert(&rid, &n)?;
                Ok(Some(n))
            }
            None => {
                self.round_names.remove(&rid)?;
                Ok(None)
            }
        }
    }

    /// Delete one finished round and everything recorded in it, taking its
    /// share back out of each pilot's lifetime totals. The round being played
    /// is refused: the engine is still writing to it.
    pub(crate) fn delete_round(&self, rid: RoundId) -> Result<()> {
        let (_, round) = self.find_round(rid)?;
        if round.end.is_none() {
            bail!(
                "round {} is still being played; it can be deleted once it ends",
                rid.0
            );
        }
        let rounds = HashSet::from([rid]);
        self.purge_rounds(&rounds)?;
        self.intel_purge_all_for(&rounds)?;
        Ok(())
    }

    /// Merge two rounds of the same server into one, as if they had been one
    /// round all along: the same rules as `merge_rounds` (counters summed,
    /// rows re-keyed). The survivor is `into`, unless `from` is the round
    /// being played, which always survives so the engine keeps writing to a
    /// round that exists. It spans both, is open if either was, and otherwise
    /// takes the later-ending round's winner. Returns the survivor.
    pub(crate) fn merge_round_into(
        &self,
        from: RoundId,
        into: RoundId,
    ) -> Result<RoundId> {
        if from == into {
            bail!("a round cannot be merged into itself");
        }
        let (from_scen, from_r) = self.find_round(from)?;
        let (into_scen, into_r) = self.find_round(into)?;
        if self.round_instance_of(from) != self.round_instance_of(into) {
            bail!("rounds {} and {} are from different servers", from.0, into.0);
        }
        let ((keep, keep_scen, keep_r), (gone, gone_scen, gone_r)) =
            if from_r.end.is_none() {
                ((from, from_scen, from_r), (into, into_scen, into_r))
            } else {
                ((into, into_scen, into_r), (from, from_scen, from_r))
            };
        let merged = Round {
            start: keep_r.start.min(gone_r.start),
            end: match (keep_r.end, gone_r.end) {
                (Some(a), Some(b)) => Some(a.max(b)),
                _ => None,
            },
            winner: match (keep_r.end, gone_r.end) {
                (Some(a), Some(b)) if b > a => gone_r.winner,
                (Some(_), Some(_)) => keep_r.winner,
                _ => None,
            },
        };
        // The admin named the target; its name wins, else the other's carries.
        let name = match self.round_names.get(&into)? {
            Some(n) => Some(n),
            None => self.round_names.get(&from)?,
        };

        self.collapse_round_data(keep, &HashSet::from([gone]))?;
        self.merge_round_extras(keep, gone, gone_r.start > keep_r.start)?;

        self.round.remove(&(gone_scen.clone(), gone))?;
        self.seq.remove(&(gone_scen, gone))?;
        self.round.insert(&(keep_scen.clone(), keep), &merged)?;
        if self.seq.get(&(keep_scen.clone(), keep))?.is_none() {
            self.seq.insert(&(keep_scen, keep), &merged.start)?;
        }
        self.round_instance.remove(&gone)?;
        self.round_names.remove(&gone)?;
        match name {
            Some(n) => self.round_names.insert(&keep, &n)?,
            None => self.round_names.remove(&keep)?,
        };
        Ok(keep)
    }

    /// `merge_round_into` for the trees `collapse_round_data` leaves alone.
    /// `gone_is_later`: the merged-away round started after the survivor, so
    /// its latest war will / air order of battle is the one to keep and its
    /// story events come second.
    fn merge_round_extras(
        &self,
        keep: RoundId,
        gone: RoundId,
        gone_is_later: bool,
    ) -> Result<()> {
        // War diary: one digest per day; the survivor's wins a clash.
        let days: Vec<((RoundId, std::string::String), std::string::String)> =
            self.news.scan_prefix(&gone)?.collect::<Result<_>>()?;
        for ((_, day), json) in days {
            self.news.remove(&(gone, day.clone()))?;
            if self.news.get(&(keep, day.clone()))?.is_none() {
                self.news.insert(&(keep, day), &json)?;
            }
        }
        let pics: Vec<_> = self
            .news_image_meta
            .iter()
            .keys_only()
            .filter_map(|k| k.ok())
            .filter(|(_, rid, _)| *rid == gone)
            .collect();
        for (inst, _, day) in pics {
            let old = (inst.clone(), gone, day.clone());
            let new = (inst, keep, day);
            let meta = self.news_image_meta.remove(&old)?;
            let data = self.news_image_data.remove(&old)?;
            if self.news_image_meta.get(&new)?.is_none() {
                if let Some(m) = meta {
                    self.news_image_meta.insert(&new, &m)?;
                }
                if let Some(d) = data {
                    self.news_image_data.insert(&new, &d)?;
                }
            }
        }
        // Combat log: same times, the survivor's round in the key.
        let (lo, hi) = combat_log_bounds(gone);
        let lines: Vec<(std::string::String, std::string::String)> =
            self.combat_log.range(lo..=hi)?.collect::<Result<_>>()?;
        let prefix = format!("{:020}:", gone.0);
        for (k, v) in lines {
            self.combat_log.remove(&k)?;
            let nanos = k.strip_prefix(&prefix).unwrap_or(&k);
            self.combat_log.insert(&format!("{:020}:{nanos}", keep.0), &v)?;
        }
        // Latest-value trees: the later round's value.
        for tree in [&self.war_will, &self.air_oob] {
            if let Some(v) = tree.remove(&gone)? {
                if gone_is_later || tree.get(&keep)?.is_none() {
                    tree.insert(&keep, &v)?;
                }
            }
        }
        // Story: both rounds' events, the earlier round's first.
        if let Some(g) = self.story.remove(&gone)? {
            let parse = |s: &str| match serde_json::from_str::<serde_json::Value>(s) {
                Ok(serde_json::Value::Array(a)) => a,
                _ => vec![],
            };
            let k = self.story.get(&keep)?.map(|s| parse(&s)).unwrap_or_default();
            let g = parse(&g);
            let all: Vec<serde_json::Value> = if gone_is_later {
                k.into_iter().chain(g).collect()
            } else {
                g.into_iter().chain(k).collect()
            };
            self.story.insert(&keep, &serde_json::to_string(&all)?)?;
        }
        Ok(())
    }
}

/// Longest name an admin can give a round.
pub(crate) const ROUND_NAME_MAX: usize = 80;

/// Re-key every row of a `(RoundId, Rest)`-keyed tree whose round id is in
/// `fork_ids` onto `canonical`. Rows come out of the tree RoundId-ascending,
/// so on a key collision the highest fork id is written last and wins.
fn rekey_round_first<Rest, V>(
    tree: &Tree<(RoundId, Rest), V>,
    canonical: RoundId,
    fork_ids: &std::collections::HashSet<RoundId>,
) -> Result<usize>
where
    Rest: serde::Serialize + serde::de::DeserializeOwned + Clone,
    V: serde::Serialize + serde::de::DeserializeOwned,
{
    let all: Vec<((RoundId, Rest), V)> = tree.iter().collect::<Result<_>>()?;
    let mut moved = 0;
    for ((rid, rest), v) in all {
        if !fork_ids.contains(&rid) {
            continue;
        }
        tree.remove(&(rid, rest.clone()))?;
        tree.insert(&(canonical, rest), &v)?;
        moved += 1;
    }
    Ok(moved)
}

/// Same as [`rekey_round_first`] for trees with a three-part `(RoundId, A, B)`
/// key.
fn rekey_round_first3<A, B, V>(
    tree: &Tree<(RoundId, A, B), V>,
    canonical: RoundId,
    fork_ids: &std::collections::HashSet<RoundId>,
) -> Result<usize>
where
    A: serde::Serialize + serde::de::DeserializeOwned + Clone,
    B: serde::Serialize + serde::de::DeserializeOwned + Clone,
    V: serde::Serialize + serde::de::DeserializeOwned,
{
    let all: Vec<((RoundId, A, B), V)> = tree.iter().collect::<Result<_>>()?;
    let mut moved = 0;
    for ((rid, a, b), v) in all {
        if !fork_ids.contains(&rid) {
            continue;
        }
        tree.remove(&(rid, a.clone(), b.clone()))?;
        tree.insert(&(canonical, a, b), &v)?;
        moved += 1;
    }
    Ok(moved)
}

#[cfg(test)]
#[path = "storage/db_tests.rs"]
mod storage_tests;

#[cfg(test)]
#[path = "history/db_tests.rs"]
mod history_tests;

#[cfg(test)]
thread_local! {
    /// Whether a database opened on this thread gets the seed wiki pictures.
    /// They are about 55 MB, every test opens its own database, and writing
    /// them a few hundred times over loaded sled enough that the suite hung
    /// on CI. Off unless a test asks with `seed_images_in_this_test`.
    static SEED_IMAGES_IN_TESTS: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Seed the wiki pictures into databases this test opens (see
/// `SEED_IMAGES_IN_TESTS`). Call it before opening the database.
#[cfg(test)]
pub(crate) fn seed_images_in_this_test() {
    SEED_IMAGES_IN_TESTS.with(|s| s.set(true));
}

#[cfg(test)]
impl StatsDb {
    /// A single default instance with no engine, no ingestion source -- what
    /// the unit tests below need. (They referred to this before it existed,
    /// which kept the whole test build from compiling.)
    pub(crate) fn new_offline<P: AsRef<Path>>(path: P) -> Result<Self> {
        let cfg: InstanceCfg = serde_json::from_value(serde_json::json!({
            "id": crate::instance::DEFAULT_INSTANCE,
        }))?;
        Self::new(&HashMap::new(), path, Registry::single(cfg))
    }

    /// `new_offline` on a given storage engine.
    pub(crate) fn new_offline_on<P: AsRef<Path>>(
        path: P,
        backend: crate::storage::Backend,
    ) -> Result<Self> {
        let cfg: InstanceCfg = serde_json::from_value(serde_json::json!({
            "id": crate::instance::DEFAULT_INSTANCE,
        }))?;
        Self::new_on(&HashMap::new(), path, Registry::single(cfg), backend)
    }
}

#[cfg(test)]
impl StatsDb {
    /// A round of `inst`'s, for route tests.
    pub(crate) fn insert_test_round(
        &self,
        rid: RoundId,
        inst: &str,
        start: DateTime<Utc>,
    ) {
        self.round
            .insert(
                &(Scenario::from("campaign"), rid),
                &Round { start, end: Some(start), winner: None },
            )
            .unwrap();
        self.round_instance.insert(&rid, &inst.to_string()).unwrap();
    }

    /// Run `stats` through the ingest pipeline for instance `inst`, one
    /// second apart, as the archive reader would.
    pub(crate) fn ingest_test_stats(&self, inst: &str, stats: Vec<Stat>) {
        let inst = self.state(&InstanceId::from(inst));
        let mut ctx = StatCtx::default();
        let t0 = Utc::now() - chrono::Duration::seconds(stats.len() as i64 + 1);
        for (i, st) in stats.into_iter().enumerate() {
            self.add_stat(&inst, &mut ctx, t0 + chrono::Duration::seconds(i as i64), st)
                .unwrap();
        }
    }
}

#[cfg(test)]
mod war_will_tests {
    use super::*;
    use bfprotocols::stats::WillCause;

    fn will() -> WarWillStat {
        WarWillStat {
            blue: 63.04,
            red: 41.5,
            blue_trend: Some(-4.0),
            red_trend: None,
            threshold: 20.,
            causes: vec![WillCause {
                side: Side::Red,
                text: "Tuapse refinery destroyed".into(),
                delta: -5.,
                time: Utc.timestamp_opt(1_760_000_000, 0).unwrap(),
            }],
        }
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn the_latest_will_is_kept_per_round() {
        let tmp = std::env::temp_dir().join(format!("bfdb-will-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let mut older = will();
        older.blue = 70.;
        db.ingest_test_stats(
            crate::instance::DEFAULT_INSTANCE,
            vec![
                Stat::NewRound { sortie: "campaign".into() },
                Stat::WarWill(older),
                Stat::WarWill(will()),
            ],
        );
        let rid = db
            .latest_rounds_for(&InstanceId::from(crate::instance::DEFAULT_INSTANCE))
            .unwrap()
            .into_iter()
            .find(|(_, _, r)| r.end.is_none())
            .map(|(_, rid, _)| rid)
            .unwrap();
        assert_eq!(db.war_will(rid), Some(will()));
        assert_eq!(db.war_will(RoundId(rid.0 + 1)), None);
        drop(db);
        let _ = std::fs::remove_dir_all(&tmp);
    }

    /// bfdb's bincode rows number `Stat` variants by position: the new one
    /// is last, and records written before it still decode.
    #[test]
    fn old_stat_records_still_decode() {
        let old = Stat::RoundEnd { winner: Some(Side::Blue) };
        let bytes = yats::serialize(&old).unwrap();
        // written by a build before `WarWill`: variant 1, Some, Blue (2)
        assert_eq!(bytes, OLD_ROUND_END);
        match yats::deserialize::<Stat>(OLD_ROUND_END).unwrap() {
            Stat::RoundEnd { winner: Some(Side::Blue) } => (),
            other => panic!("decoded as {other:?}"),
        }
        let log = Stat::CombatLog {
            side: Side::Red,
            kind: "loss".into(),
            text: "x".into(),
            pos: None,
            formation: None,
        };
        let bytes = yats::serialize(&log).unwrap();
        assert_eq!(&bytes[..4], &COMBAT_LOG_TAG, "CombatLog moved");
        let new = Stat::WarWill(will());
        let bytes = yats::serialize(&new).unwrap();
        assert_eq!(&bytes[..4], &WAR_WILL_TAG, "WarWill is not last");
        match yats::deserialize::<Stat>(&bytes).unwrap() {
            Stat::WarWill(w) => assert_eq!(w, will()),
            other => panic!("decoded as {other:?}"),
        }
    }

    const OLD_ROUND_END: &[u8] = &[0, 0, 0, 1, 1, 0, 0, 0, 2];
    const COMBAT_LOG_TAG: [u8; 4] = [0, 0, 0, 44];
    const WAR_WILL_TAG: [u8; 4] = [0, 0, 0, 45];
    const STORY_EVENT_TAG: [u8; 4] = [0, 0, 0, 46];

    fn story_event(id: &str, secs: i64) -> StoryEventStat {
        StoryEventStat {
            id: id.into(),
            time: Utc.timestamp_opt(1_760_000_000 + secs, 0).unwrap(),
            title: "Tuapse burns".into(),
            text: "Shade's strike set the Tuapse refinery on fire.".into(),
            caused_by: vec!["Shade".into()],
            side: Some(Side::Red),
            effects: vec!["Red fuel output -40%".into(), "Red will -6".into()],
        }
    }

    /// `StoryEvent` comes after `WarWill`, and both still decode.
    #[test]
    fn story_event_is_last_and_decodes() {
        let bytes = yats::serialize(&Stat::WarWill(will())).unwrap();
        assert_eq!(&bytes[..4], &WAR_WILL_TAG, "WarWill moved");
        let e = Stat::StoryEvent(story_event("tuapse_burns", 0));
        let bytes = yats::serialize(&e).unwrap();
        assert_eq!(&bytes[..4], &STORY_EVENT_TAG, "StoryEvent is not last");
        match yats::deserialize::<Stat>(&bytes).unwrap() {
            Stat::StoryEvent(s) => assert_eq!(s, story_event("tuapse_burns", 0)),
            other => panic!("decoded as {other:?}"),
        }
        // and an old record still reads as before
        assert!(matches!(
            yats::deserialize::<Stat>(OLD_ROUND_END).unwrap(),
            Stat::RoundEnd { winner: Some(Side::Blue) }
        ));
    }

    const AIR_OOB_TAG: [u8; 4] = [0, 0, 0, 47];

    fn oob() -> AirOobStat {
        AirOobStat {
            blue: vec![bfprotocols::stats::AirframeCount {
                typ: "F-14A".into(),
                stock: 12,
                lost: 3,
                unlimited: false,
            }],
            red: vec![bfprotocols::stats::AirframeCount {
                typ: "Tu-22M3".into(),
                stock: 0,
                lost: 6,
                unlimited: true,
            }],
        }
    }

    /// `AirOrderOfBattle` comes after `StoryEvent`, and everything before it
    /// still decodes where it was.
    #[test]
    fn air_oob_is_last_and_decodes() {
        let bytes = yats::serialize(&Stat::StoryEvent(story_event("x", 0))).unwrap();
        assert_eq!(&bytes[..4], &STORY_EVENT_TAG, "StoryEvent moved");
        let bytes = yats::serialize(&Stat::AirOrderOfBattle(oob())).unwrap();
        assert_eq!(&bytes[..4], &AIR_OOB_TAG, "AirOrderOfBattle is not last");
        match yats::deserialize::<Stat>(&bytes).unwrap() {
            Stat::AirOrderOfBattle(o) => assert_eq!(o, oob()),
            other => panic!("decoded as {other:?}"),
        }
        assert!(matches!(
            yats::deserialize::<Stat>(OLD_ROUND_END).unwrap(),
            Stat::RoundEnd { winner: Some(Side::Blue) }
        ));
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn the_latest_oob_is_kept_per_round() {
        let tmp = std::env::temp_dir().join(format!("bfdb-oob-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        db.ingest_test_stats(
            crate::instance::DEFAULT_INSTANCE,
            vec![
                Stat::NewRound { sortie: "campaign".into() },
                Stat::AirOrderOfBattle(AirOobStat::default()),
                Stat::AirOrderOfBattle(oob()),
            ],
        );
        let rid = db
            .latest_rounds_for(&InstanceId::from(crate::instance::DEFAULT_INSTANCE))
            .unwrap()
            .into_iter()
            .find(|(_, _, r)| r.end.is_none())
            .map(|(_, rid, _)| rid)
            .unwrap();
        assert_eq!(db.air_oob(rid), Some(oob()));
        assert_eq!(db.air_oob(RoundId(rid.0 + 1)), None);
        drop(db);
        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn story_events_are_kept_per_round_oldest_first() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-story-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        db.ingest_test_stats(
            crate::instance::DEFAULT_INSTANCE,
            vec![
                Stat::NewRound { sortie: "campaign".into() },
                Stat::StoryEvent(story_event("senaki_falls", 60)),
                Stat::StoryEvent(story_event("tuapse_burns", 0)),
                // the same firing again is not a second event
                Stat::StoryEvent(story_event("senaki_falls", 60)),
            ],
        );
        let rid = db
            .latest_rounds_for(&InstanceId::from(crate::instance::DEFAULT_INSTANCE))
            .unwrap()
            .into_iter()
            .find(|(_, _, r)| r.end.is_none())
            .map(|(_, rid, _)| rid)
            .unwrap();
        let ids: Vec<std::string::String> =
            db.story_events(rid).unwrap().into_iter().map(|e| e.id.to_string()).collect();
        assert_eq!(ids, vec!["tuapse_burns", "senaki_falls"]);
        assert_eq!(db.story_events(RoundId(rid.0 + 1)), None);
        drop(db);
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod wiki_tombstone_tests {
    use super::*;

    #[tokio::test(flavor = "multi_thread")]
    async fn deleted_seed_pages_stay_deleted() {
        let tmp = std::env::temp_dir().join(format!("bfdb-wiki-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let slug = "reference/faq";
        assert!(db.wiki_get_page(slug).unwrap().is_some(), "seeded");
        assert!(db.wiki_delete_page(slug, "admin").unwrap());
        // what every restart does
        db.seed_wiki_if_empty().unwrap();
        assert!(db.wiki_get_page(slug).unwrap().is_none(), "a deleted page came back");
        // an admin re-creating it lifts the tombstone
        let page = WikiPage {
            title: "FAQ".into(),
            section: "Reference".into(),
            order: 3,
            content: "mine".into(),
            updated_at: Utc::now(),
            updated_by: "admin".into(),
        };
        db.wiki_save_page(slug, page).unwrap();
        db.seed_wiki_if_empty().unwrap();
        assert_eq!(db.wiki_get_page(slug).unwrap().unwrap().content, "mine");
        drop(db);
        let _ = std::fs::remove_dir_all(&tmp);
    }

    /// Every picture a seed page embeds is seeded too, and the drawn
    /// diagrams are stored as SVG (and only they are).
    #[tokio::test(flavor = "multi_thread")]
    async fn seed_pages_embed_only_seeded_images() {
        seed_images_in_this_test();
        let tmp = std::env::temp_dir().join(format!("bfdb-wiki-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let pages = db.wiki_list_pages().unwrap();
        assert!(pages.len() > 60, "seeded {} pages", pages.len());
        let mut svgs = 0;
        for (slug, page) in &pages {
            for (i, _) in page.content.match_indices("/api/wiki/images/") {
                let start = i + "/api/wiki/images/".len();
                let id = page.content.get(start..start + 36).unwrap_or("");
                let id = Uuid::parse_str(id)
                    .unwrap_or_else(|_| panic!("{slug}: bad image id {id:?}"));
                let image = db
                    .wiki_get_image(&id)
                    .unwrap()
                    .unwrap_or_else(|| panic!("{slug}: image {id} is not seeded"));
                let is_svg = image.data.starts_with(b"<svg");
                assert_eq!(is_svg, image.is_seed_svg(), "{slug}: image {id}");
                svgs += is_svg as usize;
            }
        }
        assert!(svgs > 0, "no seed page embeds a diagram");
        drop(db);
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod session_key_tests {
    use super::*;

    #[tokio::test(flavor = "multi_thread")]
    async fn legacy_sessions_are_rekeyed_and_keep_working() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-session-test-{}", Uuid::new_v4()));
        let live = Uuid::new_v4();
        let stale = Uuid::new_v4();
        {
            // what a bfdb from before session_key left behind
            let db = sled::open(tmp.join("db")).unwrap();
            let old: Tree<Uuid, LegacySessionData> =
                Tree::open(&db, "auth_sessions").unwrap();
            let row = |hours: i64, admin: bool| LegacySessionData {
                discord_id: "42".into(),
                username: "pilot".into(),
                avatar: None,
                is_admin: admin,
                expires: Utc::now() + chrono::Duration::hours(hours),
            };
            old.insert(&live, &row(1, true)).unwrap();
            old.insert(&stale, &row(-1, false)).unwrap();
            db.flush().unwrap();
        }
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        assert!(db.legacy_auth_sessions.is_empty());
        let s = db.get_session(live).unwrap().expect("the old cookie still logs in");
        assert!(s.is_admin);
        assert_eq!(s.roles, crate::admin::Role::ALL);
        assert!(db.get_session(stale).unwrap().is_none());
        // no stored key is the cookie id
        for k in db.auth_sessions.iter().keys_only() {
            assert_ne!(&k.unwrap()[..16], live.as_bytes());
        }
        db.delete_session(live).unwrap();
        assert!(db.get_session(live).unwrap().is_none());
        drop(db);
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod round_number_tests {
    use super::*;

    #[tokio::test(flavor = "multi_thread")]
    async fn rounds_are_numbered_per_server_in_start_order() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-number-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let t0 = Utc::now();
        // Ids as sled hands them out: nothing like 1, 2, 3, and not in order.
        let rounds =
            [(RoundId(108_000_656), 120i64), (RoundId(0), 0), (RoundId(54_000_002), 60)];
        for (rid, mins) in rounds {
            let start = t0 + chrono::Duration::minutes(mins);
            db.round
                .insert(
                    &(Scenario::from("campaign"), rid),
                    &Round { start, end: None, winner: None },
                )
                .unwrap();
        }
        let n = db.round_numbers().unwrap();
        assert_eq!(n.get(&RoundId(0)), Some(&1));
        assert_eq!(n.get(&RoundId(54_000_002)), Some(&2));
        assert_eq!(n.get(&RoundId(108_000_656)), Some(&3));
        assert_eq!(db.round_number(RoundId(108_000_656)), Some(3));
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod merge_rounds_tests {
    use super::*;

    #[tokio::test(flavor = "multi_thread")]
    async fn collapses_forked_campaign_rounds() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-merge-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let scen = Scenario::from("campaign");
        let t0 = Utc::now();

        // Three "rounds" for the same sortie -- the fragmentation the old
        // startup sweep produced. Oldest (r1) is the canonical target.
        let r1 = RoundId(10);
        let r2 = RoundId(2_000_010);
        let r3 = RoundId(4_000_010);
        for (rid, mins, open) in [(r1, 0i64, false), (r2, 60, false), (r3, 120, true)] {
            let start = t0 + chrono::Duration::minutes(mins);
            db.round
                .insert(
                    &(scen.clone(), rid),
                    &Round {
                        start,
                        end: if open {
                            None
                        } else {
                            Some(start + chrono::Duration::minutes(30))
                        },
                        winner: None,
                    },
                )
                .unwrap();
            db.seq.insert(&(scen.clone(), rid), &start).unwrap();
        }

        let ucid: Ucid = "0123456789abcdef0123456789abcdef".parse().unwrap();
        let veh = Vehicle(String::from("F-16C_50"));
        for (rid, ak) in [(r1, 2u32), (r2, 3), (r3, 5)] {
            db.pilots
                .aggregates
                .insert(
                    &(ucid, veh.clone(), rid),
                    &Aggregates { air_kills: ak, ..Default::default() },
                )
                .unwrap();
        }
        let oid = ObjectiveId::from(1i64);
        for (rid, n) in [(r1, 1u32), (r2, 2), (r3, 4)] {
            db.objective_captures.insert(&(rid, oid), &n).unwrap();
        }
        // round_info: newest fork (r3) should win
        for (rid, pts) in [(r1, 5i32), (r3, 42)] {
            db.pilots
                .round_info
                .insert(
                    &(ucid, rid),
                    &PilotRoundInfo { points: pts, ..Default::default() },
                )
                .unwrap();
        }

        let report = db.merge_rounds("campaign").unwrap();
        assert!(report.contains("into #10"), "{report}");

        // one round left, still open (r3 was open), earliest start
        let left: Vec<_> = db.all_rounds().unwrap();
        assert_eq!(left.len(), 1);
        assert_eq!(left[0].1, r1);
        assert_eq!(left[0].2.start, t0);
        assert!(left[0].2.end.is_none());

        // aggregates summed onto canonical
        let agg = db.pilots.aggregates.get(&(ucid, veh.clone(), r1)).unwrap().unwrap();
        assert_eq!(agg.air_kills, 10);
        assert!(db.pilots.aggregates.get(&(ucid, veh.clone(), r2)).unwrap().is_none());
        assert!(db.pilots.aggregates.get(&(ucid, veh, r3)).unwrap().is_none());

        // capture counts summed
        assert_eq!(db.objective_captures.get(&(r1, oid)).unwrap().unwrap(), 7);

        // round_info: newest fork's value kept
        assert_eq!(db.pilots.round_info.get(&(ucid, r1)).unwrap().unwrap().points, 42);

        // idempotent
        let again = db.merge_rounds("campaign").unwrap();
        assert!(again.contains("already has a single round"), "{again}");

        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn merge_all_sweeps_orphan_round_ids() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-mergeall-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let scen = Scenario::from("campaign");
        let t0 = Utc::now();

        // One real (open) round in the `round` tree...
        let real = RoundId(10);
        db.round
            .insert(&(scen.clone(), real), &Round { start: t0, end: None, winner: None })
            .unwrap();
        db.seq.insert(&(scen.clone(), real), &t0).unwrap();

        // ...plus two "orphan" round ids that only exist in the data trees
        // (this is how the fork bug's later rounds show up -- "Round 48000000"
        // with no scenario in the dashboard).
        let orphan_a = RoundId(48_000_000);
        let orphan_b = RoundId(50_000_000);
        let oid = ObjectiveId::from(7i64);
        for (rid, n) in [(real, 2u32), (orphan_a, 3), (orphan_b, 4)] {
            db.objective_captures.insert(&(rid, oid), &n).unwrap();
        }

        let dry = db.merge_all_rounds(true).unwrap();
        assert!(dry.contains("DRY RUN"), "{dry}");
        assert!(dry.contains("3 round ids on disk"), "{dry}");
        assert!(dry.contains("2 with no round-tree entry"), "{dry}");

        let done = db.merge_all_rounds(false).unwrap();
        assert!(done.contains("into #10"), "{done}");

        // orphan capture counts summed onto the real round, orphans cleared
        assert_eq!(db.objective_captures.get(&(real, oid)).unwrap().unwrap(), 9);
        assert!(db.objective_captures.get(&(orphan_a, oid)).unwrap().is_none());
        assert!(db.objective_captures.get(&(orphan_b, oid)).unwrap().is_none());

        // one round left, still open
        let left = db.all_rounds().unwrap();
        assert_eq!(left.len(), 1);
        assert_eq!(left[0].1, real);
        assert!(left[0].2.end.is_none());

        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod round_admin_tests {
    use super::*;

    fn ucid() -> Ucid {
        "0123456789abcdef0123456789abcdef".parse().unwrap()
    }

    /// Two finished rounds and a live one on the default instance, each with
    /// a pilot's air kills (in his lifetime total too) and a capture count.
    fn setup(tag: &str) -> (std::path::PathBuf, StatsDb, [RoundId; 3], DateTime<Utc>) {
        let tmp = std::env::temp_dir().join(format!("bfdb-{tag}-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let scen = Scenario::from("campaign");
        let inst = db.round_instance_of(RoundId(u64::MAX));
        let t0 = Utc::now() - chrono::Duration::days(1);
        let ids = [RoundId(10), RoundId(2_000_010), RoundId(4_000_010)];
        let veh = Vehicle(String::from("F-16C_50"));
        let oid = ObjectiveId::from(1i64);
        let mut total = 0;
        for (i, rid) in ids.iter().enumerate() {
            let start = t0 + chrono::Duration::hours(i as i64 * 2);
            let open = i == 2;
            let end = (!open).then(|| start + chrono::Duration::hours(1));
            let winner = (!open).then_some(if i == 0 { Side::Blue } else { Side::Red });
            db.round
                .insert(&(scen.clone(), *rid), &Round { start, end, winner })
                .unwrap();
            db.seq.insert(&(scen.clone(), *rid), &start).unwrap();
            db.round_instance.insert(rid, &inst.to_string()).unwrap();
            let kills = 1 + i as u32;
            total += kills;
            db.pilots
                .aggregates
                .insert(
                    &(ucid(), veh.clone(), *rid),
                    &Aggregates { air_kills: kills, ..Default::default() },
                )
                .unwrap();
            db.objective_captures.insert(&(*rid, oid), &kills).unwrap();
            db.combat_log
                .insert(&combat_log_key(*rid, 1_000 + i as i64), &format!("line {i}"))
                .unwrap();
        }
        db.pilots
            .pilots
            .insert(
                &ucid(),
                &Pilot {
                    name: ArrayVec::new(),
                    total: Aggregates { air_kills: total, ..Default::default() },
                    token: ArrayVec::new(),
                },
            )
            .unwrap();
        (tmp, db, ids, t0)
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn rename_sets_trims_and_clears() {
        let (tmp, db, [r1, ..], _) = setup("round-rename");
        assert_eq!(
            db.rename_round(r1, Some("  Operation   Kingfisher ")).unwrap().as_deref(),
            Some("Operation Kingfisher")
        );
        assert_eq!(
            db.round_names().unwrap().get(&r1).map(|s| s.as_str()),
            Some("Operation Kingfisher")
        );
        assert!(db.rename_round(r1, Some(&"x".repeat(ROUND_NAME_MAX + 1))).is_err());
        assert_eq!(db.rename_round(r1, Some("   ")).unwrap(), None);
        assert!(db.round_names().unwrap().is_empty());
        assert!(db.rename_round(RoundId(77), Some("nope")).is_err());
        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn delete_removes_a_finished_round_and_its_share() {
        let (tmp, db, [r1, r2, r3], _) = setup("round-delete");
        db.rename_round(r2, Some("Doomed")).unwrap();
        // The live round is refused.
        assert!(db.delete_round(r3).is_err());

        db.delete_round(r2).unwrap();
        let left: Vec<RoundId> =
            db.all_rounds().unwrap().into_iter().map(|(_, r, _)| r).collect();
        assert_eq!(left.len(), 2);
        assert!(!left.contains(&r2));
        let oid = ObjectiveId::from(1i64);
        assert!(db.objective_captures.get(&(r2, oid)).unwrap().is_none());
        assert!(db.objective_captures.get(&(r1, oid)).unwrap().is_some());
        assert!(db.combat_log.get(&combat_log_key(r2, 1_001)).unwrap().is_none());
        assert!(db.combat_log.get(&combat_log_key(r1, 1_000)).unwrap().is_some());
        assert!(db.round_names().unwrap().is_empty());
        // 1 + 2 + 3 air kills, less round 2's two.
        assert_eq!(db.pilots.pilots.get(&ucid()).unwrap().unwrap().total.air_kills, 4);
        // The rest are renumbered 1, 2.
        assert_eq!(db.round_number(r1), Some(1));
        assert_eq!(db.round_number(r3), Some(2));
        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn merge_two_finished_rounds_keeps_the_target() {
        let (tmp, db, [r1, r2, _], t0) = setup("round-merge");
        db.rename_round(r2, Some("Second")).unwrap();
        let kept = db.merge_round_into(r2, r1).unwrap();
        assert_eq!(kept, r1);
        let rounds = db.all_rounds().unwrap();
        assert_eq!(rounds.len(), 2);
        let (_, _, merged) = rounds.iter().find(|(_, r, _)| *r == r1).unwrap();
        assert_eq!(merged.start, t0);
        assert_eq!(merged.end, Some(t0 + chrono::Duration::hours(3)));
        // Round 2 ended later, so its winner stands.
        assert_eq!(merged.winner, Some(Side::Red));
        let veh = Vehicle(String::from("F-16C_50"));
        assert_eq!(
            db.pilots.aggregates.get(&(ucid(), veh, r1)).unwrap().unwrap().air_kills,
            3
        );
        assert_eq!(
            db.objective_captures.get(&(r1, ObjectiveId::from(1i64))).unwrap(),
            Some(3)
        );
        assert_eq!(
            db.combat_log.get(&combat_log_key(r1, 1_001)).unwrap().as_deref(),
            Some("line 1")
        );
        assert!(db.combat_log.get(&combat_log_key(r2, 1_001)).unwrap().is_none());
        // The target had no name, so the merged round's carries over.
        assert_eq!(
            db.round_names().unwrap().get(&r1).map(|s| s.as_str()),
            Some("Second")
        );
        // Lifetime totals are untouched by a merge.
        assert_eq!(db.pilots.pilots.get(&ucid()).unwrap().unwrap().total.air_kills, 6);
        assert!(db.merge_round_into(r1, r1).is_err());
        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn merge_into_a_finished_round_keeps_the_live_one() {
        let (tmp, db, [_, r2, r3], _) = setup("round-merge-live");
        let kept = db.merge_round_into(r3, r2).unwrap();
        assert_eq!(kept, r3, "the engine is still writing to the live round");
        let rounds = db.all_rounds().unwrap();
        let (_, _, merged) = rounds.iter().find(|(_, r, _)| *r == r3).unwrap();
        assert!(merged.end.is_none());
        assert!(merged.winner.is_none());
        assert!(!rounds.iter().any(|(_, r, _)| *r == r2));
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod intel_storage_tests {
    use super::*;

    #[tokio::test(flavor = "multi_thread")]
    async fn on_disk_photo_round_trip() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-intel-test-{}", Uuid::new_v4()));
        let db_path = tmp.join("db");
        let img_dir = tmp.join("photos");
        let db = StatsDb::new_offline(&db_path).unwrap();
        db.set_intel_dir(Some(img_dir.clone())).unwrap();
        assert!(img_dir.is_dir(), "--intel-dir should be created");

        let id = Uuid::new_v4();
        let bytes = vec![0x89, b'P', b'N', b'G', 1, 2, 3, 4];
        db.intel_put_image(id, "image/png".into(), bytes.clone()).unwrap();

        // the row carries no inline bytes, the file holds them
        let row = db.intel_images.get(&id).unwrap().unwrap();
        assert!(row.data.is_none());
        assert_eq!(std::fs::read(img_dir.join(id.to_string())).unwrap(), bytes);

        // reads resolve back to the same (content_type, bytes)
        let (ct, got) = db.intel_get_image(&id).unwrap().unwrap();
        assert_eq!(ct, "image/png");
        assert_eq!(got, bytes);

        // purge removes both the row and the file
        db.intel_purge_all().unwrap();
        assert!(db.intel_images.get(&id).unwrap().is_none());
        assert!(!img_dir.join(id.to_string()).exists());

        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn in_db_photo_when_no_dir() {
        let tmp =
            std::env::temp_dir().join(format!("bfdb-intel-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let id = Uuid::new_v4();
        db.intel_put_image(id, "image/jpeg".into(), vec![1, 2, 3]).unwrap();
        let row = db.intel_images.get(&id).unwrap().unwrap();
        assert_eq!(row.data.as_deref(), Some(&[1, 2, 3][..]));
        let (ct, got) = db.intel_get_image(&id).unwrap().unwrap();
        assert_eq!((ct.as_str(), got), ("image/jpeg", vec![1, 2, 3]));
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod off_slot_credit_tests {
    use super::*;

    /// A Combined Arms commander's kill counts in the round, not only all-time.
    #[tokio::test(flavor = "multi_thread")]
    async fn combined_arms_kill_counts_in_round() {
        let tmp = std::env::temp_dir().join(format!("bfdb-ca-test-{}", Uuid::new_v4()));
        let db = StatsDb::new_offline(tmp.join("db")).unwrap();
        let ucid: Ucid = "0123456789abcdef0123456789abcdef".parse().unwrap();
        let rid = RoundId(7);
        db.pilots.saw_pilot(ucid, String::from("blueshack")).unwrap();
        let slot = |id, vehicle: Option<&'static str>| {
            move |ri: &mut PilotRoundInfo| {
                ri.slot = Some(Slot {
                    id,
                    time: Utc::now(),
                    vehicle: vehicle.map(Vehicle::from),
                    sortie: None,
                })
            }
        };
        let kill = || {
            db.pilots
                .with_pilot_and_aggregates(
                    ucid,
                    rid,
                    true,
                    |p| p.total.ground_kills += 1,
                    |a| a.ground_kills += 1,
                )
                .unwrap()
        };
        // Two kills from the Tactical Commander slot, one from a jet.
        db.pilots
            .with_pilot_round_info(
                ucid,
                rid,
                slot(SlotId::ArtilleryCommander(Side::Blue, 1), None),
            )
            .unwrap();
        kill();
        kill();
        db.pilots
            .with_pilot_round_info(ucid, rid, slot(SlotId::Unit(42), Some("F-16C_50")))
            .unwrap();
        kill();

        let round = db.pilot_leaderboard(Some(rid)).unwrap();
        let all = db.pilot_leaderboard(None).unwrap();
        assert_eq!(round.len(), 1);
        assert_eq!(round[0].2.ground_kills, 3);
        assert_eq!(all[0].2.ground_kills, 3, "round and all-time agree, nothing doubled");
        assert!(db
            .pilots
            .aggregates
            .get(&(ucid, Vehicle::from("Combined Arms"), rid))
            .unwrap()
            .is_some_and(|a| a.ground_kills == 2));
        let _ = std::fs::remove_dir_all(&tmp);
    }
}

#[cfg(test)]
mod jsonl_tail_tests {
    use super::*;

    /// A fresh scratch directory with an empty `stats.jsonl` path in it.
    fn scratch(name: &str) -> (PathBuf, PathBuf) {
        let dir = std::env::temp_dir().join(format!(
            "bfdb-jsonl-{name}-{}-{}",
            std::process::id(),
            Utc::now().timestamp_nanos_opt().unwrap_or(0)
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let live = dir.join("stats.jsonl");
        (dir, live)
    }

    fn line(sortie: &str) -> std::string::String {
        let st = Stat::NewRound { sortie: sortie.into() };
        format!("{}\n", serde_json::json!({"ts": Utc::now().to_rfc3339(), "stat": st}))
    }

    fn append(path: &Path, sorties: &[&str]) {
        let mut f =
            std::fs::OpenOptions::new().create(true).append(true).open(path).unwrap();
        for s in sorties {
            f.write_all(line(s).as_bytes()).unwrap();
        }
    }

    /// Step the reader until it has nothing more to do right now, collecting
    /// the sorties it delivered.
    fn drain(live: &Path, cur: &mut JsonlCursor) -> Vec<std::string::String> {
        let mut out = vec![];
        for _ in 0..32 {
            let step = jsonl_step(&"test", live, *cur).unwrap();
            for (_, st) in step.stats {
                match st {
                    Stat::NewRound { sortie } => out.push(sortie.to_string()),
                    st => panic!("unexpected {st:?}"),
                }
            }
            *cur = step.next;
            if !step.more {
                return out;
            }
        }
        panic!("reader did not settle")
    }

    #[test]
    fn follows_rotation_without_loss_or_duplicates() {
        let (dir, live) = scratch("rotate");
        append(&live, &["a", "b"]);
        let mut cur = jsonl_start_cursor(&live);
        assert_eq!(drain(&live, &mut cur), ["a", "b"]);
        assert!(cur.fp.is_some(), "fingerprint adopted once the file has a line");
        // written after the last read, then the engine rotates and carries on
        append(&live, &["c"]);
        std::fs::rename(&live, dir.join("stats-20261025T120000Z.jsonl")).unwrap();
        append(&live, &["d", "e"]);
        assert_eq!(drain(&live, &mut cur), ["c", "d", "e"]);
        append(&live, &["f"]);
        assert_eq!(drain(&live, &mut cur), ["f"]);
        assert_eq!(drain(&live, &mut cur), Vec::<std::string::String>::new());
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// A long backlog comes in capped batches, each with a cursor that resumes
    /// exactly after it -- in the live file and inside a rotated one.
    #[test]
    fn backlog_is_read_in_capped_batches() {
        let (dir, live) = scratch("batches");
        let names: Vec<std::string::String> =
            (0..JSONL_BATCH * 2 + 7).map(|i| format!("s{i}")).collect();
        let refs: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
        append(&live, &refs);
        let first = jsonl_step(&"test", &live, jsonl_start_cursor(&live)).unwrap();
        assert_eq!(first.stats.len(), JSONL_BATCH);
        assert!(first.more, "a full batch asks for another step");
        let mut cur = jsonl_start_cursor(&live);
        assert_eq!(drain(&live, &mut cur), names);
        // a backlog inside a rotated file, cursor near its start
        append(&live, &refs);
        std::fs::rename(&live, dir.join("stats-20261025T120000Z.jsonl")).unwrap();
        append(&live, &["tail"]);
        let mut want = names.clone();
        want.push("tail".into());
        assert_eq!(drain(&live, &mut cur), want);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn rotation_before_the_new_file_has_a_line() {
        let (dir, live) = scratch("empty-new");
        append(&live, &["a"]);
        let mut cur = JsonlCursor::default();
        assert_eq!(drain(&live, &mut cur), ["a"]);
        append(&live, &["b"]);
        std::fs::rename(&live, dir.join("stats-20261025T120000Z.jsonl")).unwrap();
        std::fs::write(&live, b"").unwrap();
        assert_eq!(drain(&live, &mut cur), ["b"]);
        assert_eq!(cur, JsonlCursor::default());
        append(&live, &["c"]);
        assert_eq!(drain(&live, &mut cur), ["c"]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn several_rotations_while_away_and_a_rebuild() {
        let (dir, live) = scratch("multi");
        append(&live, &["a"]);
        let mut cur = JsonlCursor::default();
        assert_eq!(drain(&live, &mut cur), ["a"]);
        append(&live, &["b"]);
        std::fs::rename(&live, dir.join("stats-20261025T120000Z.jsonl")).unwrap();
        append(&live, &["c"]);
        std::fs::rename(&live, dir.join("stats-20261025T130000Z.jsonl")).unwrap();
        append(&live, &["d"]);
        assert_eq!(drain(&live, &mut cur), ["b", "c", "d"]);
        // a rebuild starts with the oldest rotated file
        let mut cur = jsonl_start_cursor(&live);
        assert_eq!(drain(&live, &mut cur), ["a", "b", "c", "d"]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn offset_only_cursor_finds_the_rotated_file() {
        let (dir, live) = scratch("legacy");
        append(&live, &["a", "b"]);
        let pos = std::fs::metadata(&live).unwrap().len();
        append(&live, &["c"]);
        // a cursor from jsonl_cursor_v2: an offset, no fingerprint
        let mut cur = JsonlCursor { pos, fp: None };
        std::fs::rename(&live, dir.join("stats-20261025T120000Z.jsonl")).unwrap();
        append(&live, &["d"]);
        assert_eq!(drain(&live, &mut cur), ["c", "d"]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn partial_last_line_is_left_for_the_next_pass() {
        let (dir, live) = scratch("partial");
        append(&live, &["a"]);
        let full = line("b");
        let (head, tail) = full.split_at(10);
        std::fs::OpenOptions::new()
            .append(true)
            .open(&live)
            .unwrap()
            .write_all(head.as_bytes())
            .unwrap();
        let mut cur = JsonlCursor::default();
        assert_eq!(drain(&live, &mut cur), ["a"]);
        std::fs::OpenOptions::new()
            .append(true)
            .open(&live)
            .unwrap()
            .write_all(tail.as_bytes())
            .unwrap();
        assert_eq!(drain(&live, &mut cur), ["b"]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn replaced_file_is_read_from_the_top() {
        let (dir, live) = scratch("replaced");
        append(&live, &["a", "b"]);
        let mut cur = JsonlCursor::default();
        assert_eq!(drain(&live, &mut cur), ["a", "b"]);
        std::fs::remove_file(&live).unwrap();
        append(&live, &["x", "y", "z"]);
        assert_eq!(drain(&live, &mut cur), ["x", "y", "z"]);
        let _ = std::fs::remove_dir_all(&dir);
    }
}
