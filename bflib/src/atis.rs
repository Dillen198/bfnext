use crate::{Context, db::Db};
use anyhow::{Result, bail};
use bfprotocols::{cfg::UnitTag, db::objective::ObjectiveKind, stats::Stat};
use compact_str::format_compact;
use dcso3::{
    HooksLua, LuaEnv, MizLua, Vector2,
    airbase::{Airbase, ClassAirbase},
    env::miz::GroupId,
    net::SlotId,
    object::{DcsObject as _, DcsOid},
    timer::Timer,
};
use log::{error, info};
use mlua::prelude::*;
use std::{
    collections::HashMap,
    fmt::Write as _,
    sync::{OnceLock, RwLock},
};

// The ATIS is built to agree, number for number, with DCSServerBot's
// `-atis` / slot-entry ATIS (plugins/mission/lua/commands.lua getWeatherInfo +
// getAirbases, rendered by plugins/mission/atis.py), because players get both
// and any disagreement reads as "the engine ATIS is wrong":
//
// - temperature and QFE are DCS's own atmosphere model sampled AT THE FIELD
//   (atmosphere.getTemperatureAndPressure at the airdrome reference point and
//   terrain height), not the mission's sea-level season temperature / an ISA
//   reduction of the mission QNH;
// - QNH is that QFE plus elevation * 0.12017 hPa/m, the bot's reduction;
// - the surface wind in static weather is the mission's `atGround` wind
//   (what DCS's own briefing and the bot's Weather.getGroundWindAtPoint
//   report), not atmosphere.getWind at some height above the field -- that
//   blends in the 2000 m layer over high terrain and disagreed by 20-30 deg;
// - clouds are the mission's layer as authored (base MSL + thickness), or the
//   preset's METAR text from Config/Effects/clouds.lua;
// - visibility is the mission visibility, overridden by the live fog distance;
// - code, position, MGRS, tower frequencies, runway names and runway heading
//   come from the terrain's airdrome table, which only the hooks lua state can
//   read, so it is harvested there at mission load (`harvest_airdromes`).

pub(crate) struct WeatherData {
    pub(crate) wind_from_deg: f64,
    pub(crate) wind_speed_kts: f64,
    wind_speed_ms: f64,
    /// true when the surface wind was sampled live (dynamic weather); false
    /// when it is the mission's authored `atGround` wind (static weather).
    wind_live: bool,
    pub(crate) qnh_inhg: f64,
    pub(crate) qnh_hpa: f64,
    qfe_hpa: f64,
    pub(crate) temp_c: f64,
    /// Cloud base, metres MSL, as the mission authors it.
    pub(crate) cloud_base_m: f64,
    cloud_thickness_m: Option<f64>,
    pub(crate) cloud_density: u8,
    cloud_preset: Option<compact_str::CompactString>,
    has_cloud_table: bool,
    pub(crate) precip: bool,
    pub(crate) visibility_m: f64,
    ground_elev_m: f64,
    winds_aloft: Vec<AltitudeWind>,
    /// Magnetic variation, degrees east positive; 0 until the caller sets it
    /// from `magnetic_variation_deg` (this module has no cfg to hand).
    pub(crate) magvar_deg: f64,
}

impl WeatherData {
    /// The surface wind's FROM bearing, magnetic -- what runways are
    /// designated by and what a pilot is read.
    fn wind_from_mag(&self) -> f64 {
        true_to_magnetic(self.wind_from_deg, self.magvar_deg)
    }
}

impl WeatherData {
    fn has_clouds(&self) -> bool {
        self.cloud_preset.is_some() || self.cloud_density > 0
    }
}

pub struct AltitudeWind {
    pub alt_ft: u32,
    pub wind_from_deg: f64,
    pub wind_speed_kts: f64,
    pub temp_c: f64,
}

// Standard levels reported in a winds-aloft brief, feet MSL.
const WINDS_ALOFT_LEVELS_FT: [u32; 6] = [3000, 6000, 9000, 12000, 18000, 24000];
// Heights above the field for the one-line winds-aloft summary, feet: the
// pattern and approach levels, then DCS's 2000 m and 8000 m weather layers.
const WINDS_ALOFT_AGL_FT: [u32; 4] = [1000, 2000, 6600, 26000];
const M_TO_FT: f64 = 3.28084;
const MS_TO_KTS: f64 = 1.94384;
const HPA_TO_INHG: f64 = 0.0295300586467;
const HPA_TO_MMHG: f64 = 0.7500637554192;
const MMHG_TO_HPA: f64 = 1.33322;
const M_PER_SM: f64 = 1609.344;
/// DCSServerBot's QFE -> QNH reduction, hPa per metre of field elevation.
const QFE_TO_QNH_HPA_PER_M: f64 = 0.12017;
/// Fallback only, when DCS's own temperature at a level can't be read.
const ISA_LAPSE_C_PER_M: f64 = 0.0065;
// Only used when the weather is dynamic and there is no authored ground wind:
// the standard surface-wind reference height, which also keeps the getWind
// query clear of the terrain mesh (a point at or below ground returns zero).
const SURFACE_WIND_AGL_M: f64 = 10.0;
/// How far an objective may sit from the terrain's airdrome reference point
/// and still be treated as that airdrome.
const AIRDROME_MATCH_M: f64 = 10_000.0;

/// Wind at a world point: (meteorological FROM bearing, true; speed m/s).
pub(crate) fn wind_at(lua: MizLua, x: f64, y: f64, z: f64) -> Result<(f64, f64)> {
    let wind = dcso3::atmosphere::Atmosphere::singleton(lua)?
        .get_wind(dcso3::LuaVec3(dcso3::Vector3::new(x, y, z)))?;
    // DCS world frame: X = North, Z = East. getWind returns the velocity vector,
    // i.e. the direction the air is moving TOWARD. Meteorological wind direction
    // is the compass bearing it comes FROM: atan2(East, North) of the reversed
    // vector.
    let wind_x = wind.x; // north component
    let wind_z = wind.z; // east component
    let wind_speed_ms = (wind_x * wind_x + wind_z * wind_z).sqrt();
    let wind_from_deg = (-wind_z).atan2(-wind_x).to_degrees().rem_euclid(360.0);
    Ok((wind_from_deg, wind_speed_ms))
}

// ── magnetic variation ─────────────────────────────────────────────────────

/// Built-in magnetic variation per DCS theatre (`env.mission.theatre`),
/// degrees, EAST positive. APPROXIMATE -- one figure for the whole map, where
/// the real variation drifts a degree or two across it. Good enough to stop a
/// runway pick or a 9-line heading being off by the whole variation; a
/// campaign that wants better sets `magnetic_variation_deg` in its cfg.
/// Normandy / The Channel use the WWII-era figure (MOOSE uses the same),
/// not today's ~-1.
fn theatre_magvar_deg(theatre: &str) -> Option<f64> {
    Some(match theatre {
        "Caucasus" => 6.5,
        "Syria" => 5.0,
        "PersianGulf" => 2.0,
        "Nevada" => 12.0,
        "MarianaIslands" => -1.0,
        "SinaiMap" | "Sinai" => 4.5,
        "Kola" => 15.0,
        "Afghanistan" => 3.0,
        "Normandy" | "TheChannel" => -10.0,
        // Cold War Germany: the agonic line crossed the inner-German border
        // in the late 80s and early 90s (about -1 at Bonn, +0.5 at Berlin in
        // 1991). Today's figure (+3 to +4) would be wrong for the era.
        "GermanyCW" => 0.0,
        _ => return None,
    })
}

/// The theatre's magnetic variation, degrees, east positive: the cfg's
/// `magnetic_variation_deg` if set, else the built-in figure for the
/// mission's theatre, else 0 (true = magnetic) for a theatre we don't know.
pub(crate) fn magnetic_variation_deg(lua: MizLua, cfg: &bfprotocols::cfg::Cfg) -> f64 {
    if let Some(v) = cfg.magnetic_variation_deg {
        return v;
    }
    let theatre = (|| -> LuaResult<Option<std::string::String>> {
        let env: LuaTable = lua.inner().globals().raw_get("env")?;
        let mission: LuaTable = env.raw_get("mission")?;
        mission.raw_get("theatre")
    })()
    .ok()
    .flatten()
    .unwrap_or_default();
    match theatre_magvar_deg(&theatre) {
        Some(v) => v,
        None => {
            log::debug!(
                "no built-in magnetic variation for theatre {theatre:?}, using 0"
            );
            0.0
        }
    }
}

/// Magnetic bearing (0-360) for a true bearing, degrees.
pub(crate) fn true_to_magnetic(true_deg: f64, magvar_deg: f64) -> f64 {
    (true_deg - magvar_deg).rem_euclid(360.0)
}

/// Whole degrees 1-360, the way a compass heading is read out.
fn heading_deg(deg: f64) -> u32 {
    match (deg.round() as u32) % 360 {
        0 => 360,
        d => d,
    }
}

/// DCS's own temperature (C) and pressure (Pa) at a world point.
pub(crate) fn temp_pressure_at(
    lua: MizLua,
    x: f64,
    y: f64,
    z: f64,
) -> Result<(f64, f64)> {
    let atmosphere: LuaTable = lua.inner().globals().raw_get("atmosphere")?;
    let pt = lua.inner().create_table()?;
    pt.set("x", x)?;
    pt.set("y", y)?;
    pt.set("z", z)?;
    let (t, p): (f64, f64) = atmosphere.call_function("getTemperatureAndPressure", pt)?;
    if !(p > 0.0) {
        bail!("getTemperatureAndPressure returned no pressure ({p})");
    }
    // The mission API documents Kelvin; the gui API returns Celsius. Accept
    // either rather than report a 296 degree day.
    let t_c = if t > 150.0 { t - 273.15 } else { t };
    Ok((t_c, p))
}

/// Live fog visibility, metres; 0 when there is no fog.
fn fog_visibility_m(lua: MizLua) -> Option<f64> {
    let world: LuaTable = lua.inner().globals().raw_get("world").ok()?;
    let weather: LuaTable = world.raw_get("weather").ok()?;
    weather.call_function::<f64>("getFogVisibilityDistance", ()).ok()
}

pub(crate) fn fetch_weather(lua: MizLua, pos_x: f64, pos_z: f64) -> Result<WeatherData> {
    let globals = lua.inner().globals();

    // Terrain height at the point. For an airfield this is called with the
    // airdrome reference point, so it is the same field elevation the bot
    // reports (Terrain.GetHeight at that point).
    let ground_elev_m = dcso3::land::Land::singleton(lua)
        .and_then(|land| {
            land.get_height(dcso3::LuaVec2(dcso3::Vector2::new(pos_x, pos_z)))
        })
        .unwrap_or(0.0);

    let env_tbl: LuaTable = globals.raw_get("env")?;
    let mission: LuaTable = env_tbl.raw_get("mission")?;
    let wx: LuaTable = mission.raw_get("weather")?;

    // Surface wind. Static weather (atmosphere_type 0): the authored ground
    // wind, whose `dir` is the direction the air blows TOWARD, so FROM is
    // dir + 180 -- exactly what DCS's briefing and the bot show. Dynamic
    // weather has no meaningful authored value, so sample DCS live.
    let static_atmo =
        wx.get::<Option<f64>>("atmosphere_type").ok().flatten().unwrap_or(0.0) == 0.0;
    let authored_ground = if static_atmo {
        wx.get::<LuaTable>("wind")
            .and_then(|w| w.get::<LuaTable>("atGround"))
            .ok()
            .and_then(|g| Some((g.get::<f64>("dir").ok()?, g.get::<f64>("speed").ok()?)))
    } else {
        None
    };
    let (wind_from_deg, wind_speed_ms, wind_live) = match authored_ground {
        Some((dir, spd)) => ((dir + 180.0).rem_euclid(360.0), spd.max(0.0), false),
        None => {
            let (d, s) = wind_at(lua, pos_x, ground_elev_m + SURFACE_WIND_AGL_M, pos_z)?;
            (d, s, true)
        }
    };

    // Temperature and pressure at the field, from DCS's atmosphere.
    let qnh_mmhg_miz: f64 = wx.get("qnh").unwrap_or(760.0);
    let season_temp_c: f64 =
        wx.get::<LuaTable>("season").and_then(|s| s.get("temperature")).unwrap_or(15.0);
    let (temp_c, qfe_hpa) = match temp_pressure_at(lua, pos_x, ground_elev_m, pos_z) {
        Ok((t_c, p_pa)) => (t_c, p_pa / 100.0),
        Err(e) => {
            log::debug!(
                "[ATIS] getTemperatureAndPressure failed, using ISA from the mission: {e:?}"
            );
            let qnh = qnh_mmhg_miz * MMHG_TO_HPA;
            (
                season_temp_c - ISA_LAPSE_C_PER_M * ground_elev_m,
                qnh * (1.0 - 0.0065 * ground_elev_m / 288.15).powf(5.25588),
            )
        }
    };
    let qnh_hpa = qfe_hpa + ground_elev_m * QFE_TO_QNH_HPA_PER_M;
    let qnh_inhg = qnh_hpa * HPA_TO_INHG;

    let clouds: Option<LuaTable> =
        wx.raw_get::<Option<LuaTable>>("clouds").ok().flatten();
    let has_cloud_table = clouds.is_some();
    let cloud_base_m: f64 =
        clouds.as_ref().and_then(|c| c.get("base").ok()).unwrap_or(3000.0);
    let cloud_thickness_m: Option<f64> =
        clouds.as_ref().and_then(|c| c.get("thickness").ok());
    let cloud_density: u8 = clouds
        .as_ref()
        .and_then(|c| c.get::<f64>("density").ok())
        .map(|d| d.round().clamp(0.0, 10.0) as u8)
        .unwrap_or(0);
    let cloud_preset: Option<compact_str::CompactString> = clouds
        .as_ref()
        .and_then(|c| c.get::<std::string::String>("preset").ok())
        .map(|s| compact_str::CompactString::from(s.as_str()))
        .filter(|s| !s.is_empty());
    let precip: bool = clouds
        .as_ref()
        .and_then(|c| c.get::<f64>("iprecptns").ok())
        .map(|p| p > 0.0)
        .unwrap_or(false)
        || cloud_preset.as_deref().is_some_and(|p| p.starts_with("Rainy"));

    // Visibility: the mission's, unless fog is up (the bot does the same).
    let mut visibility_m: f64 = wx
        .get::<LuaTable>("visibility")
        .and_then(|v| v.get("distance"))
        .unwrap_or(80_000.0);
    match fog_visibility_m(lua) {
        Some(v) if v > 0.0 => visibility_m = v,
        Some(_) => (),
        None => {
            if wx.get::<bool>("enable_fog").unwrap_or(false)
                && let Some(v) = wx
                    .raw_get::<LuaTable>("fog")
                    .ok()
                    .and_then(|f| f.get::<f64>("visibility").ok())
                    .filter(|v| *v > 0.0)
            {
                visibility_m = visibility_m.min(v);
            }
        }
    }

    // Winds and temperatures aloft at standard MSL levels, both live from
    // DCS. Levels at or below the field are skipped.
    let winds_aloft = WINDS_ALOFT_LEVELS_FT
        .iter()
        .filter_map(|&alt_ft| {
            let y = alt_ft as f64 / M_TO_FT;
            if y < ground_elev_m + 150.0 {
                return None;
            }
            let (dir, spd_ms) = wind_at(lua, pos_x, y, pos_z).ok()?;
            let t = temp_pressure_at(lua, pos_x, y, pos_z)
                .map(|(t, _)| t)
                .unwrap_or(temp_c - (y - ground_elev_m) * ISA_LAPSE_C_PER_M);
            Some(AltitudeWind {
                alt_ft,
                wind_from_deg: dir,
                wind_speed_kts: spd_ms * MS_TO_KTS,
                temp_c: t,
            })
        })
        .collect();

    Ok(WeatherData {
        wind_from_deg,
        wind_speed_kts: wind_speed_ms * MS_TO_KTS,
        wind_speed_ms,
        wind_live,
        qnh_inhg,
        qnh_hpa,
        qfe_hpa,
        temp_c,
        cloud_base_m,
        cloud_thickness_m,
        cloud_density,
        cloud_preset,
        has_cloud_table,
        precip,
        visibility_m,
        ground_elev_m,
        winds_aloft,
        magvar_deg: 0.0,
    })
}

// ── terrain airdrome table (harvested in the hooks state) ─────────────────

#[derive(Debug, Clone, Default)]
pub(crate) struct Airdrome {
    pub(crate) name: std::string::String,
    pub(crate) code: Option<std::string::String>,
    /// Reference point, DCS world x / z.
    pub(crate) x: f64,
    pub(crate) z: f64,
    pub(crate) alt_m: f64,
    pub(crate) lat: Option<f64>,
    pub(crate) lon: Option<f64>,
    pub(crate) mgrs: Option<std::string::String>,
    pub(crate) freqs_hz: Vec<f64>,
    /// Runway-end designators as the terrain names them, e.g. ["23L", "05R"].
    pub(crate) runways: Vec<std::string::String>,
    /// True heading of the main runway (Terrain.getRunwayHeading), degrees.
    pub(crate) rwy_heading_deg: Option<f64>,
    /// The bot's own figures for this field from DCS's Mission-Editor weather
    /// model: (temperature C, QFE hPa, wind from deg, wind m/s).
    pub(crate) me_wx: Option<(f64, f64, f64, f64)>,
}

static AIRDROMES: RwLock<Vec<Airdrome>> = RwLock::new(Vec::new());

// Mirrors DCSServerBot's dcsbot.getAirbases (and DCS's own AirdromeData.lua).
const HARVEST_AIRDROMES_LUA: &str = r#"
local okT, Terrain = pcall(require, 'terrain')
if not okT or not Terrain then return nil end
local airdromes = Terrain.GetTerrainConfig('Airdromes')
if not airdromes then return nil end
local sim = DCS or Sim
-- The bot's weather numbers come from DCS's Mission-Editor weather model
-- (Weather.getTemperatureAndPressureAtPoint / getGroundWindAtPoint), run in
-- this hooks state against the mission's weather table -- not from the live
-- mission-state atmosphere. Sample the same model here so the two agree.
local okW, Weather = pcall(require, 'Weather')
local cur = sim and sim.getCurrentMission and sim.getCurrentMission()
local mwx = cur and cur.mission and cur.mission.weather
local wxok = okW and Weather and mwx and pcall(Weather.initAtmospere, mwx)
local function addFreq(list, f)
    if type(f) == 'table' then f = f[1] end
    if type(f) == 'number' then list[#list + 1] = f end
end
local out = {}
for id, a in pairs(airdromes) do
    if a.reference_point and a.abandoned ~= true then
        pcall(function()
            local r = {}
            r.code = a.code
            r.name = a.display_name or (a.names and a.names.en) or tostring(id)
            r.x = a.reference_point.x
            r.z = a.reference_point.y
            r.alt = Terrain.GetHeight(r.x, r.z)
            if wxok then
                local pos = { x = r.x, y = r.alt, z = r.z }
                local okP, t, p = pcall(Weather.getTemperatureAndPressureAtPoint, { position = pos })
                if okP and type(t) == 'number' and type(p) == 'number' then
                    r.me_temp = t
                    r.me_qfe = p / 100
                end
                local okG, w = pcall(Weather.getGroundWindAtPoint, { position = pos })
                if okG and type(w) == 'table' and type(w.v) == 'number' and type(w.a) == 'number' then
                    r.me_wind_ms = w.v
                    r.me_wind_from = math.deg(w.a + math.pi) % 360
                end
            end
            local okL, lat, lon = pcall(Terrain.convertMetersToLatLon, r.x, r.z)
            if okL then r.lat = lat; r.lon = lon end
            local okM, mgrs = pcall(Terrain.GetMGRScoordinates, r.x, r.z)
            if okM and type(mgrs) == 'string' then r.mgrs = mgrs end
            local freqs = {}
            if a.frequency then
                for _, f in pairs(a.frequency) do addFreq(freqs, f) end
            elseif a.radio and sim and sim.getATCradiosData then
                for _, radioId in pairs(a.radio) do
                    local fs = sim.getATCradiosData(radioId)
                    if fs then for _, f in pairs(fs) do addFreq(freqs, f) end end
                end
            end
            r.freqs = freqs
            local rw = {}
            if a.runwayName then
                for _, n in pairs(a.runwayName) do rw[#rw + 1] = tostring(n) end
            end
            r.runways = rw
            if a.roadnet and Terrain.getRunwayHeading then
                local okH, h = pcall(Terrain.getRunwayHeading, a.roadnet)
                if okH and type(h) == 'number' then r.heading = h * 180 / math.pi end
            end
            out[#out + 1] = r
        end)
    end
end
return out
"#;

/// Read the terrain's airdrome table (code, position, MGRS, tower
/// frequencies, runway names/heading). Only the hooks lua state has
/// `require('terrain')`, so this runs from onMissionLoadEnd and the result is
/// shared with the mission state through a static.
pub fn harvest_airdromes(lua: HooksLua) -> Result<()> {
    let v: LuaValue = lua
        .inner()
        .load(HARVEST_AIRDROMES_LUA)
        .set_name("bflib_atis_airdromes")
        .call(())?;
    let LuaValue::Table(tbl) = v else {
        bail!("the terrain airdrome table is not available in this lua state")
    };
    let mut out: Vec<Airdrome> = vec![];
    for r in tbl.sequence_values::<LuaTable>() {
        let Ok(r) = r else { continue };
        let seq_f64 = |k: &str| -> Vec<f64> {
            r.get::<Option<LuaTable>>(k)
                .ok()
                .flatten()
                .map(|t| t.sequence_values::<f64>().filter_map(|v| v.ok()).collect())
                .unwrap_or_default()
        };
        let freqs_hz = seq_f64("freqs");
        let runways: Vec<std::string::String> = r
            .get::<Option<LuaTable>>("runways")
            .ok()
            .flatten()
            .map(|t| {
                t.sequence_values::<std::string::String>()
                    .filter_map(|v| v.ok())
                    .collect()
            })
            .unwrap_or_default();
        let (Ok(x), Ok(z)) = (r.get::<f64>("x"), r.get::<f64>("z")) else {
            continue;
        };
        out.push(Airdrome {
            name: r
                .get::<Option<std::string::String>>("name")
                .ok()
                .flatten()
                .unwrap_or_default(),
            code: r
                .get::<Option<std::string::String>>("code")
                .ok()
                .flatten()
                .filter(|c| !c.is_empty()),
            x,
            z,
            alt_m: r.get::<f64>("alt").unwrap_or(0.0),
            lat: r.get::<Option<f64>>("lat").ok().flatten(),
            lon: r.get::<Option<f64>>("lon").ok().flatten(),
            mgrs: r
                .get::<Option<std::string::String>>("mgrs")
                .ok()
                .flatten()
                .filter(|m| !m.is_empty()),
            freqs_hz,
            runways,
            rwy_heading_deg: r
                .get::<Option<f64>>("heading")
                .ok()
                .flatten()
                .map(|h| h.rem_euclid(360.0)),
            me_wx: (|| {
                Some((
                    r.get::<Option<f64>>("me_temp").ok()??,
                    r.get::<Option<f64>>("me_qfe").ok()??,
                    r.get::<Option<f64>>("me_wind_from").ok()??,
                    r.get::<Option<f64>>("me_wind_ms").ok()??,
                ))
            })(),
        });
    }
    info!(
        "[ATIS] harvested {} airdromes from the terrain ({} with Mission-Editor weather)",
        out.len(),
        out.iter().filter(|a| a.me_wx.is_some()).count()
    );
    *AIRDROMES.write().unwrap_or_else(|e| e.into_inner()) = out;
    Ok(())
}

/// The terrain airdrome whose reference point is nearest `(x, z)`.
fn nearest_airdrome(x: f64, z: f64) -> Option<Airdrome> {
    let ads = AIRDROMES.read().unwrap_or_else(|e| e.into_inner());
    ads.iter()
        .map(|a| (((a.x - x).powi(2) + (a.z - z).powi(2)).sqrt(), a))
        .filter(|(d, _)| *d <= AIRDROME_MATCH_M)
        .min_by(|a, b| a.0.total_cmp(&b.0))
        .map(|(_, a)| a.clone())
}

// ── cloud presets (Config/Effects/clouds.lua) ─────────────────────────────

/// Preset name -> METAR text, parsed out of the DCS install's clouds.lua the
/// same way the bot does (the part of `readableName` after "METAR:").
fn cloud_preset_metar(preset: &str) -> Option<std::string::String> {
    static PRESETS: OnceLock<HashMap<std::string::String, std::string::String>> =
        OnceLock::new();
    PRESETS
        .get_or_init(|| {
            let mut candidates = vec![];
            if let Ok(d) = std::env::current_dir() {
                candidates.push(d.join("Config").join("Effects").join("clouds.lua"));
            }
            if let Some(root) = std::env::current_exe()
                .ok()
                .and_then(|e| e.parent()?.parent().map(|p| p.to_path_buf()))
            {
                candidates.push(root.join("Config").join("Effects").join("clouds.lua"));
            }
            let Some(src) = candidates.iter().find_map(|p| std::fs::read_to_string(p).ok()) else {
                log::warn!("[ATIS] could not read clouds.lua from {candidates:?}; presets shown by name");
                return HashMap::new();
            };
            let mut map = HashMap::new();
            let mut current: Option<std::string::String> = None;
            for line in src.lines() {
                let t = line.trim();
                if let Some(name) = t.strip_suffix('=').map(str::trim) {
                    if !name.is_empty() && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_') {
                        current = Some(name.to_string());
                    }
                } else if (t.starts_with("readableName ") || t.starts_with("readableName="))
                    && let (Some(name), Some(i)) = (current.as_ref(), t.find("METAR:")) {
                        let rest = &t[i + "METAR:".len()..];
                        let end = rest.find(['\'', '"']).unwrap_or(rest.len());
                        let metar = rest[..end].trim();
                        if !metar.is_empty() {
                            map.insert(name.clone(), metar.to_string());
                        }
                    }
            }
            map
        })
        .get(preset)
        .cloned()
}

// ── runways ────────────────────────────────────────────────────────────────

/// Designator number 01-36 for a heading in degrees.
fn rwy_num_for(heading: f64) -> i32 {
    let n = ((heading / 10.0).round() as i32).rem_euclid(36);
    if n == 0 { 36 } else { n }
}

/// Leading digits of a runway-name part, e.g. "31R" -> 31, "09" -> 9.
fn part_num(part: &str) -> Option<i32> {
    part.trim_matches(|c: char| !c.is_ascii_digit())
        .parse()
        .ok()
        .filter(|n| (1..=36).contains(n))
}

/// Leading (up to two) digits of a designator, as the bot reads it
/// (`int(runway[:2])`): "23L" -> 23, "5" -> 5.
fn designator_num(name: &str) -> Option<i32> {
    let digits: std::string::String =
        name.trim().chars().take_while(|c| c.is_ascii_digit()).take(2).collect();
    digits.parse().ok().filter(|n| (1..=36).contains(n))
}

/// The designator parts of a DCS runway name: "13L-31R" -> ["13L", "31R"].
fn name_parts(raw_name: Option<&str>) -> Vec<compact_str::CompactString> {
    raw_name
        .map(|n| {
            n.split(['-', '/', ' '])
                .map(|s| s.trim())
                .filter(|s| !s.is_empty() && part_num(s).is_some())
                .map(compact_str::CompactString::from)
                .collect()
        })
        .unwrap_or_default()
}

/// One runway end as the full ATC needs it: where its threshold is.
pub(crate) struct EndGeometry {
    pub name: compact_str::CompactString,
    /// Landing direction, degrees true.
    pub hdg_true: f64,
    /// Threshold, DCS x (north) and z (east), metres.
    pub thr_x: f64,
    pub thr_z: f64,
    pub length_m: f64,
    pub width_m: f64,
}

/// Which way a runway really points, degrees true. `Runway.course` comes
/// with an inconsistent sign across terrains, so of the course, its negation
/// and their reciprocals take the one nearest the heading its designator
/// implies (`want`).
fn true_axis(course_deg: f64, want: f64) -> f64 {
    [course_deg, -course_deg, course_deg + 180.0, 180.0 - course_deg]
        .into_iter()
        .map(|c| c.rem_euclid(360.0))
        .min_by(|a, b| angle_diff(*a, want).total_cmp(&angle_diff(*b, want)))
        .unwrap_or(want)
}

/// Every runway end of an airbase with its threshold, for the campaign's full
/// ATC (bfdb's `milatc`), which works from the field's geometry. A runway
/// shorter than 300 m (a helipad strip) is left out. `main_hdg` is the
/// terrain's own true heading for the field's main runway, if known.
pub(crate) fn runway_end_geometry(
    lua: MizLua,
    airbase_id: &DcsOid<ClassAirbase>,
    main_hdg: Option<f64>,
    magvar_deg: f64,
) -> Vec<EndGeometry> {
    let Ok(ab) = Airbase::get_instance(lua, airbase_id) else {
        return vec![];
    };
    let Ok(runways) = ab.get_runways() else {
        return vec![];
    };
    let mut raw = vec![];
    for rwy in runways {
        let Ok(rwy) = rwy else { continue };
        let (Ok(course), Ok(c), Ok(len), Ok(width)) =
            (rwy.course(), rwy.position(), rwy.length(), rwy.width())
        else {
            continue;
        };
        if len < 300.0 {
            continue;
        }
        raw.push(RawRunway {
            course_deg: course.to_degrees().rem_euclid(360.0),
            parts: name_parts(rwy.name().ok().as_deref().map(|n| n.as_str())),
            cx: c.0.x,
            cz: c.0.z,
            len,
            width,
        });
    }
    end_geometry(&raw, main_hdg, magvar_deg)
}

/// One runway as `getRunways` reports it.
struct RawRunway {
    /// `course`, degrees, with the terrain's sign.
    course_deg: f64,
    /// Its name's designators, which DCS does not always get right.
    parts: Vec<compact_str::CompactString>,
    /// Centre, DCS x (north) and z (east), metres.
    cx: f64,
    cz: f64,
    len: f64,
    width: f64,
}

/// The difference between two lines (a runway either way), 0-90 degrees.
fn line_diff(a: f64, b: f64) -> f64 {
    let d = angle_diff(a, b);
    d.min(180.0 - d)
}

/// Whether a field's `course` values mean what they say (+1) or their
/// negation (-1), the sign differing between terrains. Decided by the
/// terrain's own heading for the main runway: the sign that lines one of the
/// field's runways up with it. `None` when that heading is not known or
/// neither sign matches it.
fn course_sign(courses: &[f64], main_hdg: Option<f64>) -> Option<f64> {
    let main = main_hdg?;
    let off = |s: f64| {
        courses.iter().map(|c| line_diff(s * c, main)).fold(f64::INFINITY, f64::min)
    };
    let (plus, minus) = (off(1.0), off(-1.0));
    let (s, best) = if plus <= minus { (1.0, plus) } else { (-1.0, minus) };
    (best <= 5.0).then_some(s)
}

/// DCS's designator for a runway end landing on `hdg_true`, if one of the
/// runway's names is within 30 degrees of the end's magnetic heading (so
/// "13L" keeps its letter). A name DCS got wrong ("30" on a strip that lies
/// 029) matches neither end.
fn named_end(
    parts: &[compact_str::CompactString],
    hdg_true: f64,
    magvar_deg: f64,
) -> Option<compact_str::CompactString> {
    let m = true_to_magnetic(hdg_true, magvar_deg);
    parts
        .iter()
        .filter_map(|p| part_num(p).map(|n| (angle_diff(n as f64 * 10.0, m), p)))
        .filter(|(d, _)| *d <= 30.0)
        .min_by(|a, b| a.0.total_cmp(&b.0))
        .map(|(_, p)| p.clone())
}

/// The other end's designator: "12" -> "30", "13L" -> "31R".
fn reciprocal(name: &str) -> Option<compact_str::CompactString> {
    let n = part_num(name)?;
    let r = ((n + 18 - 1) % 36) + 1;
    let side = match name.trim().chars().last() {
        Some('L' | 'l') => "R",
        Some('R' | 'r') => "L",
        Some('C' | 'c') => "C",
        _ => "",
    };
    Some(format_compact!("{r:02}{side}"))
}

/// Both ends of a runway lying `h0`/`h0 + 180` true: DCS's designators where
/// they fit, an end's reciprocal where only the other end's fits, else the
/// number for the heading.
fn end_pair_labels(
    parts: &[compact_str::CompactString],
    h0: f64,
    magvar_deg: f64,
) -> [compact_str::CompactString; 2] {
    let h1 = (h0 + 180.0).rem_euclid(360.0);
    let (a, b) = (named_end(parts, h0, magvar_deg), named_end(parts, h1, magvar_deg));
    let num =
        |h: f64| format_compact!("{:02}", rwy_num_for(true_to_magnetic(h, magvar_deg)));
    let a2 = a
        .clone()
        .or_else(|| b.as_deref().and_then(reciprocal))
        .unwrap_or_else(|| num(h0));
    let b2 = b.or_else(|| a.as_deref().and_then(reciprocal)).unwrap_or_else(|| num(h1));
    [a2, b2]
}

/// The ends of a field's runways. The direction of each runway comes from
/// its `course` with the sign the terrain uses, and its names follow from
/// that; only when the sign cannot be told are the designators trusted to
/// pick the direction, as before.
fn end_geometry(
    runways: &[RawRunway],
    main_hdg: Option<f64>,
    magvar_deg: f64,
) -> Vec<EndGeometry> {
    let courses: Vec<f64> = runways.iter().map(|r| r.course_deg).collect();
    let sign = course_sign(&courses, main_hdg);
    let mut out = vec![];
    for r in runways {
        let ends: Vec<(f64, compact_str::CompactString)> = match sign {
            Some(s) => {
                let h0 = (s * r.course_deg).rem_euclid(360.0);
                let [a, b] = end_pair_labels(&r.parts, h0, magvar_deg);
                vec![(h0, a), ((h0 + 180.0).rem_euclid(360.0), b)]
            }
            None => end_labels(&r.parts, r.course_deg, magvar_deg)
                .into_iter()
                .map(|(want, name)| (true_axis(r.course_deg, want), name))
                .collect(),
        };
        for (h, name) in ends {
            let rad = h.to_radians();
            // the threshold is half a runway back from the centre, against
            // the landing direction
            out.push(EndGeometry {
                name,
                hdg_true: h,
                thr_x: r.cx - rad.cos() * r.len / 2.0,
                thr_z: r.cz - rad.sin() * r.len / 2.0,
                length_m: r.len,
                width_m: r.width,
            });
        }
    }
    out
}

/// Each end of one DCS runway: (true heading the designator implies,
/// designator). Designators (the number) come from DCS's runway name when it
/// has one; each maps to ~num*10 deg magnetic. Only fall back to the raw
/// course heading (`c1`, true) when there is no usable name.
fn end_labels(
    parts: &[compact_str::CompactString],
    c1: f64,
    magvar_deg: f64,
) -> Vec<(f64, compact_str::CompactString)> {
    if parts.len() == 2 {
        parts
            .iter()
            .filter_map(|p| {
                part_num(p).map(|n| {
                    ((n as f64 * 10.0 + magvar_deg).rem_euclid(360.0), p.clone())
                })
            })
            .collect()
    } else if let Some(n) = parts.first().and_then(|p| part_num(p)) {
        let recip = ((n + 18 - 1) % 36) + 1;
        vec![
            ((n as f64 * 10.0 + magvar_deg).rem_euclid(360.0), parts[0].clone()),
            (
                (recip as f64 * 10.0 + magvar_deg).rem_euclid(360.0),
                format_compact!("{recip:02}"),
            ),
        ]
    } else {
        [c1, (c1 + 180.0).rem_euclid(360.0)]
            .into_iter()
            .map(|h| {
                (
                    h,
                    format_compact!(
                        "{:02}",
                        rwy_num_for(true_to_magnetic(h, magvar_deg))
                    ),
                )
            })
            .collect()
    }
}

/// Every runway end DCS reports for the airbase (mission-state getRunways):
/// (heading_deg, designator, course_aligned). The `course_aligned` flag marks
/// the end pointing the same way as DCS's own `course` field for that runway
/// — its "primary" direction, used as the calm-wind tie-break.
///
/// Headings are TRUE throughout. A designator names a magnetic heading, so a
/// named end is placed at `num * 10 + magvar`; they used to be compared as-is
/// with the true course and the true wind, which on a map with a few degrees
/// of variation could hand the duty to the wrong end in a crosswind.
fn runway_ends(
    lua: MizLua,
    airbase_id: &DcsOid<ClassAirbase>,
    magvar_deg: f64,
) -> Option<Vec<(f64, compact_str::CompactString, bool)>> {
    let ab = Airbase::get_instance(lua, airbase_id).ok()?;
    let ab_name = ab
        .as_object()
        .and_then(|o| o.get_name())
        .map(|n| n.to_string())
        .unwrap_or_default();
    let runways = ab.get_runways().ok()?;
    let mut ends: Vec<(f64, compact_str::CompactString, bool)> = Vec::new();
    for rwy in runways {
        let Ok(rwy) = rwy else { continue };
        let Ok(course) = rwy.course() else { continue };
        let raw_name = rwy.name().ok();
        let c1 = course.to_degrees().rem_euclid(360.0);
        let parts = name_parts(raw_name.as_deref().map(|n| n.as_str()));
        // debug, not info: this fires once per runway per airbase on every ATIS
        // regeneration; at info it once made up 86% of the engine log.
        log::debug!(
            "[ATIS_RWY] {ab_name}: runway name={raw_name:?} course={course:.4}rad \
             ({c1:.0}deg) parsed_parts={parts:?}"
        );
        let named = end_labels(&parts, c1, magvar_deg);
        for (h, label) in named {
            ends.push((h, label, angle_diff(h, c1) <= 90.0));
        }
    }
    Some(ends)
}

/// Pick the runway end best aligned with the wind, reported with the real DCS
/// designator (so it can't name a runway the airfield doesn't have).
fn active_runway(
    lua: MizLua,
    airbase_id: &DcsOid<ClassAirbase>,
    wind_from_deg: f64,
    wind_speed_kts: f64,
    magvar_deg: f64,
) -> Option<compact_str::CompactString> {
    // `wind_from_deg` is true, and so are the ends' headings
    let ends = runway_ends(lua, airbase_id, magvar_deg)?;
    // Wind ≥ 3 kt: land into it. Calm: use the runway's own primary (course-
    // aligned) direction, then the lower-numbered end as a final tie-break.
    // Only truly still air has no direction. This was 3 kt, so a 2 kt
    // northerly at Gudauta fell through to the primary end and called 15
    // active while the bot (and the wind) said 33.
    let calm = wind_speed_kts < 0.5;
    let best = ends.iter().min_by(|a, b| {
        if calm {
            b.2.cmp(&a.2).then(a.0.total_cmp(&b.0))
        } else {
            angle_diff(wind_from_deg, a.0).total_cmp(&angle_diff(wind_from_deg, b.0))
        }
    });
    best.map(|(_, l, _)| l.clone())
}

/// "Runways (# = active): 23L# 238° | 05R 058°". With the terrain's runway
/// names the active marking is the bot's rule: every end whose designator is
/// within 90° of the wind it lands into. Headings pair the terrain's main
/// runway heading with the end it points along.
fn runways_line(
    lua: MizLua,
    ad: Option<&Airdrome>,
    airbase_id: Option<&DcsOid<ClassAirbase>>,
    wx: &WeatherData,
) -> compact_str::CompactString {
    if let Some(ad) = ad.filter(|a| !a.runways.is_empty()) {
        let parts: Vec<std::string::String> = ad
            .runways
            .iter()
            .map(|name| {
                let num = designator_num(name);
                let mut s = name.clone();
                // designators are magnetic, so is the wind they're held against
                if num.is_some_and(|n| {
                    angle_diff(wx.wind_from_mag(), n as f64 * 10.0) <= 90.0
                }) {
                    s.push('#');
                }
                let hdg = num.and_then(|n| {
                    let h = ad.rwy_heading_deg?;
                    [h, (h + 180.0).rem_euclid(360.0)]
                        .into_iter()
                        .find(|c| angle_diff(*c, n as f64 * 10.0) <= 45.0)
                });
                if let Some(h) = hdg {
                    let _ = write!(s, " {:03}°", (h.round() as u32) % 360);
                }
                s
            })
            .collect();
        return format_compact!("\nRunways (# = active): {}", parts.join(" | "));
    }
    // No terrain table: fall back to the mission state's getRunways.
    let Some(ab_id) = airbase_id else { return Default::default() };
    let Some(ends) = runway_ends(lua, ab_id, wx.magvar_deg) else {
        return Default::default();
    };
    if ends.is_empty() {
        return Default::default();
    }
    let active =
        active_runway(lua, ab_id, wx.wind_from_deg, wx.wind_speed_kts, wx.magvar_deg);
    let parts: Vec<std::string::String> = ends
        .iter()
        .map(|(h, l, _)| {
            let mark = if active.as_ref() == Some(l) { "#" } else { "" };
            format!("{l}{mark} {:03}°M", heading_deg(true_to_magnetic(*h, wx.magvar_deg)))
        })
        .collect();
    format_compact!("\nRunways (# = active): {}", parts.join(" | "))
}

fn angle_diff(a: f64, b: f64) -> f64 {
    let diff = (a - b).rem_euclid(360.0);
    if diff > 180.0 { 360.0 - diff } else { diff }
}

// ── formatting ─────────────────────────────────────────────────────────────

/// 13780 -> "13,780"
fn thousands(n: i64) -> std::string::String {
    let digits = n.unsigned_abs().to_string();
    let mut out = std::string::String::with_capacity(digits.len() + digits.len() / 3 + 1);
    if n < 0 {
        out.push('-');
    }
    for (i, c) in digits.chars().enumerate() {
        if i > 0 && (digits.len() - i).is_multiple_of(3) {
            out.push(',');
        }
        out.push(c);
    }
    out
}

/// N32°42'14" / E036°24'49" (truncated seconds, like the bot).
fn dms(v: f64, pos: char, neg: char, deg_width: usize) -> std::string::String {
    let h = if v >= 0.0 { pos } else { neg };
    let a = v.abs();
    let d = a.trunc();
    let m = ((a - d) * 60.0).trunc();
    let s = (((a - d) * 60.0 - m) * 60.0).trunc().min(59.0);
    format!("{h}{:0w$}°{:02}'{:02}\"", d as u32, m as u32, s as u32, w = deg_width)
}

/// Cloud line. A preset shows its METAR text; an authored layer shows base
/// (MSL, as the mission sets it), thickness and density, as the bot does.
fn clouds_line(wx: &WeatherData) -> compact_str::CompactString {
    let base_ft = thousands((wx.cloud_base_m * M_TO_FT + 0.5) as i64);
    if let Some(p) = wx.cloud_preset.as_deref() {
        return match cloud_preset_metar(p) {
            Some(metar) => format_compact!("\nClouds: {metar} (base {base_ft} ft MSL)"),
            None => format_compact!("\nClouds: preset {p}, base {base_ft} ft MSL"),
        };
    }
    if !wx.has_cloud_table {
        return compact_str::CompactString::from("\nClouds: n/a");
    }
    let thick = wx
        .cloud_thickness_m
        .map(|t| format!(" | {} ft thick", thousands((t * M_TO_FT + 0.5) as i64)))
        .unwrap_or_default();
    format_compact!(
        "\nClouds: base {base_ft} ft MSL{thick} | density {}/10{}",
        wx.cloud_density,
        if wx.cloud_density == 0 { " (clear)" } else { "" },
    )
}

fn visibility_line(vis_m: f64) -> compact_str::CompactString {
    if vis_m >= 10000.0 {
        compact_str::CompactString::from("\nVisibility: 10 km (+) / 6 SM (+)")
    } else {
        format_compact!(
            "\nVisibility: {} m / {:.2} SM",
            thousands(vis_m as i64),
            vis_m / M_PER_SM
        )
    }
}

/// "219° @ 19 kts / 10 m/s"; knots truncated like the bot.
fn wind_str(wx: &WeatherData) -> compact_str::CompactString {
    let kts = (wx.wind_speed_ms * MS_TO_KTS) as u32;
    if kts == 0 {
        return compact_str::CompactString::from("calm");
    }
    format_compact!(
        "{:03}° ({:03}°M) @ {kts} kts / {:.0} m/s{}",
        heading_deg(wx.wind_from_deg),
        heading_deg(wx.wind_from_mag()),
        wx.wind_speed_ms,
        // Dynamic weather: sampled live, so it can differ from the bot's.
        if wx.wind_live { " (live)" } else { "" },
    )
}

/// "1022 hPa | 30.19 inHg | 766 mmHg"; hPa truncated like the bot.
fn pressure_str(hpa: f64) -> compact_str::CompactString {
    format_compact!(
        "{} hPa | {:.2} inHg | {:.0} mmHg",
        hpa as i64,
        hpa * HPA_TO_INHG,
        hpa * HPA_TO_MMHG
    )
}

fn case_advisory(wx: &WeatherData) -> &'static str {
    if !wx.has_clouds() {
        "CASE I"
    } else if wx.cloud_base_m < 305.0 {
        "CASE III"
    } else if wx.cloud_base_m < 914.0 {
        "CASE II"
    } else {
        "CASE I"
    }
}

fn temp_sign(t: f64) -> &'static str {
    if t >= 0.0 { "+" } else { "" }
}

fn c_to_f(c: f64) -> f64 {
    c * 9.0 / 5.0 + 32.0
}

/// "+18°C (64°F)"
fn temp_both(c: f64) -> compact_str::CompactString {
    let f = c_to_f(c);
    format_compact!("{}{:.0}°C ({}{:.0}°F)", temp_sign(c), c, temp_sign(f), f)
}

/// "13kt (7m/s)"
fn wind_speed_both(kts: f64) -> compact_str::CompactString {
    format_compact!("{:.0}kt ({:.0}m/s)", kts, kts * 0.514444)
}

fn format_winds_aloft(winds: &[AltitudeWind]) -> compact_str::CompactString {
    if winds.is_empty() {
        return Default::default();
    }
    let mut s = compact_str::CompactString::from("\nWinds/Temps Aloft (MSL):");
    for w in winds {
        let alt_m = (w.alt_ft as f64 / M_TO_FT).round() as u32;
        let _ = write!(
            s,
            "\n  {alt:>5}ft/{alt_m}m: {wdir:03}°/{wspd} {temp}",
            alt = w.alt_ft,
            wdir = (w.wind_from_deg.round() as u32) % 360,
            wspd = wind_speed_both(w.wind_speed_kts),
            temp = temp_both(w.temp_c),
        );
    }
    s
}

/// One line of winds aloft at fixed heights above the ground at `(x, z)`,
/// live from DCS: "Winds aloft AGL (°T/kt): 1000ft 270/12, 2000ft 280/18, ...".
/// True, like the leading figure of the surface wind. Empty when DCS gives no
/// wind at any of the heights.
pub(crate) fn winds_aloft_agl_line(
    lua: MizLua,
    x: f64,
    z: f64,
) -> compact_str::CompactString {
    let ground_elev_m = dcso3::land::Land::singleton(lua)
        .and_then(|land| land.get_height(dcso3::LuaVec2(dcso3::Vector2::new(x, z))))
        .unwrap_or(0.0);
    let mut s = compact_str::CompactString::from("\nWinds aloft AGL (°T/kt):");
    let mut sep = " ";
    for alt_ft in WINDS_ALOFT_AGL_FT {
        let y = ground_elev_m + alt_ft as f64 / M_TO_FT;
        match wind_at(lua, x, y, z) {
            Ok((dir, spd_ms)) => {
                let kts = (spd_ms * MS_TO_KTS).round() as u32;
                if kts == 0 {
                    let _ = write!(s, "{sep}{alt_ft}ft calm");
                } else {
                    let _ = write!(s, "{sep}{alt_ft}ft {:03}/{kts}", heading_deg(dir));
                }
                sep = ", ";
            }
            Err(e) => log::debug!("[ATIS] getWind at {alt_ft}ft AGL failed: {e:?}"),
        }
    }
    if sep == " " { Default::default() } else { s }
}

/// Where a slot's field weather is sampled, `(x, z)`: the terrain airdrome's
/// reference point for an airbase (as the ATIS does), the objective otherwise.
pub(crate) fn slot_field_point(db: &Db, slot: &SlotId) -> Option<(f64, f64)> {
    let oid = db.ephemeral.get_slot_info(slot)?.objective;
    let obj = db.persisted.objectives.get(&oid)?;
    let pos = obj.pos();
    let ad = if obj.kind().is_airbase() { nearest_airdrome(pos.x, pos.y) } else { None };
    Some(ad.map(|a| (a.x, a.z)).unwrap_or((pos.x, pos.y)))
}

/// The shared surface-weather block: temperature, wind, visibility, clouds,
/// precipitation, QFE and QNH.
fn surface_block(wx: &WeatherData, with_qfe: bool) -> compact_str::CompactString {
    let mut s = format_compact!(
        "\nTemperature: {}{:.1}°C ({}{:.0}°F)\nSurface Wind: {}{}{}",
        temp_sign(wx.temp_c),
        wx.temp_c,
        temp_sign(c_to_f(wx.temp_c)),
        c_to_f(wx.temp_c),
        wind_str(wx),
        visibility_line(wx.visibility_m),
        clouds_line(wx),
    );
    if wx.precip {
        s.push_str("\nPrecipitation: yes");
    }
    if with_qfe {
        let _ = write!(s, "\nQFE: {}", pressure_str(wx.qfe_hpa));
    }
    let _ = write!(s, "\nQNH: {}", pressure_str(wx.qnh_hpa));
    s
}

pub(crate) fn is_aircraft_slot(db: &Db, slot: &SlotId) -> bool {
    let sifo = match db.ephemeral.get_slot_info(slot) {
        Some(s) => s,
        None => return false,
    };
    if let Some(tags) = db.ephemeral.cfg.unit_classification.get(&sifo.typ) {
        tags.contains(UnitTag::Aircraft) || tags.contains(UnitTag::Helicopter)
    } else {
        false
    }
}

/// A carrier group's recovery deck as it is now: its position (DCS x, z) and
/// what the campaign's Marshal needs of it.
fn carrier_now(
    lua: MizLua,
    db: &Db,
    oid: &bfprotocols::db::objective::ObjectiveId,
) -> Option<(Vector2, bfprotocols::atc::AtcCarrier)> {
    let name =
        crate::navaids::recovery_deck(&db.persisted, oid, &db.ephemeral.cfg.navaids)?;
    let u = dcso3::unit::Unit::get_by_name(lua, &name).ok()?;
    let p = u.get_position().ok()?;
    let v = u.get_velocity().map(|v| v.0).unwrap_or_default();
    let typ = u.get_type_name().map(|t| t.to_string()).unwrap_or_default();
    Some((
        Vector2::new(p.p.0.x, p.p.0.z),
        bfprotocols::atc::AtcCarrier {
            unit_type: typ,
            heading_true: dcso3::azumith3d(p.x.0).to_degrees().rem_euclid(360.0),
            speed_kts: (v.x * v.x + v.z * v.z).sqrt() * MS_TO_KTS,
        },
    ))
}

pub(crate) fn carrier_brc(db: &Db, kind: &ObjectiveKind) -> u32 {
    let carrier_template = match kind {
        ObjectiveKind::CarrierGroup { carrier_template, .. } => carrier_template,
        _ => return 0,
    };
    let group = db
        .persisted
        .groups
        .into_iter()
        .find(|(_, g)| g.template_name.starts_with(carrier_template.as_str()));
    let (_, group) = match group {
        Some(g) => g,
        None => return 0,
    };
    for uid in group.units.into_iter() {
        if let Some(unit) = db.persisted.units.get(uid)
            && !unit.dead
        {
            let deg = unit.heading.to_degrees().rem_euclid(360.0);
            return deg.round() as u32 % 360;
        }
    }
    0
}

/// Returns `Ok(true)` if a report was sent, `Ok(false)` if there was no slot
/// context to build one from (caller can fall back to a general brief).
/// Swap in the bot's own numbers for a field -- DCS's Mission-Editor weather
/// model sampled at the airdrome reference point (see HARVEST_AIRDROMES_LUA)
/// -- and derive QNH the bot's way, so the two ATIS panels players get on
/// spawn agree to the hPa. The live atmosphere stays the fallback.
fn apply_me_weather(wx: &mut WeatherData, ad: &Airdrome) {
    let Some((temp_c, qfe_hpa, wind_from, wind_ms)) = ad.me_wx else { return };
    wx.temp_c = temp_c;
    wx.qfe_hpa = qfe_hpa;
    wx.qnh_hpa = qfe_hpa + ad.alt_m * QFE_TO_QNH_HPA_PER_M;
    wx.qnh_inhg = wx.qnh_hpa * HPA_TO_INHG;
    wx.wind_from_deg = wind_from;
    wx.wind_speed_ms = wind_ms;
    wx.wind_speed_kts = wind_ms * MS_TO_KTS;
    wx.wind_live = false;
    wx.ground_elev_m = ad.alt_m;
}

/// The airfield ATIS in DCSServerBot's layout, line for line, so the two
/// panels a player gets on spawn read the same: title, Code, Position
/// (lat | lon | MGRS), Altitude, Tower Frequencies, Runways (# = active),
/// Heading, Temperature, Surface Wind, Visibility, Cloud Cover, QFE, QNH.
fn bot_layout_atis(
    lua: MizLua,
    obj_name: &str,
    ad: Option<&Airdrome>,
    ab_id: Option<&DcsOid<ClassAirbase>>,
    wx: &WeatherData,
    px: f64,
    pz: f64,
) -> compact_str::CompactString {
    const RULE: &str = "\n==============================";
    let title = format_compact!("ATIS-REPORT FOR {}", obj_name.to_uppercase());
    let mut m = format_compact!("{title}\n{}", "=".repeat(title.chars().count()));
    if let Some(code) = ad.and_then(|a| a.code.as_deref()) {
        let _ = write!(m, "\nCode: {code}");
    }
    let ll = ad.and_then(|a| Some((a.lat?, a.lon?))).or_else(|| {
        dcso3::coord::Coord::singleton(lua)
            .ok()?
            .lo_to_ll(dcso3::LuaVec3(dcso3::Vector3::new(px, wx.ground_elev_m, pz)))
            .ok()
            .map(|l| (l.latitude, l.longitude))
    });
    if let Some((lat, lon)) = ll {
        let mgrs = ad.and_then(|a| a.mgrs.clone()).or_else(|| {
            let g =
                dcso3::coord::Coord::singleton(lua).ok()?.ll_to_mgrs(lat, lon).ok()?;
            Some(format!(
                "{} {} {:05} {:05}",
                g.utm_zone,
                g.mgrs_digraph,
                g.easting as u32 % 100_000,
                g.northing as u32 % 100_000
            ))
        });
        let _ = write!(
            m,
            "\nPosition: {} | {}",
            dms(lat, 'N', 'S', 2),
            dms(lon, 'E', 'W', 3)
        );
        if let Some(mgrs) = mgrs {
            let _ = write!(m, " | {mgrs}");
        }
    }
    let _ = write!(m, "\nAltitude: {} ft", (wx.ground_elev_m * M_TO_FT) as i64);
    m.push_str(RULE);
    if let Some(a) = ad.filter(|a| !a.freqs_hz.is_empty()) {
        let f: Vec<std::string::String> =
            a.freqs_hz.iter().map(|hz| format!("{:.3} MHz", hz / 1_000_000.0)).collect();
        let _ = write!(m, "\nTower Frequencies: {}", f.join(" | "));
    }
    match ad.filter(|a| !a.runways.is_empty()) {
        Some(a) => {
            // The bot's rule: every end within 90 deg of the wind is active.
            let parts: Vec<std::string::String> = a
                .runways
                .iter()
                .map(|name| {
                    let active = designator_num(name).is_some_and(|n| {
                        angle_diff(wx.wind_from_mag(), n as f64 * 10.0) <= 90.0
                    });
                    if active { format!("{name}#") } else { name.clone() }
                })
                .collect();
            let _ = write!(m, "\nRunways (# = active): {}", parts.join(" | "));
            if let Some(h) = a.rwy_heading_deg {
                let _ = write!(
                    m,
                    "\nHeading: {}° | {}°",
                    ((h + 180.0).rem_euclid(360.0)) as u32,
                    (h as u32) % 360
                );
            }
        }
        None => m.push_str(&runways_line(lua, None, ab_id, wx)),
    }
    m.push_str(RULE);
    let _ = write!(m, "\nTemperature: {:.2}° C", wx.temp_c);
    let kts = (wx.wind_speed_ms * MS_TO_KTS) as u32;
    let dir = match (wx.wind_from_deg.round() as u32) % 360 {
        0 => 360,
        d => d,
    };
    // True, to agree with the bot's panel, with the magnetic figure a pilot
    // actually flies alongside it.
    let _ = write!(
        m,
        "\nSurface Wind: {dir}° ({:03}°M) @ {kts} kts{}",
        heading_deg(wx.wind_from_mag()),
        if wx.wind_live { " (live)" } else { "" }
    );
    m.push_str(&visibility_line(wx.visibility_m));
    match wx.cloud_preset.as_deref() {
        Some(p) => {
            let _ = write!(
                m,
                "\nCloud Cover: {}",
                cloud_preset_metar(p).unwrap_or_else(|| p.to_string())
            );
        }
        None if wx.has_cloud_table && wx.cloud_density > 0 => {
            let _ = write!(
                m,
                "\nClouds: Base {} ft | Thickness {} ft",
                thousands((wx.cloud_base_m * M_TO_FT + 0.5) as i64),
                thousands((wx.cloud_thickness_m.unwrap_or(0.0) * M_TO_FT + 0.5) as i64)
            );
        }
        None => m.push_str("\nClouds: n/a"),
    }
    if wx.precip {
        m.push_str("\nPrecipitation: yes");
    }
    let _ = write!(
        m,
        "\nQFE: {} hPa | {:.2} inHg",
        wx.qfe_hpa as i64,
        wx.qfe_hpa * HPA_TO_INHG
    );
    let _ = write!(
        m,
        "\nQNH: {} hPa | {:.2} inHg",
        wx.qnh_hpa as i64,
        wx.qnh_hpa * HPA_TO_INHG
    );
    m
}

fn send_atis(lua: MizLua, ctx: &mut Context, slot: SlotId, full: bool) -> Result<bool> {
    let (oid, miz_gid) = match ctx.db.ephemeral.get_slot_info(&slot) {
        Some(s) => (s.objective, s.miz_gid),
        None => return Ok(false),
    };

    let obj = match ctx.db.persisted.objectives.get(&oid) {
        Some(o) => o,
        None => return Ok(false),
    };

    let pos = obj.pos();
    let obj_name = obj.name().to_string();
    let magvar = magnetic_variation_deg(lua, &ctx.db.ephemeral.cfg);

    let msg: compact_str::CompactString = if obj.kind().is_carrier_group() {
        let mut wx = fetch_weather(lua, pos.x, pos.y)?;
        wx.magvar_deg = magvar;
        // The ship's heading is true; the BRC a pilot sets is magnetic.
        let brc_deg = heading_deg(true_to_magnetic(
            carrier_brc(&ctx.db, obj.kind()) as f64,
            magvar,
        ));
        let mut m = format_compact!(
            "CARRIER ATIS - {name}\nBRC: {brc:03}°M\nRecovery: {case}",
            name = obj_name.to_uppercase(),
            brc = brc_deg,
            case = case_advisory(&wx),
        );
        m.push_str(&surface_block(&wx, false));
        if full {
            m.push_str(&winds_aloft_agl_line(lua, pos.x, pos.y));
            m.push_str(&format_winds_aloft(&wx.winds_aloft));
        }
        m
    } else if obj.kind().is_airbase() {
        // Weather is taken at the airdrome reference point, the same point the
        // bot samples, so elevation, temperature and QFE line up with it.
        let ad = nearest_airdrome(pos.x, pos.y);
        let (px, pz) = ad.as_ref().map(|a| (a.x, a.z)).unwrap_or((pos.x, pos.y));
        let mut wx = fetch_weather(lua, px, pz)?;
        wx.magvar_deg = magvar;
        if let Some(a) = ad.as_ref() {
            apply_me_weather(&mut wx, a);
        }
        if log::log_enabled!(log::Level::Debug) {
            let live = wind_at(lua, px, wx.ground_elev_m + SURFACE_WIND_AGL_M, pz).ok();
            log::debug!(
                "[ATIS_WIND] {obj_name} (airdrome {:?}): elev {:.1}m; surface {:.0}/{:.1}kt \
                 (live={}); getWind @10m AGL {:?}",
                ad.as_ref().map(|a| (a.name.as_str(), a.alt_m)),
                wx.ground_elev_m,
                wx.wind_from_deg,
                wx.wind_speed_kts,
                wx.wind_live,
                live.map(|(d, s)| (d.round(), (s * MS_TO_KTS).round())),
            );
        }
        let ab_id = ctx.db.ephemeral.get_airbase_by_oid(&oid);
        let mut m = bot_layout_atis(lua, &obj_name, ad.as_ref(), ab_id, &wx, px, pz);
        if full {
            m.push_str(&winds_aloft_agl_line(lua, px, pz));
            m.push_str(&format_winds_aloft(&wx.winds_aloft));
        }
        m
    } else {
        return Ok(false);
    };

    ctx.db.ephemeral.msgs().panel_to_group(30, false, miz_gid, msg);
    Ok(true)
}

/// A general surface-weather brief at `pos`, for when there's no slot/field
/// context (e.g. the F10 "Weather" item used from the map or a ground slot).
pub fn send_weather_brief(
    lua: MizLua,
    ctx: &mut Context,
    gid: GroupId,
    pos: Vector2,
) -> Result<()> {
    let mut wx = fetch_weather(lua, pos.x, pos.y)?;
    wx.magvar_deg = magnetic_variation_deg(lua, &ctx.db.ephemeral.cfg);
    let mut msg = format_compact!(
        "WEATHER (general)\nElevation: {} ft / {} m",
        (wx.ground_elev_m * M_TO_FT) as i64,
        wx.ground_elev_m.round() as i64
    );
    msg.push_str(&surface_block(&wx, true));
    msg.push_str(&winds_aloft_agl_line(lua, pos.x, pos.y));
    ctx.db.ephemeral.msgs().panel_to_group(30, false, gid, msg);
    Ok(())
}

/// On-demand full weather report (surface + winds/temp aloft) for the
/// player's current slot, triggered via the `-weather` chat command.
/// `Ok(false)` when the player isn't in a slot at a known field.
pub fn send_full_weather(lua: MizLua, ctx: &mut Context, slot: SlotId) -> Result<bool> {
    send_atis(lua, ctx, slot, true)
}

pub fn publish_weather(lua: MizLua, ctx: &mut Context) -> Result<()> {
    // Use map origin as reference point for dashboard weather
    let wx = fetch_weather(lua, 0.0, 0.0)?;
    ctx.db.ephemeral.stat(Stat::Weather {
        temp_c: wx.temp_c,
        wind_speed_kts: wx.wind_speed_kts,
        wind_from_deg: wx.wind_from_deg,
        cloud_base_m: wx.cloud_base_m,
        qnh_hpa: wx.qnh_hpa,
        cloud_density: Some(wx.cloud_density),
        visibility_m: Some(wx.visibility_m),
    });
    Ok(())
}

/// How long a land field's weather, runways and geometry are reused in the ATC
/// picture before they are read from DCS again. Reading them costs about 10 to
/// 40 ms a field, so rebuilding every field on each query (bfdb asks every few
/// seconds per side) stalled the server for 1 to 4 s with ~90 fields held.
const ATC_FIELD_TTL: std::time::Duration = std::time::Duration::from_secs(60);
/// Fields rebuilt per query once warm, so the cached entries go stale at
/// different moments instead of all falling due together.
const ATC_REFRESH_PER_QUERY: usize = 6;

/// A land field's last built ATC entry, checked against the objective it came
/// from (name and position) so a new mission's objective reusing the id is
/// never served the old field.
struct AtcFieldCache {
    built: std::time::Instant,
    name: std::string::String,
    pos: (f64, f64),
    entry: bfprotocols::atc::AtcAirfield,
}

thread_local! {
    static ATC_FIELDS: std::cell::RefCell<HashMap<std::string::String, AtcFieldCache>> =
        std::cell::RefCell::new(HashMap::new());
}

/// Build one coalition's ATC picture: every field it holds, with the same
/// weather and active-runway figures the text ATIS reports, plus its aircraft.
///
/// Lives here rather than in `admin.rs` so it reuses `fetch_weather` and
/// `active_runway` directly — a spoken ATIS and the F10 text ATIS can then
/// never disagree about the wind or the duty runway.
pub(crate) fn query_atc(
    lua: MizLua,
    ctx: &Context,
    side: dcso3::coalition::Side,
) -> bfprotocols::atc::AtcPicture {
    use bfprotocols::atc::{AtcAirfield, AtcPicture, AtcRunway, AtcTraffic};
    use dcso3::airbase::Airbase;
    use dcso3::object::DcsObject as _;
    use std::string::String as StdString;

    let db = &ctx.db;
    // Everything in this picture is read out to pilots by bfdb's voice ATC,
    // so its bearings (wind, BRC, runway headings, field bearing) are magnetic.
    let magvar = magnetic_variation_deg(lua, &db.ephemeral.cfg);
    let mag = |true_deg: f64| heading_deg(true_to_magnetic(true_deg, magvar)) as u16;
    let coord = dcso3::coord::Coord::singleton(lua).ok();
    let to_ll = |x: f64, z: f64| -> (f64, f64) {
        coord
            .as_ref()
            .and_then(|c| c.lo_to_ll(dcso3::LuaVec3(dcso3::Vector3::new(x, 0.0, z))).ok())
            .map(|ll| (ll.latitude, ll.longitude))
            .unwrap_or((0.0, 0.0))
    };

    let mut airfields: Vec<AtcAirfield> = vec![];
    let mut refreshes = ATC_REFRESH_PER_QUERY;
    for (oid, obj) in &db.persisted.objectives {
        if obj.owner != side {
            continue;
        }
        let is_carrier = obj.kind().is_carrier_group();
        // A FOB gets a Tower of its own for its helicopters: no runways.
        let is_fob = matches!(obj.kind(), ObjectiveKind::Fob);
        if !obj.kind().is_airbase() && !is_carrier && !is_fob {
            continue;
        }
        // A land field doesn't move and its weather drifts slowly: reuse its
        // last entry, with the objective's own state (logistics, health,
        // threat) always read fresh. Carriers steam, so they're built live.
        let key = format_compact!("{oid}").to_string();
        if !is_carrier {
            let p = obj.pos();
            let cached = ATC_FIELDS.with_borrow(|c| {
                c.get(&key)
                    .filter(|f| f.name == obj.name() && f.pos == (p.x, p.y))
                    .map(|f| (f.built.elapsed() < ATC_FIELD_TTL, f.entry.clone()))
            });
            if let Some((fresh, mut entry)) = cached {
                if fresh || refreshes == 0 {
                    entry.logi = obj.logi();
                    entry.health = obj.health();
                    entry.supply = obj.supply();
                    entry.fuel = obj.fuel();
                    entry.threatened = obj.threatened();
                    entry.open = obj.logi() > 0 && obj.health() > 0;
                    airfields.push(entry);
                    continue;
                }
                refreshes -= 1;
            }
        }
        let mut pos = obj.pos();
        // A carrier is where its recovery deck is now, not where the task
        // force's objective was placed.
        let carrier =
            is_carrier.then(|| carrier_now(lua, db, oid)).flatten().map(|(p, c)| {
                pos = p;
                c
            });
        // Same sample point as the text ATIS: the airdrome reference point.
        let (px, pz) = if is_carrier || is_fob {
            (pos.x, pos.y)
        } else {
            nearest_airdrome(pos.x, pos.y).map(|a| (a.x, a.z)).unwrap_or((pos.x, pos.y))
        };
        let Ok(mut wx) = fetch_weather(lua, px, pz) else {
            continue;
        };
        wx.magvar_deg = magvar;
        let (lat, lon) = to_ll(pos.x, pos.y);
        let (qfe_hpa, qfe_inhg) = (wx.qfe_hpa, wx.qfe_hpa * HPA_TO_INHG);

        // Runways, straight from DCS — no per-map table needed.
        let ab = if is_fob { None } else { db.ephemeral.get_airbase_by_oid(oid) };
        let mut runways: Vec<AtcRunway> = vec![];
        if let Some(ab_id) = ab
            && let Ok(abase) = Airbase::get_instance(lua, ab_id)
            && let Ok(seq) = abase.get_runways()
        {
            for r in seq {
                let Ok(r) = r else { continue };
                let course = r.course().unwrap_or(0.0).to_degrees().rem_euclid(360.0);
                runways.push(AtcRunway {
                    name: r.name().map(|n| n.to_string()).unwrap_or_default(),
                    heading: mag(course),
                    length_m: r.length().unwrap_or(0.0) as u32,
                    width_m: r.width().unwrap_or(0.0) as u32,
                    thr_lat: None,
                    thr_lon: None,
                });
            }
        }
        let active_runway = ab
            .and_then(|ab_id| {
                active_runway(lua, ab_id, wx.wind_from_deg, wx.wind_speed_kts, magvar)
            })
            .map(|r| r.to_string());
        // The same ends with their thresholds, true, for the full ATC. The
        // terrain's main-runway heading settles which way the runways lie.
        let main_hdg = (!is_carrier && !is_fob)
            .then(|| nearest_airdrome(pos.x, pos.y))
            .flatten()
            .and_then(|a| a.rwy_heading_deg);
        let ends: Vec<AtcRunway> = ab
            .map(|ab_id| runway_end_geometry(lua, ab_id, main_hdg, magvar))
            .unwrap_or_default()
            .into_iter()
            .map(|e| {
                let (lat, lon) = to_ll(e.thr_x, e.thr_z);
                AtcRunway {
                    name: e.name.to_string(),
                    heading: (e.hdg_true.round() as u16) % 360,
                    length_m: e.length_m as u32,
                    width_m: e.width_m as u32,
                    thr_lat: Some(lat),
                    thr_lon: Some(lon),
                }
            })
            .collect();

        // Dewpoint from temperature and the cloud base (the standard
        // spread/lapse approximation — DCS models no humidity of its own).
        let base_agl_m = (wx.cloud_base_m - wx.ground_elev_m).max(0.0);
        let dewpoint_c = wx.temp_c - (base_agl_m * M_TO_FT / 1000.0) * 4.4 / 2.5;

        let entry = AtcAirfield {
            id: key.clone(),
            name: obj.name().to_string(),
            lat,
            lon,
            elev_ft: (wx.ground_elev_m * M_TO_FT) as i32,
            kind: StdString::from(if is_carrier {
                "carrier"
            } else if is_fob {
                "fob"
            } else {
                "airbase"
            }),
            runways,
            active_runway,
            brc: is_carrier.then(|| {
                mag(carrier
                    .as_ref()
                    .map(|c| c.heading_true)
                    .unwrap_or_else(|| carrier_brc(db, obj.kind()) as f64))
            }),
            carrier,
            ends,
            magvar_deg: magvar,
            wind_from_deg: mag(wx.wind_from_deg),
            wind_speed_kts: wx.wind_speed_kts as u16,
            qnh_inhg: wx.qnh_inhg,
            qnh_hpa: wx.qnh_hpa,
            qfe_inhg,
            qfe_hpa,
            temp_c: wx.temp_c.round() as i16,
            dewpoint_c: dewpoint_c as i16,
            visibility_m: wx.visibility_m as u32,
            cloud_base_ft: (wx.has_clouds() && wx.cloud_base_m > 0.0)
                .then_some((wx.cloud_base_m * M_TO_FT) as i32),
            cloud_cover: wx
                .cloud_preset
                .as_ref()
                .map(|p| cloud_preset_metar(p).unwrap_or_else(|| p.to_string())),
            precipitation: wx.precip,
            recovery_case: is_carrier.then(|| match case_advisory(&wx) {
                "CASE III" => 3u8,
                "CASE II" => 2,
                _ => 1,
            }),
            logi: obj.logi(),
            health: obj.health(),
            supply: obj.supply(),
            fuel: obj.fuel(),
            threatened: obj.threatened(),
            // A field with its logistics flattened can't turn aircraft round,
            // so ATIS calls it closed rather than pretending otherwise.
            open: obj.logi() > 0 && obj.health() > 0,
        };
        if !is_carrier {
            ATC_FIELDS.with_borrow_mut(|c| {
                c.insert(
                    key,
                    AtcFieldCache {
                        built: std::time::Instant::now(),
                        name: obj.name().to_string(),
                        pos: (pos.x, pos.y),
                        entry: entry.clone(),
                    },
                )
            });
        }
        airfields.push(entry);
    }

    // Aircraft on this side, with the field each is nearest to.
    let mut traffic: Vec<AtcTraffic> = vec![];
    for (ucid, player, inst) in db.instanced_players() {
        if player.side != side {
            continue;
        }
        let unit = player
            .current_slot
            .as_ref()
            .and_then(|(slot, _)| db.ephemeral.slot_instance_unit(lua, slot).ok());
        let unit_id = unit
            .as_ref()
            .and_then(|u| u.id().ok())
            .map(|id| id.inner())
            .filter(|id| *id > 0)
            .map(|id| id as u64);
        let callsign = unit
            .as_ref()
            .and_then(|u| u.get_callsign().ok())
            .map(|s| s.to_string())
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| player.name.to_string());
        // the controllers' wake classes, traffic calls and helicopter
        // procedures need the type
        let rotary = unit.as_ref().and_then(|u| u.get_category().ok())
            == Some(dcso3::unit::UnitCategory::Helicopter);
        let unit_type = unit
            .as_ref()
            .and_then(|u| u.get_type_name().ok())
            .map(|t| t.to_string())
            .unwrap_or_default();
        let fp = Vector2::new(inst.position.p.x, inst.position.p.z);
        let v = inst.velocity;
        let heading = if v.x.abs() > f64::EPSILON || v.z.abs() > f64::EPSILON {
            ((v.z.atan2(v.x).to_degrees() + 360.0) % 360.0) as u16
        } else {
            0
        };
        let ground_elev = dcso3::land::Land::singleton(lua)
            .and_then(|l| l.get_height(dcso3::LuaVec2(fp)))
            .unwrap_or(0.0);
        let (lat, lon) = to_ll(fp.x, fp.y);
        let mut nearest: Option<(f64, u16, StdString)> = None;
        for (oid, obj) in &db.persisted.objectives {
            if obj.owner != side
                || !(obj.kind().is_airbase() || obj.kind().is_carrier_group())
            {
                continue;
            }
            let d = obj.pos() - fp;
            let rng = d.magnitude();
            if nearest.as_ref().is_none_or(|(r, _, _)| rng < *r) {
                let brg = mag(d.y.atan2(d.x).to_degrees());
                nearest = Some((rng, brg, format_compact!("{oid}").to_string()));
            }
        }
        traffic.push(AtcTraffic {
            ucid: ucid.to_string(),
            unit_id,
            callsign,
            player_name: player.name.to_string(),
            lat,
            lon,
            alt_ft: (inst.position.p.y * M_TO_FT) as i32,
            agl_ft: ((inst.position.p.y - ground_elev).max(0.0) * M_TO_FT) as i32,
            heading,
            speed_kts: ((v.x * v.x + v.y * v.y + v.z * v.z).sqrt() * 1.944) as u16,
            vspd_fpm: (v.y * M_TO_FT * 60.0) as i32,
            on_ground: !inst.in_air,
            field: nearest.as_ref().map(|(_, _, id)| id.clone()),
            field_brg: nearest.as_ref().map_or(0, |(_, b, _)| *b),
            field_rng_m: nearest.as_ref().map_or(0, |(r, _, _)| *r as u32),
            rotary,
            ai: false,
            ai_plan: None,
            ai_state: None,
            unit_type,
        });
    }

    let mission_s = dcso3::timer::Timer::singleton(lua)
        .and_then(|t| t.get_abs_time())
        .ok()
        .map(|t| t.0);
    AtcPicture { airfields, traffic, mission_s }
}

pub fn schedule_atis(lua: MizLua, ctx: &Context, slot: SlotId) -> Result<()> {
    if !is_aircraft_slot(&ctx.db, &slot) {
        return Ok(());
    }
    let timer = Timer::singleton(lua)?;
    let when = timer.get_time()? + 15.0;
    timer.schedule_once(when, slot, move |lua, slot, _| {
        if let Err(e) =
            crate::with_ctx(lua, "atis", |ctx| send_atis(lua, ctx, slot, false))
                .and_then(|r| r)
        {
            error!("atis send failed: {:?}", e);
        }
        Ok(())
    })?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn magnetic_conversion() {
        // east variation: magnetic reads lower than true
        assert!((true_to_magnetic(90.0, 6.5) - 83.5).abs() < 1e-9);
        assert!((true_to_magnetic(3.0, 6.5) - 356.5).abs() < 1e-9);
        assert!((true_to_magnetic(355.0, -10.0) - 5.0).abs() < 1e-9);
        assert_eq!(heading_deg(0.2), 360);
        assert_eq!(heading_deg(359.6), 360);
        assert_eq!(theatre_magvar_deg("Caucasus"), Some(6.5));
        assert_eq!(theatre_magvar_deg("GermanyCW"), Some(0.0));
        assert_eq!(theatre_magvar_deg("NoSuchMap"), None);
    }

    fn rwy(course_deg: f64, name: &str) -> RawRunway {
        RawRunway {
            course_deg,
            parts: name_parts(Some(name)),
            cx: 0.0,
            cz: 0.0,
            len: 3000.0,
            width: 45.0,
        }
    }

    fn ends(e: &[EndGeometry]) -> Vec<(std::string::String, i64)> {
        e.iter().map(|e| (e.name.to_string(), e.hdg_true.round() as i64)).collect()
    }

    #[test]
    fn a_misnamed_runway_keeps_its_direction() {
        // a strip lying 029/209 true that DCS calls "30", beside a 116/296
        // strip it calls "12"; the terrain says the main runway is 116
        let rs = [rwy(29.0, "30"), rwy(116.0, "12")];
        let e = end_geometry(&rs, Some(116.0), 5.0);
        assert_eq!(
            ends(&e),
            vec![
                ("02".into(), 29),
                ("20".into(), 209),
                ("12".into(), 116),
                ("30".into(), 296),
            ]
        );
        // the threshold of 02 is south-west of the centre
        assert!(e[0].thr_x < 0.0 && e[0].thr_z < 0.0);
        // before, "30" turned the first strip round to 331/151
        let old = end_geometry(&rs, None, 5.0);
        assert_eq!(old[0].hdg_true.round(), 331.0);
    }

    #[test]
    fn the_terrains_sign_is_used() {
        // a terrain whose courses come negated: -050 is a 050/230 runway
        let e = end_geometry(&[rwy(310.0, "05-23")], Some(230.0), 6.5);
        assert_eq!(ends(&e), vec![("05".into(), 50), ("23".into(), 230)]);
        // and a designator with a letter keeps it
        let e = end_geometry(&[rwy(132.0, "13L-31R")], Some(132.0), 2.0);
        assert_eq!(ends(&e), vec![("13L".into(), 132), ("31R".into(), 312)]);
    }

    #[test]
    fn reciprocals() {
        assert_eq!(reciprocal("12").as_deref(), Some("30"));
        assert_eq!(reciprocal("13L").as_deref(), Some("31R"));
        assert_eq!(reciprocal("36").as_deref(), Some("18"));
        assert_eq!(reciprocal("18C").as_deref(), Some("36C"));
    }

    #[test]
    fn course_sign_needs_a_match() {
        assert_eq!(course_sign(&[40.0], Some(40.0)), Some(1.0));
        assert_eq!(course_sign(&[320.0], Some(220.0)), Some(-1.0));
        assert_eq!(course_sign(&[40.0], Some(90.0)), None);
        assert_eq!(course_sign(&[40.0], None), None);
    }
}
