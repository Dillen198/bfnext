/**
 * The briefing pack for one ATO flight: what a flight lead prints before
 * stepping, Falcon BMS style. This file only assembles the data (mission,
 * package, timing worked back from the TOT, steerpoints, threats on route,
 * fields, comms, weather, aircrew); each dashboard renders it to a PDF
 * kneeboard in its own `src/ato/briefingPack.ts`.
 *
 * The inputs are structural: a FlightLike off the ATO, the rest of the ATO
 * for the package, the Planner's plan and the situation report, each cut to
 * what is read here. The app types (bfweb's `Plan`, `SituationReport`) fit
 * them as they are.
 */
import { latLonDm, packageLetters, packageOf, type FlightLike } from './ato'
import { bearing, fieldStatus, metres, type FieldHotspot, type FieldObjective, type FieldSide } from '../briefing/fields'
import { routeAir, routeRings, type AirContact, type AirHit, type RingThreat, type RouteHit, type RoutePoint } from '../briefing/route'

const NM = 1852
/** Minutes from step to takeoff: walk, start, taxi, arm. */
export const STEP_MINUTES = 15
/** A target-flagged steerpoint is missing: a waypoint this close to the
 *  tasked target stands in for it. */
export const TGT_MATCH_NM = 10
/** The first steerpoint is the departure field when a friendly field is
 *  this close to it. */
export const FIELD_MATCH_NM = 15
/** A ring whose edge is this close to the target is listed at the target. */
export const TGT_THREAT_NM = 10

// ── Inputs ─────────────────────────────────────────────────────────────────

export interface PackWaypoint {
  name: string
  lat: number
  lon: number
  alt_ft: number
  elev_ft?: number
  target?: boolean
  note?: string
}

/** What the pack reads of a Planner plan (bfweb `planner/types.ts` Plan). */
export interface PackPlan {
  name?: string
  aircraft?: string
  callsign?: string
  /** Planning ground speed, knots. */
  speed_kts: number
  /** Mission time at the first waypoint; printed, not used for the times
   *  (mission time is not Zulu). */
  start_time?: string | null
  waypoints: PackWaypoint[]
}

export interface PackChannelIn {
  preset?: number
  label: string
  freq_mhz: number
  modulation: string
  purpose?: string
  note?: string
  live?: boolean
}

export interface PackSupportIn {
  label: string
  kind: string
  freq_mhz?: number
  tacan?: string
  note?: string
}

export interface PackWeatherIn {
  wind_from_deg: number
  wind_kts: number
  temp_c?: number
  qnh_hpa?: number
  qnh_inhg?: number
  cloud_base_m?: number
  visibility_m?: number
  precip?: boolean
  summary?: string
}

/** What the pack reads of the situation report (bfweb `SituationReport`). */
export interface PackSituation {
  side: FieldSide
  generated?: string
  mission_time?: string
  map: FieldObjective[]
  threats: (RingThreat & { near?: string })[]
  hotspots?: FieldHotspot[]
  comms?: PackChannelIn[]
  /** [label, MHz] */
  flight_channels?: [string, number][]
  weather?: PackWeatherIn | null
  support?: PackSupportIn[]
  air?: { nearest?: AirContact | null; radar_blind?: boolean }
}

export interface PackInput {
  flight: FlightLike
  /** The whole ATO (the flight may be in it or not): the package letter and
   *  the package mates come from here. */
  flights?: FlightLike[]
  plan?: PackPlan | null
  situation?: PackSituation | null
  /** Minutes from step to takeoff; default [`STEP_MINUTES`]. */
  stepMinutes?: number
  /** When the pack was made; default now. */
  now?: Date
}

// ── Output ─────────────────────────────────────────────────────────────────

export interface PackMate {
  id: string
  callsign: string
  role: string
  task: string
  start: string
  end: string
  crew: number
}

export interface PackTarget {
  name: string
  lat: number
  lon: number
  /** "3604N03715E", the ATO's TGTLOC. */
  dm: string
  /** "N36 04.0 E037 15.0", what goes into the jet. */
  coord: string
  elev_ft?: number
  /** Where the position came from. */
  from: 'steerpoint' | 'tasking'
}

export interface PackHeader {
  /** "HAWG 1" */
  callsign: string
  mission: string
  task: string
  package: string | null
  mates: PackMate[]
  target: PackTarget | null
  aircraft: string | null
  plan_name: string | null
  notes: string
  orig: string
  side: string
  generated: string
}

export interface PackTimes {
  window_start: string
  window_end: string
  /** Time over target (ISO). */
  tot: string
  /** 'steerpoint': the plan has a target steerpoint and takeoff is worked
   *  back from it; 'window': the TOT is the window opening and nothing is
   *  worked back. */
  tot_from: 'steerpoint' | 'window'
  takeoff: string | null
  step: string | null
  /** Minutes from takeoff to the target steerpoint. */
  enroute_min: number | null
  ground_min: number
  /** Mission start time on the plan, as written. */
  plan_start: string | null
  /** Why takeoff/step are missing, when they are. */
  note: string | null
}

export interface PackSteerpoint {
  n: number
  name: string
  lat: number
  lon: number
  coord: string
  alt_ft: number
  elev_ft: number | null
  target: boolean
  home: boolean
  note: string
  /** Leg into this steerpoint, from the one before; 0 for the first. */
  leg_nm: number
  /** Heading true flown on that leg; null for the first. */
  hdg: number | null
  cum_nm: number
  /** ISO, when the takeoff time is known. */
  eta: string | null
}

export interface PackThreats {
  route: RouteHit[]
  air: AirHit[]
  /** Rings over or near the target, when there is no route to check. */
  target: { label: string; near?: string; dist_nm: number; radius_nm: number | null }[]
  /** The route was checked (two steerpoints or more). */
  checked: boolean
}

export interface PackField {
  name: string
  kind: string
  coord: string
  /** From the point it was matched against (first steerpoint or target). */
  dist_nm: number
  level: 'bad' | 'warn' | 'info' | 'ok'
  notams: string[]
}

export interface PackFields {
  departure: PackField | null
  /** Nearest friendly field to the target. */
  nearest_to_target: PackField | null
}

export interface PackChannel {
  preset: number | null
  label: string
  mhz: number
  mod: string
  purpose: string
}

export interface PackComms {
  package_mhz: number | null
  flight: { label: string; mhz: number }[]
  card: PackChannel[]
  support: { label: string; kind: string; mhz: number | null; tacan: string | null; note: string }[]
}

export interface PackWeather {
  /** "270/15" */
  wind: string
  temp_c: number | null
  qnh_hpa: number | null
  qnh_inhg: number | null
  cloud_base_ft: number | null
  visibility_km: number | null
  summary: string
}

export interface PackCrew {
  position: number
  /** "HAWG 1-2" */
  slot: string
  name: string | null
  checked_in: boolean
}

export interface Pack {
  header: PackHeader
  times: PackTimes
  steerpoints: PackSteerpoint[]
  threats: PackThreats
  fields: PackFields
  comms: PackComms
  weather: PackWeather | null
  aircrew: PackCrew[]
  /** Things the lead should know about the pack itself. */
  remarks: string[]
}

// ── Helpers ────────────────────────────────────────────────────────────────

const p2 = (n: number) => String(n).padStart(2, '0')

/** Plain printable ASCII: accents dropped, anything else to '?'. jsPDF's
 *  built-in fonts print nothing else reliably. */
export function ascii(s: string): string {
  return s
    .normalize('NFD')
    .replace(/[̀-ͯ]/g, '')
    .replace(/[‘’]/g, "'")
    .replace(/[“”]/g, '"')
    .replace(/[–—−]/g, '-')
    .replace(/…/g, '...')
    .replace(/°/g, ' deg')
    .replace(/·/g, '-')
    .replace(/[→]/g, '->')
    .replace(/\s/g, c => (c === '\n' ? '\n' : ' '))
    .replace(/[^\x20-\x7E\n]/g, '?')
}

/** "N36 04.0 E037 15.0": degrees and decimal minutes. */
export function coordDm(lat: number, lon: number): string {
  const f = (v: number, pos: string, neg: string, w: number) => {
    const a = Math.abs(v)
    let d = Math.floor(a)
    let m = Math.round((a - d) * 600) / 10
    if (m >= 60) {
      d += 1
      m = 0
    }
    return `${v < 0 ? neg : pos}${String(d).padStart(w, '0')} ${m.toFixed(1).padStart(4, '0')}`
  }
  return `${f(lat, 'N', 'S', 2)} ${f(lon, 'E', 'W', 3)}`
}

/** "1832Z" */
export function zulu(iso: string | null | undefined): string {
  if (!iso) return '----Z'
  const d = new Date(iso)
  return `${p2(d.getUTCHours())}${p2(d.getUTCMinutes())}Z`
}

/** "18:32:10" Zulu, for the steerpoint ETAs. */
export function zuluSec(iso: string | null | undefined): string {
  if (!iso) return '--:--:--'
  const d = new Date(iso)
  return `${p2(d.getUTCHours())}:${p2(d.getUTCMinutes())}:${p2(d.getUTCSeconds())}`
}

/** "Package frequency 305.000" (bfdb's ATO generator writes this into the
 *  notes) or "PKG FREQ 251.5". */
export function packageFreq(notes: string): number | null {
  const m = /\b(?:package|pkg)\s*freq(?:uency)?\b\s*[:=]?\s*(\d{2,3}(?:\.\d+)?)/i.exec(notes)
  return m ? Number(m[1]) : null
}

const nm = (aLat: number, aLon: number, bLat: number, bLon: number) => metres(aLat, aLon, bLat, bLon) / NM

/** The steerpoint the TOT is for: the first one flagged target, else the one
 *  nearest the tasked target if it is within [`TGT_MATCH_NM`]. */
export function targetIndex(wps: PackWaypoint[], link?: { lat: number; lon: number } | null): number | null {
  const flagged = wps.findIndex(w => w.target)
  if (flagged >= 0) return flagged
  if (!link || !wps.length) return null
  let best = -1
  let bestNm = Infinity
  wps.forEach((w, i) => {
    const d = nm(w.lat, w.lon, link.lat, link.lon)
    if (d < bestNm) {
      bestNm = d
      best = i
    }
  })
  // the home field is never the target, even on a short hop
  return best > 0 && bestNm <= TGT_MATCH_NM ? best : null
}

const iso = (ms: number) => new Date(ms).toISOString()

// ── Assembly ───────────────────────────────────────────────────────────────

export function buildPack(input: PackInput): Pack {
  const { flight: f, situation: sit } = input
  const s = f.sortie
  const now = input.now ?? new Date()
  const groundMin = input.stepMinutes ?? STEP_MINUTES
  const all = input.flights ?? []
  const withMe = all.some(x => x.id === f.id) ? all : [...all, f]
  const remarks: string[] = []

  // package
  const letter = s.link ? (packageLetters(withMe).get(s.link.task_id) ?? null) : null
  const mates: PackMate[] = s.link
    ? packageOf(s.link.task_id, withMe)
        .filter(o => o.id !== f.id)
        .sort((a, b) => +new Date(a.sortie.start) - +new Date(b.sortie.start) || a.sortie.number - b.sortie.number)
        .map(o => ({
          id: o.id,
          callsign: `${o.sortie.callsign} ${o.sortie.number}`.toUpperCase(),
          role: (o.sortie.role || o.sortie.link?.kind || '').toUpperCase(),
          task: o.sortie.task,
          start: o.sortie.start,
          end: o.sortie.end,
          crew: o.sortie.members.length,
        }))
    : []
  if (!s.link) remarks.push('Not planned against a Tasking item: no target or package.')

  // route
  const plan = input.plan && input.plan.waypoints.length ? input.plan : null
  const wps = plan?.waypoints ?? []
  if (!plan) remarks.push('No flight plan: no steerpoints, takeoff or step time. Build one in the Planner.')
  const tIdx = plan ? targetIndex(wps, s.link) : null
  if (plan && tIdx == null) remarks.push('No target steerpoint on the plan: TOT is the window opening, takeoff not worked back.')
  const speed = plan?.speed_kts ?? 0
  if (plan && !(speed > 0)) remarks.push('The plan has no ground speed: no leg times.')

  // legs
  const legs: number[] = wps.map((w, i) => (i === 0 ? 0 : nm(wps[i - 1].lat, wps[i - 1].lon, w.lat, w.lon)))
  const cum: number[] = []
  legs.reduce((acc, l, i) => (cum[i] = acc + l), 0)

  // times
  const winStart = +new Date(s.start)
  const tot = winStart
  let takeoff: number | null = null
  let enroute: number | null = null
  let timesNote: string | null = null
  if (!plan) timesNote = 'No flight plan filed.'
  else if (!(speed > 0)) timesNote = 'No planning speed on the plan.'
  else if (tIdx == null) timesNote = 'No target steerpoint to work back from.'
  else {
    const hours = cum[tIdx] / speed
    enroute = Math.round(hours * 60)
    takeoff = tot - hours * 3_600_000
  }
  const step = takeoff != null ? takeoff - groundMin * 60_000 : null
  if (step != null && step < +now && +new Date(s.end) > +now) remarks.push(`Step time ${zulu(iso(step))} has passed: expect to be late on target.`)

  const steerpoints: PackSteerpoint[] = wps.map((w, i) => ({
    n: i + 1,
    name: w.name || `STPT ${i + 1}`,
    lat: w.lat,
    lon: w.lon,
    coord: coordDm(w.lat, w.lon),
    alt_ft: Math.round(w.alt_ft),
    elev_ft: w.elev_ft != null ? Math.round(w.elev_ft) : null,
    target: i === tIdx,
    home: i === 0,
    note: w.note ?? '',
    leg_nm: legs[i],
    hdg: i === 0 ? null : Math.round(bearing(wps[i - 1].lat, wps[i - 1].lon, w.lat, w.lon)) % 360,
    cum_nm: cum[i],
    eta: takeoff != null && speed > 0 ? iso(takeoff + (cum[i] / speed) * 3_600_000) : null,
  }))

  // target
  let target: PackTarget | null = null
  if (tIdx != null) {
    const w = wps[tIdx]
    target = {
      name: s.link?.objective || s.link?.title || w.name,
      lat: w.lat, lon: w.lon, dm: latLonDm(w.lat, w.lon), coord: coordDm(w.lat, w.lon),
      elev_ft: w.elev_ft != null ? Math.round(w.elev_ft) : undefined, from: 'steerpoint',
    }
  } else if (s.link) {
    const l = s.link
    target = { name: l.objective || l.title, lat: l.lat, lon: l.lon, dm: latLonDm(l.lat, l.lon), coord: coordDm(l.lat, l.lon), from: 'tasking' }
  }

  // threats
  const route: RoutePoint[] = wps.map(w => ({ name: w.name, lat: w.lat, lon: w.lon, alt_ft: w.alt_ft }))
  const rings = sit?.threats ?? []
  const air = sit?.air?.nearest ? [sit.air.nearest] : []
  const threats: PackThreats = {
    route: route.length >= 2 ? routeRings(route, rings) : [],
    air: route.length ? routeAir(route, air) : [],
    target: [],
    checked: route.length >= 2,
  }
  if (target) {
    for (const t of rings) {
      const d = nm(target.lat, target.lon, t.lat, t.lon)
      const r = t.radius_m ? t.radius_m / NM : null
      if (d - (r ?? 0) <= TGT_THREAT_NM) threats.target.push({ label: t.label, near: t.near, dist_nm: d, radius_nm: r })
    }
    threats.target.sort((a, b) => a.dist_nm - b.dist_nm)
  }

  // fields
  const fields: PackFields = { departure: null, nearest_to_target: null }
  if (sit) {
    const own = fieldStatus({ side: sit.side, map: sit.map, threats: rings, hotspots: sit.hotspots ?? [] })
    const nearest = (lat: number, lon: number) => {
      let best: { st: (typeof own)[number]; d: number } | null = null
      for (const st of own) {
        const d = nm(lat, lon, st.o.lat, st.o.lon)
        if (!best || d < best.d) best = { st, d }
      }
      return best
    }
    const toField = (b: { st: (typeof own)[number]; d: number }): PackField => ({
      name: b.st.o.name, kind: b.st.o.kind, coord: coordDm(b.st.o.lat, b.st.o.lon), dist_nm: b.d,
      level: b.st.level, notams: b.st.notams.map(n => n.text),
    })
    if (wps.length) {
      const b = nearest(wps[0].lat, wps[0].lon)
      if (b && b.d <= FIELD_MATCH_NM) fields.departure = toField(b)
      else remarks.push(`First steerpoint is not at a friendly field (none within ${FIELD_MATCH_NM} nm).`)
    }
    if (target) {
      const b = nearest(target.lat, target.lon)
      if (b) fields.nearest_to_target = toField(b)
    }
  }

  // comms
  const pkgMhz =
    packageFreq(s.notes) ??
    (s.link ? packageOf(s.link.task_id, withMe).map(o => packageFreq(o.sortie.notes)).find(x => x != null) ?? null : null)
  const comms: PackComms = {
    package_mhz: pkgMhz,
    flight: (sit?.flight_channels ?? []).map(([label, mhz]) => ({ label, mhz })),
    card: (sit?.comms ?? []).map(c => ({
      preset: c.preset ?? null, label: c.label, mhz: c.freq_mhz, mod: c.modulation,
      purpose: c.note ?? c.purpose ?? '',
    })),
    support: (sit?.support ?? []).map(x => ({
      label: x.label, kind: x.kind, mhz: x.freq_mhz ?? null, tacan: x.tacan ?? null, note: x.note ?? '',
    })),
  }

  // weather
  const wx = sit?.weather
  const weather: PackWeather | null = wx
    ? {
        wind: `${String(Math.round(wx.wind_from_deg) % 360).padStart(3, '0')}/${Math.round(wx.wind_kts)}`,
        temp_c: wx.temp_c ?? null,
        qnh_hpa: wx.qnh_hpa ?? null,
        qnh_inhg: wx.qnh_inhg ?? null,
        cloud_base_ft: wx.cloud_base_m != null ? Math.round((wx.cloud_base_m * 3.28084) / 100) * 100 : null,
        visibility_km: wx.visibility_m != null ? Math.round(wx.visibility_m / 100) / 10 : null,
        summary: wx.summary ?? '',
      }
    : null

  // aircrew
  const seats = Math.max(4, s.members.length)
  const aircrew: PackCrew[] = []
  for (let p = 1; p <= seats; p++) {
    const m = s.members.find(x => x.position === p)
    const open = s.open && p <= s.members.length + (f.seats ?? 0)
    if (!m && !open) continue
    aircrew.push({
      position: p,
      slot: `${s.callsign} ${s.number}-${p}`.toUpperCase(),
      name: m?.name ?? null,
      checked_in: !!(m?.ucid && f.log?.[m.ucid]?.checked_in),
    })
  }

  return {
    header: {
      callsign: `${s.callsign} ${s.number}`.toUpperCase(),
      mission: (s.role || s.link?.kind || 'MSN').toUpperCase(),
      task: s.task,
      package: letter,
      mates,
      target,
      aircraft: plan?.aircraft ?? null,
      plan_name: plan?.name || null,
      notes: s.notes,
      orig: f.by_name,
      side: f.side ?? sit?.side ?? '',
      generated: now.toISOString(),
    },
    times: {
      window_start: s.start,
      window_end: s.end,
      tot: iso(tot),
      tot_from: takeoff != null ? 'steerpoint' : 'window',
      takeoff: takeoff != null ? iso(takeoff) : null,
      step: step != null ? iso(step) : null,
      enroute_min: enroute,
      ground_min: groundMin,
      plan_start: plan?.start_time ?? null,
      note: timesNote,
    },
    steerpoints,
    threats,
    fields,
    comms,
    weather,
    aircrew,
    remarks,
  }
}
