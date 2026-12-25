// Field status for the briefing's Fields tab: one line per friendly airfield,
// FARP or carrier, NOTAM style, built from the situation report the engine
// already sends (objectives, threats, hotspots). Nothing here asks the engine
// for more; the warehouse read for the loadout check is the one extra call.

export type FieldSide = 'Blue' | 'Red' | 'Neutral'

export interface FieldObjective {
  name: string
  kind: string
  owner: FieldSide
  lat: number
  lon: number
  health: number
  logi: number
  supply?: number
  fuel?: number
  threatened: boolean
  captureable: boolean
  primary: boolean
  unlimited_supply?: boolean
  unlimited_aircraft?: boolean
  /** The runway is cratered until then (ISO): no fixed-wing departures. */
  runway_closed_until?: string
}

export interface FieldThreat {
  label: string
  lat: number
  lon: number
  radius_m?: number
}

export interface FieldHotspot {
  objective: string
  capture_progress?: [FieldSide, number, number]
  in_capture_hold?: boolean
  status?: string
}

export interface FieldsReport {
  side: FieldSide
  map: FieldObjective[]
  threats: FieldThreat[]
  hotspots: FieldHotspot[]
  weather?: { wind_from_deg: number; wind_kts: number; qnh_hpa?: number; qnh_inhg?: number }
  /** What the side's squadrons can still put up: airframes by type. */
  airframes?: { stock: Record<string, number>; unlimited?: boolean }
  /** Bridges that are down: road supply across them is cut. */
  bridges_down?: { name: string; lat: number; lon: number; until: string }[]
}

/** One NOTAM-style remark on a field. */
export interface Notam {
  text: string
  /** bad: don't plan to land there; warn: check before you go; info: good to know. */
  level: 'bad' | 'warn' | 'info'
}

export interface FieldStatus {
  o: FieldObjective
  notams: Notam[]
  /** The worst level among the remarks, or 'ok'. */
  level: 'bad' | 'warn' | 'info' | 'ok'
}

/** The kinds a pilot takes off from or lands at. */
const FIELD_KINDS = ['Airbase', 'FOB', 'FARP', 'Carrier Group', 'Naval Base', 'Logistics Hub']
const KIND_ORDER: Record<string, number> = { Airbase: 0, 'Carrier Group': 1, 'Naval Base': 2, FOB: 3, FARP: 4, 'Logistics Hub': 5 }

const NM = 1852
/** A SAM ring this close to the field (beyond its own radius) is worth a remark. */
export const SAM_NEAR_NM = 15
/** A downed bridge this close to a field is worth a remark: its road supply may run over it. */
export const BRIDGE_NEAR_NM = 30
/** Stock under this percentage is low. */
export const LOW_PCT = 25

/** Great-circle metres between two points. */
export function metres(aLat: number, aLon: number, bLat: number, bLon: number): number {
  const r = (d: number) => (d * Math.PI) / 180
  const dLat = r(bLat - aLat)
  const dLon = r(bLon - aLon)
  const h = Math.sin(dLat / 2) ** 2 + Math.cos(r(aLat)) * Math.cos(r(bLat)) * Math.sin(dLon / 2) ** 2
  return 2 * 6_371_000 * Math.asin(Math.min(1, Math.sqrt(h)))
}

/** Initial bearing, degrees true, from a to b. */
export function bearing(aLat: number, aLon: number, bLat: number, bLon: number): number {
  const r = (d: number) => (d * Math.PI) / 180
  const y = Math.sin(r(bLon - aLon)) * Math.cos(r(bLat))
  const x = Math.cos(r(aLat)) * Math.sin(r(bLat)) - Math.sin(r(aLat)) * Math.cos(r(bLat)) * Math.cos(r(bLon - aLon))
  return ((Math.atan2(y, x) * 180) / Math.PI + 360) % 360
}

const COMPASS = ['N', 'NE', 'E', 'SE', 'S', 'SW', 'W', 'NW']
export const compass = (deg: number) => COMPASS[Math.round(deg / 45) % 8]

const RANK = { bad: 3, warn: 2, info: 1, ok: 0 } as const

/** The side's own fields, each with its remarks, worst first within a kind. */
export function fieldStatus(rep: FieldsReport): FieldStatus[] {
  const own = rep.map.filter(o => o.owner === rep.side && FIELD_KINDS.includes(o.kind))
  const out = own.map(o => {
    const n: Notam[] = []
    const hot = rep.hotspots.find(h => h.objective === o.name)
    const cap = hot?.capture_progress
    if (cap && cap[0] !== rep.side) {
      const left = Math.max(0, cap[2] - cap[1])
      n.push({ text: `BEING CAPTURED, ${Math.ceil(left / 60)} MIN LEFT ON THE TIMER`, level: 'bad' })
    } else if (o.threatened) {
      n.push({ text: 'UNDER ATTACK', level: 'bad' })
    }
    if (o.captureable && !cap) n.push({ text: 'OPEN TO CAPTURE: DEFENCES DOWN', level: 'bad' })
    if (o.runway_closed_until) {
      const until = new Date(o.runway_closed_until)
      const z = `${String(until.getUTCHours()).padStart(2, '0')}${String(until.getUTCMinutes()).padStart(2, '0')}Z`
      n.push({ text: `RWY CLOSED, CRATERED: NO FIXED-WING DEPARTURES UNTIL ${z}`, level: 'bad' })
    }
    if (o.health < 50) n.push({ text: `DEFENCES ${o.health}%`, level: 'warn' })
    if (o.logi < 50) n.push({ text: `LOGISTICS ${o.logi}%: SLOW REPAIRS AND REARM`, level: 'warn' })
    if (o.fuel != null && !o.unlimited_supply && o.fuel < LOW_PCT) n.push({ text: `FUEL ${o.fuel}%`, level: o.fuel < 5 ? 'bad' : 'warn' })
    if (o.supply != null && !o.unlimited_supply && o.supply < LOW_PCT) n.push({ text: `STOCK ${o.supply}%: CHECK YOUR LOADOUT`, level: 'warn' })
    // the nearest known SAM ring whose edge is close (or over the field)
    let worst: { gap: number; t: FieldThreat; d: number } | null = null
    for (const t of rep.threats) {
      const d = metres(o.lat, o.lon, t.lat, t.lon)
      const gap = d - (t.radius_m ?? 0)
      if (gap <= SAM_NEAR_NM * NM && (!worst || gap < worst.gap)) worst = { gap, t, d }
    }
    if (worst) {
      const dir = compass(bearing(o.lat, o.lon, worst.t.lat, worst.t.lon))
      const where = `${Math.round(worst.d / NM)} NM ${dir}`
      n.push(
        worst.gap <= 0
          ? { text: `INSIDE A KNOWN ${worst.t.label.toUpperCase()} RING (${where})`, level: 'bad' }
          : { text: `${worst.t.label.toUpperCase()} ${where}, RING EDGE ${Math.round(worst.gap / NM)} NM OUT`, level: 'warn' },
      )
    }
    for (const b of rep.bridges_down ?? []) {
      const d = metres(o.lat, o.lon, b.lat, b.lon)
      if (d > BRIDGE_NEAR_NM * NM) continue
      const until = new Date(b.until)
      const z = `${String(until.getUTCHours()).padStart(2, '0')}${String(until.getUTCMinutes()).padStart(2, '0')}Z`
      const dir = compass(bearing(o.lat, o.lon, b.lat, b.lon))
      n.push({ text: `${b.name.toUpperCase()} BRIDGE DOWN ${Math.round(d / NM)} NM ${dir}: ROAD SUPPLY ACROSS IT CUT UNTIL ${z}`, level: 'warn' })
    }
    if (o.unlimited_aircraft) n.push({ text: 'AIRFRAMES NEVER RUN OUT', level: 'info' })
    if (o.unlimited_supply) n.push({ text: 'STOCK NEVER RUNS OUT', level: 'info' })
    const level = n.reduce<FieldStatus['level']>((m, x) => (RANK[x.level] > RANK[m] ? x.level : m), 'ok')
    return { o, notams: n, level }
  })
  out.sort(
    (a, b) =>
      (KIND_ORDER[a.o.kind] ?? 9) - (KIND_ORDER[b.o.kind] ?? 9) ||
      Number(b.o.primary) - Number(a.o.primary) ||
      RANK[b.level] - RANK[a.level] ||
      a.o.name.localeCompare(b.o.name),
  )
  return out
}

export interface SquadronLine {
  type: string
  stock: number
  /** out: none left; low: a flight of four or less; ok */
  state: 'out' | 'low' | 'ok'
}

/** The side's airframes by type, the ones running out first. Empty when
 *  the engine doesn't say, or a field never runs out. */
export function squadrons(rep: Pick<FieldsReport, 'airframes'>): SquadronLine[] {
  const a = rep.airframes
  if (!a || a.unlimited) return []
  const rank = { out: 0, low: 1, ok: 2 } as const
  return Object.entries(a.stock)
    .map(([type, stock]): SquadronLine => ({ type, stock, state: stock <= 0 ? 'out' : stock <= 4 ? 'low' : 'ok' }))
    .sort((x, y) => rank[x.state] - rank[y.state] || x.stock - y.stock || x.type.localeCompare(y.type))
}

/** "36°04.0'N 037°15.0'E" -- what a pilot types into a nav system. */
export function latLonText(lat: number, lon: number): string {
  const f = (v: number, pos: string, neg: string, w: number) => {
    const a = Math.abs(v)
    const d = Math.floor(a)
    const m = (a - d) * 60
    return `${String(d).padStart(w, '0')}°${m.toFixed(1).padStart(4, '0')}'${v >= 0 ? pos : neg}`
  }
  return `${f(lat, 'N', 'S', 2)} ${f(lon, 'E', 'W', 3)}`
}

/** A warehouse line, as bfdb's `/api/warehouse` sends it. */
export interface StockItem {
  stored: number
  capacity: number
}

export interface LoadoutLine {
  key: string
  name: string
  stored: number
  capacity: number
  /** 'out' at zero, 'low' at a fifth of capacity or less. */
  state: 'out' | 'low' | 'ok' | 'unlimited'
}

const stateOf = (i: StockItem): LoadoutLine['state'] =>
  i.capacity <= 0 ? (i.stored > 0 ? 'unlimited' : 'out') : i.stored <= 0 ? 'out' : i.stored / i.capacity <= 0.2 ? 'low' : 'ok'

/** The warehouse split into airframes and weapons, each filtered by `q`
 *  (name or DCS key, any case) and sorted by name. */
export function loadout(
  equipment: Record<string, StockItem>,
  nameOf: (key: string) => string,
  q = '',
): { airframes: LoadoutLine[]; weapons: LoadoutLine[] } {
  const want = q.trim().toLowerCase()
  const airframes: LoadoutLine[] = []
  const weapons: LoadoutLine[] = []
  for (const [key, item] of Object.entries(equipment)) {
    if (key.startsWith('vehicles.') || key.startsWith('Fortifications.')) continue
    const name = nameOf(key)
    if (want && !name.toLowerCase().includes(want) && !key.toLowerCase().includes(want)) continue
    const line: LoadoutLine = { key, name, stored: item.stored, capacity: item.capacity, state: stateOf(item) }
    ;(key.startsWith('weapons.') ? weapons : airframes).push(line)
  }
  const by = (a: LoadoutLine, b: LoadoutLine) => a.name.localeCompare(b.name)
  return { airframes: airframes.sort(by), weapons: weapons.sort(by) }
}
