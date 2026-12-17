/**
 * The airspace control order (ACO) a pilot flies by: kill boxes over the
 * front, tanker tracks, AWACS orbits and the CAP stations of the ATO.
 *
 * Kill boxes follow the common grid reference idea: 30-minute cells of
 * latitude and longitude, named by their south-west corner. A box over
 * enemy ground is OPEN (cleared to attack anything hostile in it); one over
 * our own objectives is CLOSED (talk to a JTAC first); the rest of the
 * front is RESTRICTED (positive identification). Tracks are racetracks
 * centred on the station, long axis parallel to the front.
 */
import { bearing, metres } from './fields'

const NM = 1852
/** A kill box is one of these per side, in degrees. */
export const BOX_DEG = 0.5
/** Boxes this far from any objective of either side are left out. */
export const BOX_REACH_NM = 25
export const TANKER_TRACK_NM = 30
export const CAP_TRACK_NM = 20
export const AWACS_ORBIT_NM = 15

export interface AcoObjective {
  name: string
  owner: string
  lat: number
  lon: number
}

export interface AcoReport {
  side: string
  map: AcoObjective[]
  support?: { label: string; kind: string; lat?: number | null; lon?: number | null }[]
}

/** An ATO flight with a CAP station: role, callsign and its task's point. */
export interface AcoFlight {
  sortie: {
    callsign: string
    number: number
    role?: string
    modifier?: string
    link?: { lat: number; lon: number; objective?: string; title: string } | null
  }
}

export type BoxStatus = 'open' | 'closed' | 'restricted'

export interface KillBox {
  /** "4230N04130E": the south-west corner. */
  name: string
  south: number
  west: number
  status: BoxStatus
}

export interface Track {
  name: string
  kind: 'tanker' | 'awacs' | 'cap'
  lat: number
  lon: number
  /** Long axis, degrees true. */
  axis: number
  length_nm: number
}

export interface Aco {
  boxes: KillBox[]
  tracks: Track[]
}

const CAP = ['CAP', 'DCA', 'BARCAP', 'TARCAP', 'HAVCAP', 'MIGCAP', 'RESCAP', 'FORCAP']

function dm(v: number, pos: string, neg: string, w: number): string {
  const a = Math.abs(v)
  const d = Math.floor(a + 1e-9)
  const m = Math.round((a - d) * 60)
  return `${String(d).padStart(w, '0')}${String(m).padStart(2, '0')}${v < 0 ? neg : pos}`
}

export const boxName = (south: number, west: number) => `${dm(south, 'N', 'S', 2)}${dm(west, 'E', 'W', 3)}`

/** Where the front runs: the bearing from our objectives' middle to the
 *  enemy's, turned a quarter. Tracks lie along it. */
export function frontAxis(rep: AcoReport): number {
  const mid = (owner: (o: string) => boolean) => {
    const os = rep.map.filter(o => owner(o.owner) && (o.lat || o.lon))
    if (!os.length) return null
    return [os.reduce((s, o) => s + o.lat, 0) / os.length, os.reduce((s, o) => s + o.lon, 0) / os.length] as const
  }
  const us = mid(o => o === rep.side)
  const them = mid(o => o !== rep.side && o !== 'Neutral')
  if (!us || !them) return 90
  return (bearing(us[0], us[1], them[0], them[1]) + 90) % 360
}

export function aco(rep: AcoReport, flights: AcoFlight[] = []): Aco {
  const objs = rep.map.filter(o => o.lat || o.lon)
  // kill boxes: every cell with an objective, and its neighbours within reach
  const cells = new Map<string, KillBox>()
  const cellOf = (lat: number, lon: number) => [Math.floor(lat / BOX_DEG) * BOX_DEG, Math.floor(lon / BOX_DEG) * BOX_DEG] as const
  for (const o of objs) {
    const [s0, w0] = cellOf(o.lat, o.lon)
    for (let i = -1; i <= 1; i++) {
      for (let j = -1; j <= 1; j++) {
        const south = +(s0 + i * BOX_DEG).toFixed(4)
        const west = +(w0 + j * BOX_DEG).toFixed(4)
        const key = `${south},${west}`
        if (cells.has(key)) continue
        const cLat = south + BOX_DEG / 2
        const cLon = west + BOX_DEG / 2
        const near = objs
          .map(x => ({ x, d: metres(cLat, cLon, x.lat, x.lon) }))
          .filter(n => n.d <= BOX_REACH_NM * NM)
        if (!near.length) continue
        const inside = objs.filter(x => x.lat >= south && x.lat < south + BOX_DEG && x.lon >= west && x.lon < west + BOX_DEG)
        const ours = (x: AcoObjective) => x.owner === rep.side
        const enemy = (x: AcoObjective) => x.owner !== rep.side && x.owner !== 'Neutral'
        const status: BoxStatus = inside.some(ours)
          ? 'closed'
          : inside.some(enemy) && !near.some(n => ours(n.x) && n.d < 10 * NM)
            ? 'open'
            : 'restricted'
        cells.set(key, { name: boxName(south, west), south, west, status })
      }
    }
  }
  const axis = frontAxis(rep)
  const tracks: Track[] = []
  for (const s of rep.support ?? []) {
    if (s.lat == null || s.lon == null) continue
    if (s.kind === 'TANKER') tracks.push({ name: `${s.label.toUpperCase()} TRACK`, kind: 'tanker', lat: s.lat, lon: s.lon, axis, length_nm: TANKER_TRACK_NM })
    if (s.kind === 'AWACS') tracks.push({ name: `${s.label.toUpperCase()} ORBIT`, kind: 'awacs', lat: s.lat, lon: s.lon, axis, length_nm: 0 })
  }
  const seen = new Set<string>()
  for (const f of flights) {
    const s = f.sortie
    const kind = s.modifier || s.role || ''
    if (!CAP.includes(kind) || !s.link || (!s.link.lat && !s.link.lon)) continue
    const at = `${s.link.lat.toFixed(2)},${s.link.lon.toFixed(2)}`
    if (seen.has(at)) continue
    seen.add(at)
    tracks.push({
      name: `${kind} ${(s.link.objective || s.link.title).toUpperCase()} (${s.callsign.toUpperCase()} ${s.number})`,
      kind: 'cap', lat: s.link.lat, lon: s.link.lon, axis, length_nm: CAP_TRACK_NM,
    })
  }
  const order: Record<BoxStatus, number> = { open: 0, restricted: 1, closed: 2 }
  return {
    boxes: [...cells.values()].sort((a, b) => order[a.status] - order[b.status] || a.name.localeCompare(b.name)),
    tracks,
  }
}

/** A point `nm` from (lat, lon) on bearing `deg`. */
function offset(lat: number, lon: number, deg: number, nm: number): [number, number] {
  const r = (deg * Math.PI) / 180
  const dLat = (nm * NM * Math.cos(r)) / 111_320
  const dLon = (nm * NM * Math.sin(r)) / (111_320 * Math.cos((lat * Math.PI) / 180))
  return [lon + dLon, lat + dLat]
}

/** A racetrack's outline (or, with no length, a circle) as [lon, lat]s. */
export function trackOutline(t: Track): number[][] {
  const radius = t.kind === 'awacs' ? AWACS_ORBIT_NM : 5
  const half = t.length_nm / 2
  const [aLon, aLat] = offset(t.lat, t.lon, t.axis, half)
  const [bLon, bLat] = offset(t.lat, t.lon, t.axis + 180, half)
  const pts: number[][] = []
  // the far turn, then the near one: a closed oval
  for (let i = 0; i <= 12; i++) pts.push(offset(aLat, aLon, t.axis - 90 + (i * 180) / 12, radius))
  for (let i = 0; i <= 12; i++) pts.push(offset(bLat, bLon, t.axis + 90 + (i * 180) / 12, radius))
  pts.push(pts[0])
  return pts
}

/** GeoJSON for a map: boxes (polygons with status) and tracks (lines). */
export function acoGeo(a: Aco) {
  return {
    boxes: {
      type: 'FeatureCollection' as const,
      features: a.boxes.map(b => ({
        type: 'Feature' as const,
        properties: { name: b.name, status: b.status },
        geometry: {
          type: 'Polygon' as const,
          coordinates: [[[b.west, b.south], [b.west + BOX_DEG, b.south], [b.west + BOX_DEG, b.south + BOX_DEG], [b.west, b.south + BOX_DEG], [b.west, b.south]]],
        },
      })),
    },
    tracks: {
      type: 'FeatureCollection' as const,
      features: a.tracks.map(t => ({
        type: 'Feature' as const,
        properties: { name: t.name, kind: t.kind },
        geometry: { type: 'LineString' as const, coordinates: trackOutline(t) },
      })),
    },
  }
}
