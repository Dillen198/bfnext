// Threats on a planned route: every known SAM ring a route crosses, which
// leg it is on, how far along the route the edge is, and the altitude the
// plan has there; and the enemy fighters the side has seen near it. From the
// situation report the Planner already holds.
import { bearing, compass, metres } from './fields'

const NM = 1852
/** Sampling step along a leg. */
const STEP_M = 500
/** A fighter within this of the route is listed. */
export const AIR_NEAR_NM = 40

export interface RoutePoint {
  name: string
  lat: number
  lon: number
  alt_ft: number
}

export interface RingThreat {
  label: string
  lat: number
  lon: number
  radius_m?: number
}

export interface AirContact {
  lat: number
  lon: number
  alt_ft: number
  class: string
  near?: string
}

export interface RouteHit {
  label: string
  /** Leg index: 0 is waypoint 1 to waypoint 2. */
  leg: number
  from: string
  to: string
  /** Where the route first comes inside the ring, nm from the start. */
  in_nm: number
  /** How far it stays inside, nm (0 if it only clips a waypoint). */
  inside_nm: number
  /** The plan's altitude where it goes in. */
  alt_ft: number
  /** Closest the route gets to the site, nm. */
  closest_nm: number
  /** Where the site sits from the entry point. */
  dir: string
  /** The route starts inside it (a field under a ring). */
  starts_inside: boolean
}

export interface AirHit {
  c: AirContact
  leg: number
  closest_nm: number
}

/** Every ring the route enters, in route order. A ring with no radius is
 *  skipped: there is no edge to plan around. */
export function routeRings(route: RoutePoint[], rings: RingThreat[]): RouteHit[] {
  const out: RouteHit[] = []
  if (route.length < 2) return out
  for (const t of rings) {
    if (!t.radius_m || t.radius_m <= 0) continue
    let along = 0
    let hit: RouteHit | null = null
    let closest = Infinity
    for (let i = 0; i < route.length - 1; i++) {
      const a = route[i]
      const b = route[i + 1]
      const len = metres(a.lat, a.lon, b.lat, b.lon)
      const n = Math.max(1, Math.ceil(len / STEP_M))
      for (let k = 0; k <= n; k++) {
        const f = k / n
        const lat = a.lat + (b.lat - a.lat) * f
        const lon = a.lon + (b.lon - a.lon) * f
        const d = metres(lat, lon, t.lat, t.lon)
        closest = Math.min(closest, d)
        const inside = d <= t.radius_m
        const at = along + len * f
        if (inside && !hit) {
          hit = {
            label: t.label, leg: i, from: a.name, to: b.name, in_nm: at / NM, inside_nm: 0,
            alt_ft: Math.round(a.alt_ft + (b.alt_ft - a.alt_ft) * f), closest_nm: 0,
            dir: compass(bearing(lat, lon, t.lat, t.lon)), starts_inside: i === 0 && k === 0,
          }
        }
        if (inside && hit && k > 0) hit.inside_nm += len / n / NM
      }
      along += len
    }
    if (hit) {
      hit.closest_nm = closest / NM
      out.push(hit)
    }
  }
  return out.sort((x, y) => x.in_nm - y.in_nm)
}

/** Enemy fighters seen within [`AIR_NEAR_NM`] of the route, nearest first. */
export function routeAir(route: RoutePoint[], air: AirContact[]): AirHit[] {
  const out: AirHit[] = []
  if (!route.length) return out
  for (const c of air) {
    let best = Infinity
    let leg = 0
    const legs = route.length > 1 ? route.length - 1 : 1
    for (let i = 0; i < legs; i++) {
      const a = route[i]
      const b = route[Math.min(i + 1, route.length - 1)]
      const n = Math.max(1, Math.ceil(metres(a.lat, a.lon, b.lat, b.lon) / (STEP_M * 4)))
      for (let k = 0; k <= n; k++) {
        const f = k / n
        const d = metres(a.lat + (b.lat - a.lat) * f, a.lon + (b.lon - a.lon) * f, c.lat, c.lon)
        if (d < best) {
          best = d
          leg = i
        }
      }
    }
    if (best <= AIR_NEAR_NM * NM) out.push({ c, leg, closest_nm: best / NM })
  }
  return out.sort((x, y) => x.closest_nm - y.closest_nm)
}
