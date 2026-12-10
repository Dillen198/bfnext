// Cartridge points placed on the map get the ground's height in whichever of
// their fields the annotations call an elevation ("Elevation", "Ground
// elevation", "Target elevation"), in that field's unit. Planned altitudes,
// threat ceilings and anything the route fills are left alone.

import type { AnnotationIndex, Json, Seg } from '../model'
import { isObj } from './core'
import { M_TO_FT } from '../elevation'

export interface GroundSlot {
  /** The elevation field. */
  segs: Seg[]
  /** The point's DCS x/y, to check it hasn't moved before writing. */
  x: number
  y: number
  lat?: number
  lon?: number
  unit: 'm' | 'ft'
  min?: number
  max?: number
}

/** Placed points whose elevation field still reads 0. */
export function groundSlots(value: Json, idx: AnnotationIndex): GroundSlot[] {
  const out: GroundSlot[] = []
  const walk = (v: Json, segs: Seg[]) => {
    if (Array.isArray(v)) { v.forEach((c, i) => walk(c, [...segs, i])); return }
    if (!isObj(v)) return
    const { x, y } = v
    // A template's unplaced 0/0 is nowhere.
    if (typeof x === 'number' && typeof y === 'number' && (x !== 0 || y !== 0)) {
      for (const [k, h] of Object.entries(v)) {
        if (h !== 0) continue
        const a = idx.get([...segs, k])
        if (!a || a.managed || !/elevation/i.test(a.label ?? '')) continue
        if (a.unit !== 'm' && a.unit !== 'ft') continue
        out.push({
          segs: [...segs, k], x, y, unit: a.unit, min: a.min, max: a.max,
          ...(typeof v.lat === 'number' && typeof v.lon === 'number' && (v.lat || v.lon) ? { lat: v.lat, lon: v.lon } : {}),
        })
      }
    }
    for (const [k, c] of Object.entries(v)) if (c !== null && typeof c === 'object') walk(c, [...segs, k])
  }
  walk(value, [])
  return out
}

/** Metres of ground as the slot's field takes it. */
export function groundValue(s: GroundSlot, m: number): number {
  let v = s.unit === 'ft' ? Math.round(m * M_TO_FT) : Math.round(m)
  if (s.max != null) v = Math.min(s.max, v)
  if (s.min != null) v = Math.max(s.min, v)
  return v
}
