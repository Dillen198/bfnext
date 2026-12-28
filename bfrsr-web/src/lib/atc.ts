/**
 * The campaign ATC page's logic, kept apart from React so it can be tested:
 * grouping the frequencies by field, what to tune the live feed to, and
 * reading the feed's audio frames.
 */
import type { AtcLine, AtcStation } from '../api'

/** A field's positions in the order a departure meets them; a carrier's
 *  Marshal before its Approach. */
const ORDER = ['atis', 'clearance', 'ground', 'tower', 'departure', 'marshal', 'approach', 'final']

/** Theatre-wide positions: not at a field. */
const THEATRE = new Set(['control'])

export const isTheatre = (s: AtcStation) => THEATRE.has(s.position)

/** A station's short name: "ATIS", "Tower", or the server's label. */
export function positionName(s: AtcStation): string {
  if (s.label) return s.label
  if (s.position === 'atis') return 'ATIS'
  return s.position ? s.position[0].toUpperCase() + s.position.slice(1) : s.name
}

/** A station's full name for the transcript: "Incirlik Tower", a theatre
 *  controller's own name ("Sentry Control"), or a label that is already a
 *  whole name (a carrier's "Lincoln Marshal" under "Lincoln CATCC"). */
export function stationName(s: AtcStation): string {
  if (isTheatre(s)) return s.name
  const p = positionName(s)
  return p.includes(' ') ? p : `${s.field} ${p}`
}

export interface AtcField {
  name: string
  /** Its positions, ATIS first and Final last. */
  stations: AtcStation[]
}

const rank = (p: string) => {
  const i = ORDER.indexOf(p)
  return i < 0 ? ORDER.length : i
}

/**
 * The airfields and their frequencies, fields by name. Theatre-wide
 * controllers (Control) are left out: see `theatreStations`.
 */
export function groupByField(stations: AtcStation[]): AtcField[] {
  const by = new Map<string, AtcStation[]>()
  for (const s of stations) {
    if (isTheatre(s)) continue
    const list = by.get(s.field)
    if (list) list.push(s)
    else by.set(s.field, [s])
  }
  return [...by.entries()]
    .map(([name, list]) => ({
      name,
      stations: [...list].sort((a, b) => rank(a.position) - rank(b.position) || a.freq.localeCompare(b.freq)),
    }))
    .sort((a, b) => a.name.localeCompare(b.name))
}

/** The theatre-wide controllers, by name. */
export function theatreStations(stations: AtcStation[]): AtcStation[] {
  return stations.filter(isTheatre).sort((a, b) => a.name.localeCompare(b.name))
}

/** Fields whose name (or one of whose frequencies) matches what was typed. */
export function filterFields(fields: AtcField[], q: string): AtcField[] {
  const n = q.trim().toLowerCase()
  if (!n) return fields
  return fields.filter(f => f.name.toLowerCase().includes(n) || f.stations.some(s => s.freq.startsWith(n)))
}

/** Append newly fetched lines, keeping the last `keep`. */
export function mergeLines(prev: AtcLine[], next: AtcLine[], keep: number): AtcLine[] {
  if (!next.length) return prev
  return [...prev, ...next].slice(-keep)
}

/**
 * What the live feed is tuned to, as `/api/atc/live?station=` takes it.
 *
 * - picked frequencies win;
 * - else the field being looked at, every position but ATIS (it repeats
 *   every minute and drowns the rest) unless `withAtis`;
 * - else `all`, with ATIS filtered out on this side (`skipStation`).
 */
export function tuneTo(
  picked: string[],
  field: AtcField | null,
  withAtis: boolean,
): string {
  if (picked.length) return picked.join(',')
  if (field) {
    const ids = field.stations.filter(s => withAtis || s.position !== 'atis').map(s => s.id)
    return ids.length ? ids.join(',') : field.stations.map(s => s.id).join(',')
  }
  return 'all'
}

/** On `all`, should this station's transmissions be dropped here? */
export function skipStation(tuned: string, station: string, stations: AtcStation[], withAtis: boolean): boolean {
  if (tuned !== 'all' || withAtis) return false
  return stations.find(s => s.id === station)?.position === 'atis'
}

/** Lines for the transcript: one frequency, one field, or everything. */
export function linesFor(lines: AtcLine[], stations: AtcStation[], station: string | null, field: string | null): AtcLine[] {
  if (station) return lines.filter(l => l.station === station)
  if (!field) return lines
  const ids = new Set(stations.filter(s => s.field === field && !isTheatre(s)).map(s => s.id))
  return lines.filter(l => ids.has(l.station))
}

/** Stations someone has spoken on within `withinMs` of `now`. */
export function busyStations(lines: AtcLine[], now: number, withinMs = 60_000): Set<string> {
  const out = new Set<string>()
  for (let i = lines.length - 1; i >= 0; i--) {
    const l = lines[i]
    if (now - l.t >= withinMs) break
    out.add(l.station)
  }
  return out
}

/**
 * One binary frame of the live feed: `[station id length: u8][station id]
 * [s16le samples at 8 kHz]`. Null when it is malformed.
 */
export function parseAudioFrame(buf: ArrayBuffer): { station: string; samples: Int16Array } | null {
  const b = new Uint8Array(buf)
  if (!b.length) return null
  const n = b[0]
  if (b.length < 1 + n) return null
  const station = new TextDecoder().decode(b.subarray(1, 1 + n))
  const rest = b.length - 1 - n
  if (rest % 2) return null
  // copy out: the samples need 2-byte alignment
  const samples = new Int16Array(b.slice(1 + n).buffer)
  return { station, samples }
}
