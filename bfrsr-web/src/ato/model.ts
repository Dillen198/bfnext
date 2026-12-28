/**
 * The ATO tab's data: sorties that put pilots into a flight with a flight
 * callsign the voice GCI calls them by ("Viper 1-2"). Mirrors bfdb's
 * `ato.rs`; the checks here only save a round trip -- bfdb makes them again.
 * The parts both dashboards share (mission types, packages, the teleprinter
 * print) are in `shared/ato`.
 */

import type { TaskLink } from '@shared/ato/ato'
import type { MemberLog, MissionReport } from '@shared/ato/ato'
export type { TaskLink } from '@shared/ato/ato'

export const MAX_MEMBERS = 4
export const MAX_WINDOW_HOURS = 12
export const MAX_LEAD_DAYS = 7
export const DEFAULT_WINDOW_HOURS = 3

export interface SortieMember {
  ucid: string
  /** Filled in by bfdb from its records; ignored when sent. */
  name: string
  /** 1..4: "Viper 1-2" is position 2. */
  position: number
}

export interface Sortie {
  /** One word, "Viper". */
  callsign: string
  /** 1..9: "Viper 1". */
  number: number
  task: string
  /** RFC 3339, UTC. */
  start: string
  end: string
  plan_id?: string | null
  notes: string
  members: SortieMember[]
  /** One of `ROLES` (shared/ato), or ''. */
  role?: string
  /** A second task, or ''. */
  role2?: string
  /** A kind of CAP (`CAP_MODIFIERS`), or ''. */
  modifier?: string
  /** The Tasking item the flight is part of. */
  link?: TaskLink | null
  /** Anyone on the side may claim a free seat; may have nobody in it yet. */
  open?: boolean
  /** The airframe, a Planner aircraft id ("F-16C_50"), or '': what a new
   *  plan for the flight starts on. */
  aircraft?: string
  /** The route the Air Tasking Cell drafted with the flight: "Default plan"
   *  goes back to it. bfdb keeps it; what a save sends is ignored. */
  default_plan_id?: string | null
}

/** A sortie as `/api/ato` returns it. */
export interface StoredSortie {
  id: string
  side: 'Blue' | 'Red'
  by_name: string
  created: string
  updated: string
  /** The caller may change or delete it (its creator, or an admin). */
  mine: boolean
  /** The caller's own position in it, when they are in it. */
  position: number | null
  sortie: Sortie
  /** The flight's shared cartridge, when one is attached. */
  dtc?: DtcMeta | null
  /** Who drafted an open flight before a claiming pilot took it over. */
  drafted_by?: string | null
  /** Pilots paid the package co-op bonus in this flight. */
  coop_paid?: number
  /** Free seats anyone on the side may claim (0 unless open). */
  seats?: number
  /** The generated ATO period this flight was drafted for (by the Air
   *  Tasking Cell). */
  cycle?: string | null
  /** Per pilot (ucid): checked in, airborne, over the target. */
  log?: Record<string, MemberLog>
  /** Filed once the window has closed. */
  report?: MissionReport | null
  /** One of the HQ's AI air ops on the frag: read only, never stored. */
  ai?: boolean
  ai_status?: string
  /** Nobody claimed it by its window: the Cell asked the HQ's AI to fly it. */
  handed_to_ai?: { at: string; ok: boolean; message: string } | null
}

/** The ATO asking the Planner for a flight's route: `plan` to open one, or
 *  none for a new plan started from the flight. `n` changes each time. */
export interface PlanRequest {
  n: number
  flight: StoredSortie
  plan?: string
}

/** What the list says about a flight's cartridge; the file is fetched apart. */
export interface DtcMeta {
  filename: string
  /** DCS unit type from the file ("F-16C_50"), or "". */
  aircraft: string
  /** The map it loads on ("Caucasus"), or "". */
  terrain: string
  bytes: number
  by_name: string
  at: string
}

/** The largest cartridge the server takes once its spacing is gone
 *  (`compactJson`), as it checks it. */
export const MAX_DTC_BYTES = 512 * 1024

/** `text` (JSON) without the whitespace between its tokens, or a BOM.
 *  Strings and numbers stay exactly as written. DCS saves a cartridge
 *  indented, and the indentation is most of it: a 1.9 MB Hornet file is
 *  about 230 KB this way. */
export function compactJson(text: string): string {
  return text
    .replace(/^\uFEFF/, '')
    .replace(/("(?:[^"\\]|\\.)*")|\s+/g, (_m, str: string | undefined) => str ?? '')
}

/** A quick check of a file before it is uploaded, so a wrong pick is caught
 *  here; the server checks again. null when it looks like a cartridge. */
export function dtcProblem(text: string): string | null {
  const bytes = new TextEncoder().encode(compactJson(text)).length
  if (bytes > MAX_DTC_BYTES)
    return `That cartridge is ${Math.round(bytes / 1024)} KB without its spacing; the most is ${MAX_DTC_BYTES / 1024} KB.`
  let v: unknown
  try {
    v = JSON.parse(text.replace(/^\uFEFF/, ''))
  } catch {
    return "That isn't a DCS cartridge (.dtc) file."
  }
  if (!v || typeof v !== 'object' || Array.isArray(v)) return "That isn't a DCS cartridge (.dtc) file."
  const data = (v as Record<string, unknown>).data
  if (!data || typeof data !== 'object' || Array.isArray(data)) return 'That cartridge file has no data in it.'
  return null
}

/** "F-16C_50 · Caucasus · 42 KB". */
export function dtcLabel(d: DtcMeta): string {
  const kb = Math.max(1, Math.round(d.bytes / 1024))
  return [d.aircraft, d.terrain, `${kb} KB`].filter(Boolean).join(' · ')
}

/** GET /api/ato. */
export interface AtoList {
  side: 'Blue' | 'Red'
  ucid: string | null
  /** What the AWACS calls the caller right now, if anything. */
  callsign: string | null
  sorties: StoredSortie[]
}

/** "Viper 1". */
export const flightCallsign = (s: Pick<Sortie, 'callsign' | 'number'>) => `${s.callsign} ${s.number}`

/** "Viper 1-2". */
export const memberCallsign = (s: Pick<Sortie, 'callsign' | 'number'>, position: number) =>
  `${s.callsign} ${s.number}-${position}`

/** What the controller reads out: "Viper one two". */
export function spokenCallsign(s: Pick<Sortie, 'callsign' | 'number'>, position: number): string {
  const words = ['zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine']
  return `${s.callsign} ${words[s.number] ?? s.number} ${words[position] ?? position}`
}

/** "viper " -> "Viper", or null when it isn't a callsign word. */
export function normaliseCallsign(word: string): string | null {
  const w = word.trim()
  if (!/^[A-Za-z]{3,16}$/.test(w)) return null
  return w[0].toUpperCase() + w.slice(1).toLowerCase()
}

/** Round to the next quarter hour: windows read better on the hour marks. */
function nextQuarter(now: Date): Date {
  const d = new Date(now)
  d.setSeconds(0, 0)
  d.setMinutes(Math.ceil(d.getMinutes() / 15) * 15)
  return d
}

export function newSortie(now = new Date()): Sortie {
  const start = nextQuarter(now)
  const end = new Date(start.getTime() + DEFAULT_WINDOW_HOURS * 3600_000)
  return {
    callsign: '', number: 1, task: '', notes: '', plan_id: null,
    start: start.toISOString(), end: end.toISOString(), members: [],
    role: '', role2: '', modifier: '', link: null, open: false, aircraft: '',
  }
}

/** The lowest free position, or null when the flight is full. */
export function freePosition(members: SortieMember[]): number | null {
  for (let p = 1; p <= MAX_MEMBERS; p++) if (!members.some(m => m.position === p)) return p
  return null
}

export function addMember(s: Sortie, ucid: string, name: string): Sortie {
  if (s.members.some(m => m.ucid === ucid)) return s
  const position = freePosition(s.members)
  if (position == null) return s
  return { ...s, members: [...s.members, { ucid, name, position }].sort((a, b) => a.position - b.position) }
}

export function removeMember(s: Sortie, ucid: string): Sortie {
  return { ...s, members: s.members.filter(m => m.ucid !== ucid) }
}

/** Put `ucid` in `position`; whoever held it swaps into the old place. */
export function moveMember(s: Sortie, ucid: string, position: number): Sortie {
  const me = s.members.find(m => m.ucid === ucid)
  if (!me || position < 1 || position > MAX_MEMBERS) return s
  const from = me.position
  const members = s.members.map(m =>
    m.ucid === ucid ? { ...m, position } : m.position === position ? { ...m, position: from } : m)
  return { ...s, members: members.sort((a, b) => a.position - b.position) }
}

/** Why this sortie can't be saved, or null. */
export function sortieProblem(s: Sortie, now = new Date()): string | null {
  if (!normaliseCallsign(s.callsign)) return 'The callsign is one word of 3 to 16 letters, like Viper.'
  if (!Number.isInteger(s.number) || s.number < 1 || s.number > 9) return 'The flight number is 1 to 9.'
  const start = Date.parse(s.start)
  const end = Date.parse(s.end)
  if (!Number.isFinite(start) || !Number.isFinite(end)) return 'Set the start and end of the window.'
  if (end <= start) return 'The window has to end after it starts.'
  if (end - start > MAX_WINDOW_HOURS * 3600_000) return `A sortie holds its callsign for at most ${MAX_WINDOW_HOURS} hours.`
  if (end <= now.getTime()) return 'That window is already over.'
  if (start > now.getTime() + MAX_LEAD_DAYS * 86_400_000) return `Plan at most ${MAX_LEAD_DAYS} days ahead.`
  if (s.members.length === 0 && !s.open) return 'Add at least one pilot, or leave the seats open for others to claim.'
  if (s.members.length > MAX_MEMBERS) return `A flight has at most ${MAX_MEMBERS} pilots.`
  return null
}

/** Pilots whose name has `query` in it, not already in the flight. */
export function searchPilots<P extends { ucid: string; name: string }>(
  pilots: P[], query: string, exclude: string[], limit = 8,
): P[] {
  const q = query.trim().toLowerCase()
  if (q.length < 2) return []
  const out: P[] = []
  for (const p of pilots) {
    if (exclude.includes(p.ucid) || !p.name.toLowerCase().includes(q)) continue
    out.push(p)
    if (out.length >= limit) break
  }
  // a name that starts with what was typed first
  return out.sort((a, b) =>
    Number(!a.name.toLowerCase().startsWith(q)) - Number(!b.name.toLowerCase().startsWith(q)))
}

/** Where the window stands at `now`. */
export function windowState(s: Pick<Sortie, 'start' | 'end'>, now = new Date()): 'upcoming' | 'active' | 'done' {
  const t = now.getTime()
  if (t < Date.parse(s.start)) return 'upcoming'
  if (t <= Date.parse(s.end)) return 'active'
  return 'done'
}

const pad = (n: number) => String(n).padStart(2, '0')

/** An RFC 3339 time for a `datetime-local` input, in the browser's zone. */
export function toLocalInput(iso: string): string {
  const d = new Date(iso)
  if (Number.isNaN(d.getTime())) return ''
  return `${d.getFullYear()}-${pad(d.getMonth() + 1)}-${pad(d.getDate())}T${pad(d.getHours())}:${pad(d.getMinutes())}`
}

/** A `datetime-local` value back to RFC 3339 UTC, or null. */
export function fromLocalInput(v: string): string | null {
  if (!v) return null
  const d = new Date(v)
  return Number.isNaN(d.getTime()) ? null : d.toISOString()
}

/** "20:00–23:00Z" (with the day when it isn't today's). */
export function windowLabel(s: Pick<Sortie, 'start' | 'end'>, now = new Date()): string {
  const a = new Date(s.start)
  const b = new Date(s.end)
  const hm = (d: Date) => `${pad(d.getUTCHours())}:${pad(d.getUTCMinutes())}`
  const sameDay = (x: Date, y: Date) => x.toISOString().slice(0, 10) === y.toISOString().slice(0, 10)
  const day = sameDay(a, now) ? '' : `${a.toISOString().slice(5, 10)} `
  return `${day}${hm(a)}–${hm(b)}Z`
}
