// A pilot's logbook from their sortie list (`/api/pilot/:ucid/sorties`):
// career totals, landing streaks and a CSV a pilot can keep in their own log.

export interface LogSortie {
  round_id: number
  aircraft: string
  takeoff: string
  land: string | null
  duration_secs: number
  landed: boolean
  outcome?: string
  air_kills?: number
  ground_kills?: number
}

export interface Logbook {
  sorties: number
  hours: number
  landings: number
  /** Shot down or crashed. */
  losses: number
  /** Share of sorties that didn't end in a loss, 0-1; null with none. */
  survival: number | null
  longest_secs: number
  /** Landings in a row up to the latest sortie. */
  streak: number
  best_streak: number
  hours_30d: number
  types: number
  first: string | null
  last: string | null
}

const lost = (s: LogSortie) => s.outcome === 'killed' || s.outcome === 'lost' || (!s.outcome && !s.landed)

export function logbook(list: LogSortie[], now: Date = new Date()): Logbook {
  const sorted = [...list].sort((a, b) => a.takeoff.localeCompare(b.takeoff))
  let streak = 0
  let best = 0
  let secs = 0
  let secs30 = 0
  let longest = 0
  let landings = 0
  let losses = 0
  const since = now.getTime() - 30 * 86_400_000
  for (const s of sorted) {
    const d = Math.max(0, s.duration_secs)
    secs += d
    if (Date.parse(s.takeoff) >= since) secs30 += d
    longest = Math.max(longest, d)
    if (s.landed) {
      landings++
      streak++
      best = Math.max(best, streak)
    } else {
      streak = 0
    }
    if (lost(s)) losses++
  }
  return {
    sorties: sorted.length,
    hours: secs / 3600,
    landings,
    losses,
    survival: sorted.length ? (sorted.length - losses) / sorted.length : null,
    longest_secs: longest,
    streak,
    best_streak: best,
    hours_30d: secs30 / 3600,
    types: new Set(sorted.map(s => s.aircraft)).size,
    first: sorted[0]?.takeoff ?? null,
    last: sorted[sorted.length - 1]?.takeoff ?? null,
  }
}

const cell = (v: string | number) => {
  const t = String(v)
  return /[",\n]/.test(t) ? `"${t.replace(/"/g, '""')}"` : t
}

/** Every sortie, oldest first, as CSV (times UTC). */
export function logbookCsv(list: LogSortie[], nameOf: (type: string) => string = t => t): string {
  const rows = [['Date (UTC)', 'Takeoff Z', 'Landing Z', 'Aircraft', 'DCS type', 'Duration (h)', 'Result', 'Air kills', 'Ground kills', 'Round']]
  const hm = (iso: string | null) => (iso ? iso.slice(11, 16) : '')
  for (const s of [...list].sort((a, b) => a.takeoff.localeCompare(b.takeoff))) {
    rows.push([
      s.takeoff.slice(0, 10), hm(s.takeoff), hm(s.land), nameOf(s.aircraft), s.aircraft,
      (Math.max(0, s.duration_secs) / 3600).toFixed(1), s.outcome ?? (s.landed ? 'landed' : 'no_landing'),
      String(s.air_kills ?? 0), String(s.ground_kills ?? 0), String(s.round_id),
    ])
  }
  return rows.map(r => r.map(cell).join(',')).join('\r\n') + '\r\n'
}
