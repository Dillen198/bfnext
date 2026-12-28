import { flightCallsign, type Sortie } from '../ato/model'
import { fmtClock, parseClock } from './nav'
import { AIRCRAFT, newPlan, type Plan } from './types'

/**
 * The flight's start on the mission clock, "HH:MM": the engine's clock as it
 * was at `at` (the situation report's time), moved on to the flight's window.
 * A window already open starts at the clock now. Null with no clock.
 */
export function missionStart(start: string, clock: string | null | undefined, at: string | Date): string | null {
  const c = parseClock(clock)
  const t = Date.parse(start)
  const ref = typeof at === 'string' ? Date.parse(at) : at.getTime()
  if (c == null || !Number.isFinite(t) || !Number.isFinite(ref)) return null
  const s = c + Math.max(0, (t - ref) / 1000)
  return fmtClock(Math.round(s / 60) * 60).slice(0, 5)
}

/**
 * A new plan for a flight on the ATO: its airframe, named and called after
 * the flight, starting when its window does.
 */
export function planFromFlight(
  s: Pick<Sortie, 'callsign' | 'number' | 'task' | 'start' | 'aircraft'>,
  clock?: { mission_time?: string | null; generated: string },
): Plan {
  const known = !!s.aircraft && AIRCRAFT.some(a => a.id === s.aircraft)
  const p = newPlan(known ? s.aircraft : undefined)
  const cs = flightCallsign(s)
  return {
    ...p,
    name: [cs, s.task.trim()].filter(Boolean).join(' ').slice(0, 60),
    callsign: cs.slice(0, 24),
    start_time: clock ? missionStart(s.start, clock.mission_time, clock.generated) : null,
  }
}
