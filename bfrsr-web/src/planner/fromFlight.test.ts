import { describe, expect, it } from 'vitest'
import { missionStart, planFromFlight } from './fromFlight'

const flight = {
  callsign: 'Viper', number: 2, task: 'SEAD Kutaisi',
  start: '2026-12-21T14:30:00Z', aircraft: 'F-16C_50',
}

describe('a plan started from an ATO flight', () => {
  it('takes the type, name, callsign and the start on the mission clock', () => {
    const p = planFromFlight(flight, { mission_time: '09:10', generated: '2026-12-21T14:00:00Z' })
    expect(p.aircraft).toBe('F-16C_50')
    expect(p.name).toBe('Viper 2 SEAD Kutaisi')
    expect(p.callsign).toBe('Viper 2')
    expect(p.start_time).toBe('09:40')
    expect(p.waypoints).toEqual([])
  })

  it('keeps the default type for an unknown or unset one, and no start without a clock', () => {
    const p = planFromFlight({ ...flight, aircraft: '', task: '' })
    expect(p.aircraft).toBe('F-16C_50')
    expect(p.name).toBe('Viper 2')
    expect(p.start_time).toBeNull()
    expect(planFromFlight({ ...flight, aircraft: 'Not-a-jet' }).aircraft).toBe('F-16C_50')
  })

  it('starts a window already open at the clock now, and wraps past midnight', () => {
    expect(missionStart('2026-12-21T13:00:00Z', '09:10', '2026-12-21T14:00:00Z')).toBe('09:10')
    expect(missionStart('2026-12-21T15:00:00Z', '23:30', '2026-12-21T14:00:00Z')).toBe('00:30')
    expect(missionStart('2026-12-21T15:00:00Z', 'noon', '2026-12-21T14:00:00Z')).toBeNull()
  })
})
