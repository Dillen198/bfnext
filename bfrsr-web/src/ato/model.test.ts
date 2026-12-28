import { describe, expect, it } from 'vitest'
import {
  addMember, dtcLabel, dtcProblem, flightCallsign, freePosition, fromLocalInput, memberCallsign, moveMember, newSortie,
  normaliseCallsign, removeMember, searchPilots, sortieProblem, spokenCallsign, toLocalInput,
  compactJson, windowLabel, windowState, MAX_DTC_BYTES, MAX_MEMBERS, type Sortie,
} from './model'

const NOW = new Date('2026-12-10T19:07:00Z')

function viper(): Sortie {
  return {
    ...newSortie(NOW),
    callsign: 'Viper',
    members: [
      { ucid: 'a', name: 'Alpha', position: 1 },
      { ucid: 'b', name: 'Bravo', position: 2 },
    ],
  }
}

describe('ATO callsigns', () => {
  it('names the flight and each pilot in it', () => {
    const s = viper()
    expect(flightCallsign(s)).toBe('Viper 1')
    expect(memberCallsign(s, 2)).toBe('Viper 1-2')
    expect(spokenCallsign(s, 2)).toBe('Viper one two')
  })

  it('takes one word of letters', () => {
    expect(normaliseCallsign(' viper ')).toBe('Viper')
    expect(normaliseCallsign('COLT')).toBe('Colt')
    expect(normaliseCallsign('Vi')).toBeNull()
    expect(normaliseCallsign('Viper1')).toBeNull()
    expect(normaliseCallsign('Big Dog')).toBeNull()
    expect(normaliseCallsign('a'.repeat(17))).toBeNull()
  })
})

describe('ATO flight members', () => {
  it('fills the lowest free position and stops at four', () => {
    let s = removeMember(viper(), 'a')
    expect(freePosition(s.members)).toBe(1)
    s = addMember(s, 'c', 'Charlie')
    expect(s.members.map(m => [m.ucid, m.position])).toEqual([['c', 1], ['b', 2]])
    // the same pilot twice is ignored
    expect(addMember(s, 'c', 'Charlie')).toBe(s)
    s = addMember(addMember(s, 'd', 'Delta'), 'e', 'Echo')
    expect(s.members).toHaveLength(MAX_MEMBERS)
    expect(addMember(s, 'f', 'Foxtrot')).toBe(s)
  })

  it('swaps positions', () => {
    const s = moveMember(viper(), 'b', 1)
    expect(s.members.map(m => [m.ucid, m.position])).toEqual([['b', 1], ['a', 2]])
    // to an empty slot
    expect(moveMember(viper(), 'a', 4).members.map(m => m.position)).toEqual([2, 4])
    expect(moveMember(viper(), 'a', 5)).toEqual(viper())
  })
})

describe('ATO sortie checks', () => {
  it('passes a good sortie', () => {
    expect(sortieProblem(viper(), NOW)).toBeNull()
  })

  it('catches what bfdb would refuse', () => {
    const bad = (f: (s: Sortie) => Sortie) => sortieProblem(f(viper()), NOW)
    expect(bad(s => ({ ...s, callsign: 'V1' }))).toMatch(/callsign/)
    expect(bad(s => ({ ...s, number: 0 }))).toMatch(/number/)
    expect(bad(s => ({ ...s, end: s.start }))).toMatch(/after it starts/)
    expect(bad(s => ({ ...s, end: new Date(Date.parse(s.start) + 13 * 3600_000).toISOString() }))).toMatch(/12 hours/)
    expect(bad(s => ({ ...s, start: '2026-12-10T10:00:00Z', end: '2026-12-10T12:00:00Z' }))).toMatch(/over/)
    expect(bad(s => ({ ...s, start: '2026-12-20T10:00:00Z', end: '2026-12-20T12:00:00Z' }))).toMatch(/days ahead/)
    expect(bad(s => ({ ...s, members: [] }))).toMatch(/pilot/)
  })

  it('starts a new sortie on the next quarter hour for three hours', () => {
    const s = newSortie(NOW)
    expect(s.start).toBe('2026-12-10T19:15:00.000Z')
    expect(s.end).toBe('2026-12-10T22:15:00.000Z')
  })
})

describe('ATO pilot search', () => {
  const pilots = [
    { ucid: '1', name: 'Mad Viper' },
    { ucid: '2', name: 'Viperine' },
    { ucid: '3', name: 'KillerDog' },
  ]
  it('finds by part of a name, start-of-name first, skipping the flight', () => {
    expect(searchPilots(pilots, 'v', [])).toEqual([])
    expect(searchPilots(pilots, 'vip', []).map(p => p.ucid)).toEqual(['2', '1'])
    expect(searchPilots(pilots, 'vip', ['2']).map(p => p.ucid)).toEqual(['1'])
    expect(searchPilots(pilots, 'DOG', []).map(p => p.ucid)).toEqual(['3'])
  })
})

describe('ATO windows', () => {
  it('knows where a window stands', () => {
    const s = { start: '2026-12-10T19:00:00Z', end: '2026-12-10T21:00:00Z' }
    expect(windowState(s, new Date('2026-12-10T18:00:00Z'))).toBe('upcoming')
    expect(windowState(s, NOW)).toBe('active')
    expect(windowState(s, new Date('2026-12-10T22:00:00Z'))).toBe('done')
    expect(windowLabel(s, NOW)).toBe('19:00–21:00Z')
    expect(windowLabel({ start: '2026-12-11T19:00:00Z', end: '2026-12-11T21:00:00Z' }, NOW)).toBe('12-11 19:00–21:00Z')
  })

  it('round-trips a datetime-local input', () => {
    const iso = '2026-12-10T19:15:00.000Z'
    expect(fromLocalInput(toLocalInput(iso))).toBe(iso)
    expect(fromLocalInput('')).toBeNull()
    expect(toLocalInput('nonsense')).toBe('')
  })
})

describe('flight cartridge', () => {
  it('takes a DCS .dtc and refuses anything else', () => {
    const dtc = JSON.stringify({ name: 'CAP', type: 'F-16C_50', data: { terrain: 'Caucasus' } })
    expect(dtcProblem(dtc)).toBeNull()
    expect(dtcProblem('\uFEFF' + dtc)).toBeNull()
    expect(dtcProblem('hello')).toMatch(/isn't a DCS cartridge/)
    expect(dtcProblem('[1,2]')).toMatch(/isn't a DCS cartridge/)
    expect(dtcProblem('{"type":"F-16C_50"}')).toMatch(/no data/)
    expect(dtcProblem(JSON.stringify({ data: { x: 'a'.repeat(MAX_DTC_BYTES) } }))).toMatch(/the most is 512 KB/)
    // DCS's indentation doesn't count: a 1.9 MB Hornet cartridge is ~230 KB of JSON
    const pad = ' '.repeat(400 * 1024)
    const indented = `{\n${pad}"name": "SEAD",\n${pad}"data": {"x": "${'a'.repeat(300 * 1024)}"}\n}`
    expect(indented.length).toBeGreaterThan(MAX_DTC_BYTES)
    expect(dtcProblem(indented)).toBeNull()
  })

  it('compacts a cartridge without touching its strings or numbers', () => {
    const pretty = '\uFEFF{\n  "a b": "x  \\" y",\n  "n": [1.0, -2e5,\ttrue, null]\r\n}'
    expect(compactJson(pretty)).toBe('{"a b":"x  \\" y","n":[1.0,-2e5,true,null]}')
    expect(JSON.parse(compactJson(pretty))['a b']).toBe('x  " y')
  })

  it('says what the file is', () => {
    const at = NOW.toISOString()
    expect(dtcLabel({ filename: 'a.dtc', aircraft: 'F-16C_50', terrain: 'Caucasus', bytes: 43_000, by_name: 'x', at }))
      .toBe('F-16C_50 · Caucasus · 42 KB')
    expect(dtcLabel({ filename: 'a.dtc', aircraft: '', terrain: '', bytes: 10, by_name: 'x', at })).toBe('1 KB')
  })
})
