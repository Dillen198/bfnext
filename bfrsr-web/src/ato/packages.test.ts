import { describe, expect, it } from 'vitest'
import {
  atoNumber, bdaText, dtg, handoffText, flightStatus, groupOf, MISSION_GROUPS, missionType, ROLES, takesCapModifier, latLonDm, openSeatsUnder, reportLines, packageLetters, packageOf, rolesFor, taskLine, taskLink, teletype, type FlightLike,
} from '@shared/ato/ato'
import { sortieProblem, newSortie } from './model'

const task = {
  id: 'cas-Al Safira Military Base', kind: 'cas', title: 'CAS Al Safira Military Base',
  objective: 'Al Safira Military Base', lat: 36.0667, lon: 37.25, roles: ['CAS'],
}

const flight = (id: string, over: Partial<FlightLike['sortie']> = {}, more: Partial<FlightLike> = {}): FlightLike => ({
  id,
  by_name: 'Shamansky',
  seats: 0,
  position: null,
  sortie: {
    callsign: 'Hawg', number: 1, task: 'CAS Al Safira', notes: '',
    start: '2026-12-15T18:00:00Z', end: '2026-12-15T21:00:00Z',
    role: 'CAS', open: false, link: taskLink(task),
    members: [{ name: 'Shamansky', position: 1 }],
    ...over,
  },
  ...more,
})

describe('ATO packages', () => {
  it('copies the task into the flight', () => {
    expect(taskLink(task)).toEqual({
      task_id: 'cas-Al Safira Military Base', kind: 'cas', objective: 'Al Safira Military Base',
      title: 'CAS Al Safira Military Base', lat: 36.0667, lon: 37.25,
    })
    expect(taskLine('ESCORT', task)).toBe('ESCORT Al Safira Military Base')
    expect(taskLine('CAS', { title: 'RECON Hatay', objective: null })).toBe('CAS Hatay')
  })

  it('offers what the task wants, then its support', () => {
    expect(rolesFor(task)).toEqual(['CAS', 'ESCORT', 'SEAD', 'CAP'])
    expect(rolesFor({ kind: 'intercept', roles: [] })).toEqual(['INTERCEPT', 'CAP'])
    expect(rolesFor({ kind: 'defend', roles: ['cap', 'bogus'] })).toEqual(['CAP', 'ESCORT', 'SEAD'])
  })

  it('groups a task\'s flights and finds its open seats', () => {
    const now = new Date('2026-12-15T19:00:00Z')
    const all = [
      flight('a'),
      flight('b', { callsign: 'Colt', role: 'ESCORT', open: true, members: [] }, { seats: 4 }),
      flight('c', { link: { ...taskLink(task), task_id: 'recon-Hatay' } }),
      flight('d', { open: true, end: '2026-12-15T18:30:00Z' }, { seats: 2 }),
    ]
    expect(packageOf(task.id, all).map(f => f.id)).toEqual(['a', 'b', 'd'])
    expect(openSeatsUnder(task.id, all, now).map(f => f.id)).toEqual(['b'])
  })

  it('letters packages in the order they fly', () => {
    const other = { ...taskLink(task), task_id: 'strike-Sukhumi' }
    const all = [
      flight('s1', { link: other, start: '2026-12-15T17:00:00Z' }),
      flight('a'),
      flight('s2', { link: other, callsign: 'Colt', start: '2026-12-15T17:00:00Z' }),
      flight('b', { callsign: 'Colt' }),
      flight('lone', { link: { ...other, task_id: 'recon-Hatay' } }),
    ]
    const l = packageLetters(all)
    expect([l.get('strike-Sukhumi'), l.get(task.id), l.get('recon-Hatay')]).toEqual(['A', 'B', undefined])
  })

  it('lets an open flight be saved with nobody in it', () => {
    const s = { ...newSortie(new Date('2026-12-15T17:00:00Z')), callsign: 'Colt' }
    const now = new Date('2026-12-15T17:00:00Z')
    expect(sortieProblem(s, now)).toMatch(/at least one pilot/)
    expect(sortieProblem({ ...s, open: true }, now)).toBeNull()
  })
})

describe('ATO teleprinter', () => {
  it('writes date-time groups and positions', () => {
    expect(dtg('2026-12-15T18:05:00Z')).toBe('151805ZDEC')
    expect(latLonDm(36.0667, 37.25)).toBe('3604N03715E')
    expect(latLonDm(-0.5, -120.9999)).toBe('0030S12100W')
  })

  it('prints the side\'s flights as an ATO message', () => {
    const all = [
      flight('b', { callsign: 'Colt', role: 'ESCORT', open: true, members: [], start: '2026-12-15T18:15:00Z' }, { seats: 4 }),
      flight('a', { notes: 'Push at 1830, tanker Texaco on 251.0/ch 40' }),
    ]
    const lines = teletype(all, { side: 'Blue', serial: 42, now: new Date('2026-12-15T17:00:00Z') })
    const text = lines.map(l => l.text).join('\n')
    expect(lines[0].text).toBe('ZCZC ATO 0042')
    expect(text).toContain('MSGID/ATO/AOC-BLUE/ATO 0042/DEC//')
    expect(text).toContain('AKNLDG/NO//')
    expect(text.replace(/\n\s+/g, '')).toContain('TIMEFRAM/FROM:151800ZDEC2026/TO:152100ZDEC2026/ASOF:151700ZDEC2026//')
    // Hawg flies first, so it is 01; both share package A
    expect(text).toContain('01. AMSNDAT/0001/-/A/MC/CAS/-//')
    expect(text).toContain('02. AMSNDAT/0002/-/A/-/ESCORT/-//')
    expect(text).toContain('MSNACFT/1/HAWG 1//')
    expect(text).toContain('MSNACFT/4/COLT 1//')
    expect(text).toContain('TGT/AL SAFIRA MILITARY BASE/3604N03715E//')
    expect(text).toContain('AIRCREW/1-1 SHAMANSKY//')
    expect(text).toContain('AIRCREW/1-1 OPEN 1-2 OPEN 1-3 OPEN 1-4 OPEN//')
    expect(text).toContain('PKGWITH/COLT 1 ESCORT//')
    expect(text).toContain('SEATS/4 OPEN')
    // a slash in the notes would break the line's fields
    expect(text).toContain('RMKS/PUSH AT 1830, TANKER TEXACO ON 251.0-CH 40//')
    expect(lines.at(-1)!.text).toBe('NNNN')
    // every flight line can open its flight
    expect(lines.filter(l => l.id === 'a').length).toBeGreaterThan(3)
    expect(lines.every(l => l.text.length <= 64)).toBe(true)
    // a flight's lines sit under its MSN line, wrapped ones included
    expect(lines.filter(l => l.id && !l.head).every(l => l.text.startsWith('    '))).toBe(true)
  })

  it('says so when there is nothing on it', () => {
    expect(teletype([], { side: 'Red' }).map(l => l.text)).toContain('NIL TASKING. NO FLIGHTS ORDERED.')
  })

})

describe('ATO mission status', () => {
  const crew = { members: [{ ucid: 'a', name: 'Shamansky', position: 1 }, { ucid: 'b', name: 'Dill', position: 2 }] }
  it('follows the flight through its window', () => {
    const now = new Date('2026-12-15T19:00:00Z')
    expect(flightStatus(flight('1', crew), now)).toBeNull()
    expect(flightStatus(flight('1', crew, { log: { a: { checked_in: '2026-12-15T17:50:00Z' } } }), now)?.text).toBe('1/2 CHECKED IN')
    const up = { log: { a: { airborne: '2026-12-15T18:05:00Z' }, b: { checked_in: '2026-12-15T18:00:00Z' } } }
    expect(flightStatus(flight('1', crew, up), now)?.text).toBe('1/2 AIRBORNE')
    const over = { log: { a: { airborne: 'x', on_target: '2026-12-15T18:40:00Z' } } }
    expect(flightStatus(flight('1', crew, over), now)).toMatchObject({ text: '1/2 ON TGT', tone: 'good' })
    expect(flightStatus(flight('1', crew), new Date('2026-12-15T22:00:00Z'))?.text).toBe('AWAITING REPORT')
  })

  it('prints the mission report', () => {
    const f = flight('1', crew, {
      report: {
        at: '2026-12-15T22:01:00Z', on_target: '2026-12-15T18:40:00Z', on_time: true, captured_by: 'Blue',
        air_kills: 0, ground_kills: 4,
        crew: [
          { ucid: 'a', name: 'Shamansky', outcome: 'landed', aircraft: 'A-10C_2' },
          { ucid: 'b', name: 'Dill', outcome: 'killed', aircraft: 'A-10C_2' },
        ],
      },
    })
    expect(flightStatus(f)).toMatchObject({ text: 'ON TGT · 1/2 RTB', tone: 'bad' })
    const lines = reportLines(f)
    expect(lines[0]).toBe('Over the target 1840Z, inside the window')
    expect(lines).toContain('Al Safira Military Base captured by Blue')
    expect(lines).toContain('Hawg 1-2 Dill: SHOT DOWN (A-10C_2)')
    const tty = teletype([f], { side: 'Blue', serial: 1, now: new Date('2026-12-15T22:05:00Z'), width: 200 }).map(l => l.text)
    expect(tty.find(l => l.includes('MISREP'))).toBe('    MISREP/TOT 151840ZDEC/TGT CAPTURED BLUE/KILLS AIR 0 GND 4/1-1 RTB 1-2 SHOT DOWN//')
  })

  it('says when nobody flew it', () => {
    const f = flight('1', crew, {
      report: { at: 'x', air_kills: 0, ground_kills: 0, crew: [{ ucid: 'a', name: 'Shamansky', outcome: 'no_show' }, { ucid: 'b', name: 'Dill', outcome: 'no_show' }] },
    })
    expect(flightStatus(f)).toMatchObject({ text: 'NOT FLOWN', tone: 'bad' })
  })

  it('shows the HQ\'s AI flights and judges reports', () => {
    const now = new Date('2026-12-15T19:00:00Z')
    expect(flightStatus(flight('ai', { members: [] }, { ai: true, ai_status: 'active' }), now)?.text).toBe('AI · AIRBORNE')
    expect(flightStatus(flight('ai', { members: [] }, { ai: true, ai_status: 'failed' }), now)).toMatchObject({ tone: 'bad' })
    const tty = teletype([flight('ai', { members: [] }, { ai: true, ai_status: 'active' })], { side: 'Blue', serial: 1, now }).map(l => l.text)
    expect(tty).toContain('    AIRCREW/AI - ACTIVE//')
    const judged = flight('1', crew, {
      report: { at: 'x', air_kills: 0, ground_kills: 2, verdict: 'success', why: '2 ground kill(s)', on_target: '2026-12-15T18:40:00Z', on_time: true,
        crew: [{ ucid: 'a', name: 'Shamansky', outcome: 'landed' }, { ucid: 'b', name: 'Dill', outcome: 'landed' }] },
    })
    expect(flightStatus(judged)).toMatchObject({ text: 'SUCCESS · 2/2 RTB', tone: 'good' })
    expect(reportLines(judged)[0]).toBe('SUCCESS: 2 ground kill(s)')
  })

  it('picks tasks by category, two tasks and a kind of CAP', () => {
    expect(MISSION_GROUPS.map(g => g.name)).toEqual(['Counter-Air', 'Counter-Land', 'Counter-Maritime', 'ISR', 'Electronic Warfare', 'Air Mobility & Support'])
    expect(groupOf('SCAR')).toBe('Counter-Land')
    expect(new Set(ROLES).size).toBe(ROLES.length)
    expect(missionType({ role: 'CAS', role2: 'SCAR' })).toBe('CAS+SCAR')
    expect(missionType({ role: 'CAP', modifier: 'BARCAP' })).toBe('BARCAP')
    expect(missionType({ role: 'ESCORT', role2: 'DCA', modifier: 'HAVCAP' })).toBe('ESCORT+HAVCAP')
    expect(missionType({ link: { kind: 'cas' } })).toBe('CAS')
    expect(takesCapModifier('SWEEP', 'OCA')).toBe(true)
    expect(takesCapModifier('CAS')).toBe(false)
  })

  it('numbers the ATO by year, day and originator', () => {
    const now = new Date('2026-12-17T08:00:00Z')
    expect(atoNumber('Blue', now)).toEqual({ serial: '26-351', originator: 'AOC-BLUE' })
    const tty = teletype([flight('1', { role: 'CAP', modifier: 'TARCAP' })], { side: 'Blue', now }).map(l => l.text)
    expect(tty[0]).toBe('ZCZC ATO 26-351')
    expect(tty).toContain('MSGID/ATO/AOC-BLUE/ATO 26-351/DEC//')
    // a lone flight is no package: no letter, no mission commander
    expect(tty).toContain('01. AMSNDAT/0001/-/-/-/TARCAP/-//')
  })

  it('shows the package BDA in the report and on the teleprinter', () => {
    const before = { at: '2026-12-15T18:40:00Z', owner: 'Red', health: 80, logi: 90, supply: 50 }
    const after = { at: '2026-12-15T19:10:00Z', owner: 'Red', health: 35, logi: 60, supply: 40 }
    const report = {
      at: '2026-12-15T21:30:00Z', on_target: before.at, on_time: true, air_kills: 0, ground_kills: 2,
      verdict: 'success', why: '2 ground kill(s)', crew: [], bda: { by: 'Hunter 1', before, after },
    }
    const f = flight('1', {}, { report })
    expect(bdaText(report.bda)).toBe('defences 80% → 35%, logistics 90% → 60%')
    expect(reportLines(f).some(l => l.startsWith('BDA by Hunter 1 at ') && l.endsWith('defences 80% → 35%, logistics 90% → 60%'))).toBe(true)
    const tty = teletype([f], { side: 'Blue', now: new Date('2026-12-15T22:00:00Z') }).map(l => l.text).join(' ').replace(/\s+/g, ' ')
    expect(tty).toContain('BDA HUNTER 1 DEF 80-35 LOG 90-60')
    // without one, the damage is unconfirmed
    expect(reportLines(flight('2', {}, { report: { ...report, bda: null } }))).toContain('No BDA flown: damage unconfirmed')
  })

  it('says when an unclaimed flight went to the HQ\'s AI', () => {
    const f = flight('1', { members: [] }, { handed_to_ai: { at: '2026-12-15T18:00:00Z', ok: true, message: 'HQ copies: CAS at Al Safira.' } })
    expect(handoffText(f.handed_to_ai!)).toBe("Handed to the HQ's AI at 1800Z: HQ copies: CAS at Al Safira.")
    const text = teletype([f], { side: 'Blue', now: new Date('2026-12-15T18:05:00Z') }).map(l => l.text)
    expect(text).toContain('    AITASK/FLOWN BY HQ AI/151800ZDEC//')
    expect(handoffText({ at: '2026-12-15T18:00:00Z', ok: false, message: '' })).toBe("The HQ's AI could not take it at 1800Z")
  })

  it('counts recon photos of the target as imagery', () => {
    const report = {
      at: '2026-12-15T21:30:00Z', on_target: '2026-12-15T18:40:00Z', on_time: true, air_kills: 0, ground_kills: 1,
      verdict: 'success', why: '', crew: [],
      photos: [{ id: 'p1', by: 'Kodak', at: '2026-12-15T19:00:00Z', range_m: 400 }, { id: 'p2', by: 'Kodak', at: '2026-12-15T19:01:00Z', range_m: 900 }],
    }
    const lines = reportLines(flight('1', {}, { report }))
    expect(lines).toContain('Recon imagery: 2 photos of the target, by Kodak')
    // imagery is an assessment: not "unconfirmed"
    expect(lines.some(l => l.startsWith('No BDA flown'))).toBe(false)
    const tty = teletype([flight('1', {}, { report })], { side: 'Blue', now: new Date('2026-12-15T22:00:00Z') }).map(l => l.text).join(' ').replace(/\s+/g, ' ')
    expect(tty).toContain('IMAGERY 2')
  })
})
