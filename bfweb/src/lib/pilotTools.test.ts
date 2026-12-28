// The briefing's Fields tab, the Planner's threats on route and the pilot
// logbook: shared helpers (`@shared/briefing`, `@shared/pilot`).
import { describe, expect, it } from 'vitest'
import { fieldStatus, latLonText, loadout, metres, squadrons, type FieldObjective, type FieldsReport } from '@shared/briefing/fields'
import { routeAir, routeRings } from '@shared/briefing/route'
import { logbook, logbookCsv } from '@shared/pilot/logbook'
import { aco, acoGeo, boxName, frontAxis } from '@shared/briefing/aco'

const obj = (name: string, over: Partial<FieldObjective> = {}): FieldObjective => ({
  name, kind: 'Airbase', owner: 'Blue', lat: 42, lon: 42, health: 100, logi: 100, supply: 80, fuel: 80,
  threatened: false, captureable: false, primary: true, ...over,
})

describe('field status', () => {
  const rep = (map: FieldObjective[], more: Partial<FieldsReport> = {}): FieldsReport => ({
    side: 'Blue', map, threats: [], hotspots: [], ...more,
  })

  it('lists our fields only, airbases first', () => {
    const out = fieldStatus(rep([
      obj('Senaki', { kind: 'FARP', primary: false }),
      obj('Kutaisi'),
      obj('Sochi', { owner: 'Red' }),
      obj('Hill 101', { kind: 'Town' }),
    ]))
    expect(out.map(f => f.o.name)).toEqual(['Kutaisi', 'Senaki'])
    expect(out[0].level).toBe('ok')
  })

  it('writes the NOTAMs a pilot needs', () => {
    const [f] = fieldStatus(rep([obj('Kutaisi', { threatened: true, fuel: 3, supply: 20, logi: 40 })], {
      threats: [{ label: 'SA-11', lat: 42.2, lon: 42, radius_m: 20_000 }],
    }))
    const texts = f.notams.map(n => n.text)
    expect(texts).toContain('UNDER ATTACK')
    expect(texts).toContain('FUEL 3%')
    expect(texts.some(t => t.startsWith('STOCK 20%'))).toBe(true)
    expect(texts.some(t => t.startsWith('LOGISTICS 40%'))).toBe(true)
    // 22 km north, ring 20 km: the edge is about 1 nm out
    expect(texts.find(t => t.startsWith('SA-11'))).toMatch(/^SA-11 12 NM N, RING EDGE 1 NM OUT$/)
    expect(f.level).toBe('bad')
  })

  it('calls out a capture in progress and a field under a ring', () => {
    const [f] = fieldStatus(rep([obj('Kutaisi', { threatened: true })], {
      hotspots: [{ objective: 'Kutaisi', capture_progress: ['Red', 60, 300] }],
      threats: [{ label: 'SA-6', lat: 42.01, lon: 42, radius_m: 25_000 }],
    }))
    expect(f.notams[0].text).toBe('BEING CAPTURED, 4 MIN LEFT ON THE TIMER')
    expect(f.notams.some(n => n.text.startsWith('INSIDE A KNOWN SA-6 RING'))).toBe(true)
  })

  it('posts a cratered runway as a NOTAM', () => {
    const [f] = fieldStatus(rep([obj('Kutaisi', { runway_closed_until: '2026-12-16T18:45:00Z' })]))
    expect(f.notams[0]).toEqual({ text: 'RWY CLOSED, CRATERED: NO FIXED-WING DEPARTURES UNTIL 1845Z', level: 'bad' })
    expect(f.level).toBe('bad')
  })

  it('posts a downed bridge near a field', () => {
    const bridge = { name: 'Rioni', lat: 42.1, lon: 42, until: '2026-12-16T20:00:00Z' }
    const far = { name: 'Inguri', lat: 44, lon: 42, until: '2026-12-16T20:00:00Z' }
    const [f] = fieldStatus(rep([obj('Kutaisi')], { bridges_down: [bridge, far] }))
    expect(f.notams).toEqual([{ text: 'RIONI BRIDGE DOWN 6 NM N: ROAD SUPPLY ACROSS IT CUT UNTIL 2000Z', level: 'warn' }])
    expect(f.level).toBe('warn')
  })

  it('lists the squadrons running out first', () => {
    expect(squadrons({ airframes: { stock: { 'F-16C_50': 12, 'FA-18C_hornet': 0, 'A-10C_2': 3 } } })).toEqual([
      { type: 'FA-18C_hornet', stock: 0, state: 'out' },
      { type: 'A-10C_2', stock: 3, state: 'low' },
      { type: 'F-16C_50', stock: 12, state: 'ok' },
    ])
    expect(squadrons({ airframes: { stock: { 'F-16C_50': 0 }, unlimited: true } })).toEqual([])
    expect(squadrons({})).toEqual([])
  })

  it('splits a warehouse into airframes and weapons', () => {
    const eq = {
      'F-16C_50': { stored: 4, capacity: 10 },
      'weapons.bombs.GBU_12': { stored: 0, capacity: 40 },
      'weapons.missiles.AIM_120C': { stored: 3, capacity: 20 },
      'vehicles.M-1 Abrams': { stored: 2, capacity: 4 },
    }
    const all = loadout(eq, k => k.split('.').pop()!)
    expect(all.airframes.map(l => l.name)).toEqual(['F-16C_50'])
    expect(all.weapons.map(l => [l.name, l.state])).toEqual([['AIM_120C', 'low'], ['GBU_12', 'out']])
    expect(loadout(eq, k => k, 'gbu').weapons).toHaveLength(1)
  })

  it('prints coordinates the way a pilot types them', () => {
    expect(latLonText(36.0667, 37.25)).toBe("36°04.0'N 037°15.0'E")
    expect(Math.round(metres(42, 42, 43, 42) / 1000)).toBe(111)
  })
})

describe('threats on route', () => {
  const route = [
    { name: 'HOME', lat: 42, lon: 41, alt_ft: 0 },
    { name: 'PUSH', lat: 42, lon: 42, alt_ft: 20_000 },
    { name: 'TGT', lat: 42, lon: 43, alt_ft: 20_000 },
  ]

  it('finds the ring a leg flies into', () => {
    const hits = routeRings(route, [
      { label: 'SA-10', lat: 42.05, lon: 42.5, radius_m: 30_000 },
      { label: 'far away', lat: 45, lon: 45, radius_m: 30_000 },
      { label: 'no radius', lat: 42, lon: 42.5 },
    ])
    expect(hits).toHaveLength(1)
    const h = hits[0]
    expect(h.leg).toBe(1)
    expect([h.from, h.to]).toEqual(['PUSH', 'TGT'])
    expect(h.in_nm).toBeGreaterThan(50)
    expect(h.in_nm).toBeLessThan(80)
    expect(h.inside_nm).toBeGreaterThan(25)
    expect(h.alt_ft).toBe(20_000)
    expect(h.starts_inside).toBe(false)
  })

  it('knows when the route starts under a ring', () => {
    const [h] = routeRings(route, [{ label: 'SA-6', lat: 42, lon: 41, radius_m: 10_000 }])
    expect(h.starts_inside).toBe(true)
  })

  it('lists fighters near the route', () => {
    const near = { lat: 42.3, lon: 42.5, alt_ft: 25_000, class: 'MiG-29' }
    const far = { lat: 44, lon: 42.5, alt_ft: 25_000, class: 'Su-27' }
    const hits = routeAir(route, [far, near])
    expect(hits.map(h => h.c.class)).toEqual(['MiG-29'])
    expect(hits[0].leg).toBe(1)
  })
})

describe('logbook', () => {
  const s = (takeoff: string, secs: number, landed: boolean, outcome?: string) => ({
    round_id: 1, aircraft: 'F-16C_50', takeoff, land: landed ? takeoff : null, duration_secs: secs, landed, outcome,
  })
  const list = [
    s('2026-12-01T10:00:00Z', 3600, true, 'landed'),
    s('2026-12-02T10:00:00Z', 1800, false, 'killed'),
    s('2026-12-10T10:00:00Z', 5400, true, 'landed'),
    s('2026-12-12T10:00:00Z', 3600, true, 'landed'),
  ]

  it('adds up a career', () => {
    const b = logbook(list, new Date('2026-12-16T00:00:00Z'))
    expect(b.sorties).toBe(4)
    expect(b.hours).toBe(4)
    expect(b.landings).toBe(3)
    expect(b.losses).toBe(1)
    expect(b.survival).toBe(0.75)
    expect(b.streak).toBe(2)
    expect(b.best_streak).toBe(2)
    expect(b.longest_secs).toBe(5400)
    expect(b.hours_30d).toBe(4)
    expect(logbook([]).survival).toBeNull()
  })

  it('writes a CSV, oldest first', () => {
    const csv = logbookCsv([list[1], list[0]], () => 'F-16C, Viper').split('\r\n')
    expect(csv[0]).toMatch(/^Date \(UTC\),Takeoff Z/)
    expect(csv[1]).toBe('2026-12-01,10:00,10:00,"F-16C, Viper",F-16C_50,1.0,landed,0,0,1')
    expect(csv[2]).toContain(',killed,')
  })
})

describe('airspace control order', () => {
  const rep = {
    side: 'Blue',
    map: [
      { name: 'Kutaisi', owner: 'Blue', lat: 42.18, lon: 42.48 },
      { name: 'Sukhumi', owner: 'Red', lat: 42.86, lon: 41.13 },
    ],
    support: [
      { label: 'Texaco', kind: 'TANKER', lat: 42.3, lon: 42.2 },
      { label: 'Overlord', kind: 'AWACS', lat: 42.1, lon: 42.6 },
      { label: 'Axeman', kind: 'JTAC', lat: 42.5, lon: 41.5 },
    ],
  }

  it('opens the boxes over the enemy and closes ours', () => {
    const a = aco(rep)
    const box = (n: string) => a.boxes.find(b => b.name === n)
    expect(box('4200N04200E')?.status).toBe('closed')
    expect(box('4230N04100E')?.status).toBe('open')
    // the neighbours are restricted, and open boxes are listed first
    expect(a.boxes.some(b => b.status === 'restricted')).toBe(true)
    expect(a.boxes[0].status).toBe('open')
    expect(boxName(-0.5, -120)).toBe('0030S12000W')
  })

  it('draws tanker and AWACS tracks and the ATO CAP stations', () => {
    const cap = (role: string, modifier: string, lat: number) => ({
      sortie: { callsign: 'Colt', number: 1, role, modifier, link: { lat, lon: 42.48, objective: 'Kutaisi', title: 'Defend Kutaisi' } },
    })
    const a = aco(rep, [cap('CAP', 'BARCAP', 42.18), cap('CAP', 'BARCAP', 42.18), cap('CAS', '', 42.9)])
    expect(a.tracks.map(t => [t.kind, t.name])).toEqual([
      ['tanker', 'TEXACO TRACK'],
      ['awacs', 'OVERLORD ORBIT'],
      ['cap', 'BARCAP KUTAISI (COLT 1)'],
    ])
    // the front runs across the line between the two sides
    expect(Math.round(frontAxis(rep))).toBeGreaterThan(0)
    const g = acoGeo(a)
    expect(g.tracks.features[0].geometry.coordinates.at(0)).toEqual(g.tracks.features[0].geometry.coordinates.at(-1))
    expect(g.boxes.features.length).toBe(a.boxes.length)
  })
})

