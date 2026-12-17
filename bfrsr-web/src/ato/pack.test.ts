// The ATO briefing pack: data assembly (`@shared/ato/pack`) and the kneeboard
// PDF drawn from it (`./briefingPack`).
import { describe, expect, it } from 'vitest'
import { taskLink, type FlightLike } from '@shared/ato/ato'
import { metres } from '@shared/briefing/fields'
import { ascii, buildPack, coordDm, packageFreq, targetIndex, type PackPlan, type PackSituation } from '@shared/ato/pack'
import { buildPackPdf, packFileName } from './briefingPack'

const task = {
  id: 'cas-Al Safira Military Base', kind: 'cas', title: 'CAS Al Safira Military Base',
  objective: 'Al Safira Military Base', lat: 36.0667, lon: 37.25, roles: ['CAS'],
}

const flight = (id: string, over: Partial<FlightLike['sortie']> = {}, more: Partial<FlightLike> = {}): FlightLike => ({
  id,
  by_name: 'Shamansky',
  side: 'Blue',
  seats: 0,
  sortie: {
    callsign: 'Hawg', number: 1, task: 'CAS Al Safira', notes: '',
    start: '2026-12-15T18:00:00Z', end: '2026-12-15T19:00:00Z',
    role: 'CAS', open: false, link: taskLink(task),
    members: [{ ucid: 'u1', name: 'Alpha', position: 1 }, { ucid: 'u2', name: 'Bravo', position: 2 }],
    ...over,
  },
  ...more,
})

// Home at Incirlik-ish, a turn point due east, then the target. Legs measured
// with the same great-circle helper the pack uses.
const HOME = { name: 'HOME', lat: 37.0, lon: 35.43, alt_ft: 200, elev_ft: 200, target: false, note: '' }
const IP = { name: 'IP', lat: 36.5, lon: 36.8, alt_ft: 15000, elev_ft: 1000, target: false, note: '' }
const TGT = { name: 'TGT', lat: 36.0667, lon: 37.25, alt_ft: 12000, elev_ft: 1100, target: true, note: '' }
const EGR = { name: 'EGRESS', lat: 36.6, lon: 36.2, alt_ft: 20000, elev_ft: 900, target: false, note: '' }
const plan = (over: Partial<PackPlan> = {}): PackPlan => ({
  name: 'Hawg route', aircraft: 'A-10C_2', callsign: 'Hawg', speed_kts: 360, start_time: null,
  waypoints: [HOME, IP, TGT, EGR, HOME], ...over,
})
const nm = (a: { lat: number; lon: number }, b: { lat: number; lon: number }) => metres(a.lat, a.lon, b.lat, b.lon) / 1852

const sit = (over: Partial<PackSituation> = {}): PackSituation => ({
  side: 'Blue',
  map: [
    { name: 'Incirlik', kind: 'Airbase', owner: 'Blue', lat: 37.002, lon: 35.426, health: 100, logi: 100, fuel: 3, threatened: false, captureable: false, primary: true },
    { name: 'Minakh FARP', kind: 'FARP', owner: 'Blue', lat: 36.2, lon: 37.1, health: 100, logi: 100, threatened: false, captureable: false, primary: false },
    { name: 'Aleppo', kind: 'Airbase', owner: 'Red', lat: 36.18, lon: 37.22, health: 100, logi: 100, threatened: false, captureable: false, primary: true },
  ],
  threats: [{ label: 'SA-6', lat: 36.3, lon: 36.95, radius_m: 25_000, near: 'Minakh' }],
  hotspots: [],
  comms: [{ preset: 1, label: 'Blue Guard', freq_mhz: 243, modulation: 'AM', purpose: 'Guard', live: true }],
  flight_channels: [['FLIGHT 1', 305], ['FLIGHT 2', 306]],
  weather: { wind_from_deg: 270, wind_kts: 15, temp_c: 18, qnh_hpa: 1013, qnh_inhg: 29.92, cloud_base_m: 1524, visibility_m: 20000, summary: 'Few clouds' },
  support: [{ label: 'Texaco', kind: 'tanker', freq_mhz: 251, tacan: '51X' }],
  air: { nearest: { lat: 36.55, lon: 36.7, alt_ft: 25000, class: 'MiG-29', near: 'Minakh' } },
  ...over,
})

const NOW = new Date('2026-12-15T16:00:00Z')

describe('briefing pack timing', () => {
  it('works takeoff back from the TOT over the target steerpoint', () => {
    const p = buildPack({ flight: flight('a'), plan: plan(), situation: sit(), now: NOW })
    const toTgt = nm(HOME, IP) + nm(IP, TGT)
    const secs = (toTgt / 360) * 3600
    expect(p.times.tot_from).toBe('steerpoint')
    expect(p.times.tot).toBe('2026-12-15T18:00:00.000Z')
    expect(+new Date(p.times.takeoff!)).toBeCloseTo(+new Date('2026-12-15T18:00:00Z') - secs * 1000, -1)
    expect(+new Date(p.times.step!)).toBe(+new Date(p.times.takeoff!) - 15 * 60_000)
    expect(p.times.enroute_min).toBe(Math.round(secs / 60))
    expect(p.times.note).toBeNull()
  })

  it('gives every steerpoint a leg, heading and ETA, the target on the TOT', () => {
    const p = buildPack({ flight: flight('a'), plan: plan(), situation: sit(), now: NOW })
    const s = p.steerpoints
    expect(s.map(x => x.n)).toEqual([1, 2, 3, 4, 5])
    expect(s[0].home).toBe(true)
    expect(s[0].leg_nm).toBe(0)
    expect(s[0].hdg).toBeNull()
    expect(s[0].eta).toBe(p.times.takeoff)
    expect(s[1].leg_nm).toBeCloseTo(nm(HOME, IP), 6)
    expect(s[1].hdg).toBeGreaterThan(90)
    expect(s[1].hdg).toBeLessThan(135)
    expect(s[2].target).toBe(true)
    expect(+new Date(s[2].eta!)).toBeCloseTo(+new Date(p.times.tot), -1)
    // after the target, ETAs keep running at the planning speed
    const leg = (nm(TGT, EGR) / 360) * 3_600_000
    expect(+new Date(s[3].eta!) - +new Date(s[2].eta!)).toBeCloseTo(leg, -1)
    expect(s[4].cum_nm).toBeCloseTo(s.reduce((a, x) => a + x.leg_nm, 0), 6)
  })

  it('falls back to the waypoint over the tasked target when none is flagged', () => {
    const wps = plan().waypoints.map(w => ({ ...w, target: false }))
    expect(targetIndex(wps, task)).toBe(2)
    const p = buildPack({ flight: flight('a'), plan: plan({ waypoints: wps }), now: NOW })
    expect(p.times.tot_from).toBe('steerpoint')
    expect(p.steerpoints[2].target).toBe(true)
  })

  it('keeps the window as TOT with no target steerpoint', () => {
    const wps = [HOME, { ...IP, target: false }, HOME]
    const p = buildPack({ flight: flight('a'), plan: plan({ waypoints: wps }), now: NOW })
    expect(p.times.tot_from).toBe('window')
    expect(p.times.takeoff).toBeNull()
    expect(p.steerpoints.every(s => s.eta == null)).toBe(true)
    expect(p.remarks.join(' ')).toMatch(/No target steerpoint/)
  })

  it('says so when there is no plan', () => {
    const p = buildPack({ flight: flight('a'), situation: sit(), now: NOW })
    expect(p.steerpoints).toEqual([])
    expect(p.times.takeoff).toBeNull()
    expect(p.times.step).toBeNull()
    expect(p.times.tot).toBe('2026-12-15T18:00:00.000Z')
    expect(p.times.note).toMatch(/No flight plan/)
    expect(p.remarks.join(' ')).toMatch(/No flight plan/)
    expect(p.threats.checked).toBe(false)
    // the target still comes from the tasking, and the ring near it is listed
    expect(p.header.target?.from).toBe('tasking')
    expect(p.header.target?.dm).toBe('3604N03715E')
    expect(p.threats.target.map(t => t.label)).toEqual(['SA-6'])
    expect(p.fields.departure).toBeNull()
    expect(p.fields.nearest_to_target?.name).toBe('Minakh FARP')
  })

  it('handles a flight with no tasking link', () => {
    const p = buildPack({ flight: flight('a', { link: null }), now: NOW })
    expect(p.header.target).toBeNull()
    expect(p.header.package).toBeNull()
    expect(p.header.mates).toEqual([])
    expect(p.remarks.join(' ')).toMatch(/Tasking item/)
  })
})

describe('briefing pack content', () => {
  it('names the package mates and the letter', () => {
    const me = flight('a')
    const esc = flight('b', { callsign: 'Viper', number: 2, role: 'ESCORT', notes: 'Package frequency 305.000.' })
    const sead = flight('c', { callsign: 'Weasel', number: 3, role: 'SEAD', start: '2026-12-15T17:50:00Z' })
    const other = flight('d', { callsign: 'Eagle', number: 4, link: null })
    const p = buildPack({ flight: me, flights: [me, esc, sead, other], now: NOW })
    expect(p.header.package).toBe('A')
    expect(p.header.mates.map(m => `${m.callsign} ${m.role}`)).toEqual(['WEASEL 3 SEAD', 'VIPER 2 ESCORT'])
    // the package frequency is in a mate's notes
    expect(p.comms.package_mhz).toBe(305)
  })

  it('matches the first steerpoint to the departure field', () => {
    const p = buildPack({ flight: flight('a'), plan: plan(), situation: sit(), now: NOW })
    expect(p.fields.departure?.name).toBe('Incirlik')
    expect(p.fields.departure?.dist_nm).toBeLessThan(1)
    expect(p.fields.departure?.notams.join(' ')).toMatch(/FUEL 3%/)
    expect(p.fields.departure?.level).toBe('bad')
    expect(p.fields.nearest_to_target?.name).toBe('Minakh FARP')
  })

  it('does not match a departure field far from the first steerpoint', () => {
    const far = { ...HOME, lat: 35.0, lon: 34.0 }
    const p = buildPack({ flight: flight('a'), plan: plan({ waypoints: [far, IP, TGT] }), situation: sit(), now: NOW })
    expect(p.fields.departure).toBeNull()
    expect(p.remarks.join(' ')).toMatch(/not at a friendly field/)
  })

  it('lists threats on route, comms, weather and aircrew', () => {
    const p = buildPack({
      flight: flight('a', { open: true }, { seats: 1, log: { u1: { checked_in: '2026-12-15T17:00:00Z' } } }),
      plan: plan(), situation: sit(), now: NOW,
    })
    expect(p.threats.checked).toBe(true)
    expect(p.threats.route.map(r => r.label)).toEqual(['SA-6'])
    expect(p.threats.air.map(a => a.c.class)).toEqual(['MiG-29'])
    expect(p.comms.flight).toEqual([{ label: 'FLIGHT 1', mhz: 305 }, { label: 'FLIGHT 2', mhz: 306 }])
    expect(p.comms.card[0]).toMatchObject({ preset: 1, mhz: 243, purpose: 'Guard' })
    expect(p.comms.support[0]).toMatchObject({ label: 'Texaco', tacan: '51X' })
    expect(p.weather).toMatchObject({ wind: '270/15', qnh_hpa: 1013, cloud_base_ft: 5000, visibility_km: 20 })
    expect(p.aircrew.map(c => `${c.slot} ${c.name ?? 'OPEN'} ${c.checked_in}`)).toEqual([
      'HAWG 1-1 Alpha true', 'HAWG 1-2 Bravo false', 'HAWG 1-3 OPEN false',
    ])
  })

  it('reads a package frequency and prints plain ASCII coordinates', () => {
    expect(packageFreq('Escort the strike. Package frequency 305.000.')).toBe(305)
    expect(packageFreq('PKG FREQ: 251.5')).toBe(251.5)
    expect(packageFreq('Fly safe')).toBeNull()
    expect(coordDm(36.0667, 37.25)).toBe('N36 04.0 E037 15.0')
    expect(coordDm(-0.5, -0.999999)).toBe('S00 30.0 W001 00.0')
    expect(ascii('Şanlıurfa → Hawg · 270°')).toBe('Sanl?urfa -> Hawg - 270 deg')
  })
})

describe('briefing pack PDF', () => {
  it('draws a document for a full pack and an empty one', () => {
    const me = flight('a')
    const esc = flight('b', { callsign: 'Viper', number: 2, role: 'ESCORT' })
    const full = buildPack({ flight: me, flights: [me, esc], plan: plan(), situation: sit(), now: NOW })
    const doc = buildPackPdf(full)
    const bytes = doc.output('arraybuffer')
    expect(bytes.byteLength).toBeGreaterThan(2000)
    expect(doc.getNumberOfPages()).toBeGreaterThanOrEqual(1)
    expect(doc.getNumberOfPages()).toBeLessThanOrEqual(2)
    expect(packFileName(full)).toBe('briefing-pack-hawg-1-1800z.pdf')

    const bare = buildPackPdf(buildPack({ flight: flight('x', { link: null, members: [] }), now: NOW }))
    expect(bare.output('arraybuffer').byteLength).toBeGreaterThan(1000)
  })
})
