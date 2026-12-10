// Ground elevation for placed points: the tile maths, and which cartridge
// fields take the ground.
import { describe, expect, it } from 'vitest'
import { sample, terrarium, tileAt } from './elevation'
import { groundSlots, groundValue } from './dtc/ground'
import { AnnotationIndex, normaliseAnnotations, setAt, type Json } from './model'
import viper from './data/native/F-16C_50.defaults.json'
import viperA from './data/native/F-16C_50.annotations.json'
import tomcat from './data/native/F-14BU.defaults.json'
import tomcatA from './data/native/F-14BU.annotations.json'

const idx = (a: unknown) => new AnnotationIndex(normaliseAnnotations(a as never))
const copy = (v: unknown) => JSON.parse(JSON.stringify(v)) as Json

describe('elevation tiles', () => {
  it('decodes Terrarium heights, sea floor as sea level', () => {
    expect(terrarium(128, 0, 0)).toBe(0)
    expect(terrarium(128, 100, 128)).toBe(100.5)
    expect(terrarium(127, 0, 0)).toBe(0)
  })

  it('finds the tile a point is in', () => {
    // Kutaisi, zoom 12.
    const t = tileAt(42.176, 42.482, 12)
    expect(t).toMatchObject({ x: 2531, y: 1517 })
    expect(t.fx).toBeGreaterThanOrEqual(0)
    expect(t.fx).toBeLessThan(1)
  })

  it('interpolates between pixel centres', () => {
    // 2x2: left column 0 m, right column 100 m.
    const h = [0, 100, 0, 100]
    expect(sample(h, 2, 0.25, 0.5)).toBe(0)
    expect(sample(h, 2, 0.75, 0.5)).toBe(100)
    expect(sample(h, 2, 0.5, 0.5)).toBe(50)
    expect(sample(h, 2, 0, 0)).toBe(0)
  })
})

describe('cartridge ground fields', () => {
  it('fills a DEST point and a threat ground, not the threat ceiling', () => {
    const v = copy(viper)
    setAt(v, ['MPD', 'DEST'], [{ number: 1, id: 81, x: -280000, y: 640000, alt: 0, text: 'KUT', note: '' }])
    setAt(v, ['MPD', 'THREAT_PTS'], [{ number: 1, id: 56, x: -281000, y: 641000, def_num: 1, threatName: 'Custom', radius: 9000, alt: 0, elev: 0, text: 'SA6', ring: true }])
    const s = groundSlots(v, idx(viperA))
    expect(s.map(x => x.segs.join('.'))).toEqual(['MPD.DEST.0.alt', 'MPD.THREAT_PTS.0.elev'])
    expect(s[0]).toMatchObject({ x: -280000, y: 640000, unit: 'm' })
  })

  it('leaves the route steerpoints (filled from the plan) and set heights alone', () => {
    const v = copy(viper)
    setAt(v, ['MPD', 'NAV_PTS'], [{ number: 1, id: 1, x: -280000, y: 640000, alt: 0, routeAltitude: 6000 }])
    setAt(v, ['MPD', 'DEST'], [{ number: 1, id: 81, x: -280000, y: 640000, alt: 150, text: 'KUT', note: '' }])
    expect(groundSlots(v, idx(viperA))).toEqual([])
  })

  it('skips an unplaced template at 0/0', () => {
    const v = copy(viper)
    setAt(v, ['MPD', 'DEST'], [{ number: 1, id: 81, x: 0, y: 0, alt: 0, text: '', note: '' }])
    expect(groundSlots(v, idx(viperA))).toEqual([])
  })

  it('writes feet where the field is feet (F-14 NAV)', () => {
    const v = copy(tomcat)
    setAt(v, ['NAV', 1, 'additional_points'], [{ name: 'AP', x: -280000, y: 640000, lat: 42.17, lon: 42.48, elev: 0 }])
    const [s] = groundSlots(v, idx(tomcatA))
    expect(s).toMatchObject({ unit: 'ft', lat: 42.17, lon: 42.48 })
    expect(groundValue(s, 45)).toBe(148)
  })
})
