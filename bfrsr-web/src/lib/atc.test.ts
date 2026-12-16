import { describe, it, expect } from 'vitest'
import type { AtcLine, AtcStation } from '../api'
import {
  busyStations, filterFields, groupByField, linesFor, mergeLines, parseAudioFrame,
  positionName, skipStation, stationName, theatreStations, tuneTo,
} from './atc'

const st = (id: string, field: string, position: string, freq: string, label?: string): AtcStation => ({
  id, field, position, freq, label, name: `${field} ${position}`,
})

const stations: AtcStation[] = [
  st('1:tower', 'Incirlik', 'tower', '301.300', 'Tower'),
  st('1:atis', 'Incirlik', 'atis', '301.000', 'ATIS'),
  st('1:final', 'Incirlik', 'final', '301.600'),
  st('1:ground', 'Incirlik', 'ground', '301.200'),
  st('0:tower', 'Hatay', 'tower', '300.300'),
  st('0:atis', 'Hatay', 'atis', '300.000'),
  { id: '9:control', field: 'Sentry Control', position: 'control', name: 'Sentry Control', label: 'Control', freq: '299.000' },
]

const line = (t: number, station: string): AtcLine => ({ t, station, who: 'x', text: 'y', pilot: false, ai: false })

describe('groupByField', () => {
  it('groups by field, fields by name and positions in departure order', () => {
    const g = groupByField(stations)
    expect(g.map(f => f.name)).toEqual(['Hatay', 'Incirlik'])
    expect(g[1].stations.map(s => s.position)).toEqual(['atis', 'ground', 'tower', 'final'])
  })
  it('leaves the theatre-wide controller out of the fields', () => {
    expect(groupByField(stations).some(f => f.name === 'Sentry Control')).toBe(false)
    expect(theatreStations(stations).map(s => s.id)).toEqual(['9:control'])
  })
})

describe('positionName', () => {
  it('uses the label, else the position', () => {
    expect(positionName(stations[0])).toBe('Tower')
    expect(positionName(st('x', 'F', 'atis', '1'))).toBe('ATIS')
    expect(positionName(st('x', 'F', 'approach', '1'))).toBe('Approach')
  })
})

describe('stationName', () => {
  it('is field and position, or a theatre controller name', () => {
    expect(stationName(stations[0])).toBe('Incirlik Tower')
    expect(stationName(stations[6])).toBe('Sentry Control')
  })
  it('names a carrier position by its own label', () => {
    expect(stationName(st('5:marshal', 'Lincoln CATCC', 'marshal', '303.300', 'Lincoln Marshal'))).toBe('Lincoln Marshal')
  })
})

describe('a carrier', () => {
  it('lists Marshal before Approach', () => {
    const g = groupByField([
      st('5:approach', 'Lincoln CATCC', 'approach', '303.500', 'Lincoln Approach'),
      st('5:marshal', 'Lincoln CATCC', 'marshal', '303.300', 'Lincoln Marshal'),
    ])
    expect(g[0].stations.map(s => s.position)).toEqual(['marshal', 'approach'])
  })
})

describe('filterFields', () => {
  const g = groupByField(stations)
  it('matches a name, any case', () => {
    expect(filterFields(g, 'inc').map(f => f.name)).toEqual(['Incirlik'])
  })
  it('matches a frequency', () => {
    expect(filterFields(g, '300.3').map(f => f.name)).toEqual(['Hatay'])
  })
  it('keeps everything with nothing typed', () => {
    expect(filterFields(g, '  ')).toHaveLength(2)
  })
})

describe('tuneTo', () => {
  const inc = groupByField(stations)[1]
  it('prefers the picked frequencies', () => {
    expect(tuneTo(['1:tower', '0:tower'], inc, false)).toBe('1:tower,0:tower')
  })
  it('tunes a field without its ATIS unless asked', () => {
    expect(tuneTo([], inc, false)).toBe('1:ground,1:tower,1:final')
    expect(tuneTo([], inc, true)).toBe('1:atis,1:ground,1:tower,1:final')
  })
  it('falls back to ATIS for a field with nothing else', () => {
    expect(tuneTo([], { name: 'X', stations: [st('5:atis', 'X', 'atis', '1')] }, false)).toBe('5:atis')
  })
  it('is everything with no field', () => {
    expect(tuneTo([], null, false)).toBe('all')
  })
})

describe('skipStation', () => {
  it('drops ATIS on "all" only', () => {
    expect(skipStation('all', '1:atis', stations, false)).toBe(true)
    expect(skipStation('all', '1:atis', stations, true)).toBe(false)
    expect(skipStation('all', '1:tower', stations, false)).toBe(false)
    expect(skipStation('1:atis', '1:atis', stations, false)).toBe(false)
  })
})

describe('linesFor', () => {
  const lines = [line(1, '1:tower'), line(2, '0:tower'), line(3, '9:control'), line(4, '1:ground')]
  it('filters by frequency, then by field', () => {
    expect(linesFor(lines, stations, '0:tower', 'Incirlik').map(l => l.t)).toEqual([2])
    expect(linesFor(lines, stations, null, 'Incirlik').map(l => l.t)).toEqual([1, 4])
    expect(linesFor(lines, stations, null, null)).toHaveLength(4)
  })
})

describe('mergeLines', () => {
  it('appends and keeps the newest', () => {
    const a = [line(1, 'a'), line(2, 'a')]
    expect(mergeLines(a, [], 3)).toBe(a)
    expect(mergeLines(a, [line(3, 'a'), line(4, 'a')], 3).map(l => l.t)).toEqual([2, 3, 4])
  })
})

describe('busyStations', () => {
  it('is who spoke in the last minute', () => {
    const lines = [line(0, 'old'), line(50_000, 'a'), line(90_000, 'b')]
    expect([...busyStations(lines, 100_000)].sort()).toEqual(['a', 'b'])
  })
})

describe('parseAudioFrame', () => {
  it('reads the station and the samples', () => {
    const id = new TextEncoder().encode('1:tower')
    const b = new Uint8Array(1 + id.length + 4)
    b[0] = id.length
    b.set(id, 1)
    b.set([1, 0, 0xfe, 0xff], 1 + id.length)
    const f = parseAudioFrame(b.buffer)
    expect(f?.station).toBe('1:tower')
    expect([...f!.samples]).toEqual([1, -2])
  })
  it('refuses a truncated frame', () => {
    expect(parseAudioFrame(new Uint8Array([9, 65]).buffer)).toBeNull()
    expect(parseAudioFrame(new Uint8Array([1, 65, 0]).buffer)).toBeNull()
    expect(parseAudioFrame(new ArrayBuffer(0))).toBeNull()
  })
})
