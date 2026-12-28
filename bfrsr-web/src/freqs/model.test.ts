import { describe, expect, it } from 'vitest'
import ExcelJS from 'exceljs'
import { applyRows, band, check, parseTacan, readRows, type FreqsInfo, type Json } from './model'
import { buildWorkbook, readWorkbook } from './workbook'

const cfg = (): Json => ({
  comms_plan: {
    blue: [
      { preset: 1, label: 'AWACS -- MAGIC', freq_mhz: 251, modulation: 'AM', purpose: 'Picture' },
      { preset: 2, label: 'TANKER -- TEXACO', freq_mhz: 253, modulation: 'AM' },
    ],
    red: [{ preset: 1, label: 'GCI', freq_mhz: 124, modulation: 'AM' }],
    blue_flight_base_mhz: 305, red_flight_base_mhz: 230, flight_step_mhz: 1, flight_count: 8,
  },
  gci_briefing: { blue_freq: '251.0 AM', red_freq: '124.0 AM', blue_callsign: 'Magic', red_callsign: 'Overlord' },
  actions: {
    Blue: {
      'KC-135 Basket': { cost: 10, kind: { Tanker: { plane: 'KC135', freq: 264000000, tacan_channel: 34, tacan_band: 'Y', tacan_callsign: 'ARC' } } },
    },
  },
  other_setting: 7,
})

const info = (): FreqsInfo => ({
  server: 'vs1', has_engine_config: true,
  gci: { blueFreqs: [{ mhz: 251, modulation: 'AM' }], redFreqMhz: 124, campaignAtc: { enabled: true, freqPlan: { baseMhz: 300 } } },
  atc: [
    { field: 'Sentry Control', side: 'Blue', position: 'Control', key: 'control', mhz: 299, source: 'default' },
    { field: 'Incirlik', side: 'Blue', position: 'Tower', key: 'tower', mhz: 360.1, source: 'block' },
  ],
  defaults: { navaids: { enabled: true, blue_tacan: { lo: 2, hi: 62 } } },
})

describe('frequency rows', () => {
  it('reads every kind of station', () => {
    const rows = readRows('vs1', cfg(), info())
    const by = (s: string) => rows.filter(r => r.sheet === s)
    expect(by('comms').map(r => r.mhz)).toEqual([251, 253, 124])
    expect(by('support')[0]).toMatchObject({ mhz: 264, tacan: '34Y', morse: 'ARC', role: 'Tanker' })
    expect(by('gci').some(r => r.key === 'gci.redFreqs[0]' && r.mhz === 124)).toBe(true)
    expect(by('atc').map(r => r.key)).toEqual(['atc.control.blue', 'atc.field.Incirlik.tower'])
    expect(by('flight')).toHaveLength(2)
    expect(by('fixed').length).toBeGreaterThan(5)
  })

  it('finds shared and out-of-band frequencies', () => {
    const rows = readRows('vs1', cfg(), info())
    const p = check(rows)
    // 251 is the comms card and the GCI radio: shared, same side
    expect(p.some(x => x.text.includes('251.000 is shared'))).toBe(true)
    expect(band(500)).toBe('OUT OF BAND')
    expect(band(127.5)).toBe('VHF AM')
    expect(parseTacan('34y')).toEqual({ channel: 34, band: 'Y' })
    expect(parseTacan('200X')).toBe('bad')
  })

  it('puts nothing back when nothing changed', () => {
    const rows = readRows('vs1', cfg(), info())
    const a = applyRows('vs1', rows, cfg(), info().gci, info())
    expect(a.errors).toEqual([])
    expect(a.cfgChanges).toEqual([])
    expect(a.gciChanges).toEqual([])
    expect(a.cfg).toEqual(cfg())
  })

  it('writes edits, deletions and additions to the right keys', () => {
    const rows = readRows('vs1', cfg(), info())
    const tanker = rows.find(r => r.sheet === 'support')!
    tanker.mhz = 270.5; tanker.tacan = '51Y'; tanker.morse = 'tex'
    // drop TEXACO, add a JTAC line
    const kept = rows.filter(r => !(r.sheet === 'comms' && r.station === 'TANKER -- TEXACO'))
    kept.push({ ...rows[0], key: '', station: 'JTAC', preset: 5, mhz: 133, purpose: '' })
    kept.find(r => r.key === 'atc.field.Incirlik.tower')!.mhz = 360.5
    const a = applyRows('vs1', kept, cfg(), info().gci, info())
    expect(a.errors).toEqual([])
    const plan = a.cfg!.comms_plan as Json
    expect((plan.blue as Json[]).map(c => c.label)).toEqual(['AWACS -- MAGIC', 'JTAC'])
    const t = ((a.cfg!.actions as Json).Blue as Json)['KC-135 Basket'] as Json
    expect((t.kind as Json).Tanker).toMatchObject({ freq: 270500000, tacan_channel: 51, tacan_band: 'Y', tacan_callsign: 'TEX' })
    expect(a.cfg!.other_setting).toBe(7)
    const fields = (a.gci!.campaignAtc as Json).fields as Json
    expect(fields.Incirlik).toEqual({ positions: { tower: [{ mhz: 360.5, modulation: 'AM' }] } })
    expect((a.gci!.campaignAtc as Json).enabled).toBe(true)
  })

  it('round-trips through the workbook', async () => {
    const rows = readRows('vs1', cfg(), info())
    const wb = await buildWorkbook(rows, { title: 'vs1', generated: new Date(0) }, ExcelJS)
    const buf = await wb.xlsx.writeBuffer()
    const back = await readWorkbook(buf as ArrayBuffer, ExcelJS)
    expect(back.warnings).toEqual([])
    const a = applyRows('vs1', back.rows, cfg(), info().gci, info())
    expect(a.errors).toEqual([])
    expect(a.cfgChanges).toEqual([])
    expect(a.gciChanges).toEqual([])
  })
})
