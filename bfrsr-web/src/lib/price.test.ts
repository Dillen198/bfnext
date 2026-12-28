import { describe, it, expect } from 'vitest'
import { breakdownText, checkPrices, fmtMinutes, fmtShare, incomeMinutes, lineTotal, orderTotal, previewClass, previewScale, previewVehicle } from './price'
import type { PriceLine, PricesCfg } from '../api'

const tank: PriceLine = { label: 'T-72B', basis: 'MBT', count: 1, each: 150, per_order: false }
const fee: PriceLine = { label: 'formation fee', basis: 'per order', count: 1, each: 100, per_order: true }

describe('orderTotal', () => {
  it('pays the fee once and the vehicles per copy', () => {
    // six tanks: 6 x 150 + 100
    expect(orderTotal({ cost: 150, breakdown: [tank, fee] }, 6)).toBe(1000)
  })
  it('falls back to cost per copy from an older engine', () => {
    expect(orderTotal({ cost: 10 }, 6)).toBe(60)
    expect(orderTotal({ cost: 10, breakdown: [] }, 2)).toBe(20)
  })
  it('counts every vehicle of a line', () => {
    const battery = { ...tank, label: 'Hawk ln', count: 3, each: 300 }
    expect(lineTotal(battery)).toBe(900)
    expect(lineTotal(battery, 2)).toBe(1800)
  })
})

describe('breakdownText', () => {
  it('reads like the order', () => {
    expect(breakdownText({ breakdown: [tank, fee] }, 6)).toBe('6 × T-72B 150 + formation fee 100')
  })
})


const settings = (): PricesCfg => ({
  enabled: true, follow_income: true, reference_income_per_hour: 6000, baseline: 50,
  classes: { armor: 3, aaa: 1, apc: 1.5, other: 1 }, units: {}, deploy_fee: 25, formation_fee: 100, action_factor: 1,
})

describe('income terms', () => {
  it('is minutes of the regular income', () => {
    // a 1000-point formation on the default 6000 an hour
    expect(incomeMinutes(1000, 6000)).toBe(10)
    expect(incomeMinutes(1000, null)).toBeNull()
    expect(incomeMinutes(1000, 0)).toBeNull()
  })
  it('reads like a duration', () => {
    expect(fmtMinutes(0.5)).toBe('30 s')
    expect(fmtMinutes(10)).toBe('10 min')
    expect(fmtMinutes(200)).toBe('3 h 20 min')
    expect(fmtMinutes(4 * 1440)).toBe('4.0 days')
  })
  it('shares of the treasury', () => {
    expect(fmtShare(0.25)).toBe('25%')
    expect(fmtShare(0.001)).toBe('<1%')
    expect(fmtShare(3.4)).toBe('3.4×')
    expect(fmtShare(Infinity)).toBe('—')
  })
})

describe('the editor preview matches the engine', () => {
  it('follows the income the way the engine does', () => {
    // Red Storm: 98,000 every 5 minutes
    expect(previewScale({ cost_scale: 196, income_per_hour: 1_176_000 }, settings())).toBe(196)
    expect(previewScale({ cost_scale: 1, income_per_hour: 1_176_000 }, settings())).toBe(196)
    expect(previewScale({ cost_scale: 1, income_per_hour: 1_176_000 }, { ...settings(), follow_income: false })).toBe(1)
    expect(previewScale({ cost_scale: 2, income_per_hour: null }, settings())).toBe(2)
  })
  it('prices a vehicle by its class, or exactly', () => {
    const s = settings()
    expect(previewVehicle({ typ: 'T-72B', class_key: 'armor' }, s, 1)).toBe(150)
    expect(previewClass('aaa', s, 10)).toBe(500)
    s.units['T-72B'] = 140
    expect(previewVehicle({ typ: 'T-72B', class_key: 'armor' }, s, 2)).toBe(280)
  })
  it('refuses what bfdb refuses', () => {
    expect(checkPrices(settings())).toBeNull()
    expect(checkPrices({ ...settings(), baseline: -1 })).toMatch(/baseline/)
    expect(checkPrices({ ...settings(), baseline: 1.5 })).toMatch(/baseline/)
    expect(checkPrices({ ...settings(), reference_income_per_hour: 0 })).toMatch(/reference/)
    expect(checkPrices({ ...settings(), classes: { armor: NaN } })).toMatch(/armor/)
    expect(checkPrices({ ...settings(), units: { ' ': 5 } })).toMatch(/type name/)
  })
})
