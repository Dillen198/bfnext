// Treasury prices from an order's itemised breakdown (`OrderOption.breakdown`)
// and the server's price list (`PriceSheet`).
import type { OrderOption, PriceLine, PriceSheet, PricesCfg } from '../api'

/** One line's points for `copies` copies of the order. */
export function lineTotal(l: PriceLine, copies = 1): number {
  return l.each * l.count * (l.per_order ? 1 : copies)
}

/** What `copies` copies of `o` cost: its lines when it has them (a
 *  formation's fee once, its vehicles per copy), else `cost` per copy. */
export function orderTotal(o: Pick<OrderOption, 'cost' | 'breakdown'>, copies = 1): number {
  const lines = o.breakdown ?? []
  if (lines.length === 0) return o.cost * copies
  return lines.reduce((sum, l) => sum + lineTotal(l, copies), 0)
}

/** The breakdown in one line, for a tooltip: "4 × T-72B 150 + deployment fee 25". */
export function breakdownText(o: Pick<OrderOption, 'breakdown'>, copies = 1): string {
  return (o.breakdown ?? [])
    .map((l) => {
      const n = l.count * (l.per_order ? 1 : copies)
      return `${n > 1 ? `${n} × ` : ''}${l.label} ${l.each.toLocaleString()}`
    })
    .join(' + ')
}

/** How many minutes of regular income `cost` is, or null with no income. */
export function incomeMinutes(cost: number, incomePerHour: number | null | undefined): number | null {
  if (!incomePerHour || incomePerHour <= 0) return null
  return (cost / incomePerHour) * 60
}

/** "45 s", "12 min", "3 h 20 min", "2.5 days". */
export function fmtMinutes(min: number): string {
  if (min < 1) return `${Math.max(1, Math.round(min * 60))} s`
  if (min < 60) return `${Math.round(min)} min`
  if (min < 48 * 60) {
    const h = Math.floor(min / 60)
    const m = Math.round(min - h * 60)
    return m === 0 || h >= 10 ? `${Math.round(min / 60)} h` : `${h} h ${m} min`
  }
  return `${(min / 1440).toFixed(1)} days`
}

/** `cost` as a share of `treasury`, 0..∞ (1 = all of it). */
export function treasuryShare(cost: number, treasury: number): number {
  if (treasury <= 0) return cost > 0 ? Infinity : 0
  return cost / treasury
}

/** "12%", "<1%", "3.4×" for more than the treasury holds. */
export function fmtShare(share: number): string {
  if (!Number.isFinite(share)) return '—'
  if (share > 1) return `${share.toFixed(share >= 10 ? 0 : 1)}×`
  if (share > 0 && share < 0.01) return '<1%'
  return `${Math.round(share * 100)}%`
}

/** A compact "1.2M", "29.4k", "950". */
export function fmtPoints(n: number): string {
  const a = Math.abs(n)
  if (a >= 1e6) return `${(n / 1e6).toFixed(a >= 1e7 ? 0 : 1)}M`
  if (a >= 1e4) return `${(n / 1e3).toFixed(a >= 1e5 ? 0 : 1)}k`
  return Math.round(n).toLocaleString()
}

/** The engine's defaults (`PricesCfg::default`), for the editor's DEFAULTS. */
export const DEFAULT_PRICES: PricesCfg = {
  enabled: true,
  follow_income: true,
  reference_income_per_hour: 6000,
  baseline: 50,
  classes: {
    sam_long: 12, sam_medium: 6, sam_short: 2.5, ewr: 4, missile: 8, artillery: 2.5, aaa: 1,
    armor: 3, atgm: 2, apc: 1.5, logistics: 0.4, infantry: 0.2, unarmed: 0.5, other: 1,
  },
  units: {},
  deploy_fee: 25,
  formation_fee: 100,
  action_factor: 1,
}

/** The class labels the engine uses (`PriceClass::label`), by key. */
export const CLASS_LABEL: Record<string, string> = {
  sam_long: 'long-range SAM', sam_medium: 'medium-range SAM', sam_short: 'short-range SAM', ewr: 'EWR',
  missile: 'missile launcher', artillery: 'artillery', aaa: 'AAA', armor: 'MBT', atgm: 'IFV / ATGM',
  apc: 'APC', logistics: 'logistics', infantry: 'infantry', unarmed: 'unarmed', other: 'other',
}

// ── The editor's preview ─────────────────────────────────────────────────
// The engine's arithmetic (`bflib::command::prices` and
// `hq::treasury::price_scale`), so an admin sees what their edit does before
// saving it. The engine stays the authority: the saved prices come back in
// the next picture.

/** A raw price at a scale, as the engine rounds it. */
const scaled = (raw: number, scale: number): number => Math.max(0, Math.round(raw * Math.max(0, scale)))

/** The scale `settings` would charge at on this server. */
export function previewScale(sheet: Pick<PriceSheet, 'cost_scale' | 'income_per_hour'>, settings: PricesCfg): number {
  const hq = Math.max(0, sheet.cost_scale)
  const inc = sheet.income_per_hour
  if (settings.enabled && settings.follow_income && settings.reference_income_per_hour > 0 && inc != null) {
    return Math.max(hq, inc / settings.reference_income_per_hour)
  }
  return hq
}

/** One vehicle's price under `settings`. */
export function previewVehicle(
  v: { typ: string; class_key: string; fixedClassKey?: string },
  settings: PricesCfg,
  scale: number,
): number {
  const exact = settings.units[v.typ]
  if (exact != null) return scaled(exact, scale)
  const key = v.class_key || v.fixedClassKey || 'other'
  return scaled(Math.max(0, settings.baseline) * Math.max(0, settings.classes[key] ?? 0), scale)
}

/** One class's price under `settings`. */
export function previewClass(key: string, settings: PricesCfg, scale: number): number {
  return scaled(Math.max(0, settings.baseline) * Math.max(0, settings.classes[key] ?? 0), scale)
}

/** What is wrong with `settings`, as bfdb would say it, or null. */
export function checkPrices(p: PricesCfg): string | null {
  const MAX = 10_000_000
  for (const [name, v] of [['baseline', p.baseline], ['deployment fee', p.deploy_fee], ['formation fee', p.formation_fee]] as const) {
    if (!Number.isInteger(v) || v < 0 || v > MAX) return `The ${name} must be a whole number from 0 to ${MAX.toLocaleString()}.`
  }
  if (!Number.isInteger(p.reference_income_per_hour) || p.reference_income_per_hour < 1) return 'The reference income must be at least 1 an hour.'
  const mult = (n: number) => Number.isFinite(n) && n >= 0 && n <= 1000
  if (!mult(p.action_factor)) return 'The action factor must be from 0 to 1000.'
  for (const [k, v] of Object.entries(p.classes)) if (!mult(v)) return `The ${k} multiple must be from 0 to 1000.`
  for (const [k, v] of Object.entries(p.units)) {
    if (!k.trim()) return 'A unit price needs a DCS type name.'
    if (!Number.isInteger(v) || v < 0 || v > MAX) return `The price of ${k} must be a whole number from 0 to ${MAX.toLocaleString()}.`
  }
  return null
}
