// The frequency database: every radio frequency a campaign server uses, read
// out of its two config files into rows, and the rows put back.
//
// - The engine CFG (`<sortie>_CFG`, bflib): the comms card (`comms_plan`),
//   the intra-flight channels, the slot-entry GCI line (`gci_briefing`), the
//   AWACS / tanker / drone radios and TACANs (`actions`), the navaid pools
//   (`navaids`) and the jammer band (`modern_war.ew.band_mhz`).
// - bfdb's `gci.json` (only its frequency keys, see routes/freqs.rs): the GCI
//   voice radios, campaign ATC's Control, its frequency plan and per-field
//   overrides, and the older tower/ATIS plan.
//
// The spreadsheet (workbook.ts) is these rows laid out for people; reading it
// back gives rows again, and `applyRows` turns those into the two files.

export type Json = Record<string, unknown>

/** What bfdb's GET /api/admin/freqs answers. */
export interface FreqsInfo {
  server: string
  has_engine_config: boolean
  gci_file?: string | null
  /** The frequency keys of gci.json, or null when there is none. */
  gci: Json | null
  gci_error?: string | null
  /** The live campaign-ATC plan, or null when the server runs none. */
  atc: AtcRow[] | null
  /** The engine's built-in defaults, for keys the CFG leaves out. */
  defaults?: { comms_plan?: Json; navaids?: Json }
}

export interface AtcRow {
  field: string
  side?: string
  position: string
  /** "tower", "control", ...; '' for a field that is off. */
  key: string
  mhz: number | null
  modulation?: string
  /** "override", "real-world", "made-up", "block", "default" or "off". */
  source: string
  callsign?: string | null
}

export type Sheet = 'comms' | 'flight' | 'support' | 'gci' | 'atc' | 'settings' | 'fixed'

/** One frequency (or one setting) on one server. */
export interface FreqRow {
  sheet: Sheet
  /** Where it lives, stable across a round trip. '' is a row someone added. */
  key: string
  server: string
  side: string
  /** Who is on it: "AWACS / GCI -- MAGIC", "Incirlik Tower". */
  station: string
  /** AWACS, Tanker, JTAC, Package, Guard, Tower... */
  role: string
  preset: number | null
  mhz: number | null
  modulation: string
  /** "34Y", or '' */
  tacan: string
  /** TACAN morse ident, 3 letters. */
  morse: string
  callsign: string
  purpose: string
  /** For a setting: its value as text. */
  value: string
  unit: string
  /** The config file and key it is written to. */
  where: string
  editable: boolean
  /** "engine CFG", "built-in default", "gci.json", "live ATC plan", "code" */
  source: string
  notes: string
  /** The value when downloaded, to tell what was changed. */
  orig: string
}

export const SIDES = ['Blue', 'Red', 'Both'] as const
export const MODULATIONS = ['AM', 'FM'] as const

const row = (r: Partial<FreqRow> & Pick<FreqRow, 'sheet' | 'key' | 'server' | 'station'>): FreqRow => ({
  side: '', role: '', preset: null, mhz: null, modulation: '', tacan: '', morse: '', callsign: '',
  purpose: '', value: '', unit: '', where: '', editable: true, source: '', notes: '', orig: '', ...r,
})

const num = (v: unknown): number | null => (typeof v === 'number' && Number.isFinite(v) ? v : null)
const str = (v: unknown): string => (v === null || v === undefined ? '' : String(v))
const obj = (v: unknown): Json => (v && typeof v === 'object' && !Array.isArray(v) ? (v as Json) : {})
const arr = (v: unknown): unknown[] => (Array.isArray(v) ? v : [])
/** 251 -> "251.000" */
export const mhzText = (m: number | null) => (m === null ? '' : m.toFixed(3))
const mod = (m: unknown, mhz: number | null) => {
  const s = str(m).toUpperCase()
  if (s === 'AM' || s === 'FM') return s
  return mhz !== null && mhz < 108 ? 'FM' : 'AM'
}

/** What a frequency is: DCS radios cover these bands. */
export function band(mhz: number | null): string {
  if (mhz === null) return ''
  if (mhz >= 225 && mhz <= 399.975) return 'UHF'
  if (mhz >= 108 && mhz <= 173.975) return 'VHF AM'
  if (mhz >= 30 && mhz <= 87.975) return 'VHF FM'
  return 'OUT OF BAND'
}

/** The role a comms-card label is for, from its words. */
export function roleOf(label: string): string {
  const l = label.toUpperCase()
  const has = (...w: string[]) => w.some(x => l.includes(x))
  if (has('GUARD')) return 'Guard'
  if (has('AWACS', 'MAGIC', 'DARKSTAR', 'A-50', 'WIZARD', 'OVERLORD', 'FOCUS')) return 'AWACS / GCI'
  if (has('GCI')) return 'AWACS / GCI'
  if (has('TANKER', 'TEXACO', 'ARCO', 'SHELL', 'IL-78')) return 'Tanker'
  if (has('JTAC', 'FAC')) return 'JTAC'
  if (has('CSAR', 'SANDY', 'RESCUE')) return 'CSAR'
  if (has('MARSHAL', 'CARRIER', 'LSO', 'PADDLES')) return 'Carrier'
  if (has('PACKAGE', 'STRIKE', 'SEAD', 'CAP', 'CAS')) return 'Package'
  if (has('GROUND', 'TROOP', 'CRATE', 'LOGI')) return 'Ground / logistics'
  if (has('TOWER', 'ATIS', 'APPROACH')) return 'Airfield'
  return 'Other'
}

// ─── reading ────────────────────────────────────────────────────────────────

/** Every object under `o` that carries a radio (`freq`), with its JSON path. */
function radios(o: unknown, path: (string | number)[], out: { path: (string | number)[]; v: Json }[]) {
  if (Array.isArray(o)) o.forEach((v, i) => radios(v, [...path, i], out))
  else if (o && typeof o === 'object') {
    const j = o as Json
    if ('freq' in j) out.push({ path, v: j })
    for (const [k, v] of Object.entries(j)) radios(v, [...path, k], out)
  }
  return out
}

export const pathKey = (p: (string | number)[]) => JSON.stringify(p)

/** The rows of one server, from its engine CFG and its bfdb frequencies. */
export function readRows(server: string, cfg: Json | null, info: Partial<FreqsInfo> = {}): FreqRow[] {
  const out: FreqRow[] = []
  const defaults = info.defaults ?? {}
  if (cfg) {
    // the comms card
    const plan = obj(cfg.comms_plan)
    const fromDefault = !cfg.comms_plan
    const card = fromDefault ? obj(defaults.comms_plan) : plan
    for (const side of ['blue', 'red'] as const) {
      arr(card[side]).forEach((c, i) => {
        const ch = obj(c)
        const mhz = num(ch.freq_mhz)
        out.push(row({
          sheet: 'comms', key: `comms_plan.${side}[${i}]`, server, side: side === 'blue' ? 'Blue' : 'Red',
          station: str(ch.label), role: roleOf(str(ch.label)), preset: num(ch.preset), mhz,
          modulation: mod(ch.modulation, mhz), purpose: str(ch.purpose),
          where: `engine CFG › comms_plan.${side}`,
          source: fromDefault ? 'built-in default' : 'engine CFG',
          notes: fromDefault ? 'Not in the CFG yet: uploading writes the card into it.' : '',
          orig: mhzText(mhz),
        }))
      })
    }
    // intra-flight
    const fp = { ...obj(defaults.comms_plan), ...plan }
    for (const side of ['blue', 'red'] as const) {
      const base = num(fp[`${side}_flight_base_mhz`]) ?? (side === 'blue' ? 305 : 230)
      const step = num(fp.flight_step_mhz) ?? 1
      const count = num(fp.flight_count) ?? 8
      out.push(row({
        sheet: 'flight', key: `flight.${side}`, server, side: side === 'blue' ? 'Blue' : 'Red',
        station: `${side === 'blue' ? 'Blue' : 'Red'} intra-flight`, role: 'Intra-flight',
        mhz: base, modulation: 'AM', value: `${step}|${count}`,
        where: `engine CFG › comms_plan.${side}_flight_base_mhz, flight_step_mhz, flight_count`,
        source: cfg.comms_plan ? 'engine CFG' : 'built-in default', orig: `${base}|${step}|${count}`,
        notes: 'Step and count are shared by both sides.',
      }))
    }
    // the slot-entry GCI line
    const gb = obj(cfg.gci_briefing)
    for (const side of ['blue', 'red'] as const) {
      const freq = str(gb[`${side}_freq`])
      const cs = str(gb[`${side}_callsign`])
      out.push(row({
        sheet: 'gci', key: `gci_briefing.${side}`, server, side: side === 'blue' ? 'Blue' : 'Red',
        station: 'Slot-entry GCI line', role: 'AWACS / GCI', callsign: cs, value: freq,
        where: `engine CFG › gci_briefing.${side}_freq / ${side}_callsign`, source: cfg.gci_briefing ? 'engine CFG' : 'not set',
        notes: 'Free text shown when a pilot takes a slot, e.g. "251.0 AM / 119.0 AM". Keep it the same as the GCI voice radios.',
        orig: `${freq}|${cs}`,
      }))
    }
    // AI aircraft radios
    const acts = obj(cfg.actions)
    for (const [side, m] of Object.entries(acts)) {
      for (const [name, a] of Object.entries(obj(m))) {
        const kind = Object.keys(obj(obj(a).kind))[0] ?? str(obj(a).kind)
        for (const { path, v } of radios(a, [], [])) {
          const hz = num(v.freq)
          const mhz = hz === null ? null : Math.round(hz / 1000) / 1000
          const ch = num(v.tacan_channel)
          const tacan = ch === null ? '' : `${ch}${str(v.tacan_band) || 'X'}`
          out.push(row({
            sheet: 'support', key: pathKey(['actions', side, name, ...path]), server, side,
            station: name, role: kind, mhz, modulation: 'AM', tacan, morse: str(v.tacan_callsign),
            where: `engine CFG › actions.${side}["${name}"].${path.join('.')}.freq`,
            source: 'engine CFG',
            notes: mhz === null
              ? (kind === 'Tanker' ? 'No radio set: the engine puts tankers on 264.000.' : kind === 'Awacs' ? 'No radio set: the engine uses 264.000 (Link 16) or 125.000.' : 'No radio set.')
              : '',
            orig: `${mhzText(mhz)}|${tacan}|${str(v.tacan_callsign)}`,
          }))
        }
      }
    }
    // navaids and other settings
    const nav = { ...obj(defaults.navaids), ...obj(cfg.navaids) }
    const navSrc = cfg.navaids ? 'engine CFG' : 'built-in default'
    const set = (key: string, station: string, value: string, unit: string, notes: string, source = navSrc) =>
      out.push(row({ sheet: 'settings', key, server, side: 'Both', station, role: 'Setting', value, unit,
        where: `engine CFG › ${key}`, source, notes, orig: value }))
    const rng = (v: unknown) => { const r = obj(v); return r.lo === undefined ? '' : `${str(r.lo)}-${str(r.hi)}` }
    set('navaids.enabled', 'Navaids on FARPs, logistics hubs and naval bases', str(nav.enabled ?? true), 'true/false', 'TACANs and NDBs the engine puts on captured sites.')
    set('navaids.blue_tacan', 'Blue TACAN channel pool', rng(nav.blue_tacan) || '2-62', 'channels', 'Lowest free channel goes to each new blue site.')
    set('navaids.red_tacan', 'Red TACAN channel pool', rng(nav.red_tacan) || '63-125', 'channels', 'Red sites get NDBs only while red_ground_ndb_only is on.')
    set('navaids.tacan_band', 'TACAN band for site beacons', str(nav.tacan_band ?? 'Y'), 'X/Y', '')
    set('navaids.red_ground_ndb_only', 'Red ground sites get an NDB, no TACAN', str(nav.red_ground_ndb_only ?? true), 'true/false', '')
    set('navaids.min_separation_nm', 'Same TACAN channel no nearer than', str(nav.min_separation_nm ?? 150), 'nm', '')
    set('navaids.ndb_enabled', 'NDBs on sites', str(nav.ndb_enabled ?? true), 'true/false', '')
    set('navaids.ndb_khz', 'NDB frequency pool', rng(nav.ndb_khz) || '200-1400', 'kHz', 'In 5 kHz steps.')
    set('navaids.ndb_on_fob', 'NDBs on FOBs too', str(nav.ndb_on_fob ?? false), 'true/false', '')
    set('navaids.carrier_icls', 'Carrier ICLS', str(nav.carrier_icls ?? true), 'true/false', 'Channels 1-20, lowest free.')
    set('navaids.carrier_acls', 'Carrier ACLS', str(nav.carrier_acls ?? true), 'true/false', '')
    set('navaids.carrier_link4_mhz', 'Carrier Link 4', str(nav.carrier_link4_mhz ?? 336), 'MHz', '0 turns it off.')
    const ew = obj(obj(cfg.modern_war).ew)
    if (Array.isArray(ew.band_mhz)) {
      set('modern_war.ew.band_mhz', 'Jammer band', `${str(ew.band_mhz[0])}-${str(ew.band_mhz[1])}`, 'MHz', 'Radios inside it can be jammed.', 'engine CFG')
    }
  }

  // bfdb's gci.json
  const gci = info.gci
  if (gci) {
    for (const side of ['blue', 'red'] as const) {
      const S = side === 'blue' ? 'Blue' : 'Red'
      const list = arr(gci[`${side}Freqs`])
      const legacy = num(gci[`${side}FreqMhz`])
      const specs = list.length ? list.map(obj) : legacy ? [{ mhz: legacy }] : []
      specs.forEach((f, i) => {
        const mhz = num(f.mhz)
        out.push(row({
          sheet: 'gci', key: `gci.${side}Freqs[${i}]`, server, side: S, station: str(f.label) || 'GCI voice',
          role: 'AWACS / GCI', mhz, modulation: mod(f.modulation ?? gci.modulation, mhz),
          where: `gci.json › ${side}Freqs`, source: 'gci.json', orig: mhzText(mhz),
          notes: 'The radios the GCI voice controller listens and talks on (SRS).',
        }))
      })
    }
    const ca = obj(gci.campaignAtc)
    const plan = obj(ca.freqPlan)
    if (gci.campaignAtc) {
      const set = (key: string, station: string, value: string, unit: string, notes: string) =>
        out.push(row({ sheet: 'settings', key, server, side: 'Both', station, role: 'ATC plan', value, unit,
          where: `gci.json › ${key}`, source: 'gci.json', notes, orig: value }))
      set('campaignAtc.freqPlan.baseMhz', 'ATC block base', str(plan.baseMhz ?? 300), 'MHz', 'Field n gets base + step × n; positions sit at +.1 Clearance … +.7 ATIS.')
      set('campaignAtc.freqPlan.fieldStepMhz', 'ATC block step per field', str(plan.fieldStepMhz ?? 1), 'MHz', '')
      set('campaignAtc.freqPlan.realWorld', 'Real-world VHF frequencies first', str(plan.realWorld ?? true), 'true/false', 'Each field also answers on its real-world frequencies.')
      set('campaignAtc.freqPlan.reserved', 'Reserved (no real-world frequency may take)', arr(plan.reserved).map(str).join(', '), 'MHz list', 'Comma separated.')
    }
    const atc = obj(gci.atc)
    if (gci.atc) {
      const set = (key: string, station: string, value: string, unit: string) =>
        out.push(row({ sheet: 'settings', key, server, side: 'Both', station, role: 'Spoken tower/ATIS', value, unit,
          where: `gci.json › ${key}`, source: 'gci.json', notes: 'The older spoken tower and ATIS: base + step × field.', orig: value }))
      set('atc.towerBaseMhz', 'Spoken tower base', str(atc.towerBaseMhz ?? 340), 'MHz')
      set('atc.towerStepMhz', 'Spoken tower step', str(atc.towerStepMhz ?? 0.5), 'MHz')
      set('atc.atisBaseMhz', 'Spoken ATIS base', str(atc.atisBaseMhz ?? 370), 'MHz')
      set('atc.atisStepMhz', 'Spoken ATIS step', str(atc.atisStepMhz ?? 0.5), 'MHz')
    }
  }
  for (const a of info.atc ?? []) {
    const isControl = a.key === 'control'
    out.push(row({
      sheet: 'atc', key: isControl ? `atc.control.${(a.side ?? '').toLowerCase()}` : `atc.field.${a.field}.${a.key}`,
      server, side: a.side ?? '', station: isControl ? a.field : `${a.field} ${a.position}`.trim(),
      role: a.position || 'Off', mhz: a.mhz, modulation: a.mhz === null ? '' : mod(a.modulation, a.mhz),
      callsign: str(a.callsign) || (isControl ? '' : a.field), value: a.field,
      where: isControl ? `gci.json › campaignAtc.control.${(a.side ?? '').toLowerCase()}Freqs` : `gci.json › campaignAtc.fields["${a.field}"].positions.${a.key}`,
      source: `live ATC plan (${a.source})`, orig: mhzText(a.mhz),
      notes: a.source === 'real-world' ? 'Real-world frequency of the field.' : a.source === 'made-up' ? 'Made-up Tower VHF: DCS\'s is shared with another field or on a campaign channel.' : a.source === 'block' ? 'From the field\'s block (base + step × slot).' : a.source === 'off' ? 'No controllers at this field.' : '',
    }))
  }
  for (const f of FIXED) out.push(row({ ...f, server, editable: false, source: 'code', orig: mhzText(f.mhz ?? null) }))
  return out
}

/** Frequencies set in the engine's code, for reference. */
export const FIXED: (Partial<FreqRow> & Pick<FreqRow, 'sheet' | 'key' | 'station'>)[] = [
  { sheet: 'fixed', key: 'fixed.guard.uhf', side: 'Both', station: 'Guard (UHF)', role: 'Guard', mhz: 243, modulation: 'AM', where: 'every radio', notes: 'Never assign a station to it.' },
  { sheet: 'fixed', key: 'fixed.guard.vhf', side: 'Both', station: 'Guard (VHF)', role: 'Guard', mhz: 121.5, modulation: 'AM', where: 'every radio', notes: 'Never assign a station to it.' },
  { sheet: 'fixed', key: 'fixed.fatcow', side: 'Both', station: 'Fat Cow FARP heliport', role: 'FARP', mhz: 127.5, modulation: 'AM', where: 'bflib/src/db/fat_cow.rs', notes: 'Set in code.' },
  { sheet: 'fixed', key: 'fixed.tanker', side: 'Both', station: 'Tanker without a radio set', role: 'Tanker', mhz: 264, modulation: 'AM', where: 'bflib/src/db/actions.rs (tanker_mission)', notes: 'Used only when the action has no freq.' },
  { sheet: 'fixed', key: 'fixed.awacs.l16', side: 'Both', station: 'AWACS without a radio set (Link 16)', role: 'AWACS', mhz: 264, modulation: 'AM', where: 'bflib/src/db/actions.rs (awacs_mission)', notes: 'Used only when the action has no freq.' },
  { sheet: 'fixed', key: 'fixed.awacs', side: 'Both', station: 'AWACS without a radio set', role: 'AWACS', mhz: 125, modulation: 'AM', where: 'bflib/src/db/actions.rs (awacs_mission)', notes: 'Used only when the action has no freq.' },
  { sheet: 'fixed', key: 'fixed.control.blue', side: 'Blue', station: 'Sentry Control (no freqs set)', role: 'ATC Control', mhz: 299, modulation: 'AM', where: 'bfdb milatc/campaign.rs', notes: 'Set campaignAtc.control.blueFreqs to move it.' },
  { sheet: 'fixed', key: 'fixed.control.red', side: 'Red', station: 'Bastion Control (no freqs set)', role: 'ATC Control', mhz: 298, modulation: 'AM', where: 'bfdb milatc/campaign.rs', notes: 'Set campaignAtc.control.redFreqs to move it.' },
  { sheet: 'fixed', key: 'fixed.carrier', side: 'Both', station: 'Carrier Marshal/Approach fallback base', role: 'Carrier', mhz: 309, modulation: 'AM', where: 'bfdb milatc/carrier.rs', notes: 'Only when the carrier has no override.' },
  { sheet: 'fixed', key: 'fixed.jtac', side: 'Both', station: 'JTAC radios', role: 'JTAC', mhz: null, where: 'Mission Editor (each JTAC group\'s radio)', notes: 'Set on the JTAC groups in the .miz; the comms card shows their laser codes.' },
  { sheet: 'fixed', key: 'fixed.atis', side: 'Both', station: 'DCS airfield tower / ATIS', role: 'Airfield', mhz: null, where: 'DCS terrain data', notes: 'Every real airfield\'s own radios come from the map; the engine only shows them.' },
]

// ─── checking ───────────────────────────────────────────────────────────────

export interface Problem { row: FreqRow; text: string; bad: boolean }

/** What is wrong with a set of rows: out of band, two stations on one
 *  frequency, a preset used twice. */
export function check(rows: FreqRow[]): Problem[] {
  const out: Problem[] = []
  const live = rows.filter(r => r.mhz !== null && r.sheet !== 'fixed' && r.sheet !== 'settings')
  for (const r of live) {
    if (band(r.mhz) === 'OUT OF BAND') out.push({ row: r, text: `${mhzText(r.mhz)} is outside every DCS radio band`, bad: true })
    if (r.mhz === 243 || r.mhz === 121.5) {
      if (r.role !== 'Guard') out.push({ row: r, text: `${mhzText(r.mhz)} is guard`, bad: true })
    }
    if (r.modulation === 'FM' && r.mhz !== null && r.mhz >= 108) out.push({ row: r, text: 'FM above 108 MHz: no DCS radio will hear it', bad: false })
  }
  const by = new Map<string, FreqRow[]>()
  for (const r of live) {
    const k = `${r.server}|${(r.mhz as number).toFixed(3)}`
    by.set(k, [...(by.get(k) ?? []), r])
  }
  for (const group of by.values()) {
    const sides = new Set(group.map(r => r.side))
    if (group.length < 2) continue
    if (group.every(r => r.role === 'Guard')) continue
    const names = group.map(r => `${r.station} (${r.side})`).join(', ')
    for (const r of group) {
      out.push({
        row: r,
        text: `${mhzText(r.mhz)} is shared by ${names}${sides.has('Blue') && sides.has('Red') ? ' — both sides' : ''}`,
        bad: sides.has('Blue') && sides.has('Red'),
      })
    }
  }
  const presets = new Map<string, FreqRow[]>()
  for (const r of rows.filter(r => r.sheet === 'comms' && r.preset !== null)) {
    const k = `${r.server}|${r.side}|${r.preset}`
    presets.set(k, [...(presets.get(k) ?? []), r])
  }
  for (const g of presets.values()) {
    if (g.length > 1) for (const r of g) out.push({ row: r, text: `preset ${r.preset} used ${g.length} times on ${r.side}`, bad: false })
  }
  return out
}

// ─── writing back ───────────────────────────────────────────────────────────

export interface Change { where: string; before: string; after: string }

export interface Applied {
  cfg: Json | null
  gci: Json | null
  cfgChanges: Change[]
  gciChanges: Change[]
  errors: string[]
}

const clone = <T>(v: T): T => JSON.parse(JSON.stringify(v)) as T
const parseNum = (s: string) => { const n = Number(s.trim()); return s.trim() !== '' && Number.isFinite(n) ? n : null }
const parseBool = (s: string) => { const t = s.trim().toLowerCase(); return t === 'true' || t === 'yes' || t === '1' ? true : t === 'false' || t === 'no' || t === '0' ? false : null }
const parseRange = (s: string) => { const m = s.match(/^\s*(\d+(?:\.\d+)?)\s*[-–to]+\s*(\d+(?:\.\d+)?)\s*$/); return m ? { lo: Number(m[1]), hi: Number(m[2]) } : null }
export function parseTacan(s: string): { channel: number; band: 'X' | 'Y' } | null | 'bad' {
  const t = s.trim().toUpperCase()
  if (!t) return null
  const m = t.match(/^(\d{1,3})\s*([XY])?$/)
  if (!m) return 'bad'
  const channel = Number(m[1])
  if (channel < 1 || channel > 126) return 'bad'
  return { channel, band: (m[2] as 'X' | 'Y' | undefined) ?? 'X' }
}

function setPath(o: Json, path: (string | number)[], v: unknown) {
  let cur: Record<string | number, unknown> = o
  for (const k of path.slice(0, -1)) {
    if (cur[k] === undefined || cur[k] === null) cur[k] = {}
    cur = cur[k] as Record<string | number, unknown>
  }
  cur[path[path.length - 1]] = v
}
function getPath(o: unknown, path: (string | number)[]): unknown {
  let cur = o as Record<string | number, unknown> | undefined
  for (const k of path) cur = cur && typeof cur === 'object' ? (cur[k] as Record<string | number, unknown>) : undefined
  return cur
}

/** The server's two files with the rows put in. Rows of other servers are
 *  ignored. Comms-card and GCI rows are the whole list (one deleted from the
 *  sheet is gone); every other row changes only what it names. */
export function applyRows(server: string, rows: FreqRow[], cfg0: Json | null, gci0: Json | null, info: Partial<FreqsInfo> = {}): Applied {
  const rs = rows.filter(r => r.server === server)
  const errors: string[] = []
  const cfgChanges: Change[] = []
  const gciChanges: Change[] = []
  const cfg = cfg0 ? clone(cfg0) : null
  const gci = gci0 ? clone(gci0) : null
  const err = (r: FreqRow, t: string) => errors.push(`${r.station || r.key || 'a row'} (${r.side}): ${t}`)

  if (cfg) {
    // the comms card: the whole list per side
    const plan = cfg.comms_plan ? obj(cfg.comms_plan) : clone(obj(info.defaults?.comms_plan))
    let planChanged = false
    for (const side of ['blue', 'red'] as const) {
      const S = side === 'blue' ? 'Blue' : 'Red'
      const mine = rs.filter(r => r.sheet === 'comms' && r.side === S)
      if (!mine.length && !rs.some(r => r.sheet === 'comms')) continue
      const list = mine.flatMap(r => {
        if (r.mhz === null) { if (r.station) err(r, 'no frequency: the line is left out'); return [] }
        if (!r.station.trim()) { err(r, 'no label: the line is left out'); return [] }
        const c: Json = { preset: r.preset, label: r.station.trim(), freq_mhz: Math.round(r.mhz * 1000) / 1000, modulation: r.modulation === 'FM' ? 'FM' : 'AM' }
        if (r.purpose.trim()) c.purpose = r.purpose.trim()
        return [c]
      })
      const before = arr(plan[side])
      const show = (l: unknown[]) => l.map(c => { const j = obj(c); return `${str(j.preset)} ${str(j.label)} ${mhzText(num(j.freq_mhz))} ${str(j.modulation)}` })
      const b = show(before), a = show(list)
      if (JSON.stringify(before.map(c => ({ ...obj(c), purpose: obj(c).purpose ?? undefined }))) !== JSON.stringify(list.map(c => ({ ...c, purpose: c.purpose ?? undefined })))) {
        planChanged = true
        const gone = b.filter(x => !a.includes(x)), added = a.filter(x => !b.includes(x))
        for (const x of gone) cfgChanges.push({ where: `Comms card ${S}`, before: x, after: '' })
        for (const x of added) cfgChanges.push({ where: `Comms card ${S}`, before: '', after: x })
        if (!gone.length && !added.length) cfgChanges.push({ where: `Comms card ${S}`, before: 'order or purposes', after: 'changed' })
      }
      plan[side] = list
    }
    // intra-flight
    for (const r of rs.filter(r => r.sheet === 'flight')) {
      const side = r.key.endsWith('red') ? 'red' : 'blue'
      const [stepS, countS] = r.value.split('|')
      const step = parseNum(stepS ?? ''), count = parseNum(countS ?? '')
      if (r.mhz === null || step === null || count === null) { err(r, 'base, step and count are all needed'); continue }
      const cur = `${num(plan[`${side}_flight_base_mhz`])}|${num(plan.flight_step_mhz)}|${num(plan.flight_count)}`
      if (`${r.mhz}|${step}|${count}` !== cur) {
        cfgChanges.push({ where: `Intra-flight ${r.side}`, before: cur.replace(/\|/g, ' / '), after: `${r.mhz} / ${step} / ${count}` })
        plan[`${side}_flight_base_mhz`] = r.mhz
        plan.flight_step_mhz = step
        plan.flight_count = Math.max(0, Math.min(255, Math.round(count)))
        planChanged = true
      }
    }
    if (planChanged) cfg.comms_plan = plan

    // the slot-entry GCI line
    for (const r of rs.filter(r => r.sheet === 'gci' && r.key.startsWith('gci_briefing.'))) {
      const side = r.key.endsWith('red') ? 'red' : 'blue'
      const gb = obj(cfg.gci_briefing)
      if (str(gb[`${side}_freq`]) !== r.value || str(gb[`${side}_callsign`]) !== r.callsign) {
        cfgChanges.push({ where: `Slot-entry GCI line ${r.side}`, before: `${str(gb[`${side}_freq`])} ${str(gb[`${side}_callsign`])}`, after: `${r.value} ${r.callsign}` })
        cfg.gci_briefing = { ...gb, [`${side}_freq`]: r.value, [`${side}_callsign`]: r.callsign }
      }
    }

    // AI aircraft radios and TACANs
    for (const r of rs.filter(r => r.sheet === 'support')) {
      let path: (string | number)[]
      try { path = JSON.parse(r.key) } catch { err(r, 'its key was changed; row skipped'); continue }
      const target = getPath(cfg, path)
      if (!target || typeof target !== 'object') { err(r, 'that action is no longer in the CFG; row skipped'); continue }
      const t = target as Json
      const hz = r.mhz === null ? null : Math.round(r.mhz * 1e6)
      const tac = parseTacan(r.tacan)
      if (tac === 'bad') { err(r, `TACAN "${r.tacan}" is not a channel 1-126 with X or Y`); continue }
      const before = `${mhzText(num(t.freq) === null ? null : (t.freq as number) / 1e6)} ${num(t.tacan_channel) ?? ''}${str(t.tacan_band)} ${str(t.tacan_callsign)}`.trim()
      const after = `${mhzText(r.mhz)} ${tac ? `${tac.channel}${tac.band}` : ''} ${tac ? r.morse.trim().toUpperCase() : ''}`.trim()
      if (before !== after) {
        cfgChanges.push({ where: `${r.side} ${r.station}`, before, after })
        setPath(cfg, [...path, 'freq'], hz)
        setPath(cfg, [...path, 'tacan_channel'], tac ? tac.channel : null)
        setPath(cfg, [...path, 'tacan_band'], tac ? tac.band : null)
        setPath(cfg, [...path, 'tacan_callsign'], tac && r.morse.trim() ? r.morse.trim().toUpperCase().slice(0, 4) : null)
      }
    }

    // settings
    for (const r of rs.filter(r => r.sheet === 'settings' && !r.key.startsWith('campaignAtc.') && !r.key.startsWith('atc.'))) {
      if (r.value === r.orig) continue
      const path = r.key.split('.')
      let v: unknown
      if (/(_tacan|ndb_khz)$/.test(r.key)) {
        v = parseRange(r.value)
      } else if (r.key === 'modern_war.ew.band_mhz') {
        const g = parseRange(r.value); v = g ? [g.lo, g.hi] : null
      } else if (r.key === 'navaids.tacan_band') {
        v = ['X', 'Y'].includes(r.value.trim().toUpperCase()) ? r.value.trim().toUpperCase() : null
      } else if (r.unit === 'true/false') {
        v = parseBool(r.value)
      } else {
        v = parseNum(r.value)
      }
      if (v === null) { err(r, `"${r.value}" is not a valid ${r.unit}`); continue }
      if (path[0] === 'navaids' && !cfg.navaids) cfg.navaids = clone(obj(info.defaults?.navaids))
      setPath(cfg, path, v)
      cfgChanges.push({ where: r.station, before: r.orig, after: r.value })
    }
  }

  if (gci) {
    // the GCI voice radios: the whole list per side
    for (const side of ['blue', 'red'] as const) {
      const S = side === 'blue' ? 'Blue' : 'Red'
      const mine = rs.filter(r => r.sheet === 'gci' && r.key.startsWith('gci.') && r.side === S || (r.sheet === 'gci' && r.key === '' && r.side === S))
      const before = arr(gci[`${side}Freqs`]).map(obj)
      const list = mine.flatMap(r => {
        if (r.mhz === null) return []
        const f: Json = { mhz: Math.round(r.mhz * 1000) / 1000, modulation: r.modulation === 'FM' ? 'FM' : 'AM' }
        if (r.station.trim() && r.station.trim() !== 'GCI voice') f.label = r.station.trim()
        return [f]
      })
      const show = (l: Json[]) => l.map(f => `${mhzText(num(f.mhz))} ${str(f.modulation)}`).join(', ')
      const legacy = num(gci[`${side}FreqMhz`])
      const withMod = (l: Json[]) => l.map(f => ({ ...f, modulation: mod(f.modulation ?? gci.modulation, num(f.mhz)) }))
      const beforeShown = show(withMod(before.length ? before : legacy ? [{ mhz: legacy }] : []))
      if (show(list) !== beforeShown) {
        gciChanges.push({ where: `GCI voice ${S}`, before: beforeShown, after: show(list) })
        gci[`${side}Freqs`] = list
      }
    }
    // campaign ATC
    const ca = obj(gci.campaignAtc)
    const caTouched: Json = {}
    for (const side of ['blue', 'red'] as const) {
      const mine = rs.filter(r => r.sheet === 'atc' && r.key === `atc.control.${side}`)
      if (!mine.length || mine.every(r => mhzText(r.mhz) === r.orig)) continue
      const list = mine.filter(r => r.mhz !== null).map(r => ({ mhz: r.mhz, modulation: r.modulation || 'AM' }))
      gciChanges.push({ where: `ATC Control ${side === 'blue' ? 'Blue' : 'Red'}`, before: mine.map(r => r.orig).join(', '), after: list.map(f => mhzText(f.mhz)).join(', ') })
      caTouched.control = { ...obj(caTouched.control), ...obj(ca.control), [`${side}Freqs`]: list }
    }
    const fieldKeys = new Map<string, FreqRow[]>()
    for (const r of rs.filter(r => r.sheet === 'atc' && r.key.startsWith('atc.field.'))) {
      const k = r.key
      fieldKeys.set(k, [...(fieldKeys.get(k) ?? []), r])
    }
    const fields = clone(obj(ca.fields))
    let fieldsChanged = false
    for (const [k, group] of fieldKeys) {
      if (group.every(r => mhzText(r.mhz) === r.orig)) continue
      const rest = k.slice('atc.field.'.length)
      const dot = rest.lastIndexOf('.')
      const field = rest.slice(0, dot), pos = rest.slice(dot + 1)
      if (!pos) continue
      const list = group.filter(r => r.mhz !== null).map(r => ({ mhz: r.mhz, modulation: r.modulation || 'AM' }))
      const f = obj(fields[field])
      fields[field] = { ...f, positions: { ...obj(f.positions), [pos]: list } }
      fieldsChanged = true
      gciChanges.push({ where: `ATC ${field} ${group[0].role}`, before: group.map(r => r.orig).filter(Boolean).join(', '), after: list.length ? list.map(x => mhzText(x.mhz)).join(', ') : 'off' })
    }
    if (fieldsChanged) caTouched.fields = fields
    // the ATC plan and spoken tower/ATIS settings
    for (const r of rs.filter(r => r.sheet === 'settings' && (r.key.startsWith('campaignAtc.') || r.key.startsWith('atc.')))) {
      if (r.value === r.orig) continue
      const path = r.key.split('.')
      let v: unknown
      if (r.unit === 'true/false') v = parseBool(r.value)
      else if (r.unit === 'MHz list') {
        const parts = r.value.split(/[,; ]+/).filter(Boolean).map(Number)
        v = parts.every(Number.isFinite) ? parts : null
      } else v = parseNum(r.value)
      if (v === null) { err(r, `"${r.value}" is not a valid ${r.unit}`); continue }
      gciChanges.push({ where: r.station, before: r.orig, after: r.value })
      if (path[0] === 'campaignAtc') {
        caTouched.freqPlan = { ...obj(ca.freqPlan), ...obj(caTouched.freqPlan), [path[2]]: v }
      } else {
        gci.atc = { ...obj(gci.atc), [path[1]]: v }
      }
    }
    if (Object.keys(caTouched).length) gci.campaignAtc = { ...ca, ...caTouched }
  }
  return { cfg, gci, cfgChanges, gciChanges, errors }
}
