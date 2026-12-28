// The frequency database as an Excel workbook (ExcelJS), and back.
//
// One sheet per kind of station. Yellow cells are the ones to edit; the
// grey ones say where a row came from and are read back to put it where it
// belongs. Band and Shared are formulas, so they follow edits in Excel.

import type ExcelJS from 'exceljs'
import { band, check, mhzText, MODULATIONS, type FreqRow, type Sheet } from './model'

type Cell = ExcelJS.Cell
type Worksheet = ExcelJS.Worksheet

const FONT = 'Arial'
const NAVY = 'FF1F2A44'
const EDIT = 'FFFFF6CC'
const GREY = 'FF6B7280'
const BAND_FILL = 'FFF3F4F6'
const BORDER = { style: 'thin' as const, color: { argb: 'FFD1D5DB' } }

interface Col {
  header: string
  /** The row field it holds; formula columns have none. */
  field?: keyof FreqRow | 'step' | 'count' | 'flightN'
  width: number
  edit?: boolean
  /** A number shown with 3 decimals. */
  mhz?: boolean
  /** Formula, with `{r}` for the row and `{col:Header}` for another column. */
  formula?: string
  list?: string
  note?: string
}

interface SheetSpec {
  sheet: Sheet
  name: string
  title: string
  intro: string
  cols: Col[]
}

const SHARED = `=IF({col:MHz}="","",IF({col:Role}="Guard","guard",IF(SUMPRODUCT(('Comms Card'!$A$5:$A$2000={col:Server})*('Comms Card'!$F$5:$F$2000={col:MHz}))+SUMPRODUCT(('AI Support'!$A$5:$A$2000={col:Server})*('AI Support'!$E$5:$E$2000={col:MHz}))+SUMPRODUCT((GCI!$A$5:$A$2000={col:Server})*(GCI!$E$5:$E$2000={col:MHz}))+SUMPRODUCT((ATC!$A$5:$A$2000={col:Server})*(ATC!$F$5:$F$2000={col:MHz}))>1,"SHARED","ok")))`
const BAND = `=IF({col:MHz}="","",IF(AND({col:MHz}>=225,{col:MHz}<=399.975),"UHF",IF(AND({col:MHz}>=108,{col:MHz}<=173.975),"VHF AM",IF(AND({col:MHz}>=30,{col:MHz}<=87.975),"VHF FM","OUT OF BAND"))))`
const TAIL: Col[] = [
  { header: 'Source', field: 'source', width: 22 },
  { header: 'Where it is set', field: 'where', width: 46 },
  { header: 'Notes', field: 'notes', width: 48, edit: true },
  { header: 'Key (do not edit)', field: 'key', width: 26 },
  { header: 'Original', field: 'orig', width: 12 },
]

export const SPECS: SheetSpec[] = [
  {
    sheet: 'comms', name: 'Comms Card', title: 'Coalition comms card',
    intro: 'The card every pilot flies with (F10 briefing, kneeboard, dashboard, ATO cartridges). This list is the whole card: delete a row to drop the line, add a row (leave Key blank) to add one. AWACS / TANKER / JTAC lines show the live asset\'s radio when one is up.',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Side', field: 'side', width: 8, edit: true, list: 'Sides' },
      { header: 'Preset', field: 'preset', width: 8, edit: true },
      { header: 'Station / label', field: 'station', width: 34, edit: true },
      { header: 'Role', field: 'role', width: 18 },
      { header: 'MHz', field: 'mhz', width: 11, edit: true, mhz: true },
      { header: 'Mod', field: 'modulation', width: 7, edit: true, list: 'Mods' },
      { header: 'Band', width: 12, formula: BAND },
      { header: 'Shared', width: 10, formula: SHARED, note: 'SHARED: another station on this server uses the same frequency (on any sheet).' },
      { header: 'Purpose', field: 'purpose', width: 44, edit: true },
      ...TAIL,
    ],
  },
  {
    sheet: 'flight', name: 'Intra-Flight', title: 'Intra-flight channels',
    intro: 'Numbered flight frequencies: FLIGHT 1 is the base, each next one adds the step. Step and count are shared by both sides (the last row read wins).',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Side', field: 'side', width: 8 },
      { header: 'Base MHz', field: 'mhz', width: 11, edit: true, mhz: true },
      { header: 'Step MHz', field: 'step', width: 10, edit: true, mhz: true },
      { header: 'Count', field: 'count', width: 8, edit: true },
      ...Array.from({ length: 12 }, (_, i): Col => ({
        header: `FLIGHT ${i + 1}`, width: 10, mhz: true,
        formula: `=IF(${i + 1}>{col:Count},"",{col:Base MHz}+{col:Step MHz}*${i})`,
      })),
      ...TAIL,
    ],
  },
  {
    sheet: 'support', name: 'AI Support', title: 'AI aircraft radios and TACANs',
    intro: 'AWACS, tankers, drones and other AI flights the campaign launches (engine CFG actions). Blank MHz means the engine picks its fallback (see Fixed in Code). TACAN is channel + band, e.g. 34Y; Morse is its 3-letter ident.',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Side', field: 'side', width: 8 },
      { header: 'Station (action)', field: 'station', width: 26 },
      { header: 'Role', field: 'role', width: 12 },
      { header: 'MHz', field: 'mhz', width: 11, edit: true, mhz: true },
      { header: 'Mod', field: 'modulation', width: 7 },
      { header: 'TACAN', field: 'tacan', width: 9, edit: true },
      { header: 'Morse', field: 'morse', width: 8, edit: true },
      { header: 'Band', width: 12, formula: BAND },
      { header: 'Shared', width: 10, formula: SHARED },
      ...TAIL,
    ],
  },
  {
    sheet: 'gci', name: 'GCI', title: 'GCI: voice radios and the slot-entry line',
    intro: 'The GCI voice controller\'s radios (bfdb gci.json; add or delete rows freely, Key blank for a new one) and the line a pilot sees when taking a slot (engine CFG, free text in "Slot text").',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Side', field: 'side', width: 8, edit: true, list: 'Sides' },
      { header: 'Station', field: 'station', width: 26, edit: true },
      { header: 'Role', field: 'role', width: 14 },
      { header: 'MHz', field: 'mhz', width: 11, edit: true, mhz: true },
      { header: 'Mod', field: 'modulation', width: 7, edit: true, list: 'Mods' },
      { header: 'Callsign', field: 'callsign', width: 12, edit: true },
      { header: 'Slot text', field: 'value', width: 26, edit: true },
      { header: 'Band', width: 12, formula: BAND },
      { header: 'Shared', width: 10, formula: SHARED },
      ...TAIL,
    ],
  },
  {
    sheet: 'atc', name: 'ATC', title: 'Campaign ATC: Control and every field\'s positions',
    intro: 'The live plan of the voice ATC (bfdb gci.json campaignAtc). Change a MHz to give that field and position its own frequency; clear every MHz of a position to switch it off. A position with two rows answers on both. Rows left alone keep their plan.',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Side', field: 'side', width: 8 },
      { header: 'Field', field: 'value', width: 24 },
      { header: 'Role', field: 'role', width: 12 },
      { header: 'Callsign', field: 'callsign', width: 16 },
      { header: 'MHz', field: 'mhz', width: 11, edit: true, mhz: true },
      { header: 'Mod', field: 'modulation', width: 7, edit: true, list: 'Mods' },
      { header: 'Band', width: 12, formula: BAND },
      { header: 'Shared', width: 10, formula: SHARED },
      { header: 'Station', field: 'station', width: 30 },
      ...TAIL,
    ],
  },
  {
    sheet: 'settings', name: 'Navaids & Plans', title: 'Navaid pools, ATC plan and bands',
    intro: 'How the engine hands out TACANs, NDBs, ICLS and Link 4 to sites it owns, the ATC frequency plan and the jammer band. Ranges are written lo-hi.',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Setting', field: 'station', width: 44 },
      { header: 'Value', field: 'value', width: 16, edit: true },
      { header: 'Unit', field: 'unit', width: 12 },
      { header: 'Group', field: 'role', width: 18 },
      ...TAIL,
    ],
  },
  {
    sheet: 'fixed', name: 'Fixed in Code', title: 'Frequencies set in code or by DCS',
    intro: 'For reference: these are not changed from the sheet. Keep stations off them.',
    cols: [
      { header: 'Server', field: 'server', width: 18 },
      { header: 'Side', field: 'side', width: 8 },
      { header: 'Station', field: 'station', width: 38 },
      { header: 'Role', field: 'role', width: 14 },
      { header: 'MHz', field: 'mhz', width: 11, mhz: true },
      { header: 'Mod', field: 'modulation', width: 7 },
      { header: 'Where it is set', field: 'where', width: 46 },
      { header: 'Notes', field: 'notes', width: 54 },
      { header: 'Key (do not edit)', field: 'key', width: 20 },
    ],
  },
]

const HEAD_ROW = 4

function letter(n: number): string {
  let s = ''
  while (n > 0) { const m = (n - 1) % 26; s = String.fromCharCode(65 + m) + s; n = Math.floor((n - 1) / 26) }
  return s
}

function styleHead(c: Cell) {
  c.font = { name: FONT, bold: true, color: { argb: 'FFFFFFFF' }, size: 10 }
  c.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: NAVY } }
  c.alignment = { vertical: 'middle', horizontal: 'center', wrapText: true }
  c.border = { top: BORDER, left: BORDER, bottom: BORDER, right: BORDER }
}

function rowValue(r: FreqRow, c: Col): ExcelJS.CellValue {
  switch (c.field) {
    case undefined: return null
    case 'step': return Number(r.value.split('|')[0]) || null
    case 'count': return Number(r.value.split('|')[1]) || null
    case 'flightN': return null
    case 'editable': return r.editable ? 'yes' : 'no'
    default: {
      const v = r[c.field as keyof FreqRow]
      return v === '' || v === undefined ? null : (v as ExcelJS.CellValue)
    }
  }
}

export interface BuildOpts {
  /** "Levant (vs1)", or several servers for the repo export. */
  title: string
  generated: Date
}

export async function buildWorkbook(rows: FreqRow[], opts: BuildOpts, Excel: typeof ExcelJS): Promise<ExcelJS.Workbook> {
  const wb = new Excel.Workbook()
  wb.creator = 'Fowl Engine'
  wb.created = opts.generated
  const servers = [...new Set(rows.map(r => r.server))]
  const problems = check(rows)

  readMe(wb.addWorksheet('Read Me', { properties: { tabColor: { argb: NAVY } } }), opts, servers)
  const summary = wb.addWorksheet('Summary', { properties: { tabColor: { argb: 'FF2563EB' } } })

  for (const spec of SPECS) {
    const ws = wb.addWorksheet(spec.name, { views: [{ state: 'frozen', ySplit: HEAD_ROW, xSplit: 0 }] })
    const mine = rows.filter(r => r.sheet === spec.sheet)
    const idx = new Map(spec.cols.map((c, i) => [c.header, i + 1]))
    ws.getCell('A1').value = spec.title
    ws.getCell('A1').font = { name: FONT, bold: true, size: 14, color: { argb: NAVY } }
    ws.getCell('A2').value = spec.intro
    ws.getCell('A2').font = { name: FONT, size: 9, color: { argb: GREY } }
    ws.getCell('A2').alignment = { wrapText: true, vertical: 'top' }
    ws.mergeCells(2, 1, 2, Math.min(spec.cols.length, 12))
    ws.getRow(2).height = 42
    spec.cols.forEach((c, i) => {
      ws.getColumn(i + 1).width = c.width
      const h = ws.getCell(HEAD_ROW, i + 1)
      h.value = c.header
      styleHead(h)
      if (c.edit) h.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: 'FF8A6D00' } }
      if (c.note) h.note = c.note
    })
    ws.getRow(HEAD_ROW).height = 30
    const n = Math.max(mine.length, 1)
    // room for rows added in Excel: formulas and checks run this far
    const last = HEAD_ROW + mine.length + 40
    for (let i = 0; i < last - HEAD_ROW; i++) {
      const rn = HEAD_ROW + 1 + i
      const r = mine[i]
      spec.cols.forEach((c, ci) => {
        const cell = ws.getCell(rn, ci + 1)
        if (c.formula) {
          const f = c.formula
            .replace(/\{col:([^}]+)\}/g, (_, h: string) => `${letter(idx.get(h) ?? 1)}${rn}`)
            .replace(/\{r\}/g, String(rn))
          cell.value = { formula: f.replace(/^=/, '') }
        } else if (r) {
          cell.value = rowValue(r, c)
        }
        cell.font = { name: FONT, size: 10, color: { argb: c.edit ? 'FF000000' : c.formula ? 'FF000000' : GREY } }
        if (c.edit && (!r || r.editable)) cell.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: EDIT } }
        else if (i % 2 === 1) cell.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: BAND_FILL } }
        cell.border = { bottom: BORDER }
        if (c.mhz) cell.numFmt = '0.000'
        if (c.field === 'notes' || c.field === 'purpose' || c.field === 'where') cell.alignment = { wrapText: true, vertical: 'top' }
        if (c.list) cell.dataValidation = { type: 'list', allowBlank: true, formulae: [c.list] }
        else if (c.edit && c.mhz && c.field === 'mhz') {
          cell.dataValidation = {
            type: 'decimal', operator: 'between', allowBlank: true, formulae: [30, 399.975],
            showErrorMessage: true, errorStyle: 'warning', errorTitle: 'Frequency',
            error: 'DCS radios run from 30 to 399.975 MHz.',
          }
        } else if (c.field === 'preset') {
          cell.dataValidation = { type: 'whole', operator: 'between', allowBlank: true, formulae: [1, 20], showErrorMessage: true, errorStyle: 'warning', error: 'Presets run 1-20.' }
        } else if (c.field === 'tacan') {
          cell.dataValidation = { type: 'textLength', operator: 'lessThanOrEqual', allowBlank: true, formulae: [4], showErrorMessage: true, errorStyle: 'warning', error: 'Channel and band, e.g. 34Y.' }
        }
      })
      // a problem with the row, from the checks made at download
      if (r) {
        const p = problems.filter(x => x.row === r)
        const key = spec.cols.findIndex(c => c.field === 'station' || c.field === 'value')
        if (p.length && key >= 0) {
          const cell = ws.getCell(rn, key + 1)
          cell.note = p.map(x => x.text).join('\n')
        }
      }
    }
    // checks shown in colour
    const bandCol = idx.get('Band'), sharedCol = idx.get('Shared')
    const ref = (c: number) => `${letter(c)}${HEAD_ROW + 1}:${letter(c)}${last}`
    if (bandCol) {
      ws.addConditionalFormatting({ ref: ref(bandCol), rules: [{ type: 'containsText', operator: 'containsText', text: 'OUT OF BAND', priority: 1, style: { font: { color: { argb: 'FFB91C1C' }, bold: true }, fill: { type: 'pattern', pattern: 'solid', bgColor: { argb: 'FFFEE2E2' } } } }] })
    }
    if (sharedCol) {
      ws.addConditionalFormatting({ ref: ref(sharedCol), rules: [{ type: 'containsText', operator: 'containsText', text: 'SHARED', priority: 2, style: { font: { color: { argb: 'FF9A3412' }, bold: true }, fill: { type: 'pattern', pattern: 'solid', bgColor: { argb: 'FFFFEDD5' } } } }] })
    }
    ws.autoFilter = { from: { row: HEAD_ROW, column: 1 }, to: { row: HEAD_ROW + n, column: spec.cols.length } }
    ws.pageSetup = { orientation: 'landscape', fitToPage: true, fitToWidth: 1, fitToHeight: 0 }
  }

  allFrequencies(wb.addWorksheet('All Frequencies', { views: [{ state: 'frozen', ySplit: HEAD_ROW }] }), rows, problems)
  summarise(summary, servers)
  const lists = wb.addWorksheet('Lists', { state: 'veryHidden' })
  lists.getCell('A1').value = 'Blue'; lists.getCell('A2').value = 'Red'; lists.getCell('A3').value = 'Both'
  MODULATIONS.forEach((m, i) => { lists.getCell(`B${i + 1}`).value = m })
  wb.definedNames.add("'Lists'!$A$1:$A$3", 'Sides')
  wb.definedNames.add("'Lists'!$B$1:$B$2", 'Mods')
  return wb
}

function readMe(ws: Worksheet, opts: BuildOpts, servers: string[]) {
  ws.getColumn(1).width = 4
  ws.getColumn(2).width = 30
  ws.getColumn(3).width = 100
  const put = (r: number, a: string, b = '', bold = false, size = 10) => {
    ws.getCell(r, 2).value = a
    ws.getCell(r, 3).value = b
    ws.getCell(r, 2).font = { name: FONT, bold: true, size, color: { argb: NAVY } }
    ws.getCell(r, 3).font = { name: FONT, size: 10, bold }
    ws.getCell(r, 3).alignment = { wrapText: true, vertical: 'top' }
    ws.getCell(r, 2).alignment = { vertical: 'top' }
  }
  ws.getCell('B2').value = 'Fowl Engine frequency database'
  ws.getCell('B2').font = { name: FONT, bold: true, size: 18, color: { argb: NAVY } }
  put(3, 'Servers', `${opts.title}  ·  ${servers.join(', ')}`)
  put(4, 'Made', opts.generated.toISOString().replace('T', ' ').slice(0, 16) + 'Z')
  let r = 6
  put(r++, 'HOW TO USE', '', false, 12)
  const steps = [
    ['1. Edit', 'Change only the yellow cells. Delete rows you do not need on Comms Card and GCI (those sheets are the whole list). Add a row at the bottom of a sheet with Key left blank to add a station.'],
    ['2. Check', 'Band turns red for a frequency no DCS radio can tune; Shared turns orange when two stations on the same server use one frequency (any sheet). The Summary counts both.'],
    ['3. Upload', 'Dashboard › Admin › Config › Frequencies › Upload sheet. You see every change (old → new) and any problem before anything is saved.'],
    ['4. Apply', 'Saving writes the engine CFG (and gci.json for GCI/ATC rows), each with a backup. The engine reads its CFG when the mission starts; bfdb reads gci.json when it starts. Restart them to put the new frequencies on the air.'],
  ]
  for (const [a, b] of steps) put(r++, a, b)
  r++
  put(r++, 'COLOURS', '', false, 12)
  const legend: [string, string, string][] = [
    ['Yellow cell', 'You can change it.', EDIT],
    ['Grey text', 'Where the row comes from. Read back on upload: leave Key and Original alone.', 'FFFFFFFF'],
    ['Orange "SHARED"', 'Same frequency as another station on the same server.', 'FFFFEDD5'],
    ['Red "OUT OF BAND"', 'Outside 30-87.975 FM, 108-173.975 VHF AM and 225-399.975 UHF.', 'FFFEE2E2'],
  ]
  for (const [a, b, fill] of legend) {
    put(r, a, b)
    ws.getCell(r, 2).fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: fill } }
    r++
  }
  r++
  put(r++, 'SHEETS', '', false, 12)
  for (const s of SPECS) put(r++, s.name, s.intro)
  put(r++, 'All Frequencies', 'Every frequency on one list as it was at download, sorted by server and MHz, with the problems found then.')
  r++
  put(r++, 'EXAMPLE ROW', 'Comms Card:  Side Blue · Preset 3 · Station "TANKER -- TEXACO (KC-135 MPRS)" · MHz 253.000 · Mod AM · Purpose "Boom and basket, TACAN 53Y"')
  put(r++, 'UNITS', 'Frequencies in MHz with three decimals (251.000). The CFG keeps AI radios in Hz; the upload converts. NDB pools are kHz, TACANs channel + X/Y.')
  put(r++, 'NOT IN THIS SHEET', 'Each real airfield\'s own DCS tower/ATIS frequencies (from the map) and JTAC radios (set on the JTAC groups in the mission) — see Fixed in Code.')
}

function summarise(ws: Worksheet, servers: string[]) {
  ws.getColumn(1).width = 34
  ws.getCell('A1').value = 'Summary'
  ws.getCell('A1').font = { name: FONT, bold: true, size: 14, color: { argb: NAVY } }
  ws.getCell('A2').value = 'Counted live from the sheets: edit a sheet and these follow.'
  ws.getCell('A2').font = { name: FONT, size: 9, color: { argb: GREY } }
  const heads = ['', ...servers]
  heads.forEach((h, i) => {
    const c = ws.getCell(4, i + 1)
    c.value = h || 'Count'
    styleHead(c)
    if (i) ws.getColumn(i + 1).width = 22
  })
  const span = (sheet: string, col: string) => `'${sheet}'!$${col}$5:$${col}$2000`
  const lines: [string, (s: string) => string][] = [
    ['Comms card lines', s => `COUNTIFS(${span('Comms Card', 'A')},"${s}",${span('Comms Card', 'F')},"<>")`],
    ['  of them Blue', s => `COUNTIFS(${span('Comms Card', 'A')},"${s}",${span('Comms Card', 'B')},"Blue",${span('Comms Card', 'F')},"<>")`],
    ['  of them Red', s => `COUNTIFS(${span('Comms Card', 'A')},"${s}",${span('Comms Card', 'B')},"Red",${span('Comms Card', 'F')},"<>")`],
    ['AI aircraft with a radio', s => `COUNTIFS(${span('AI Support', 'A')},"${s}",${span('AI Support', 'E')},"<>")`],
    ['AI aircraft with a TACAN', s => `COUNTIFS(${span('AI Support', 'A')},"${s}",${span('AI Support', 'G')},"<>")`],
    ['GCI radios', s => `COUNTIFS(${span('GCI', 'A')},"${s}",${span('GCI', 'E')},"<>")`],
    ['ATC frequencies', s => `COUNTIFS(${span('ATC', 'A')},"${s}",${span('ATC', 'F')},"<>")`],
    ['UHF', s => ['Comms Card', 'AI Support', 'GCI', 'ATC'].map(sh => `COUNTIFS(${span(sh, 'A')},"${s}",${span(sh, sh === 'Comms Card' ? 'H' : sh === 'AI Support' ? 'I' : sh === 'GCI' ? 'I' : 'H')},"UHF")`).join('+')],
    ['VHF AM', s => ['Comms Card', 'AI Support', 'GCI', 'ATC'].map(sh => `COUNTIFS(${span(sh, 'A')},"${s}",${span(sh, sh === 'Comms Card' ? 'H' : sh === 'AI Support' ? 'I' : sh === 'GCI' ? 'I' : 'H')},"VHF AM")`).join('+')],
    ['VHF FM', s => ['Comms Card', 'AI Support', 'GCI', 'ATC'].map(sh => `COUNTIFS(${span(sh, 'A')},"${s}",${span(sh, sh === 'Comms Card' ? 'H' : sh === 'AI Support' ? 'I' : sh === 'GCI' ? 'I' : 'H')},"VHF FM")`).join('+')],
    ['OUT OF BAND (fix these)', s => ['Comms Card', 'AI Support', 'GCI', 'ATC'].map(sh => `COUNTIFS(${span(sh, 'A')},"${s}",${span(sh, sh === 'Comms Card' ? 'H' : sh === 'AI Support' ? 'I' : sh === 'GCI' ? 'I' : 'H')},"OUT OF BAND")`).join('+')],
    ['SHARED frequencies (check these)', s => ['Comms Card', 'AI Support', 'GCI', 'ATC'].map(sh => `COUNTIFS(${span(sh, 'A')},"${s}",${span(sh, sh === 'Comms Card' ? 'I' : sh === 'AI Support' ? 'J' : sh === 'GCI' ? 'J' : 'I')},"SHARED")`).join('+')],
  ]
  lines.forEach(([label, f], i) => {
    const rn = 5 + i
    const a = ws.getCell(rn, 1)
    a.value = label
    a.font = { name: FONT, size: 10, bold: !label.startsWith('  ') }
    servers.forEach((s, si) => {
      const c = ws.getCell(rn, si + 2)
      c.value = { formula: f(s.replace(/"/g, '""')) }
      c.font = { name: FONT, size: 10 }
      c.alignment = { horizontal: 'center' }
      c.border = { bottom: BORDER }
    })
  })
  const bad = 5 + lines.length - 2
  for (const rn of [bad, bad + 1]) {
    ws.addConditionalFormatting({
      ref: `B${rn}:${letter(servers.length + 1)}${rn}`,
      rules: [{ type: 'cellIs', operator: 'greaterThan', formulae: [0], priority: 1, style: { font: { color: { argb: 'FFB91C1C' }, bold: true } } }],
    })
  }
}

function allFrequencies(ws: Worksheet, rows: FreqRow[], problems: ReturnType<typeof check>) {
  const heads = ['Server', 'Side', 'MHz', 'Mod', 'Band', 'Station', 'Role', 'Sheet', 'Source', 'Problems at download']
  const widths = [18, 8, 11, 7, 11, 40, 16, 14, 26, 70]
  ws.getCell('A1').value = 'Every frequency, by server and MHz'
  ws.getCell('A1').font = { name: FONT, bold: true, size: 14, color: { argb: NAVY } }
  ws.getCell('A2').value = 'A snapshot made with the workbook: it does not follow edits (the other sheets\' Band and Shared do).'
  ws.getCell('A2').font = { name: FONT, size: 9, color: { argb: GREY } }
  heads.forEach((h, i) => { const c = ws.getCell(HEAD_ROW, i + 1); c.value = h; styleHead(c); ws.getColumn(i + 1).width = widths[i] })
  const name = new Map(SPECS.map(s => [s.sheet, s.name]))
  const list = rows.filter(r => r.mhz !== null && r.sheet !== 'settings')
    .sort((a, b) => a.server.localeCompare(b.server) || (a.mhz as number) - (b.mhz as number) || a.side.localeCompare(b.side))
  list.forEach((r, i) => {
    const rn = HEAD_ROW + 1 + i
    const p = problems.filter(x => x.row === r).map(x => x.text)
    const vals = [r.server, r.side, r.mhz, r.modulation, band(r.mhz), r.station, r.role, name.get(r.sheet) ?? r.sheet, r.source, p.join('; ')]
    vals.forEach((v, ci) => {
      const c = ws.getCell(rn, ci + 1)
      c.value = v === '' ? null : v
      c.font = { name: FONT, size: 10, color: { argb: ci === 9 && p.length ? 'FFB91C1C' : 'FF000000' } }
      if (ci === 2) c.numFmt = '0.000'
      if (i % 2 === 1) c.fill = { type: 'pattern', pattern: 'solid', fgColor: { argb: BAND_FILL } }
    })
  })
  ws.autoFilter = { from: { row: HEAD_ROW, column: 1 }, to: { row: HEAD_ROW + Math.max(list.length, 1), column: heads.length } }
}

// ─── reading back ───────────────────────────────────────────────────────────

function text(v: ExcelJS.CellValue): string {
  if (v === null || v === undefined) return ''
  if (typeof v === 'object') {
    if ('result' in v) return text((v as ExcelJS.CellFormulaValue).result as ExcelJS.CellValue)
    if ('richText' in v) return (v as ExcelJS.CellRichTextValue).richText.map(t => t.text).join('')
    if ('text' in v) return String((v as ExcelJS.CellHyperlinkValue).text)
    if (v instanceof Date) return v.toISOString()
    return ''
  }
  return String(v).trim()
}

const numOrNull = (s: string) => { const t = s.replace(',', '.').trim(); const n = Number(t); return t && Number.isFinite(n) ? n : null }

/** The rows in an edited workbook. Sheets and columns are found by name, so
 *  moving or adding columns is fine. */
export async function readWorkbook(data: ArrayBuffer, Excel: typeof ExcelJS): Promise<{ rows: FreqRow[]; warnings: string[] }> {
  const wb = new Excel.Workbook()
  await wb.xlsx.load(data)
  const rows: FreqRow[] = []
  const warnings: string[] = []
  for (const spec of SPECS) {
    if (spec.sheet === 'fixed') continue
    const ws = wb.getWorksheet(spec.name)
    if (!ws) { warnings.push(`No "${spec.name}" sheet: its frequencies are left as they are.`); continue }
    // the header row: the first one with "Server" in column A
    let head = 0
    for (let r = 1; r <= 10; r++) if (text(ws.getCell(r, 1).value).toLowerCase() === 'server') { head = r; break }
    if (!head) { warnings.push(`"${spec.name}" has no header row: skipped.`); continue }
    const at = new Map<string, number>()
    ws.getRow(head).eachCell((c, n) => at.set(text(c.value).toLowerCase(), n))
    const get = (r: ExcelJS.Row, h: string) => { const n = at.get(h.toLowerCase()); return n ? text(r.getCell(n).value) : '' }
    for (let rn = head + 1; rn <= ws.rowCount; rn++) {
      const r = ws.getRow(rn)
      const server = get(r, 'Server')
      if (!server) continue
      const base: FreqRow = {
        sheet: spec.sheet, key: get(r, 'Key (do not edit)'), server, side: get(r, 'Side'),
        station: '', role: get(r, 'Role') || get(r, 'Group'), preset: null, mhz: null, modulation: get(r, 'Mod').toUpperCase(),
        tacan: get(r, 'TACAN'), morse: get(r, 'Morse'), callsign: get(r, 'Callsign'), purpose: get(r, 'Purpose'),
        value: '', unit: get(r, 'Unit'), where: get(r, 'Where it is set'), editable: true, source: get(r, 'Source'),
        notes: get(r, 'Notes'), orig: get(r, 'Original'),
      }
      switch (spec.sheet) {
        case 'comms':
          base.station = get(r, 'Station / label'); base.preset = numOrNull(get(r, 'Preset')); base.mhz = numOrNull(get(r, 'MHz'))
          break
        case 'flight':
          base.station = `${base.side} intra-flight`; base.mhz = numOrNull(get(r, 'Base MHz'))
          base.value = `${get(r, 'Step MHz')}|${get(r, 'Count')}`
          break
        case 'support':
          base.station = get(r, 'Station (action)'); base.mhz = numOrNull(get(r, 'MHz'))
          break
        case 'gci':
          base.station = get(r, 'Station'); base.mhz = numOrNull(get(r, 'MHz')); base.value = get(r, 'Slot text')
          break
        case 'atc':
          base.station = get(r, 'Station'); base.value = get(r, 'Field'); base.mhz = numOrNull(get(r, 'MHz'))
          break
        case 'settings':
          base.station = get(r, 'Setting'); base.value = get(r, 'Value')
          break
      }
      if (base.mhz !== null) base.mhz = Math.round(base.mhz * 1000) / 1000
      if (spec.sheet === 'atc' || spec.sheet === 'support' || spec.sheet === 'settings' || spec.sheet === 'flight') {
        if (!base.key) { warnings.push(`${spec.name} row ${rn}: no Key, so it can't be placed; skipped (add stations on Comms Card or GCI).`); continue }
      }
      rows.push(base)
    }
  }
  return { rows, warnings }
}

/** "251.000" for the preview. */
export { mhzText }
