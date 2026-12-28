// The briefing pack as a printable kneeboard: one ATO flight's mission,
// package, timing, steerpoints, threats, fields, comms, weather and aircrew,
// Falcon BMS style. Same page, colours and fonts as the briefing's kneeboard
// PDF (pages/KneeboardTab.tsx `buildPdf`). The data comes from
// `@shared/ato/pack`; this file only draws it. bfweb and bfrsr-web each keep
// a copy, because jsPDF is an app dependency and shared/ cannot import it.
import { jsPDF } from 'jspdf'
import { ascii, zulu, zuluSec, type Pack } from '@shared/ato/pack'

type Col = { h: string; w: number; right?: boolean }

const GREEN: [number, number, number] = [142, 200, 63]
const HEAD: [number, number, number] = [200, 200, 130]
const BODY: [number, number, number] = [200, 230, 160]
const DIM: [number, number, number] = [120, 140, 110]
const BAD: [number, number, number] = [235, 110, 90]
const WARN: [number, number, number] = [240, 190, 80]

const f1 = (n: number) => n.toFixed(1)
const mhz = (n: number) => n.toFixed(3)
const hdg = (n: number | null) => (n == null ? '---' : String(n).padStart(3, '0'))

/** "briefing-pack-hawg-1-1830z.pdf" */
export function packFileName(p: Pack): string {
  const cs = ascii(p.header.callsign).toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '')
  return `briefing-pack-${cs || 'flight'}-${zulu(p.times.tot).toLowerCase()}.pdf`
}

/**
 * Draw the pack. Returns the document; the caller saves it
 * (`buildPackPdf(pack).save(packFileName(pack))`) or takes a Blob
 * (`.output('blob')`).
 */
export function buildPackPdf(p: Pack): jsPDF {
  const doc = new jsPDF({ unit: 'pt', format: 'a4', orientation: 'portrait' })
  const W = doc.internal.pageSize.getWidth()
  const H = doc.internal.pageSize.getHeight()
  const M = 32
  const ROW = 11
  const h = p.header
  let y = 0

  const bg = () => {
    doc.setFillColor(15, 18, 20)
    doc.rect(0, 0, W, H, 'F')
  }
  const color = (c: [number, number, number]) => doc.setTextColor(c[0], c[1], c[2])

  const fit = (raw: string, w: number): string => {
    const s = ascii(raw)
    if (doc.getTextWidth(s) <= w) return s
    let lo = 0
    let hi = s.length
    while (lo < hi) {
      const mid = (lo + hi + 1) >> 1
      if (doc.getTextWidth(s.slice(0, mid) + '...') <= w) lo = mid
      else hi = mid - 1
    }
    return s.slice(0, lo) + '...'
  }

  const top = () => {
    bg()
    color(GREEN)
    doc.setFont('helvetica', 'bold')
    doc.setFontSize(15)
    doc.text(fit(`BRIEFING PACK  ${h.callsign}`, W / 2), M, M + 4)
    doc.setFont('courier', 'normal')
    doc.setFontSize(8)
    color(DIM)
    const right = [h.side.toUpperCase(), h.package ? `PKG ${h.package}` : '', `TOT ${zulu(p.times.tot)}`, `MADE ${h.generated.slice(0, 16).replace('T', ' ')}Z`]
    doc.text(ascii(right.filter(Boolean).join('   ')), W - M, M + 4, { align: 'right' })
    doc.setDrawColor(60, 80, 40)
    doc.line(M, M + 12, W - M, M + 12)
    y = M + 28
  }

  const room = (need: number) => {
    if (y + need > H - M) {
      doc.addPage()
      top()
    }
  }

  const section = (title: string) => {
    room(ROW * 3)
    y += 4
    doc.setFillColor(28, 36, 24)
    doc.rect(M, y - 9, W - 2 * M, 13, 'F')
    doc.setFont('helvetica', 'bold')
    doc.setFontSize(9)
    color(GREEN)
    doc.text(title, M + 4, y)
    y += ROW + 3
  }

  /** "LABEL  value" pairs, laid out in `cols` columns. */
  const pairs = (items: [string, string, ([number, number, number] | undefined)?][], cols = 2) => {
    const cw = (W - 2 * M) / cols
    doc.setFontSize(8)
    for (let i = 0; i < items.length; i += cols) {
      room(ROW)
      items.slice(i, i + cols).forEach(([k, v, c], j) => {
        const x = M + j * cw
        doc.setFont('courier', 'bold')
        color(HEAD)
        doc.text(fit(k, 70), x, y)
        doc.setFont('courier', 'normal')
        color(c ?? BODY)
        doc.text(fit(v, cw - 78), x + 74, y)
      })
      y += ROW
    }
  }

  const para = (text: string, c: [number, number, number] = BODY, indent = 0) => {
    doc.setFont('courier', 'normal')
    doc.setFontSize(8)
    color(c)
    const lines = doc.splitTextToSize(ascii(text), W - 2 * M - indent) as string[]
    for (const line of lines) {
      room(ROW)
      doc.text(line, M + indent, y)
      y += ROW - 1
    }
    y += 1
  }

  const table = (cols: Col[], rows: { cells: string[]; c?: [number, number, number] }[], empty: string) => {
    const x: number[] = []
    let acc = M
    for (const c of cols) {
      x.push(acc)
      acc += c.w
    }
    const header = () => {
      doc.setFont('courier', 'bold')
      doc.setFontSize(7.5)
      color(HEAD)
      cols.forEach((c, i) => doc.text(c.h, c.right ? x[i] + c.w - 6 : x[i], y, c.right ? { align: 'right' } : undefined))
      y += 3
      doc.setDrawColor(50, 60, 40)
      doc.line(M, y, W - M, y)
      y += 9
    }
    room(ROW * 2)
    header()
    doc.setFont('courier', 'normal')
    if (!rows.length) {
      color(DIM)
      doc.text(ascii(empty), M, y)
      y += ROW
      return
    }
    for (const r of rows) {
      if (y + ROW > H - M) {
        doc.addPage()
        top()
        header()
        doc.setFont('courier', 'normal')
      }
      color(r.c ?? BODY)
      r.cells.forEach((cell, i) => {
        const c = cols[i]
        const s = fit(cell, c.w - 6)
        doc.text(s, c.right ? x[i] + c.w - 6 : x[i], y, c.right ? { align: 'right' } : undefined)
      })
      y += ROW
    }
  }

  top()

  // ── MISSION ──
  section('MISSION')
  pairs([
    ['FLIGHT', h.callsign],
    ['MSNTYPE', h.mission],
    ['TASK', h.task || '-'],
    ['AIRCRAFT', h.aircraft ?? '-'],
    ['TARGET', h.target ? h.target.name : 'NONE TASKED'],
    ['TGTLOC', h.target ? `${h.target.dm}  ${h.target.coord}` : '-'],
    ['TGT ELEV', h.target?.elev_ft != null ? `${h.target.elev_ft} FT` : '-'],
    ['ORIG', h.orig],
  ])
  if (h.notes.trim()) para(`RMKS: ${h.notes.trim()}`, BODY)

  // ── PACKAGE ──
  section(`PACKAGE${h.package ? ` ${h.package}` : ''}`)
  if (!h.mates.length) para(h.package ? 'No other flights in the package.' : 'Single-flight mission: no package.', DIM)
  else
    table(
      [{ h: 'FLIGHT', w: 90 }, { h: 'MSN', w: 70 }, { h: 'WINDOW', w: 90 }, { h: 'CREW', w: 40, right: true }, { h: 'TASK', w: 241 }],
      [
        { cells: [h.callsign, h.mission, `${zulu(p.times.window_start)}-${zulu(p.times.window_end)}`, String(p.aircrew.filter(c => c.name).length), `${h.task} (THIS FLIGHT)`], c: GREEN },
        ...h.mates.map(m => ({ cells: [m.callsign, m.role || '-', `${zulu(m.start)}-${zulu(m.end)}`, String(m.crew), m.task] })),
      ],
      '',
    )

  // ── TIMING ──
  const t = p.times
  section('TIMING')
  pairs([
    ['STEP', t.step ? zulu(t.step) : '-'],
    ['TAKEOFF', t.takeoff ? zulu(t.takeoff) : '-'],
    ['TOT', `${zulu(t.tot)}${t.tot_from === 'window' ? ' (WINDOW OPEN)' : ''}`, GREEN],
    ['WINDOW', `${zulu(t.window_start)} - ${zulu(t.window_end)}`],
    ['ENROUTE', t.enroute_min != null ? `${t.enroute_min} MIN TO TGT` : '-'],
    ['GROUND', `${t.ground_min} MIN STEP TO T/O`],
  ])
  if (t.plan_start) para(`Plan mission start time ${t.plan_start} (mission clock, not Zulu).`, DIM)
  if (t.note) para(t.note, WARN)

  // ── STEERPOINTS ──
  section('STEERPOINTS (HDG TRUE)')
  table(
    [
      { h: 'STP', w: 26 }, { h: 'NAME', w: 104 }, { h: 'COORD', w: 118 }, { h: 'ALT', w: 48, right: true },
      { h: 'ELEV', w: 46, right: true }, { h: 'LEG', w: 40, right: true }, { h: 'HDG', w: 34, right: true },
      { h: 'DIST', w: 44, right: true }, { h: 'ETA Z', w: 71, right: true },
    ],
    p.steerpoints.map(s => ({
      cells: [
        `${s.n}${s.target ? '*' : ''}`,
        `${s.name}${s.home && !/home/i.test(s.name) ? ' (HOME)' : ''}${s.target && !/tgt|target/i.test(s.name) ? ' (TGT)' : ''}`,
        s.coord,
        String(s.alt_ft),
        s.elev_ft != null ? String(s.elev_ft) : '-',
        s.n === 1 ? '-' : f1(s.leg_nm),
        hdg(s.hdg),
        f1(s.cum_nm),
        s.eta ? zuluSec(s.eta) : '-',
      ],
      c: s.target ? GREEN : undefined,
    })),
    'No flight plan: no steerpoints.',
  )

  // ── THREATS ──
  const th = p.threats
  section('THREATS (YOUR SIDE\'S INTEL ONLY)')
  if (th.checked && !th.route.length && !th.air.length) para('Route clear of every known SAM ring and fighter.', GREEN)
  for (const r of th.route) {
    para(
      r.starts_inside
        ? `LEG ${r.leg + 1}  ${r.label}: route starts inside its ring at ${r.from}. Closest ${f1(r.closest_nm)} NM.`
        : `LEG ${r.leg + 1}  ${r.label}: in at ${r.in_nm.toFixed(0)} NM (${r.from} -> ${r.to}) at ${r.alt_ft} FT, ` +
            `${f1(r.inside_nm)} NM inside, site ${r.dir}, closest ${f1(r.closest_nm)} NM.`,
      BAD,
    )
  }
  for (const a of th.air) {
    para(`LEG ${a.leg + 1}  ${a.c.class} at ${a.c.alt_ft} FT${a.c.near ? ` near ${a.c.near}` : ''}, ${f1(a.closest_nm)} NM off the route.`, WARN)
  }
  if (!th.checked) {
    if (th.target.length)
      for (const x of th.target)
        para(`TGT AREA  ${x.label}${x.near ? ` near ${x.near}` : ''}: ${f1(x.dist_nm)} NM from target, ${x.radius_nm != null ? `${f1(x.radius_nm)} NM ring` : 'ring unknown'}.`, BAD)
    else para(h.target ? 'No route to check; no known ring near the target.' : 'No route or target to check.', DIM)
  }

  // ── FIELDS ──
  section('FIELDS')
  const field = (label: string, fd: Pack['fields']['departure'], none: string) => {
    if (!fd) {
      pairs([[label, none]], 1)
      return
    }
    const c = fd.level === 'bad' ? BAD : fd.level === 'warn' ? WARN : BODY
    pairs([[label, `${fd.name} (${fd.kind})  ${fd.coord}  ${f1(fd.dist_nm)} NM`, c]], 1)
    para(fd.notams.length ? fd.notams.join('. ') + '.' : 'NIL NOTAMS.', c, 74)
  }
  field('DEPARTURE', p.fields.departure, 'Not matched to a friendly field.')
  field('NEAR TGT', p.fields.nearest_to_target, h.target ? 'No friendly field known.' : 'No target.')

  // ── COMMS ──
  const cm = p.comms
  section('COMMS')
  pairs(
    [
      ['PACKAGE', cm.package_mhz != null ? `${mhz(cm.package_mhz)} MHZ` : '-', cm.package_mhz != null ? GREEN : undefined],
      ...cm.flight.map(x => [x.label, `${mhz(x.mhz)} MHZ`] as [string, string]),
    ],
    3,
  )
  if (cm.card.length || cm.support.length)
    table(
      [{ h: 'CH', w: 28 }, { h: 'MHZ', w: 56, right: true }, { h: 'MOD', w: 34 }, { h: 'STATION', w: 150 }, { h: 'PURPOSE / TACAN', w: 263 }],
      [
        ...cm.card.map(c => ({ cells: [c.preset != null ? String(c.preset) : '-', mhz(c.mhz), c.mod, c.label, c.purpose || '-'] })),
        ...cm.support.map(s => ({
          cells: ['-', s.mhz != null ? mhz(s.mhz) : '-', s.kind.toUpperCase().slice(0, 6), s.label, [s.tacan, s.note].filter(Boolean).join('  ') || '-'],
        })),
      ],
      '',
    )

  // ── WEATHER ──
  section('WEATHER')
  const wx = p.weather
  if (!wx) para('No weather in the situation report.', DIM)
  else {
    pairs(
      [
        ['WIND', `${wx.wind} KT`],
        ['QNH', [wx.qnh_hpa != null ? `${Math.round(wx.qnh_hpa)} HPA` : '', wx.qnh_inhg != null ? `${wx.qnh_inhg.toFixed(2)} INHG` : ''].filter(Boolean).join(' / ') || '-'],
        ['TEMP', wx.temp_c != null ? `${Math.round(wx.temp_c)} C` : '-'],
        ['CLOUD', wx.cloud_base_ft != null ? `BASE ${wx.cloud_base_ft} FT` : '-'],
        ['VIS', wx.visibility_km != null ? `${wx.visibility_km} KM` : '-'],
      ],
      2,
    )
    if (wx.summary) para(wx.summary, DIM)
  }

  // ── AIRCREW ──
  section('AIRCREW')
  table(
    [{ h: 'POS', w: 90 }, { h: 'PILOT', w: 300 }, { h: 'STATUS', w: 141 }],
    p.aircrew.map(c => ({
      cells: [c.slot, c.name ?? 'OPEN SEAT', c.name ? (c.checked_in ? 'CHECKED IN' : '') : 'CLAIM ON THE DASHBOARD'],
      c: c.name ? undefined : DIM,
    })),
    'No aircrew assigned.',
  )

  if (p.remarks.length) {
    section('NOTES')
    for (const r of p.remarks) para(`- ${r}`, WARN)
  }

  return doc
}
