import { useCallback, useEffect, useRef, useState } from 'react'
import { RANGE_CHART } from '@shared/servers/rangeChart'
import type { ChartGroup } from '@shared/servers/rangeChartTypes'
import { FDM_ISLAND, MARIANAS, islandPath } from '@shared/servers/marianas'

// ─────────────────────────────────────────────────────────────────────────────
// The range's chart: every sector from the range mission's own layout
// (shared/servers/rangeChart.ts, generated from bfrange/mission/layout.py),
// over the islands, beside the sector directory. Pick a sector in either and
// the chart flies to it; the published airspace is drawn as thin outlines and
// the ranges inside it filled, as on the F10 map.
// ─────────────────────────────────────────────────────────────────────────────

/** Chart units: north up, 100 to the degree of latitude, longitude scaled for 14°N. */
const COS = Math.cos((14 * Math.PI) / 180)
const LON0 = 141.3
const LAT0 = 17.2
const P = (lon: number, lat: number): [number, number] => [(lon - LON0) * COS * 100, (LAT0 - lat) * 100]

/** x, y, width, height: always square, as the chart is. */
type Box = [number, number, number, number]

function fit(x0: number, y0: number, x1: number, y1: number, pad: number, min = 0): Box {
  const side = Math.max(x1 - x0, y1 - y0, min) * (1 + pad)
  return [(x0 + x1) / 2 - side / 2, (y0 + y1) / 2 - side / 2, side, side]
}

const GROUPS: ChartGroup[] = ['Air-to-air', 'Refuelling', 'Air-to-ground', 'Threat', 'Guam', 'At sea']

const KIND_LABEL: Record<string, string> = {
  ag: 'Air-to-ground', cas: 'Tactical / CAS', threat: 'Threat / SEAD', gunnery: 'CA gunnery', helo: 'Helicopter',
  aa: 'Air-to-air', bvr: 'BVR', duel: 'Duels', tanker: 'Air refuelling', carrier: 'Carrier / decks',
  ship: 'Anti-ship', hot: 'Hot zone', ew: 'EW / GPS jamming', low: 'Low-level route',
}

/** "TN-1 NORTH FIELD" → TN-1; "ATCAA 2 (W-12)" → ATCAA 2. */
function shortName(name: string): string {
  const bare = name.replace(/\s*\(.*\)\s*/, '')
  return /^[A-Z]{1,3}-\d+[A-Z]?/.exec(bare)?.[0] ?? bare
}

/** The rest of the name, in sentence case: "NORTH FIELD" → North Field, "TINIAN MLA" → Tinian MLA. */
function restName(name: string, short: string): string {
  const rest = name.replace(/\s*\(.*\)\s*/, '').slice(short.length).trim()
  const paren = /\((.*)\)/.exec(name)?.[1]
  const words = rest.split(/\s+/).filter(Boolean).map(w => (w.length <= 3 && /^[A-Z]+$/.test(w) ? w : w[0] + w.slice(1).toLowerCase()))
  return [words.join(' '), paren].filter(Boolean).join(' · ')
}

const SECTORS = RANGE_CHART.sectors.map(s => {
  const pts = s.pts.map(([lon, lat]) => P(lon, lat))
  const xs = pts.map(p => p[0])
  const ys = pts.map(p => p[1])
  const [x0, x1, y0, y1] = [Math.min(...xs), Math.max(...xs), Math.min(...ys), Math.max(...ys)]
  const d = `M${pts.map(p => `${p[0].toFixed(2)} ${p[1].toFixed(2)}`).join(' L')}${s.geom === 'area' ? ' Z' : ''}`
  const short = shortName(s.name)
  return {
    ...s,
    d,
    short,
    rest: restName(s.name, short),
    bbox: [x0, y0, x1, y1] as const,
    w: x1 - x0,
    label: [(x0 + x1) / 2, (y0 + y1) / 2] as const,
    box: fit(x0, y0, x1, y1, 0.5, 40),
  }
})
// The big airspace first, so a small range inside it is on top and takes the click.
const DRAW_ORDER = [...SECTORS].sort((a, b) => b.w * (b.bbox[3] - b.bbox[1]) - a.w * (a.bbox[3] - a.bbox[1]))

const ALL = SECTORS.reduce<[number, number, number, number]>(
  (b, s) => [Math.min(b[0], s.bbox[0]), Math.min(b[1], s.bbox[1]), Math.max(b[2], s.bbox[2]), Math.max(b[3], s.bbox[3])],
  [Infinity, Infinity, -Infinity, -Infinity],
)
const VIEWS: { key: string; label: string; box: Box }[] = [
  { key: 'complex', label: 'Whole complex', box: fit(ALL[0], ALL[1], ALL[2], ALL[3], 0.04) },
  { key: 'islands', label: 'Guam to Saipan', box: fit(...P(144.55, 15.35), ...P(145.95, 13.15), 0.08) },
  { key: 'fdm', label: 'R-7201 FDM', box: fit(...P(145.8, 16.25), ...P(146.32, 15.78), 0.1) },
]

const ISLANDS = [
  ...MARIANAS.map(i => ({ name: i.name, d: islandPath(i.pts, P), label: i.label && P(...i.label), anchor: i.anchor })),
  { name: 'FDM', d: islandPath(FDM_ISLAND, P), label: P(146.085, 16.03) as [number, number], anchor: undefined },
]
const FIELDS = Object.entries(RANGE_CHART.fields).map(([name, [lon, lat]]) => ({ name, at: P(lon, lat) }))

/** Whole and half degrees inside the view, for the ticks round the frame. */
function ticks(lo: number, hi: number, step: number) {
  const out: number[] = []
  for (let v = Math.ceil(lo / step) * step; v <= hi; v += step) out.push(+v.toFixed(2))
  return out
}

const fmtDeg = (v: number, pos: string, neg: string) => {
  const d = Math.floor(Math.abs(v))
  const m = Math.round((Math.abs(v) - d) * 60)
  return `${d}°${m ? `${String(m).padStart(2, '0')}′` : ''}${v >= 0 ? pos : neg}`
}

export default function RangeChart({ selected, onSelect }: { selected: string | null; onSelect: (id: string | null) => void }) {
  const [view, setView] = useState<Box>(VIEWS[0].box)
  const viewRef = useRef<Box>(VIEWS[0].box)
  const raf = useRef(0)
  const [hover, setHover] = useState<string | null>(null)
  const [group, setGroup] = useState<ChartGroup | 'All'>('All')
  const listRef = useRef<HTMLDivElement>(null)

  const flyTo = useCallback((to: Box) => {
    cancelAnimationFrame(raf.current)
    const from = viewRef.current
    const reduced = window.matchMedia('(prefers-reduced-motion: reduce)').matches
    const t0 = performance.now()
    const step = (t: number) => {
      const k = reduced ? 1 : Math.min(1, (t - t0) / 520)
      const e = k < 0.5 ? 2 * k * k : 1 - (-2 * k + 2) ** 2 / 2
      const v = from.map((f, i) => f + (to[i] - f) * e) as Box
      viewRef.current = v
      setView(v)
      if (k < 1) raf.current = requestAnimationFrame(step)
    }
    raf.current = requestAnimationFrame(step)
  }, [])
  useEffect(() => () => cancelAnimationFrame(raf.current), [])

  // Fly to a sector however it was picked: here, or a tanker plate further down.
  useEffect(() => {
    const s = SECTORS.find(x => x.id === selected)
    if (!s) return
    flyTo(s.box)
    const list = listRef.current
    const row = list?.querySelector<HTMLElement>(`[data-id="${s.id}"]`)
    if (list && row) {
      const top = row.offsetTop - list.offsetTop
      if (top < list.scrollTop || top + row.offsetHeight > list.scrollTop + list.clientHeight) list.scrollTo({ top: top - 12, behavior: 'smooth' })
    }
  }, [selected, flyTo])

  const [vx, vy, vw] = view
  const fs = vw / 52
  const shown = (g: string) => group === 'All' || g === group

  // Degree ticks: every degree across the complex, every half when zoomed in.
  const step = vw > 260 ? 1 : vw > 70 ? 0.5 : 0.25
  const lonTicks = ticks(LON0 + vx / (COS * 100), LON0 + (vx + vw) / (COS * 100), step)
  const latTicks = ticks(LAT0 - (vy + vw) / 100, LAT0 - vy / 100, step)

  // A scale bar about a fifth of the view wide, in nautical miles (1 NM = 1/60 degree of latitude).
  const nm = [2, 5, 10, 20, 50, 100, 200].find(n => (n * 100) / 60 >= vw * 0.16) ?? 200
  const barW = (nm * 100) / 60

  const listed = GROUPS.filter(shown).map(g => ({ g, rows: SECTORS.filter(s => s.group === g) }))
  const active = selected ?? hover

  return (
    <div className="rgc">
      <div className="rgc-map">
        <svg
          viewBox={`${vx} ${vy} ${vw} ${vw}`}
          role="img"
          aria-label="Chart of the Mariana Islands Range Complex: every sector, over the islands"
          onClick={() => onSelect(null)}
        >
          <rect className="rgc-sea" x={vx - vw} y={vy - vw} width={vw * 3} height={vw * 3} />

          {DRAW_ORDER.filter(s => s.airspace).map(s => (
            <path
              key={s.id}
              d={s.d}
              className={`rgc-sector air k-${s.kind}${s.id === active ? ' on' : ''}${active && s.id !== active ? ' dim' : ''}${shown(s.group) ? '' : ' off'}`}
              vectorEffect="non-scaling-stroke"
              onMouseEnter={() => setHover(s.id)}
              onMouseLeave={() => setHover(null)}
              onClick={e => { e.stopPropagation(); onSelect(s.id === selected ? null : s.id) }}
            />
          ))}

          {ISLANDS.map(i => <path key={`r-${i.name}`} className="rgc-reef" d={i.d} strokeWidth={vw / 160} />)}
          {ISLANDS.map(i => <path key={i.name} className="rgc-land" d={i.d} vectorEffect="non-scaling-stroke" />)}

          {DRAW_ORDER.filter(s => !s.airspace).map(s => (
            <path
              key={s.id}
              d={s.d}
              className={`rgc-sector ${s.geom === 'line' ? 'line' : 'area'} k-${s.kind}${s.dashed ? ' dashed' : ''}${s.id === active ? ' on' : ''}${active && s.id !== active ? ' dim' : ''}${shown(s.group) ? '' : ' off'}`}
              vectorEffect="non-scaling-stroke"
              onMouseEnter={() => setHover(s.id)}
              onMouseLeave={() => setHover(null)}
              onClick={e => { e.stopPropagation(); onSelect(s.id === selected ? null : s.id) }}
            />
          ))}

          {FIELDS.map(f => (
            <g key={f.name} className="rgc-field">
              <circle cx={f.at[0]} cy={f.at[1]} r={vw / 130} vectorEffect="non-scaling-stroke" />
              <line x1={f.at[0] - vw / 170} y1={f.at[1] + vw / 400} x2={f.at[0] + vw / 170} y2={f.at[1] - vw / 400} vectorEffect="non-scaling-stroke" />
              {vw < 120 && <text x={f.at[0] + vw / 90} y={f.at[1] - vw / 120} fontSize={fs * 0.8}>{f.name}</text>}
            </g>
          ))}

          {vw < 330 && ISLANDS.map(i => i.label && (
            <text key={`l-${i.name}`} className="rgc-island" x={i.label[0]} y={i.label[1]} fontSize={fs} textAnchor={i.anchor}>{i.name}</text>
          ))}

          {SECTORS.map(s => {
            const big = s.w > vw * 0.07 && s.w < vw * 1.3
            if (!(big || s.id === active) || !shown(s.group)) return null
            return (
              <text key={`t-${s.id}`} className={`rgc-tag k-${s.kind}${s.id === active ? ' on' : ''}`} x={s.label[0]} y={s.label[1]} fontSize={fs * (s.id === active ? 1.05 : 0.85)}>
                {s.short}
              </text>
            )
          })}

          {/* Degree ticks round the frame, and the scale bar. */}
          <g className="rgc-frame" fontSize={fs * 0.72}>
            {lonTicks.map(lon => {
              const [x] = P(lon, 0)
              return (
                <g key={`x${lon}`}>
                  <line x1={x} y1={vy + vw} x2={x} y2={vy + vw - vw / 60} vectorEffect="non-scaling-stroke" />
                  <text x={x + vw / 200} y={vy + vw - vw / 45}>{fmtDeg(lon, 'E', 'W')}</text>
                </g>
              )
            })}
            {latTicks.map(lat => {
              const [, y] = P(0, lat)
              return (
                <g key={`y${lat}`}>
                  <line x1={vx} y1={y} x2={vx + vw / 60} y2={y} vectorEffect="non-scaling-stroke" />
                  <text x={vx + vw / 45} y={y - vw / 200}>{fmtDeg(lat, 'N', 'S')}</text>
                </g>
              )
            })}
            <g transform={`translate(${vx + vw - barW - vw / 24} ${vy + vw - vw / 9})`}>
              <rect className="rgc-bar" x={0} y={0} width={barW / 2} height={vw / 150} />
              <rect className="rgc-bar alt" x={barW / 2} y={0} width={barW / 2} height={vw / 150} />
              <text x={barW} y={vw / 150 + fs * 0.95} textAnchor="end">{nm} NM</text>
            </g>
          </g>
        </svg>

        <div className="rgc-views" role="group" aria-label="Chart view">
          {VIEWS.map(v => (
            <button key={v.key} type="button" onClick={() => { onSelect(null); flyTo(v.box) }}>{v.label}</button>
          ))}
        </div>
      </div>

      <div className="rgc-side">
        <div className="rgc-chips" role="group" aria-label="Show sectors">
          {(['All', ...GROUPS] as const).map(g => (
            <button key={g} type="button" className={g === group ? 'on' : undefined} aria-pressed={g === group} onClick={() => setGroup(g)}>{g}</button>
          ))}
        </div>
        <div className="rgc-list" ref={listRef}>
          {listed.map(({ g, rows }) => (
            <div key={g} className="rgc-group">
              <h3>{g}</h3>
              {rows.map(s => (
                <button
                  key={s.id}
                  type="button"
                  data-id={s.id}
                  className={`rgc-row k-${s.kind}${s.id === selected ? ' on' : ''}${s.id === hover ? ' hover' : ''}`}
                  aria-pressed={s.id === selected}
                  onMouseEnter={() => setHover(s.id)}
                  onMouseLeave={() => setHover(null)}
                  onClick={() => onSelect(s.id === selected ? null : s.id)}
                >
                  <span className="rgc-sw" />
                  <span className="rgc-id">{s.short}</span>
                  <span className="rgc-name">{s.rest || KIND_LABEL[s.kind]}</span>
                  <span className="rgc-kind">{KIND_LABEL[s.kind]}</span>
                  <span className="rgc-what">{s.purpose}</span>
                  {s.tag && s.id === selected && <span className="rgc-freq">{s.tag}</span>}
                </button>
              ))}
            </div>
          ))}
        </div>
      </div>
    </div>
  )
}
