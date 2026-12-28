import { useMemo, useState, type CSSProperties, type ReactNode } from 'react'
import {
  SAM_NEAR_NM, fieldStatus, latLonText, loadout, squadrons, type FieldStatus, type FieldsReport, type LoadoutLine, type StockItem,
} from './fields'

/** What the loadout check needs from bfdb's `/api/warehouse`. */
export interface WarehouseLike {
  visibility?: string
  supply: number | null
  fuel: number | null
  equipment: Record<string, StockItem>
}

const LEVEL_COLOR: Record<string, string> = {
  bad: 'var(--red, #d9534f)',
  warn: 'var(--amber, var(--accent))',
  info: 'var(--text-dim)',
  ok: 'var(--green, #4caf50)',
}
const LEVEL_WORD: Record<string, string> = { bad: 'NO-GO', warn: 'CAUTION', info: 'OPEN', ok: 'OPEN' }

const mono: CSSProperties = { fontFamily: 'var(--font-mono)' }
const dim: CSSProperties = { color: 'var(--text-dim)', fontSize: '0.66rem' }
const box: CSSProperties = { border: '1px solid var(--border)', background: 'var(--bg-card, transparent)', minWidth: 0 }
const head: CSSProperties = {
  ...mono, fontSize: '0.62rem', fontWeight: 700, letterSpacing: '0.1em', padding: '7px 10px',
  borderBottom: '1px solid var(--border)', display: 'flex', gap: 8, alignItems: 'center',
}

function Box({ title, right, children, style }: { title: ReactNode; right?: ReactNode; children: ReactNode; style?: CSSProperties }) {
  return (
    <div style={{ ...box, ...style }}>
      <div style={head}>
        <span style={{ flex: 1 }}>{title}</span>
        {right}
      </div>
      {children}
    </div>
  )
}

const pad3 = (n: number) => String(Math.round(n) % 360).padStart(3, '0')

/**
 * The briefing's Fields tab: every friendly airfield, carrier and FARP with
 * its NOTAMs (under attack, SAM rings close by, fuel or stock running low),
 * and for the one picked, what its warehouse has: airframes by type and the
 * weapons on the shelf, so a pilot knows before the slot what they can load.
 *
 * The app owns the warehouse fetch (`warehouse` for `selected`); this only
 * shows it.
 */
export default function FieldsTab({
  report,
  selected,
  onSelect,
  warehouse,
  nameOf,
}: {
  report: FieldsReport | undefined
  selected: string | null
  onSelect: (name: string) => void
  warehouse: { data?: WarehouseLike; loading: boolean; error?: string | null }
  nameOf: (key: string) => string
}) {
  const fields = useMemo(() => (report ? fieldStatus(report) : []), [report])
  const [q, setQ] = useState('')
  const [onlyStock, setOnlyStock] = useState(true)
  const sqn = useMemo(() => (report ? squadrons(report) : []), [report])
  const pick = fields.find(f => f.o.name === selected) ?? null
  const wx = report?.weather

  if (!report) return <div style={{ padding: 16, ...dim }}>Waiting for the situation report…</div>

  return (
    <div style={{ display: 'flex', gap: 12, flexWrap: 'wrap', alignItems: 'flex-start', padding: 12 }}>
      <Box
        title={`FIELD STATUS · ${fields.length} FIELD${fields.length === 1 ? '' : 'S'}`}
        right={wx && <span style={{ ...dim, ...mono }}>WIND {pad3(wx.wind_from_deg)}/{Math.round(wx.wind_kts)}{wx.qnh_hpa ? ` · QNH ${Math.round(wx.qnh_hpa)}` : ''}</span>}
        style={{ flex: '1 1 380px', maxWidth: 640 }}
      >
        {!fields.length && <div style={{ padding: 10, ...dim }}>Your side holds no airfields right now.</div>}
        {fields.map(f => (
          <FieldRow key={f.o.name} f={f} on={f.o.name === selected} onPick={() => onSelect(f.o.name)} />
        ))}
        {report.airframes?.unlimited && (
          <div style={{ padding: '6px 10px', ...dim, borderTop: '1px solid var(--border)' }}>SQUADRONS: airframes never run out on this campaign.</div>
        )}
        {!!sqn.length && (
          <div style={{ padding: '6px 10px', borderTop: '1px solid var(--border)', fontSize: '0.66rem', lineHeight: 1.7 }}>
            <div style={{ ...dim, ...mono, fontWeight: 700 }}>SQUADRONS · AIRFRAMES ON HAND</div>
            {sqn.map(l => (
              <span key={l.type} style={{ ...mono, marginRight: 12, whiteSpace: 'nowrap', color: l.state === 'out' ? LEVEL_COLOR.bad : l.state === 'low' ? LEVEL_COLOR.warn : undefined }}>
                {nameOf(l.type)} {l.state === 'out' ? 'OUT' : l.stock}
              </span>
            ))}
            <div style={dim}>Losses come off the warehouses; the Air Tasking Cell only drafts what is on hand.</div>
          </div>
        )}
        <div style={{ padding: '6px 10px', ...dim, borderTop: '1px solid var(--border)' }}>
          Built from what your side knows: a SAM nobody has seen isn't here. Rings within {SAM_NEAR_NM} NM of a field are listed.
        </div>
      </Box>

      <Box
        title={pick ? `LOADOUT CHECK · ${pick.o.name.toUpperCase()}` : 'LOADOUT CHECK'}
        style={{ flex: '1 1 340px', maxWidth: 560 }}
      >
        {!pick && <div style={{ padding: 10, ...dim }}>Pick a field to see what its warehouse holds.</div>}
        {pick && (
          <Loadout
            f={pick}
            w={warehouse}
            nameOf={nameOf}
            q={q}
            setQ={setQ}
            onlyStock={onlyStock}
            setOnlyStock={setOnlyStock}
          />
        )}
      </Box>
    </div>
  )
}

function FieldRow({ f, on, onPick }: { f: FieldStatus; on: boolean; onPick: () => void }) {
  const o = f.o
  return (
    <button
      type="button"
      onClick={onPick}
      style={{
        all: 'unset', display: 'block', boxSizing: 'border-box', width: '100%', cursor: 'pointer',
        padding: '7px 10px', borderTop: '1px solid var(--border)',
        background: on ? 'var(--accent-glow, rgba(106,171,31,0.12))' : undefined,
      }}
    >
      <div style={{ display: 'flex', gap: 8, alignItems: 'baseline', flexWrap: 'wrap' }}>
        <b style={{ fontSize: '0.78rem' }}>{o.name}</b>
        <span style={dim}>{o.kind}</span>
        <span style={{ ...mono, ...dim }}>{latLonText(o.lat, o.lon)}</span>
        <span
          style={{
            ...mono, marginLeft: 'auto', fontSize: '0.625rem', fontWeight: 700, padding: '0 5px',
            color: LEVEL_COLOR[f.level], border: `1px solid ${LEVEL_COLOR[f.level]}`, borderRadius: 2,
          }}
        >
          {LEVEL_WORD[f.level]}
        </span>
      </div>
      <div style={{ display: 'flex', gap: 10, ...mono, fontSize: '0.62rem', marginTop: 2, color: 'var(--text-dim)' }}>
        <span>DEF {o.health}%</span>
        <span>LOGI {o.logi}%</span>
        {o.fuel != null && <span>FUEL {o.unlimited_supply ? '∞' : `${o.fuel}%`}</span>}
        {o.supply != null && <span>STOCK {o.unlimited_supply ? '∞' : `${o.supply}%`}</span>}
      </div>
      {f.notams.map((n, i) => (
        <div key={i} style={{ ...mono, fontSize: '0.64rem', color: LEVEL_COLOR[n.level] }}>
          · {n.text}
        </div>
      ))}
    </button>
  )
}

function Loadout({ f, w, nameOf, q, setQ, onlyStock, setOnlyStock }: {
  f: FieldStatus
  w: { data?: WarehouseLike; loading: boolean; error?: string | null }
  nameOf: (key: string) => string
  q: string
  setQ: (q: string) => void
  onlyStock: boolean
  setOnlyStock: (b: boolean) => void
}) {
  const lists = useMemo(() => (w.data ? loadout(w.data.equipment, nameOf, q) : null), [w.data, nameOf, q])
  if (w.loading && !w.data) return <div style={{ padding: 10, ...dim }}>Reading the warehouse…</div>
  if (w.error) return <div style={{ padding: 10, ...dim }}>Couldn't read the warehouse: {w.error}</div>
  if (!w.data || !lists) return null
  const shown = (l: LoadoutLine[]) => (onlyStock ? l.filter(x => x.state !== 'out') : l)
  const air = shown(lists.airframes)
  const wpn = shown(lists.weapons)
  const out = lists.weapons.filter(x => x.state === 'out').length
  return (
    <div style={{ padding: 10, display: 'flex', flexDirection: 'column', gap: 8 }}>
      <div style={{ display: 'flex', gap: 12, ...mono, fontSize: '0.66rem' }}>
        <span>FUEL {f.o.unlimited_supply ? '∞' : w.data.fuel != null ? `${w.data.fuel}%` : '—'}</span>
        <span>STOCK {f.o.unlimited_supply ? '∞' : w.data.supply != null ? `${w.data.supply}%` : '—'}</span>
        {out > 0 && <span style={{ color: LEVEL_COLOR.bad }}>{out} WEAPON{out === 1 ? '' : 'S'} OUT</span>}
      </div>
      <div style={{ display: 'flex', gap: 8, alignItems: 'center', flexWrap: 'wrap' }}>
        <input
          className="vs-input"
          style={{ flex: 1, minWidth: 140, fontSize: '0.7rem', padding: '4px 7px' }}
          placeholder="Find a weapon or airframe (GBU-12, AIM-120, F-16…)"
          value={q}
          onChange={e => setQ(e.target.value)}
        />
        <label style={{ ...dim, display: 'flex', gap: 4, alignItems: 'center' }}>
          <input type="checkbox" checked={onlyStock} onChange={e => setOnlyStock(e.target.checked)} />
          In stock only
        </label>
      </div>
      <Section title={`AIRFRAMES (${air.length})`} lines={air} unlimited={!!f.o.unlimited_aircraft} />
      <Section title={`WEAPONS (${wpn.length})`} lines={wpn} unlimited={!!f.o.unlimited_supply} />
      {!air.length && !wpn.length && <div style={dim}>{q ? 'Nothing here matches.' : 'Nothing in stock.'}</div>}
    </div>
  )
}

function Section({ title, lines, unlimited }: { title: string; lines: LoadoutLine[]; unlimited: boolean }) {
  if (!lines.length) return null
  return (
    <div>
      <div style={{ ...mono, fontSize: '0.625rem', fontWeight: 700, letterSpacing: '0.08em', color: 'var(--text-dim)', marginBottom: 3 }}>
        {title}
      </div>
      <div style={{ display: 'grid', gridTemplateColumns: 'repeat(auto-fill, minmax(180px, 1fr))', gap: '2px 12px' }}>
        {lines.map(l => {
          const col = l.state === 'out' ? LEVEL_COLOR.bad : l.state === 'low' ? LEVEL_COLOR.warn : undefined
          return (
            <div key={l.key} title={l.key} style={{ display: 'flex', gap: 6, fontSize: '0.68rem', minWidth: 0 }}>
              <span style={{ flex: 1, overflow: 'hidden', textOverflow: 'ellipsis', whiteSpace: 'nowrap' }}>{l.name}</span>
              <b style={{ ...mono, color: col }}>
                {unlimited || l.state === 'unlimited' ? '∞' : l.stored.toLocaleString()}
              </b>
            </div>
          )
        })}
      </div>
    </div>
  )
}
