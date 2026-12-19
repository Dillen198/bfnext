import type { CSSProperties } from 'react'
import { CELL_NAME, missionType, packageLetters, type FlightLike } from './ato'
import StatusBadge from './StatusBadge'

const cell: CSSProperties = { padding: '5px 7px', borderTop: '1px solid var(--border)', whiteSpace: 'nowrap' }
const head: CSSProperties = {
  ...cell, borderTop: 'none', fontSize: '0.625rem', letterSpacing: '0.08em', textTransform: 'uppercase',
  color: 'var(--text-dim)', textAlign: 'left', fontWeight: 700,
}
const mono: CSSProperties = { fontFamily: 'var(--font-mono)' }

const hm = (iso: string) => {
  const d = new Date(iso)
  return `${String(d.getUTCHours()).padStart(2, '0')}${String(d.getUTCMinutes()).padStart(2, '0')}`
}

/**
 * The ATO as a tasking table, one row per flight: package, mission number,
 * callsign, mission type, window, target, crew, open seats and status. Rows sort by
 * window, then package; a row opens its flight, Claim takes a seat.
 */
export default function AtoTable({
  flights,
  selected,
  busy,
  onPick,
  onClaim,
}: {
  flights: FlightLike[]
  selected?: string
  busy?: boolean
  onPick: (id: string) => void
  onClaim?: (id: string) => void
}) {
  const pkg = packageLetters(flights)
  const rows = [...flights].sort(
    (a, b) =>
      +new Date(a.sortie.start) - +new Date(b.sortie.start) ||
      (pkg.get(a.sortie.link?.task_id ?? '') ?? '~').localeCompare(pkg.get(b.sortie.link?.task_id ?? '') ?? '~') ||
      a.sortie.number - b.sortie.number,
  )
  if (!rows.length) return <div style={{ padding: 10, fontSize: '0.66rem', color: 'var(--text-dim)' }}>Nothing tasked.</div>
  return (
    <div style={{ overflowX: 'auto' }}>
      <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.68rem' }}>
        <thead>
          <tr>
            {['Pkg', 'Msn', 'Callsign', 'Type', 'Window Z', 'Target', 'Aircrew', 'Seats', 'Status', ''].map(h => (
              <th key={h} style={head}>{h}</th>
            ))}
          </tr>
        </thead>
        <tbody>
          {rows.map((f, i) => {
            const s = f.sortie
            const letter = s.link ? pkg.get(s.link.task_id) : undefined
            const sel = f.id === selected
            return (
              <tr key={f.id} onClick={() => onPick(f.id)}
                style={{ cursor: 'pointer', background: sel ? 'var(--accent-glow, rgba(106,171,31,0.12))' : undefined }}>
                <td style={{ ...cell, ...mono, fontWeight: 700 }}>{letter ?? '–'}</td>
                <td style={{ ...cell, ...mono }}>{String(i + 1).padStart(2, '0')}</td>
                <td style={{ ...cell, fontWeight: 700 }}>
                  {s.callsign} {s.number}
                  {f.ai && (
                    <span title="One of the HQ's AI flights" style={{ ...mono, marginLeft: 5, fontSize: '0.625rem', color: 'var(--text-dim)' }}>
                      AI
                    </span>
                  )}
                  {f.by_name === CELL_NAME && f.cycle && (
                    <span title="Drafted by the Air Tasking Cell" style={{ ...mono, marginLeft: 5, fontSize: '0.625rem', color: 'var(--text-dim)' }}>
                      ATC
                    </span>
                  )}
                </td>
                <td style={{ ...cell, ...mono }}>{missionType(s) || '–'}</td>
                <td style={{ ...cell, ...mono }}>{hm(s.start)}–{hm(s.end)}</td>
                <td style={{ ...cell, whiteSpace: 'normal', minWidth: 110 }}>{s.link?.objective || s.link?.title || s.task || '–'}</td>
                <td style={{ ...cell, whiteSpace: 'normal', minWidth: 90, color: s.members.length ? undefined : 'var(--text-dim)' }}>
                  {f.ai ? 'AI' : s.members.length ? s.members.map(m => `${s.number}-${m.position} ${m.name}`).join(', ') : '—'}
                </td>
                <td style={{ ...cell, ...mono, color: f.seats ? 'var(--accent)' : 'var(--text-dim)', fontWeight: f.seats ? 700 : undefined }}>
                  {f.seats ? f.seats : '0'}
                </td>
                <td style={cell}><StatusBadge flight={f} /></td>
                <td style={cell}>
                  {f.position != null ? (
                    <span style={{ fontSize: '0.625rem', fontWeight: 700 }}>YOU {s.number}-{f.position}</span>
                  ) : !!f.seats && onClaim ? (
                    <button type="button" className="vs-btn" style={{ padding: '2px 7px', fontSize: '0.62rem' }} disabled={busy}
                      onClick={e => { e.stopPropagation(); onClaim(f.id) }}>
                      Claim
                    </button>
                  ) : null}
                </td>
              </tr>
            )
          })}
        </tbody>
      </table>
    </div>
  )
}
