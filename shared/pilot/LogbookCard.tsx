import { useMemo, type CSSProperties } from 'react'
import { logbook, logbookCsv, type LogSortie } from './logbook'

const mono: CSSProperties = { fontFamily: 'var(--font-mono)' }

const hrs = (h: number) => (h >= 100 ? h.toFixed(0) : h.toFixed(1))
const dur = (s: number) => `${Math.floor(s / 3600)}h ${String(Math.round((s % 3600) / 60)).padStart(2, '0')}m`
const day = (iso: string | null) => (iso ? new Date(iso).toLocaleDateString(undefined, { day: 'numeric', month: 'short', year: 'numeric' }) : '—')

/**
 * The pilot's logbook page: career totals a squadron asks for (hours,
 * landings, losses, streaks) and the whole log as a CSV for their own book.
 */
export default function LogbookCard({ sorties, pilotName, nameOf, className, style }: {
  sorties: LogSortie[]
  pilotName: string
  nameOf?: (type: string) => string
  className?: string
  style?: CSSProperties
}) {
  const b = useMemo(() => logbook(sorties), [sorties])
  if (!b.sorties) return null
  const save = () => {
    const blob = new Blob([logbookCsv(sorties, nameOf)], { type: 'text/csv' })
    const a = document.createElement('a')
    a.href = URL.createObjectURL(blob)
    a.download = `logbook-${pilotName.replace(/[^\w-]+/g, '_') || 'pilot'}.csv`
    a.click()
    setTimeout(() => URL.revokeObjectURL(a.href), 1000)
  }
  const cells: [string, string, string?][] = [
    ['TOTAL HOURS', hrs(b.hours)],
    ['LAST 30 DAYS', `${hrs(b.hours_30d)} h`],
    ['SORTIES', String(b.sorties)],
    ['LANDINGS', String(b.landings)],
    ['LOSSES', String(b.losses), 'Shot down or crashed'],
    ['SURVIVAL', b.survival == null ? '—' : `${Math.round(b.survival * 100)}%`],
    ['LANDING STREAK', String(b.streak), `Best: ${b.best_streak}`],
    ['LONGEST SORTIE', dur(b.longest_secs)],
    ['TYPES FLOWN', String(b.types)],
  ]
  return (
    <div className={className} style={{ border: '1px solid var(--border)', ...style }}>
      <div style={{ display: 'flex', alignItems: 'center', gap: 8, padding: '8px 12px', borderBottom: '1px solid var(--border)' }}>
        <b style={{ ...mono, fontSize: '0.7rem', letterSpacing: '0.12em', flex: 1 }}>PILOT&apos;S LOGBOOK</b>
        <span style={{ fontSize: '0.64rem', color: 'var(--text-dim)' }}>{day(b.first)} – {day(b.last)}</span>
        <button type="button" className="vs-btn-ghost" style={{ fontSize: '0.64rem', padding: '3px 8px' }} onClick={save}
          title="Every sortie as a spreadsheet, for your own logbook">
          Download CSV
        </button>
      </div>
      <div style={{ display: 'grid', gridTemplateColumns: 'repeat(auto-fill, minmax(118px, 1fr))' }}>
        {cells.map(([k, v, t]) => (
          <div key={k} title={t} style={{ padding: '8px 12px', borderRight: '1px dashed var(--border)', borderBottom: '1px dashed var(--border)' }}>
            <div style={{ ...mono, fontSize: '0.625rem', letterSpacing: '0.1em', color: 'var(--text-dim)' }}>{k}</div>
            <div style={{ ...mono, fontSize: '1rem', fontWeight: 700 }}>{v}</div>
          </div>
        ))}
      </div>
    </div>
  )
}
