import { useState, type CSSProperties } from 'react'
import { COOP_BONUS_POINTS, missionType, packageOf, rolesFor, type FlightLike, type TaskLike } from './ato'
import StatusBadge from './StatusBadge'

const small: CSSProperties = { padding: '3px 7px', fontSize: '0.64rem' }
const dim: CSSProperties = { fontSize: '0.64rem', color: 'var(--text-dim)' }
const mono: CSSProperties = { fontFamily: 'var(--font-mono)' }

/**
 * Under a Tasking row: the flights planned against the task (its package),
 * each open seat with a Claim button, and, while the task is picked, "Plan
 * a flight" by mission type. A package's open seats go when the task drops
 * off the list, since this only draws under tasks that are on it.
 */
export default function TaskPackage({
  task,
  flights,
  expanded,
  busy,
  onPlan,
  onClaim,
  onOpen,
}: {
  task: TaskLike
  flights: FlightLike[]
  /** The task is picked: offer to plan a flight on it. */
  expanded: boolean
  /** A claim is on its way. */
  busy?: boolean
  onPlan?: (role: string) => void
  onClaim?: (id: string) => void
  onOpen?: (id: string) => void
}) {
  const [more, setMore] = useState(false)
  const pkg = packageOf(task.id, flights).filter(f => new Date(f.sortie.end) > new Date())
  if (!pkg.length && !(expanded && onPlan)) return null
  const roles = rolesFor(task)
  const shown = more ? roles : roles.slice(0, 4)
  return (
    <div
      style={{
        padding: '6px 13px 8px 30px', borderBottom: '1px solid var(--border)',
        display: 'flex', flexDirection: 'column', gap: 4,
      }}
    >
      {pkg.map(f => {
        const s = f.sortie
        const callsign = `${s.callsign} ${s.number}`
        return (
          <div key={f.id} style={{ display: 'flex', gap: 6, alignItems: 'center', flexWrap: 'wrap', fontSize: '0.68rem' }}>
            <span style={{ color: 'var(--text-dim)' }}>↳</span>
            {missionType(s) && <b style={{ ...mono, fontSize: '0.62rem' }}>{missionType(s)}</b>}
            <button type="button" className="vs-btn-ghost" style={{ ...small, fontWeight: 700 }}
              title="Open this flight in the ATO" onClick={() => onOpen?.(f.id)}>
              {callsign}
            </button>
            <span style={dim}>
              {f.ai
                ? 'AI flight'
                : s.members.length
                  ? s.members.map(m => m.name).join(', ')
                  : `drafted by ${f.by_name}`}
            </span>
            <StatusBadge flight={f} />
            {!!f.seats && (
              <span style={{ fontSize: '0.625rem', fontWeight: 700, color: 'var(--accent)' }}>
                {f.seats} seat{f.seats > 1 ? 's' : ''} open
              </span>
            )}
            {!!f.seats && f.position == null && onClaim && (
              <button type="button" className="vs-btn" style={{ ...small, marginLeft: 'auto' }} disabled={busy}
                onClick={() => onClaim(f.id)}>
                Claim
              </button>
            )}
            {f.position != null && (
              <span style={{ marginLeft: 'auto', fontSize: '0.625rem', fontWeight: 700 }}>
                YOU: {s.number}-{f.position}
              </span>
            )}
            {/* Claimed: the next step is the flight itself, in the ATO. */}
            {f.position != null && onOpen && !f.ai && (
              <button type="button" className="vs-btn" style={small}
                title="Open your flight in the ATO: aircraft, flight plan, cartridge"
                onClick={() => onOpen(f.id)}>
                ATO
              </button>
            )}
          </div>
        )
      })}
      {pkg.length > 1 && (
        <div style={dim}>
          Package of {pkg.length}: a pilot over the target with another of these flights up beside them gets
          +{COOP_BONUS_POINTS}.
        </div>
      )}
      {expanded && onPlan && (
        <div style={{ display: 'flex', gap: 4, alignItems: 'center', flexWrap: 'wrap', marginTop: 2 }}>
          <span style={dim}>{pkg.length ? 'Add a flight:' : 'Plan a flight:'}</span>
          {shown.map(r => (
            <button key={r} type="button" className="vs-btn-ghost" style={{ ...small, ...mono }}
              title={`A new ${r} flight on this task, in the ATO`} onClick={() => onPlan(r)}>
              + {r}
            </button>
          ))}
          {roles.length > shown.length && (
            <button type="button" className="vs-btn-ghost" style={small} onClick={() => setMore(true)}>…</button>
          )}
        </div>
      )}
    </div>
  )
}
