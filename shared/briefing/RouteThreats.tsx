import { useMemo, type CSSProperties } from 'react'
import { AIR_NEAR_NM, routeAir, routeRings, type AirContact, type RingThreat, type RoutePoint } from './route'

const mono: CSSProperties = { fontFamily: 'var(--font-mono)' }
const dim: CSSProperties = { color: 'var(--text-dim)', fontSize: '0.66rem' }
const BAD = 'var(--red, #d9534f)'
const WARN = 'var(--amber, var(--accent))'

/**
 * What the route flies into: each known SAM ring it crosses (leg, where the
 * edge is, the planned altitude there) and enemy fighters seen near it. Only
 * what the side knows; the panel says so.
 */
export default function RouteThreats({ route, rings, air }: { route: RoutePoint[]; rings: RingThreat[]; air: AirContact[] }) {
  const hits = useMemo(() => routeRings(route, rings), [route, rings])
  const bandits = useMemo(() => routeAir(route, air), [route, air])
  if (route.length < 2) return <div style={{ padding: 10, ...dim }}>Two waypoints or more and this lists the known threats along the route.</div>
  return (
    <div style={{ padding: 10, display: 'flex', flexDirection: 'column', gap: 6, fontSize: '0.7rem' }}>
      {!hits.length && !bandits.length && (
        <div style={{ color: 'var(--green, #4caf50)' }}>The route stays clear of every SAM ring and fighter your side knows about.</div>
      )}
      {hits.map((h, i) => (
        <div key={`r${i}`} style={{ display: 'flex', gap: 8, alignItems: 'baseline', flexWrap: 'wrap' }}>
          <b style={{ ...mono, color: BAD, minWidth: 44 }}>LEG {h.leg + 1}</b>
          <span style={{ flex: 1, minWidth: 160 }}>
            <b>{h.label}</b>{' '}
            {h.starts_inside
              ? `· you start inside its ring at ${h.from}`
              : `· in at ${h.in_nm.toFixed(0)} nm (${h.from} → ${h.to}), site ${h.dir}`}
            <span style={dim}> · {h.inside_nm.toFixed(0)} nm inside · closest {h.closest_nm.toFixed(0)} nm · plan {h.alt_ft.toLocaleString()} ft</span>
          </span>
        </div>
      ))}
      {bandits.map((b, i) => (
        <div key={`a${i}`} style={{ display: 'flex', gap: 8, alignItems: 'baseline', flexWrap: 'wrap' }}>
          <b style={{ ...mono, color: WARN, minWidth: 44 }}>LEG {b.leg + 1}</b>
          <span style={{ flex: 1, minWidth: 160 }}>
            <b>{b.c.class || 'Fighter'}</b> seen {b.closest_nm.toFixed(0)} nm off the route
            {b.c.near ? ` near ${b.c.near}` : ''}
            <span style={dim}> · {Math.round(b.c.alt_ft / 1000)}k ft</span>
          </span>
        </div>
      ))}
      <div style={dim}>
        Known SAM rings and fighters within {AIR_NEAR_NM} nm only: a site nobody has spotted isn't here.
      </div>
    </div>
  )
}
