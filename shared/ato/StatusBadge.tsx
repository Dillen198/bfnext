import type { CSSProperties } from 'react'
import { flightStatus, type FlightLike } from './ato'

const TONE: Record<string, string> = {
  dim: 'var(--text-dim)',
  live: 'var(--accent)',
  good: 'var(--green, #4caf50)',
  bad: 'var(--red, #d9534f)',
}

/** Where a flight is in its mission: checked in, airborne, on target, or
 *  how the mission report says it went. Nothing when there is nothing yet. */
export default function StatusBadge({ flight, style }: { flight: FlightLike; style?: CSSProperties }) {
  const st = flightStatus(flight)
  if (!st) return null
  return (
    <span
      title={st.title}
      style={{
        fontFamily: 'var(--font-mono)', fontSize: '0.625rem', fontWeight: 700, letterSpacing: '0.05em',
        color: TONE[st.tone], border: `1px solid ${TONE[st.tone]}`, borderRadius: 2, padding: '0 4px',
        whiteSpace: 'nowrap', ...style,
      }}
    >
      {st.text}
    </span>
  )
}
