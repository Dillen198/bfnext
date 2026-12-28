import type { TtyLine } from './ato'
import './teletype.css'
import Decode from '../web/Decode'

/**
 * The ATO as it came off the teleprinter: tractor-feed paper, a fixed-pitch
 * face in capitals, a flight's lines clickable to open it. Colours come from
 * the dashboard's own variables, so it sits in either look.
 */
export default function Teletype({
  lines,
  selected,
  onPick,
}: {
  lines: TtyLine[]
  /** The open flight, whose lines are marked. */
  selected?: string
  onPick?: (id: string) => void
}) {
  return (
    <div className="ato-tty" role="document" aria-label="Air tasking order">
      <div className="ato-tty-feed" aria-hidden="true" />
      <pre className="ato-tty-paper">
        {lines.map((l, i) => {
          const cls = ['ato-tty-line', l.head ? 'ato-tty-head' : '', l.id && l.id === selected ? 'ato-tty-sel' : '', l.id && onPick ? 'ato-tty-pick' : '']
            .filter(Boolean)
            .join(' ')
          return l.id && onPick ? (
            <span key={i} className={cls} role="button" tabIndex={0}
              onClick={() => onPick(l.id!)}
              onKeyDown={e => (e.key === 'Enter' || e.key === ' ') && (e.preventDefault(), onPick(l.id!))}>
              <Decode text={l.text} />
              {'\n'}
            </span>
          ) : (
            <span key={i} className={cls}>
              <Decode text={l.text} />
              {'\n'}
            </span>
          )
        })}
        <span className="ato-tty-caret" aria-hidden="true">█</span>
      </pre>
      <div className="ato-tty-feed" aria-hidden="true" />
    </div>
  )
}
