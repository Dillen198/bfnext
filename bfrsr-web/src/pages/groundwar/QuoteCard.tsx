// An order's price, line by line (`OrderOption.breakdown`), as a quote: the
// vehicles (per copy when it is bought by the copy), the fees and
// operations paid once per order, the total, and -- when it is known -- what
// it leaves in the treasury and how much income it is.
import type { ReactElement } from 'react'
import type { PriceLine } from '../../api'
import { fmtMinutes, incomeMinutes, lineTotal } from '../../lib/price'
import './quote.css'

export function QuoteCard({ lines, copies = 1, title, treasury, incomePerHour, compact }: {
  lines: PriceLine[]
  /** Copies of the order (a formation's count). */
  copies?: number
  title?: string
  treasury?: number
  incomePerHour?: number | null
  /** Smaller, for the command map's side panel. */
  compact?: boolean
}): ReactElement | null {
  if (lines.length === 0) return null
  const units = lines.filter((l) => !l.per_order)
  const once = lines.filter((l) => l.per_order)
  const total = lines.reduce((s, l) => s + lineTotal(l, copies), 0)
  const vehicles = units.reduce((s, l) => s + l.count * copies, 0)
  const mins = incomeMinutes(total, incomePerHour)
  const after = treasury != null ? treasury - total : null
  // a single operation line is the whole price: no need for a heading
  const onlyOp = units.length === 0 && once.length === 1
  return (
    <div className={`qt${compact ? ' qt-compact' : ''}`} role="group" aria-label={title ? `Price of ${title}` : 'Price'}>
      {title && <div className="qt-title">{title}</div>}
      <table className="qt-lines">
        <tbody>
          {units.length > 0 && (
            <tr className="qt-group">
              <td colSpan={4}>
                {copies > 1 ? `VEHICLES · ${units.reduce((s, l) => s + l.count, 0)} PER COPY × ${copies}` : `VEHICLES · ${vehicles}`}
              </td>
            </tr>
          )}
          {units.map((l, i) => <Line key={`u${i}`} l={l} copies={copies} />)}
          {once.length > 0 && !onlyOp && (
            <tr className="qt-group"><td colSpan={4}>{units.length > 0 ? 'PER ORDER' : 'CHARGES'}</td></tr>
          )}
          {once.map((l, i) => <Line key={`o${i}`} l={l} copies={copies} />)}
        </tbody>
        <tfoot>
          <tr className="qt-total">
            <td colSpan={3}>TOTAL</td>
            <td className="qt-sum">{total.toLocaleString()}</td>
          </tr>
        </tfoot>
      </table>
      {(after != null || mins != null) && (
        <div className="qt-after">
          {after != null && (
            <span className={after < 0 ? 'qt-short' : ''}>
              {after < 0
                ? `${(-after).toLocaleString()} short of the treasury`
                : <>treasury {treasury!.toLocaleString()} → <b>{after.toLocaleString()}</b></>}
            </span>
          )}
          {mins != null && <span title="At this server's regular treasury income">≈ {fmtMinutes(mins)} of income</span>}
        </div>
      )}
    </div>
  )
}

function Line({ l, copies }: { l: PriceLine; copies: number }): ReactElement {
  const n = l.count * (l.per_order ? 1 : copies)
  return (
    <tr>
      <td className="qt-n">{n > 1 ? `${n} ×` : ''}</td>
      <td className="qt-what">
        <span className="qt-label">{l.label}</span>
        {l.basis && <span className={`qt-basis${l.basis === 'fixed' ? ' qt-fixed' : ''}`}>{l.basis}</span>}
      </td>
      <td className="qt-each">{n > 1 ? `@ ${l.each.toLocaleString()}` : ''}</td>
      <td className="qt-sum">{lineTotal(l, copies).toLocaleString()}</td>
    </tr>
  )
}
