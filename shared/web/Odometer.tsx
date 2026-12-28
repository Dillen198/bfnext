// A number that rolls to its new value, digit by digit, like a mechanical
// counter. Non-digits (commas, signs, %, units) stay put. With reduced motion
// the CSS transition is cut, so it simply shows the new value.
import type { CSSProperties } from 'react'

const DIGITS = ['0', '1', '2', '3', '4', '5', '6', '7', '8', '9']

export default function Odometer({ value, format, className, style, title }: {
  value: number | string
  /** How to print a number; default is the locale's grouping (12,345). */
  format?: (n: number) => string
  className?: string
  style?: CSSProperties
  title?: string
}) {
  const text = typeof value === 'number' ? (format ? format(value) : value.toLocaleString()) : value
  const chars = [...text]
  return (
    <span className={`vs-odo${className ? ` ${className}` : ''}`} style={style} title={title}>
      <span className="vs-sr">{text}</span>
      {chars.map((c, i) => {
        // Keyed from the right, so a new leading digit doesn't spin the rest.
        const key = chars.length - i
        if (!/\d/.test(c)) return <span key={key} className="vs-odo-sym" aria-hidden>{c}</span>
        return (
          <span key={key} className="vs-odo-col" aria-hidden>
            <span className="vs-odo-strip" style={{ transform: `translateY(-${Number(c)}em)` }}>
              {DIGITS.map(d => <span key={d}>{d}</span>)}
            </span>
          </span>
        )
      })}
    </span>
  )
}
