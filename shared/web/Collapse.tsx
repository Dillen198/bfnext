// Delete collapse: wrap a list row; when `gone` turns true it fades, its
// height closes so the rows below slide up, then `onGone` runs (remove it
// from the list there).
import { useEffect, type ReactNode } from 'react'

export default function Collapse({ gone, onGone, children }: { gone: boolean; onGone?: () => void; children: ReactNode }) {
  useEffect(() => {
    if (!gone || !onGone) return
    const t = setTimeout(onGone, 420)
    return () => clearTimeout(t)
  }, [gone, onGone])
  return <div className="vs-collapse" data-gone={gone}><div>{children}</div></div>
}
