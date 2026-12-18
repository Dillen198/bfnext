// One toast stack for every page: saves, errors, things that finished in the
// background. Newest in front, the last three tucked behind it; hover or focus
// fans them out. Errors stay until closed, the rest leave after a few seconds.
import { useCallback, useMemo, useRef, useState, type ReactNode } from 'react'
import { ToastCtx, type Push, type ToastKind } from './toastContext'

interface Toast { id: number; kind: ToastKind; text: ReactNode }

export function ToastProvider({ children }: { children: ReactNode }) {
  const [toasts, setToasts] = useState<Toast[]>([])
  const next = useRef(1)
  const close = useCallback((id: number) => setToasts(t => t.filter(x => x.id !== id)), [])
  const push = useCallback<Push>((text, kind = 'ok') => {
    const id = next.current++
    setToasts(t => [...t, { id, kind, text }].slice(-4))
    if (kind !== 'error') setTimeout(() => close(id), kind === 'warn' ? 7000 : 4000)
  }, [close])
  const value = useMemo(() => push, [push])
  return (
    <ToastCtx.Provider value={value}>
      {children}
      <div className="vs-toasts" role="status" aria-live="polite">
        {toasts.map((t, i) => (
          <div key={t.id} className="vs-toast" data-kind={t.kind} style={{ ['--i' as string]: toasts.length - 1 - i, zIndex: i }}>
            <div style={{ flex: 1, minWidth: 0 }}>{t.text}</div>
            <button type="button" className="vs-toast-x" aria-label="Dismiss" onClick={() => close(t.id)}>×</button>
          </div>
        ))}
      </div>
    </ToastCtx.Provider>
  )
}
