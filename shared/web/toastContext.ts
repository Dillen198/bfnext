// The toast stack's context and hook (the stack itself is toast.tsx).
import { createContext, useContext, type ReactNode } from 'react'

export type ToastKind = 'ok' | 'error' | 'warn' | 'info'
export type Push = (text: ReactNode, kind?: ToastKind) => void

export const ToastCtx = createContext<Push | null>(null)

const noop: Push = () => {}

/** Push a toast. Outside a ToastProvider it does nothing, so a component can
 *  use it in every app whether or not that app mounts the stack. */
export function useToast(): Push {
  return useContext(ToastCtx) ?? noop
}
