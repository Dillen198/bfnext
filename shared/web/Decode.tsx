// Text that decodes in, like a teletype breaking cipher: scrambled characters
// settle left to right. Only on first show or when the text changes, and not
// at all for people who ask for reduced motion.
import { useEffect, useState } from 'react'

const GLYPHS = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789/-'

function reduced() {
  return typeof window !== 'undefined' && !!window.matchMedia?.('(prefers-reduced-motion: reduce)').matches
}

function scramble(text: string, settled: number, now: number) {
  let out = text.slice(0, settled)
  for (let i = settled; i < text.length; i++) {
    out += text[i] === ' ' ? ' ' : GLYPHS[(i * 7 + Math.floor(now / 40)) % GLYPHS.length]
  }
  return out
}

export default function Decode({ text, ms = 450 }: { text: string; ms?: number }) {
  // The frame being shown while decoding, for the text it belongs to.
  const [frame, setFrame] = useState<{ of: string; shown: string } | null>(null)
  useEffect(() => {
    if (reduced() || !text) return
    const start = performance.now()
    let raf = 0
    const tick = (now: number) => {
      const p = Math.min(1, (now - start) / ms)
      setFrame(p < 1 ? { of: text, shown: scramble(text, Math.floor(p * text.length), now) } : null)
      if (p < 1) raf = requestAnimationFrame(tick)
    }
    raf = requestAnimationFrame(tick)
    return () => cancelAnimationFrame(raf)
  }, [text, ms])
  // Plain text once settled, so copying the ATO copies it once.
  if (!frame || frame.of !== text) return <>{text}</>
  return (
    <>
      <span className="vs-sr">{text}</span>
      <span aria-hidden>{frame.shown}</span>
    </>
  )
}
