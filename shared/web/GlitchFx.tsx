import { useEffect, useRef } from 'react'
import { burstPlan, nextBurst, GLITCH_COLORS, type GlitchFrame, type GlitchRect, type BurstKind } from './glitch'

// ─────────────────────────────────────────────────────────────────────────────
// Signal glitch over a home page (bfweb's SITREP, bfrsr-web's, bfsite's hero):
// a heavy burst once the page has filled, then a short one every 6-16 s
// (./glitch plans them). It glitches whatever element it is placed in -- its
// parent -- so drop it inside the page's root.
//
// Two layers do the work:
//  * an SVG filter on the parent tears the real page into horizontal bands
//    that slide sideways (turbulence stretched flat, quantised into steps,
//    as a displacement map) and splits it into red, green and blue;
//  * a canvas, fixed over the parent's box, flashes blocks, rainbow streaks
//    and line fragments.
// Both are made here and hung off <body>, not rendered: a canvas inside the
// filtered parent would be filtered too and lose its fixed position, and
// shared/ has no react-dom for a portal (see README).
//
// It costs nothing at rest: between bursts there is one pending timeout, no
// filter and a hidden canvas. A burst is a few hundred milliseconds of
// timeouts, not a rAF loop. It yields to `prefers-reduced-motion`, skips
// bursts while the tab is hidden, and holds off while `paused` (an open
// drawer: a filter on an ancestor would make the drawer's fixed position
// relative to it for the length of the burst).
// ─────────────────────────────────────────────────────────────────────────────

const FILTER_ID = 'vs-glitch-fx'

const FILTER_SVG = `
<svg xmlns="http://www.w3.org/2000/svg" aria-hidden="true" width="0" height="0" style="position:absolute;width:0;height:0;overflow:hidden">
  <filter id="${FILTER_ID}" x="-5%" y="0" width="110%" height="100%" color-interpolation-filters="sRGB">
    <feTurbulence type="fractalNoise" baseFrequency="0 0.03" numOctaves="1" seed="1" result="noise"/>
    <feComponentTransfer in="noise" result="bands">
      <feFuncR type="discrete" tableValues="0.5"/>
      <feFuncG type="discrete" tableValues="0.5"/>
    </feComponentTransfer>
    <feDisplacementMap in="SourceGraphic" in2="bands" scale="30" xChannelSelector="R" yChannelSelector="G" result="torn"/>
    <feColorMatrix in="torn" type="matrix" values="1 0 0 0 0  0 0 0 0 0  0 0 0 0 0  0 0 0 1 0" result="r"/>
    <feOffset in="r" dx="3" result="r2"/>
    <feColorMatrix in="torn" type="matrix" values="0 0 0 0 0  0 1 0 0 0  0 0 0 0 0  0 0 0 1 0" result="g"/>
    <feColorMatrix in="torn" type="matrix" values="0 0 0 0 0  0 0 0 0 0  0 0 1 0 0  0 0 0 1 0" result="b"/>
    <feOffset in="b" dx="-3" result="b2"/>
    <feBlend in="r2" in2="g" mode="screen" result="rg"/>
    <feBlend in="rg" in2="b2" mode="screen"/>
  </filter>
</svg>`

export default function GlitchFx({ paused = false }: { paused?: boolean }) {
  const anchor = useRef<HTMLSpanElement>(null)
  const pausedRef = useRef(paused)
  useEffect(() => { pausedRef.current = paused }, [paused])

  useEffect(() => {
    const target = anchor.current?.parentElement
    if (!target) return

    // The filter: noise flat along x so it varies only down the page (bands),
    // quantised into steps so a band slides as a block, not a wave; green
    // held at 0.5 so nothing moves vertically.
    const holder = document.createElement('div')
    holder.innerHTML = FILTER_SVG
    const svg = holder.firstElementChild as SVGSVGElement
    document.body.appendChild(svg)
    const canvas = document.createElement('canvas')
    canvas.setAttribute('aria-hidden', 'true')
    Object.assign(canvas.style, { position: 'fixed', display: 'none', pointerEvents: 'none', zIndex: '50' })
    document.body.appendChild(canvas)

    const ctx = canvas.getContext('2d')
    const turb = svg.querySelector('feTurbulence')
    const funcR = svg.querySelector('feFuncR')
    const disp = svg.querySelector('feDisplacementMap')
    const offR = svg.querySelector('feOffset[result="r2"]')
    const offB = svg.querySelector('feOffset[result="b2"]')
    const teardown = () => { svg.remove(); canvas.remove() }
    if (!ctx || !turb || !funcR || !disp || !offR || !offB) return teardown

    const reduced = window.matchMedia('(prefers-reduced-motion: reduce)')
    const saved = { filter: target.style.filter, transform: target.style.transform }
    let timer: number | undefined
    let alive = true

    const restore = () => {
      target.style.filter = saved.filter
      target.style.transform = saved.transform
      ctx.clearRect(0, 0, canvas.width, canvas.height)
      canvas.style.display = 'none'
    }

    const show = (f: GlitchFrame) => {
      ctx.clearRect(0, 0, canvas.width, canvas.height)
      if (f.clear) {
        target.style.filter = saved.filter
        target.style.transform = saved.transform
        return
      }
      turb.setAttribute('seed', String(f.seed))
      turb.setAttribute('baseFrequency', `0 ${f.bandFreq.toFixed(4)}`)
      funcR.setAttribute('tableValues', f.table.map(v => v.toFixed(3)).join(' '))
      disp.setAttribute('scale', String(f.tear))
      offR.setAttribute('dx', String(f.split))
      offB.setAttribute('dx', String(-f.split))
      target.style.filter = `url(#${FILTER_ID})`
      target.style.transform = f.jolt ? `translateX(${f.jolt}px)` : saved.transform
      f.patches.forEach(r => drawPatch(ctx, r))
      f.streaks.forEach(r => drawStreak(ctx, r))
      f.lines.forEach(r => drawLine(ctx, r))
    }

    const play = (kind: BurstKind) => {
      // Only the part of the parent on screen: on a page that scrolls (the
      // website's hero) it may be partly or wholly out of view, and a burst
      // nobody sees is wasted -- worse, the opening one would be spent.
      const box = target.getBoundingClientRect()
      const left = Math.max(0, box.left)
      const top = Math.max(0, box.top)
      const w = Math.round(Math.min(window.innerWidth, box.right) - left)
      const h = Math.round(Math.min(window.innerHeight, box.bottom) - top)
      if (w < 2 || h < Math.min(120, window.innerHeight / 4)) return schedule(kind === 'intro' ? 'intro' : undefined, kind === 'intro' ? 1200 : undefined)
      Object.assign(canvas.style, {
        display: 'block', left: `${left}px`, top: `${top}px`, width: `${w}px`, height: `${h}px`,
      })
      // One canvas pixel per CSS pixel: these are hard-edged blocks, and a
      // retina-sized canvas would be four times the fill for nothing.
      canvas.width = w
      canvas.height = h
      const frames = burstPlan(Math.random, w, h, kind)
      let i = 0
      const step = () => {
        if (!alive) return
        if (i >= frames.length) { restore(); return schedule() }
        const f = frames[i++]
        show(f)
        timer = window.setTimeout(step, f.ms)
      }
      step()
    }

    const schedule = (kind?: BurstKind, inMs?: number) => {
      const next = kind && inMs != null ? { kind, inMs } : nextBurst(Math.random)
      timer = window.setTimeout(() => {
        if (!alive) return
        if (reduced.matches || document.hidden || pausedRef.current) return schedule()
        play(next.kind)
      }, next.inMs)
    }

    // Late enough that the first poll has filled the page: the boot glitch
    // over an empty page just looks like it failed to load.
    schedule('intro', 1200)
    return () => {
      alive = false
      window.clearTimeout(timer)
      restore()
      teardown()
    }
  }, [])

  return <span ref={anchor} hidden />
}

/** 0..1 from three integers: the drawing's own noise, so a frame draws the same each time. */
function hash(a: number, b: number, c: number): number {
  let h = (Math.imul(a, 374761393) + Math.imul(b, 668265263) + Math.imul(c, 1442695041)) | 0
  h = Math.imul(h ^ (h >>> 13), 1274126177)
  return ((h ^ (h >>> 16)) >>> 0) / 4294967296
}

/**
 * A block with a scanline comb through it. About half are corrupt
 * macroblocks: rows of uneven runs in two colours, each row sheared a little,
 * with gaps -- a picture decoded wrong, not a checkerboard.
 */
function drawPatch(ctx: CanvasRenderingContext2D, r: GlitchRect) {
  const base = GLITCH_COLORS[r.color]
  const kind = hash(r.x, r.y, r.w)
  ctx.globalAlpha = r.alpha
  ctx.fillStyle = base
  if (kind < 0.5 && r.w > 24) {
    const alt = GLITCH_COLORS[(r.color + 1 + Math.floor(kind * 10)) % GLITCH_COLORS.length]
    const rowH = 2 + Math.floor(kind * 8)
    const right = r.x + r.w
    for (let y = r.y; y < r.y + r.h; y += rowH) {
      let x = r.x + Math.floor(hash(y, r.x, 7) * 10) - 5
      while (x < right) {
        const q = hash(x, y, r.color)
        const run = 2 + Math.floor(q * 22)
        const x0 = Math.max(r.x, x)
        const x1 = Math.min(right, x + run)
        if (q > 0.2 && x1 > x0) {
          ctx.fillStyle = q > 0.66 ? alt : base
          ctx.fillRect(x0, y, x1 - x0, Math.min(rowH, r.y + r.h - y))
        }
        x += run
      }
    }
  } else {
    ctx.fillRect(r.x, r.y, r.w, r.h)
  }
  ctx.globalAlpha = r.alpha * 0.45
  ctx.fillStyle = '#000'
  for (let y = r.y + 1; y < r.y + r.h; y += 2) ctx.fillRect(r.x, y, r.w, 1)
  ctx.globalAlpha = 1
}

const STREAK = ['#ff2b2b', '#2bff6b', '#2b6bff', '#ff2bd6', '#00e5ff', '#ffe14d']

/** A tall bar of one-pixel rainbow columns. */
function drawStreak(ctx: CanvasRenderingContext2D, r: GlitchRect) {
  ctx.globalAlpha = r.alpha
  for (let x = 0; x < r.w; x++) {
    ctx.fillStyle = STREAK[(x + r.color) % STREAK.length]
    ctx.fillRect(r.x + x, r.y, 1, r.h)
  }
  ctx.globalAlpha = 1
}

function drawLine(ctx: CanvasRenderingContext2D, r: GlitchRect) {
  ctx.globalAlpha = r.alpha
  ctx.fillStyle = GLITCH_COLORS[r.color]
  ctx.fillRect(r.x, r.y, r.w, r.h)
  ctx.globalAlpha = 1
}
