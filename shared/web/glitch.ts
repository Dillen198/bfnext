// ─────────────────────────────────────────────────────────────────────────────
// The signal glitch on the home pages: now and then the page tears into horizontal
// bands that slide sideways, splits into its red, green and blue, and flashes
// blocks, rainbow streaks and line fragments over itself, for a fraction of a
// second -- a feed dropping frames, then catching up.
//
// This file only plans a burst: which frames, how long each holds, how hard
// the page tears and where the blocks go. GlitchFx plays the plan (an SVG
// filter on the page for the tear and colour split, a canvas for the rest).
// Kept pure, with the random source passed in, so it can be tested.
// ─────────────────────────────────────────────────────────────────────────────

export type Rng = () => number

/** A small seeded generator, for tests and for repeatable bursts. */
export function mulberry32(seed: number): Rng {
  let a = seed >>> 0
  return () => {
    a = (a + 0x6d2b79f5) >>> 0
    let t = a
    t = Math.imul(t ^ (t >>> 15), t | 1)
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61)
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

/**
 * The glitch's colours: phosphor primaries and neons, not the theme's, plus a
 * near-black for dropout slabs where the signal is simply gone.
 */
export const GLITCH_COLORS = ['#ff2bd6', '#2b6bff', '#00e5ff', '#39ff88', '#ff3b3b', '#ffe14d', '#ffffff', '#05070a'] as const

export interface GlitchRect {
  x: number
  y: number
  w: number
  h: number
  /** Index into GLITCH_COLORS. */
  color: number
  alpha: number
}

export interface GlitchFrame {
  /** How long this frame holds, ms. */
  ms: number
  /** A quiet frame: the page shows clean between hits. */
  clear: boolean
  /** feTurbulence seed: which bands tear. */
  seed: number
  /** Band frequency down the page: higher is thinner bands. */
  bandFreq: number
  /** How far a torn band slides, px (the displacement map's scale). */
  tear: number
  /** Per-band shift table for feFuncR, 0.5 meaning "stays put". */
  table: number[]
  /** Red/blue channel split, px. */
  split: number
  /** The whole page knocked sideways, px. */
  jolt: number
  /** Solid blocks with scanline texture. */
  patches: GlitchRect[]
  /** Tall thin rainbow-striped bars. */
  streaks: GlitchRect[]
  /** Thin horizontal fragments. */
  lines: GlitchRect[]
}

export type BurstKind = 'intro' | 'hit'

const between = (rng: Rng, lo: number, hi: number) => lo + rng() * (hi - lo)
const int = (rng: Rng, lo: number, hi: number) => Math.floor(between(rng, lo, hi + 1))
const pick = (rng: Rng) => int(rng, 0, GLITCH_COLORS.length - 1)

function rect(rng: Rng, w: number, h: number, rw: number, rh: number, alpha: [number, number]): GlitchRect {
  const cw = Math.max(1, Math.min(rw, w))
  const ch = Math.max(1, Math.min(rh, h))
  return {
    x: Math.round(between(rng, 0, w - cw)),
    y: Math.round(between(rng, 0, h - ch)),
    w: Math.round(cw),
    h: Math.round(ch),
    color: pick(rng),
    alpha: between(rng, alpha[0], alpha[1]),
  }
}

const CLEAR: Omit<GlitchFrame, 'ms'> = {
  clear: true, seed: 0, bandFreq: 0, tear: 0, table: [0.5], split: 0, jolt: 0,
  patches: [], streaks: [], lines: [],
}

/** One torn frame over a w×h page, at strength 0..1. */
export function glitchFrame(rng: Rng, w: number, h: number, strength: number): GlitchFrame {
  const s = Math.max(0, Math.min(1, strength))
  // Most bands stay put; the rest slide left or right by up to the full tear.
  const table = Array.from({ length: 12 }, () =>
    rng() < 0.55 - 0.25 * s ? 0.5 : Math.min(1, Math.max(0, 0.5 + (rng() - 0.5) * (0.6 + 0.4 * s))),
  )
  const patches = Array.from({ length: int(rng, 1, 2 + Math.round(6 * s)) }, () =>
    // Wide and short: a torn scanline run, not a sticker.
    rect(rng, w, h, between(rng, 30, 80 + 340 * s), between(rng, 4, 14 + 50 * s), [0.35, 0.9]))
  const streaks = Array.from({ length: int(rng, 0, 1 + Math.round(4 * s)) }, () =>
    rect(rng, w, h, between(rng, 2, 6 + 14 * s), between(rng, 40, 120 + 300 * s), [0.5, 0.9]))
  const lines = Array.from({ length: int(rng, 1, 3 + Math.round(8 * s)) }, () =>
    rect(rng, w, h, between(rng, 20, 120 + w * 0.6 * s), int(rng, 1, 3), [0.4, 0.95]))
  return {
    ms: Math.round(between(rng, 40, 90)),
    clear: false,
    seed: int(rng, 1, 9999),
    bandFreq: between(rng, 0.008, 0.05 + 0.04 * s),
    tear: Math.round(between(rng, 12, 30 + 90 * s)),
    table,
    split: Math.round(between(rng, 1, 3 + 6 * s)),
    jolt: rng() < 0.35 ? Math.round(between(rng, -1, 1) * (3 + 12 * s)) : 0,
    patches, streaks, lines,
  }
}

/**
 * A burst: torn frames with the odd clean one between them. `intro` is the
 * long one when the page opens; `hit` every one after it, a little shorter
 * but just as hard. (Weaker in-between bursts -- half strength, or a single
 * frame -- were tried and read as the effect stuttering, not as a glitch.)
 */
export function burstPlan(rng: Rng, w: number, h: number, kind: BurstKind): GlitchFrame[] {
  const [lo, hi, strength] = kind === 'intro' ? [10, 16, 0.9] : [6, 10, 0.85]
  const n = int(rng, lo, hi)
  const frames: GlitchFrame[] = []
  for (let i = 0; i < n; i++) {
    // Strength eases off towards the end, so a burst settles rather than cuts.
    const fall = 1 - (i / Math.max(1, n)) * 0.5
    frames.push(glitchFrame(rng, w, h, strength * fall * between(rng, 0.7, 1.1)))
    if (i < n - 1 && rng() < 0.3) frames.push({ ...CLEAR, ms: Math.round(between(rng, 30, 120)) })
  }
  return frames
}

/** What the next burst is and how long until it, ms: a full hit every 6-16 s. */
export function nextBurst(rng: Rng): { kind: BurstKind; inMs: number } {
  return { kind: 'hit', inMs: Math.round(between(rng, 6_000, 16_000)) }
}
