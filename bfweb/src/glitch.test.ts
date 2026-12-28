import { describe, expect, it } from 'vitest'
import { burstPlan, glitchFrame, mulberry32, nextBurst, GLITCH_COLORS } from '@shared/web/glitch'

const W = 1280
const H = 720

describe('glitch planning', () => {
  it('keeps every block on the page', () => {
    const rng = mulberry32(7)
    for (let i = 0; i < 200; i++) {
      const f = glitchFrame(rng, W, H, rng())
      for (const r of [...f.patches, ...f.streaks, ...f.lines]) {
        expect(r.x).toBeGreaterThanOrEqual(0)
        expect(r.y).toBeGreaterThanOrEqual(0)
        expect(r.x + r.w).toBeLessThanOrEqual(W)
        expect(r.y + r.h).toBeLessThanOrEqual(H)
        expect(r.color).toBeGreaterThanOrEqual(0)
        expect(r.color).toBeLessThan(GLITCH_COLORS.length)
      }
      expect(f.table.every(v => v >= 0 && v <= 1)).toBe(true)
    }
  })

  it('copes with a page smaller than the blocks', () => {
    const f = glitchFrame(mulberry32(3), 20, 10, 1)
    for (const r of [...f.patches, ...f.streaks, ...f.lines]) {
      expect(r.x + r.w).toBeLessThanOrEqual(20)
      expect(r.y + r.h).toBeLessThanOrEqual(10)
    }
  })

  it('makes every burst a full one, not just the first', () => {
    // Weak follow-ups (one frame, half strength) read as the effect breaking.
    const rng = mulberry32(5)
    for (let i = 0; i < 50; i++) {
      const { kind } = nextBurst(rng)
      const torn = burstPlan(rng, W, H, kind).filter(f => !f.clear)
      expect(torn.length).toBeGreaterThanOrEqual(6)
      expect(Math.max(...torn.map(f => f.tear))).toBeGreaterThanOrEqual(20)
    }
    for (let seed = 1; seed < 20; seed++) {
      expect(burstPlan(mulberry32(seed), W, H, 'intro').filter(f => !f.clear).length).toBeGreaterThanOrEqual(10)
    }
  })

  it('never ends a burst on a clean frame', () => {
    for (let seed = 1; seed < 50; seed++) {
      const plan = burstPlan(mulberry32(seed), W, H, 'hit')
      expect(plan.at(-1)?.clear).toBe(false)
    }
  })

  it('waits 6-16 s between bursts', () => {
    const rng = mulberry32(11)
    for (let i = 0; i < 100; i++) {
      const { inMs } = nextBurst(rng)
      expect(inMs).toBeGreaterThanOrEqual(6_000)
      expect(inMs).toBeLessThanOrEqual(16_000)
    }
  })
})
