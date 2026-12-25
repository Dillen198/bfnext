// Tests for @shared/web/changelog, which has no test runner of its own.
import { describe, expect, it } from 'vitest'
import { latestRelease, releaseSummary } from '@shared/web/changelog'
import seed from '../../bfdb/seed_wiki/reference/changelog.md?raw'

describe('changelog', () => {
  it('reads the newest release of the real changelog', () => {
    // The page the bell reads; if its headings change shape, this says so.
    const r = latestRelease(seed)
    expect(r).not.toBeNull()
    expect(r!.version).toMatch(/^v\d+\.\d+$/)
    expect(r!.headlines.length).toBeGreaterThan(0)
    expect(Number.isNaN(r!.time)).toBe(false)
    const current = /Current version: \*\*(v[\d.]+)\*\*/.exec(seed)?.[1]
    expect(r!.version).toBe(current)
  })

  it('takes the top section only, as plain text', () => {
    const md = [
      '# Changelog', '', 'Intro **not a headline** here.', '',
      '## v4.1 — March 3, 2027', '',
      '**Bases hold at {{cfg:threat_remnant_pct|50}}% now**', '- detail', '',
      '**`FARP` fix!**', '- more', '',
      '## v4.0 — February 1, 2027', '', '**Old news**',
    ].join('\n')
    const r = latestRelease(md)!
    expect(r.version).toBe('v4.1')
    expect(r.time).toBe(Date.UTC(2027, 2, 3))
    expect(r.headlines).toEqual(['Bases hold at 50% now', 'FARP fix!'])
    expect(releaseSummary(r)).toBe('Bases hold at 50% now. FARP fix!')
  })

  it('ignores a page without a dated release', () => {
    expect(latestRelease('# Changelog\n\n## Notes\n\n**x**')).toBeNull()
    expect(latestRelease('## v1.0 — Smarch 3, 2027')).toBeNull()
    expect(releaseSummary({ version: 'v1', time: 0, headlines: [] })).toBeUndefined()
  })
})
