// The newest release in the players' changelog, for the dashboards' bell.
//
// The changelog is a wiki page (bfdb/seed_wiki/reference/changelog.md, served
// at /api/wiki/pages/reference/changelog), written for players with one
// section per release:
//
//   ## v3.9 — December 2, 2026
//
//   **FARP slots are back, without the crash**
//   - ...
//
// The bell reads the page and announces the top section, so writing the
// changelog is all it takes to post an update: nobody has to copy it into a
// notice by hand.

import { VS_URLS } from './urls'

/** The changelog's wiki slug. */
export const CHANGELOG_SLUG = 'reference/changelog'

/** The changelog on the wiki, for the bell's link. */
export const CHANGELOG_URL = `${VS_URLS.wiki}/${CHANGELOG_SLUG}`

/** How long a release stays in the bell. */
export const RELEASE_NEWS_MS = 14 * 86_400_000

export interface Release {
  /** "v3.9" */
  version: string
  /** The release date, midnight UTC (ms). */
  time: number
  /** The section's bold headlines, in order, as plain text. */
  headlines: string[]
}

const MONTHS = ['january', 'february', 'march', 'april', 'may', 'june', 'july',
  'august', 'september', 'october', 'november', 'december']

/** Markdown and wiki templates out of a headline: `{{cfg:key|50}}` reads as its fallback, 50. */
function plain(s: string): string {
  return s
    .replace(/\{\{cfg:[^|}]*\|([^}]*)\}\}/g, '$1')
    .replace(/\{\{[^}]*\}\}/g, '')
    .replace(/[`*_]/g, '')
    .replace(/\s+/g, ' ')
    .trim()
}

/** The first `## vX.Y — Month D, YYYY` section, or null if there is none. */
export function latestRelease(markdown: string): Release | null {
  const head = /^##[ \t]+(v\d+(?:\.\d+)*)[ \t]+[—–-][ \t]+([A-Za-z]+)[ \t]+(\d{1,2}),[ \t]+(\d{4})[ \t]*$/m.exec(markdown)
  if (!head) return null
  const month = MONTHS.indexOf(head[2].toLowerCase())
  if (month < 0) return null
  const body = markdown.slice(head.index + head[0].length)
  const next = /^##[ \t]/m.exec(body)
  const section = next ? body.slice(0, next.index) : body
  const headlines = [...section.matchAll(/^\*\*(.+?)\*\*[ \t]*$/gm)].map(m => plain(m[1])).filter(Boolean)
  return {
    version: head[1],
    time: Date.UTC(Number(head[4]), month, Number(head[3])),
    headlines,
  }
}

/** The bell's line for a release: its headlines as sentences. */
export function releaseSummary(r: Release): string | undefined {
  if (!r.headlines.length) return undefined
  return r.headlines.map(h => (/[.!?]$/.test(h) ? h : `${h}.`)).join(' ')
}
