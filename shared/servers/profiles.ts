// ─────────────────────────────────────────────────────────────────────────────
// Vector Strike — the servers
// One entry per DCS server with a page on the site and a field guide in the
// wiki. This is the pitch for each one; the briefing and story are beside it
// in shared/servers/, and the rules (lives, rosters, points) in the wiki.
// ─────────────────────────────────────────────────────────────────────────────

import { VS_URLS } from '../web/urls'

/**
 * Flags blended into a theatre's backdrop: the blue side's, then the red side's.
 * `rsii` is one picture of four: Russia, Syria, Iran and Iraq.
 */
export type FlagId = 'blufor' | 'redfor' | 'georgia' | 'russia' | 'nato' | 'rsii' | 'ussr'

/**
 * Each server's page has its own look: `desert` is the modern war's
 * battlefield, `staff` the 1985 staff paper, `chart` the range's
 * aeronautical chart, `curtain` Germany '91's Iron Curtain (the inner-German
 * border: concrete, steel, wire and the striped border posts). The theme
 * names the palette; the site picks each server's page by its slug.
 */
export type ServerTheme = 'desert' | 'staff' | 'chart' | 'curtain'

/** The class that carries each theme's palette (themes.css). */
export const THEME_CLASS: Record<ServerTheme, string> = {
  desert: 'srv-desert',
  staff: 'srv-redstorm',
  chart: 'srv-range',
  curtain: 'srv-curtain',
}

export interface ServerProfile {
  /** Its page: /servers/<slug>. */
  slug: string
  /**
   * The campaign bfdb instance this profile describes (`?instance=`). The
   * live data comes from `/api/instances`; a profile is matched to it by this
   * id. The range runs on its own box, behind its own bfdb, so it has none.
   */
  instanceId?: string
  /**
   * The mission's name in DCS. For a campaign that takes over another's
   * server: while the server runs this mission it wears this profile, not
   * the one its id has (`runningProfile`).
   */
  sortie?: string
  theme: ServerTheme
  label: string
  /** The campaign's own name, for the page masthead. */
  title: string
  era: string
  summary: string
  /** Exactly as it appears in the DCS multiplayer server browser. */
  browserName: string
  /**
   * Where to connect directly (host:port), for the dashboard's About page.
   * Unset until the server's public address is settled; the page then shows
   * only the browser name.
   */
  address?: string
  /**
   * The engine's `limited_lives`. It is the first thing a new pilot asks, so
   * the page says it plainly. Unset where there are no lives at all.
   */
  livesEnforced?: boolean
  /** Coalition names for this campaign — they are not BLUFOR/REDFOR everywhere. */
  blueLabel: string
  redLabel: string
  flags?: [FlagId, FlagId]
  /** The live companion site: this campaign's dashboard, or the range site. */
  site: { label: string; url: string }
  /**
   * Announced but not running yet: the site says "Coming soon" instead of a
   * server state, and the dashboard does not offer it. Drop it at launch.
   */
  upcoming?: boolean
  /**
   * The campaign's own masthead picture on the dashboard, when its server's
   * bfdb config names none (`art` there wins).
   */
  art?: string
}

export const SERVERS: ServerProfile[] = [
  {
    slug: 'syria',
    instanceId: 'vs1',
    theme: 'desert',
    label: 'Modern · Syria',
    title: 'Levant Ablaze',
    era: 'Modern day',
    summary:
      'A Russian-built air defence shield has gone up over Syria and Lebanon, and ' +
      'NATO has gone to war to break it. The Alliance against the RSII coalition, ' +
      'with current-generation jets across the Levant.',
    browserName: '[VS] Vector Strike | Dynamic Campaign PVP Modern',
    livesEnforced: false,
    blueLabel: 'NATO',
    // Russia, Syria, Iran and Iraq: the 2015 four-nation coalition.
    redLabel: 'RSII',
    flags: ['nato', 'rsii'],
    site: { label: 'Campaign dashboard', url: VS_URLS.dashboard },
  },
  {
    // Takes over Levant Ablaze's server, with the same look. At go-live: give
    // it `instanceId: 'vs1'`, drop `upcoming`, and take the entry above out
    // (miz/Scenarios/Gulf Ablaze/GULF_ABLAZE.md, "Going live").
    slug: 'gulf',
    sortie: 'GULF',
    theme: 'desert',
    label: 'Modern · Persian Gulf',
    title: 'Gulf Ablaze',
    era: 'Modern day',
    summary:
      'The RSII has closed the Strait of Hormuz, and NATO has come to open it. Coast ' +
      'against coast, with the islands between them, and merchant ships running the ' +
      'blockade under missiles and fast boats.',
    browserName: '[VS] Vector Strike | Dynamic Campaign PVP Modern',
    livesEnforced: false,
    blueLabel: 'NATO',
    redLabel: 'RSII',
    flags: ['nato', 'rsii'],
    site: { label: 'Campaign dashboard', url: VS_URLS.dashboard },
    upcoming: true,
  },
  {
    slug: 'southern-flank',
    // deploy: miz/Scenarios/Red Storm Rising/DEPLOY.md ("Names used").
    instanceId: 'redstorm',
    theme: 'staff',
    label: '1985 · Caucasus',
    title: 'Southern Flank 1985',
    era: 'Red Storm Rising, 15 June 1985',
    summary:
      'The war in Central Europe is a week old. NATO has come ashore in western ' +
      'Georgia to cut the supply lines of the Soviet Transcaucasus Front, with ' +
      '1985 aircraft and 1985 weapons only.',
    browserName: '[VS] Vector Strike | Cold War 1985 PvP',
    livesEnforced: true,
    blueLabel: 'NATO',
    redLabel: 'Soviet',
    flags: ['nato', 'ussr'],
    site: { label: 'Red Storm dashboard', url: VS_URLS.redstorm },
  },
  {
    slug: 'germany-91',
    // deploy: the instance id is a working name until the box is chosen
    // (miz/Scenarios/Germany 91/GERMANY91.md, open questions).
    instanceId: 'germany91',
    // Its own look, the Iron Curtain. It takes over Southern Flank's server
    // (GERMANY91.md, section 7), not its look.
    theme: 'curtain',
    label: '1991 · Germany',
    title: "Germany '91",
    era: 'The Central Front, September 1991',
    summary:
      'The Wall still stands and the Pact has crossed the inner-German border. NATO fights back with what it ' +
      'learned in the Gulf: every aircraft flies, with the weapons of Desert Storm.',
    browserName: "[VS] Vector Strike | Germany '91 PvP",
    livesEnforced: false,
    blueLabel: 'NATO',
    redLabel: 'Pact',
    flags: ['nato', 'ussr'],
    site: { label: 'Campaign dashboard', url: VS_URLS.dashboard },
    upcoming: true,
    art: '/media/germany91/faceoff.jpg',
  },
  {
    slug: 'range',
    theme: 'chart',
    label: 'Training · Marianas',
    title: 'Training Range',
    era: 'Mariana Islands Range Complex',
    summary:
      'A practice server. No campaign, no lives, no points: every slot is open ' +
      'and everything you fly is graded, from bomb circles to carrier passes.',
    browserName: '[VS] Vector Strike | Training Range',
    blueLabel: 'Blue',
    redLabel: 'Red',
    site: { label: 'Range results', url: VS_URLS.range },
  },
]

/** The servers that run a campaign on this site's bfdb. */
export const CAMPAIGNS = SERVERS.filter((s): s is ServerProfile & { instanceId: string } => !!s.instanceId)

/** The profile a running server wears: its mission's own if it has one, else its id's. */
export const runningProfile = (instanceId: string | undefined, sortie?: string | null) =>
  (sortie ? SERVERS.find(s => s.sortie === sortie) : undefined) ?? SERVERS.find(s => !!s.instanceId && s.instanceId === instanceId)

export const serverBySlug = (slug: string | undefined) => SERVERS.find(s => s.slug === slug)
