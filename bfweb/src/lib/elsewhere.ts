import { SERVERS, runningProfile, type ServerProfile, type ServerTheme } from '@shared/servers/profiles'
import { VS_URLS } from '@shared/web/urls'

/** The campaigns this dashboard is the dashboard of (Levant Ablaze, Germany '91). */
const HERE: ServerProfile[] = SERVERS.filter(s => s.instanceId && s.site.url === VS_URLS.dashboard)

/** The modern campaign, Levant Ablaze: the look worn when no campaign of its own is chosen. */
export const MODERN: ServerProfile | undefined = HERE[0]

/** The looks this dashboard can wear: each has a palette in dash-themes.css (desert) or dash-<name>.css. */
export const DASH_THEMES: readonly ServerTheme[] = ['desert', 'curtain']

/** What a server's own bfdb config says about its look (`GET /api/instances`). */
export interface InstanceLook {
  theme?: string | null
  brand_name?: string | null
  label?: string
  /** The mission it runs, which may have a profile of its own (Gulf Ablaze on Levant Ablaze's server). */
  sortie?: string | null
}

/**
 * Whose look the dashboard wears for a server (lib/look). A server with a
 * dashboard elsewhere (Red Storm) gets none, the plain look. Otherwise the
 * server's own config comes first: its `theme` (one of DASH_THEMES) and
 * `brand_name` dress it, over the profile in shared/servers/profiles.ts for
 * its mission or its id if there is one, else over the modern campaign's. So a new
 * campaign needs no code to look like itself, only a theme and a name in
 * its bfdb instance config. With neither, or no choice yet, the modern
 * campaign's look.
 */
export function lookProfile(instanceId: string | undefined, inst?: InstanceLook): ServerProfile | undefined {
  if (elsewhere(instanceId)) return undefined
  const running = runningProfile(instanceId, inst?.sortie)
  const known = running && running.site.url === VS_URLS.dashboard ? running : undefined
  const wanted = inst?.theme?.trim().toLowerCase()
  const theme = DASH_THEMES.find(t => t === wanted)
  const brand = inst?.brand_name?.trim()
  const base = known ?? MODERN
  // a profile whose look this dashboard has no stylesheet for wears the modern campaign's
  const worn = (t: ServerTheme) => (DASH_THEMES.includes(t) ? t : MODERN?.theme ?? t)
  if (!theme && !brand) return base && { ...base, instanceId: known ? instanceId ?? base.instanceId : base.instanceId, theme: worn(base.theme) }
  if (!base) return undefined
  return {
    ...base,
    instanceId: instanceId ?? base.instanceId,
    theme: theme ?? worn(base.theme),
    // a campaign this file does not know goes by its server's name, never the modern campaign's
    title: brand || (known ? known.title : inst?.label?.trim() || base.title),
  }
}

/**
 * Where a server's own dashboard lives, when it is not this one: Red Storm
 * has bfrsr-web, its 1985 situation room. Picking such a server hands the
 * viewer over to it (Layout, and a ?instance= link on arrival), except on the
 * admin pages, which work on any server here.
 */
export function elsewhere(instanceId: string | undefined): string | undefined {
  const p = instanceId ? SERVERS.find(s => s.instanceId === instanceId) : undefined
  return p && p.site.url !== VS_URLS.dashboard ? p.site.url : undefined
}

/** The admin pages, where every server is looked at here, in the plain look. */
export const onAdminPage = (path: string) => path === '/admin' || path.startsWith('/admin/')

/**
 * The same page on that dashboard: its routes are this app's, so the viewer
 * lands where they were (an unknown one falls back to its SITREP there).
 * The ?instance= that chose the server is dropped -- the other app knows its
 * own.
 */
export function handOffUrl(base: string, loc: { pathname: string; search: string; hash: string }): string {
  const q = new URLSearchParams(loc.search)
  q.delete('instance')
  const qs = q.toString()
  return `${base}${loc.pathname}${qs ? `?${qs}` : ''}${loc.hash}`
}
