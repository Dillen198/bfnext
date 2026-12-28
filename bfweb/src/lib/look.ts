import { useMemo, type CSSProperties } from 'react'
import { THEME_CLASS, type ServerProfile } from '@shared/servers/profiles'
import { FONTS, useFonts } from '@shared/servers/fonts'
import { useInstance } from '../context/InstanceContext'
import { lookProfile } from './elsewhere'
import '@shared/servers/themes.css'
import '../components/dash-themes.css'
import '../components/levant.css'
import '../components/levant-motion.css'
import '../components/dash-curtain.css'

export { MODERN } from './elsewhere'

export interface DashLook {
  /** The profile whose look the dashboard wears, if any. */
  profile?: ServerProfile
  /**
   * Classes for the wrapper that carries the palette: `lv-look` for the
   * layout and parts the campaign look is built from (levant.css and
   * friends), then the look's own class. Empty for the plain look.
   */
  className: string
  /** True when the dashboard is looking at that campaign itself, not merely wearing its look. */
  onCampaign: boolean
  /**
   * For the same wrapper: `--campaign-art` when the server has masthead art
   * of its own (`art` in its bfdb instance config, else its profile's, as
   * Germany '91's face-off), which the look's bands, hero and login draw
   * instead of the theme's own.
   */
  style?: CSSProperties
  /**
   * What the masthead picture shows, for its alt text: only the desert's own
   * battle art is a picture worth describing. A server's own `art` and the
   * other looks' drawn scenes are decoration (undefined: aria-hidden).
   */
  mastheadLabel?: string
}

/** The desert's masthead art (/media/hero.jpg), described. */
const DESERT_ART_LABEL = 'Two jets fighting low over a burning battlefield at dusk'

/** A URL bfdb vetted (InstanceCfg::art) as a CSS url(); anything else, none. */
function cssUrl(url: string | null | undefined): string | undefined {
  const u = url?.trim()
  if (!u || !/^(\/|https?:\/\/)/.test(u) || /["'()\\\s]/.test(u)) return undefined
  return `url("${u}")`
}

/**
 * The look for the server being looked at: a campaign whose dashboard this
 * is wears its own (Levant Ablaze the desert, Germany '91 the Iron
 * Curtain), from its bfdb config's theme, brand_name and art if it sets
 * them, else from its profile (lib/elsewhere lookProfile); any other server
 * here wears the modern campaign's.
 *
 * It is right from the first paint, not once /api/instances answers: the
 * chosen id (a ?instance= link, a remembered pick) is known before the list
 * is, and with none the dashboard opens as the modern campaign. Before, it
 * opened olive-drab and changed clothes a second later, and stayed olive
 * whenever bfdb was down. Only a campaign with a dashboard of its own (Red
 * Storm, which an admin can still look at here, on the admin pages) gets the
 * plain look, so its numbers are never dressed as another campaign's.
 */
export function useDashLook(): DashLook {
  const { current, selected } = useInstance()
  const id = current?.id ?? selected
  const theme = current?.theme, brand = current?.brand_name, label = current?.label, rawArt = current?.art
  const sortie = current?.sortie ?? current?.active_round?.scenario
  const profile = useMemo(
    () => lookProfile(id, { theme, brand_name: brand, label, sortie }),
    [id, theme, brand, label, sortie],
  )
  useFonts(profile && FONTS[profile.theme])
  const ownArt = !rawArt?.trim() && !!profile?.art
  const art = profile ? cssUrl(rawArt?.trim() || profile.art) : undefined
  // `art-own`: the campaign's own picture, drawn in its look already, which
  // the look shows as it is instead of draining it like a server's art.
  const artClass = art ? (ownArt ? ' has-art art-own' : ' has-art') : ''
  return {
    profile,
    className: profile ? `dash-themed lv-look ${THEME_CLASS[profile.theme]}${artClass}` : '',
    onCampaign: !!profile && (!id || id === profile.instanceId),
    style: art ? ({ '--campaign-art': art } as CSSProperties) : undefined,
    mastheadLabel: profile?.theme === 'desert' && !art ? DESERT_ART_LABEL : undefined,
  }
}
