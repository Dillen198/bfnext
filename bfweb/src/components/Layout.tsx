import React from 'react'
import { NavLink, Outlet, useNavigate, useLocation } from 'react-router-dom'
import { useQuery } from '@tanstack/react-query'
import { api, roundNo, type Round, type ServerInstance } from '../api'
import { useRound } from '../context/RoundContext'
import { useAuth } from '../context/AuthContext'
import { campaign } from '../config/campaign'
import { ThemeToggle } from '@shared/web/theme'
import { useInstance } from '../context/InstanceContext'
import { LogoMark } from '@shared/web/LogoMark'
import Backdrop from './Backdrop'
import { useDashLook } from '../lib/look'
import { elsewhere, handOffUrl, onAdminPage } from '../lib/elsewhere'
import StatusBanner from './StatusBanner'
import { useOffline } from '@shared/web/snapshot'
import { ErrorBoundary } from '@shared/web/ErrorBoundary'
import NotificationBell from './NotificationBell'
import { useWireframe } from '../lib/wireframe'
import { getDevUser } from '../lib/devAuth'
import { canSeeBotConsole } from '../lib/botconsole'
import {
  Sitrep,
  Tacmap,
  Objective,
  Briefing,
  ReconIntel,
  Armor,
  Supply,
  CommandCenter,
  Rankings,
  KillFeed,
  Pilot,
  Info,
  Wiki,
  Support,
  Admin,
  Config,
  Shield,
  Server,
  Terminal,
  Comms,
  Crosshair,
  Aircraft,
  PlayCircle,
  type IconComponent,
  LogOut,
  ChevronRight,
  Menu,
  X,
  ChevronsLeft,
  ChevronsRight,
  Lock,
  Rocket,
} from '@icons'

// ── Nav config ────────────────────────────────────────────────────────────────

/** A sidebar entry. `locked` marks one the viewer can see but has not
 *  unlocked -- it still navigates (to the login page, or to the page's own
 *  "why can't I see this" explainer), because an inert nav item that
 *  swallows the click just reads as broken. */
interface NavItem {
  to: string
  icon: IconComponent
  label: string
  /** Set when the entry is gated: why, and where a click should go instead. */
  locked?: { reason: string; go: string }
}

// Operational picture. BRIEFING / RECON INTEL are coalition-locked: they show
// as locked entries until bfdb can resolve the viewer's side (or they're an
// admin), so anonymous visitors can at least see the features exist.
const OPS_NAV: NavItem[] = [
  { to: '/',            icon: Sitrep,          label: 'SITREP'     },
  { to: '/map',         icon: Tacmap,          label: 'TACMAP'     },
  { to: '/objectives',  icon: Objective,       label: 'OBJECTIVES' },
  // Public on purpose: one paper both coalitions read, no fog of war.
  { to: '/news',        icon: Briefing,        label: 'WAR DIARY'  },
  // Public: losses are reported to all; each side's stock is classified by
  // bfdb, not by the menu.
  { to: '/oob',         icon: Aircraft,        label: 'ORDER OF BATTLE' },
  // Public: what each airframe may load under this campaign's era rules.
  { to: '/armory',      icon: Rocket,          label: 'ARMORY'     },
]
const COALITION_NAV: NavItem[] = [
  { to: '/briefing', icon: Briefing,   label: 'BRIEFING'     },
  { to: '/intel',    icon: ReconIntel, label: 'RECON INTEL'  },
  { to: '/hq',       icon: CommandCenter, label: 'THEATRE HQ' },
  { to: '/command',  icon: Armor,      label: 'COMMAND' },
  // What the treasury pays for every order, and the admins' price editor.
  { to: '/prices',   icon: Supply,     label: 'PRICE LIST' },
  // Your side's airfield controllers: frequencies, transcript, live listen.
  { to: '/atc',      icon: Comms,      label: 'ATC RADIO' },
  // The cockpit panel's JTAC tab on its own: a second screen or a phone.
  { to: '/cockpit?tab=jtac', icon: Crosshair, label: 'JTAC CONTROL' },
]
// Stats & people.
const STATS_NAV: NavItem[] = [
  { to: '/leaderboard', icon: Rankings,   label: 'RANKINGS'  },
  { to: '/pilots',      icon: Pilot,      label: 'PILOTS'    },
  { to: '/kills',       icon: KillFeed,   label: 'KILL FEED' },
  { to: '/replay',      icon: PlayCircle, label: 'REPLAY'    },
  { to: '/rounds',      icon: Rankings,   label: 'ROUNDS'    },
  { to: '/squadrons',   icon: Pilot,      label: 'SQUADRONS' },
]
const PROFILE_NAV = (ucid: string): NavItem => ({ to: `/pilots?ucid=${ucid}`, icon: Pilot, label: 'MY PROFILE' })

/** Gate the coalition pages for a viewer who can't open them yet.
 *  Signed out -> the click goes to login. Signed in but with no resolvable
 *  side -> the click goes to the page itself, which renders the
 *  "link your Discord with -linkme" explainer (see RequireCoalition). */
function lockCoalition(items: NavItem[], signedIn: boolean): NavItem[] {
  return items.map(i => ({
    ...i,
    locked: {
      reason: signedIn
        ? 'Locked to your coalition - link your Discord in game with -linkme'
        : 'Sign in with Discord to view',
      go: signedIn ? i.to : '/login',
    },
  }))
}
// Meta / system.
const ABOUT_NAV = { to: '/about', icon: Info, label: 'ABOUT' }
const ADMIN_NAV = { to: '/admin', icon: Admin, label: 'ADMIN' }
const CONFIG_NAV = { to: '/admin/config', icon: Config, label: 'CONFIG' }
const SERVER_OPS_NAV = { to: '/admin/ops', icon: Server, label: 'OPS' }
const BOT_NAV = { to: '/admin/bot', icon: Terminal, label: 'SERVER BOT' }

// ── Helpers ───────────────────────────────────────────────────────────────────

// NavLink's built-in isActive only matches pathname, so PILOTS (/pilots) and
// MY PROFILE (/pilots?ucid=...) -- same route, different query string --
// would both light up together on the pilot profile page. Match search too
// so only one of them is active at a time.
function isNavActive(to: string, pathname: string, search: string, exact: boolean): boolean {
  const [toPath, toQuery] = to.split('?')
  const pathMatches = exact ? pathname === toPath : pathname === toPath || pathname.startsWith(toPath + '/')
  if (!pathMatches) return false
  return toQuery ? search === `?${toQuery}` : search === ''
}

function Sep() { return <div className="topbar-sep" /> }

function pad(n: number) { return String(n).padStart(2, '0') }
function fmtDuration(s: number) {
  return `${pad(Math.floor(s / 3600))}:${pad(Math.floor((s % 3600) / 60))}:${pad(Math.floor(s % 60))}`
}

// ── Clock ─────────────────────────────────────────────────────────────────────

function Clock() {
  const [now, setNow] = React.useState(new Date())
  React.useEffect(() => {
    const t = setInterval(() => setNow(new Date()), 1000)
    return () => clearInterval(t)
  }, [])
  const utc = now.toUTCString()
  return (
    <div style={{ textAlign: 'right', lineHeight: 1.2 }}>
      <div className="font-mono-vs tabular-nums" style={{ fontSize: '0.95rem', fontWeight: 700, color: 'var(--text)', letterSpacing: '0.05em' }}>
        {utc.slice(17, 25)} <span style={{ color: 'var(--accent)', fontSize: '0.62rem', letterSpacing: '0.1em' }}>Z</span>
      </div>
      <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.06em' }}>
        {utc.slice(5, 16)}
      </div>
    </div>
  )
}

function SessionTimer({ start }: { start: string }) {
  const [elapsed, setElapsed] = React.useState(0)
  React.useEffect(() => {
    const startMs = new Date(start).getTime()
    const tick = () => setElapsed(Math.max(0, Math.floor((Date.now() - startMs) / 1000)))
    tick(); const t = setInterval(tick, 1000); return () => clearInterval(t)
  }, [start])
  return (
    <div style={{ textAlign: 'right', lineHeight: 1.2 }}>
      <div className="font-mono-vs tabular-nums" style={{ fontSize: '0.9rem', fontWeight: 700, color: 'var(--text-muted)', letterSpacing: '0.05em' }}>
        {fmtDuration(elapsed)}
      </div>
      <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.08em', textTransform: 'uppercase' }}>Mission</div>
    </div>
  )
}

function RestartCountdown({ restartAt }: { restartAt: string }) {
  const [remaining, setRemaining] = React.useState(0)
  React.useEffect(() => {
    const endMs = new Date(restartAt).getTime()
    const tick = () => setRemaining(Math.max(0, Math.floor((endMs - Date.now()) / 1000)))
    tick(); const t = setInterval(tick, 1000); return () => clearInterval(t)
  }, [restartAt])
  const urgent = remaining < 1800
  return (
    <div style={{ textAlign: 'right', lineHeight: 1.2 }}>
      <div className="font-mono-vs tabular-nums" style={{ fontSize: '0.85rem', fontWeight: 700, color: urgent ? '#fbbf24' : 'var(--text-dim)', letterSpacing: '0.05em' }}>
        {fmtDuration(remaining)}
      </div>
      <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.08em', textTransform: 'uppercase' }}>Restart</div>
    </div>
  )
}


// ── Discord icon ──────────────────────────────────────────────────────────────

function DiscordIcon({ size = 11 }: { size?: number }) {
  return (
    <svg width={size} height={size} viewBox="0 0 24 24" fill="currentColor">
      <path d="M20.317 4.37a19.791 19.791 0 0 0-4.885-1.515.074.074 0 0 0-.079.037c-.21.375-.444.864-.608 1.25a18.27 18.27 0 0 0-5.487 0 12.64 12.64 0 0 0-.617-1.25.077.077 0 0 0-.079-.037A19.736 19.736 0 0 0 3.677 4.37a.07.07 0 0 0-.032.027C.533 9.046-.32 13.58.099 18.057a.082.082 0 0 0 .031.057 19.9 19.9 0 0 0 5.993 3.03.078.078 0 0 0 .084-.028 14.09 14.09 0 0 0 1.226-1.994.076.076 0 0 0-.041-.106 13.107 13.107 0 0 1-1.872-.892.077.077 0 0 1-.008-.128 10.2 10.2 0 0 0 .372-.292.074.074 0 0 1 .077-.01c3.928 1.793 8.18 1.793 12.062 0a.074.074 0 0 1 .078.01c.12.098.246.198.373.292a.077.077 0 0 1-.006.127 12.299 12.299 0 0 1-1.873.892.077.077 0 0 0-.041.107c.36.698.772 1.362 1.225 1.993a.076.076 0 0 0 .084.028 19.839 19.839 0 0 0 6.002-3.03.077.077 0 0 0 .032-.054c.5-5.177-.838-9.674-3.549-13.66a.061.061 0 0 0-.031-.03z"/>
    </svg>
  )
}

/* A round's `scenario` is the sortie name of the .miz the campaign was
   STARTED under -- frozen at that moment, so a server that began life on
   `campaign.miz` still reads "campaign" months later under a differently
   named mission. That is fine as a history label, where it sits next to
   dates and distinguishes one past round from another, but it is noise for
   the live round in multi-server mode: the <optgroup> above it already
   names the server and its campaign. `named` drops it there. */
function roundLabel(r: Round, named = true) {
  const n = roundNo(r)
  // An admin's name for the round is always worth showing; the scenario is not.
  const title = r.name || r.scenario
  if (r.active) return named || r.name ? `${title} · Round ${n} — Active` : `Round ${n} — Active`
  const start = new Date(r.start).toLocaleDateString([], { month: 'short', day: 'numeric' })
  const end   = r.end ? new Date(r.end).toLocaleDateString([], { month: 'short', day: 'numeric' }) : '?'
  return `Round ${n} · ${title} · ${start}–${end}`
}

/* Campaign selector. With one DCS server this is the round picker it has
   always been; with several it groups by server, so choosing a campaign
   also switches which server the whole dashboard is showing.

   Rendered in two places -- the topbar on desktop and the nav drawer on
   mobile, where the topbar has no room for it. CSS shows exactly one. */
function CampaignSelect({
  value, onChange, multi, currentId, activeRound, pastRounds, groups, style,
}: {
  value: string
  onChange: (value: string) => void
  multi: boolean
  currentId: string
  activeRound?: Round
  pastRounds: Round[]
  groups: { instance: ServerInstance; rounds: Round[] }[]
  style?: React.CSSProperties
}) {
  return (
    <select
      value={value}
      onChange={e => onChange(e.target.value)}
      className="vs-input"
      title={multi ? 'Server and campaign' : 'Campaign'}
      style={{ fontSize: '0.68rem', padding: '4px 8px', height: 28, cursor: 'pointer', ...style }}
    >
      {/* Single server: same "<instance>|<round>" encoding as the
          grouped case, so `selectorValue` matches an option and the
          select shows the right thing when a past round is chosen. */}
      {!multi && <>
        {activeRound  && <option value={`${currentId}|`}>{roundLabel(activeRound)}</option>}
        {!activeRound && <option value={`${currentId}|`}>Latest Round</option>}
        {pastRounds.map(r => <option key={r.id} value={`${currentId}|${r.id}`}>{roundLabel(r)}</option>)}
      </>}
      {multi && groups.map(({ instance, rounds: rs }) => {
        const live = rs.find(r => r.active)
        const past = rs.filter(r => !r.active)
        return (
          <optgroup
            key={instance.id}
            label={`${instance.label}${instance.public === false ? ' [test]' : ''}`}
          >
            <option value={`${instance.id}|`}>
              {live ? roundLabel(live, false) : 'Latest Round'}
            </option>
            {past.map(r => (
              <option key={r.id} value={`${instance.id}|${r.id}`}>{roundLabel(r)}</option>
            ))}
          </optgroup>
        )
      })}
    </select>
  )
}

// ── Main Layout ───────────────────────────────────────────────────────────────

export default function Layout() {
  const { user, logout } = useAuth()
  // The selected server's flags behind the top bar, on every page.
  // A carrier under way along the top bar, starting just past the clocks
  // (which end about 530px in): on a wide screen that is open bar; on a
  // narrow one it passes behind the counters, soft enough to read over.
  const topbarArt = useWireframe('carrier', { base: 'var(--bg-chrome)', strength: 'faint', position: 'left 540px center', size: 'auto 96%', fade: 'none' })
  const navigate = useNavigate()
  const location = useLocation()
  const [sidebarOpen, setSidebarOpen] = React.useState(false)
  const [sidebarCollapsed, setSidebarCollapsed] = React.useState(() => {
    try { return localStorage.getItem('vs_sidebar_collapsed') === '1' } catch { return false }
  })
  React.useEffect(() => {
    try { localStorage.setItem('vs_sidebar_collapsed', sidebarCollapsed ? '1' : '0') } catch { /* quota */ }
  }, [sidebarCollapsed])

  const { data: stats }       = useQuery({ queryKey: ['stats'],      queryFn: api.stats,      refetchInterval: 30_000 })
  // With several DCS servers behind one bfdb, the campaign selector lists
  // every server's campaigns (grouped by server) rather than only the selected
  // server's -- picking one switches server and campaign together, which is
  // what "go and look at that campaign" actually means.
  const { instances, selected: selectedInstance, current, multi, select } = useInstance()
  const { data: rounds = [] } = useQuery({
    // Its own key: this list spans every server and survives a switch
    // (InstanceContext), where the pages' ['rounds'] are one server's.
    queryKey: ['rounds-all', multi],
    queryFn: () => api.rounds(multi),
    refetchInterval: 60_000,
  })

  const { selectedRound, setSelectedRound } = useRound()

  const isDevUser   = !!getDevUser()

  // Three states, not two. `stats.active_round` only says a round row exists
  // in sled -- it survives the DCS server crashing, which is exactly when the
  // old badge kept cheerfully pulsing LIVE. /api/health probes the engine.
  const { data: health } = useQuery({
    queryKey: ['health'],
    queryFn: api.health,
    refetchInterval: 30_000,
    retry: false,
  })
  // bfdb down: whatever `stats` says came from the snapshot, not the server.
  const { offline: bfdbDown } = useOffline()
  const liveState: 'live' | 'engine-down' | 'offline' =
    bfdbDown ? 'offline'
      : health?.engine.reachable ? 'live'
      : health ? (health.active_round ? 'engine-down' : 'offline')
        : (stats?.active_round ? 'live' : 'offline')
  // `rounds` spans every server in multi-instance mode, so anything that
  // describes "this server's campaign" has to be filtered to it first.
  const instanceOf  = (r: { instance?: string }) => r.instance ?? current?.id
  const ownRounds   = multi ? rounds.filter(r => instanceOf(r) === current?.id) : rounds
  const activeRound = ownRounds.find(r => r.active)
  const pastRounds  = ownRounds.filter(r => !r.active)

  // Option values encode both halves: "<instance>|<roundId>", with an empty
  // round meaning "whatever is live on that server right now".
  const selectorValue = `${selectedInstance ?? current?.id ?? ''}|${selectedRound ?? ''}`

  function onSelectCampaign(value: string) {
    const [inst, round] = value.split('|')
    // A campaign with a dashboard of its own opens there, on the same page
    // (lib/elsewhere); the admin pages look at every server here.
    const away = elsewhere(inst)
    if (away && !onAdminPage(location.pathname)) {
      window.location.assign(handOffUrl(away, location))
      return
    }
    if (inst && inst !== current?.id) select(inst)
    setSelectedRound(round === '' ? undefined : Number(round))
  }

  // One <optgroup> per server, in configured order, each listing that
  // server's live campaign first and then its history.
  const groups = (multi ? instances : []).map(i => ({
    instance: i,
    rounds: rounds.filter(r => instanceOf(r) === i.id),
  }))

  // Grouped by purpose: operational picture, then stats/people, then
  // meta/system. Empty groups (e.g. no coalition, not admin) are dropped so
  // no stray dividers show.
  //
  // Gated entries fall into two classes, and they are treated differently on
  // purpose. Coalition pages and MY PROFILE are things any visitor could
  // plausibly unlock, so they show as locked entries -- that's how anyone
  // finds out they exist, and the lock doubles as the prompt to sign in.
  // ADMIN / CONFIG stay hidden: advertising an admin surface to anonymous
  // visitors only invites probing and is noise for everyone who'll never
  // use it. (bfdb enforces both server-side regardless of what's rendered.)
  const hasCoalition = !!(user?.side || user?.is_admin)
  const navGroups: NavItem[][] = [
    [
      ...OPS_NAV,
      ...(hasCoalition ? COALITION_NAV : lockCoalition(COALITION_NAV, !!user)),
    ],
    [
      ...STATS_NAV,
      ...(user?.ucid
        ? [PROFILE_NAV(user.ucid)]
        : [{
            to: '/pilots', icon: Pilot, label: 'MY PROFILE',
            locked: user
              ? { reason: 'No DCS account linked - run -linkme in game chat', go: '/pilots' }
              : { reason: 'Sign in with Discord to view your own record', go: '/login' },
          } satisfies NavItem]),
    ],
    [
      ABOUT_NAV,
      ...(user?.is_admin ? [ADMIN_NAV, CONFIG_NAV, SERVER_OPS_NAV] : []),
      // ops and moderation roles get the bot console too: the plugin
      // checks each action against the role it needs
      ...(canSeeBotConsole(user) ? [BOT_NAV] : []),
    ],
  ].filter(g => g.length > 0)

  // The campaign's own look: Levant Ablaze's desert, or Germany '91's Iron Curtain when that is the server (lib/look).
  const dashLook = useDashLook()
  const look = dashLook.profile

  const hasCampaignSelect = rounds.length > 0 || multi
  const campaignProps = {
    value: selectorValue,
    onChange: onSelectCampaign,
    multi,
    currentId: current?.id ?? '',
    activeRound,
    pastRounds,
    groups,
  }


  return (
    <div className={dashLook.className || undefined} style={{ ...dashLook.style, display: 'contents' }}>
      <Backdrop />
    <div className="vs-shell" style={{ display: 'flex', flexDirection: 'column', height: '100dvh', overflow: 'hidden' }}>

      {/* ══════════════════════════════════════════════════════════
          TOP BAR
          ══════════════════════════════════════════════════════════ */}
      <header className="topbar" style={look ? undefined : topbarArt}>

        {/* Mobile nav toggle */}
        <button
          className="mobile-menu-btn"
          onClick={() => setSidebarOpen(v => !v)}
          aria-label={sidebarOpen ? 'Close navigation' : 'Open navigation'}
          style={{ marginRight: 12 }}
        >
          {sidebarOpen ? <X size={16} /> : <Menu size={16} />}
        </button>

        {/* Brand */}
        <div className="topbar-brand" style={{ gap: 10, flexShrink: 0, paddingRight: 16 }}>
          {campaign.logoUrl ? (
            <img src={campaign.logoUrl} alt={campaign.shortName}
              style={{ width: 28, height: 28, objectFit: 'contain', borderRadius: 4, flexShrink: 0 }} />
          ) : (
            <LogoMark size={46} alt={campaign.name} />
          )}
          <div>
            <div className="topbar-brandname" style={{ fontFamily: 'var(--font-display)', fontSize: '0.9rem', letterSpacing: '0.2em', color: 'var(--text)', lineHeight: 1 }}>
              {campaign.name}
            </div>
            <div style={{ marginTop: 2 }}>
              {liveState === 'live' ? (
                <span className="vs-badge vs-badge-live">
                  <span style={{ width: 5, height: 5, borderRadius: '50%', background: '#4ade80', display: 'inline-block' }} className="vs-pulse" />
                  LIVE
                </span>
              ) : liveState === 'engine-down' ? (
                <span
                  className="vs-badge vs-badge-degraded"
                  title={health?.engine.error ?? 'The campaign round is open but the DCS server is not answering.'}
                >
                  <span style={{ width: 5, height: 5, borderRadius: '50%', background: '#fbbf24', display: 'inline-block' }} className="vs-pulse" />
                  NO ENGINE
                </span>
              ) : (
                <span className="vs-badge vs-badge-offline">OFFLINE</span>
              )}
            </div>
          </div>
        </div>

        {/* Secondary readouts -- collapse on mobile, there's no room and
            none of these are essential to have visible at all times */}
        <div className="topbar-secondary">
          <Sep />
          <div style={{ padding: '0 4px' }}><Clock /></div>

          {stats?.active_round && (
            <><Sep /><div style={{ padding: '0 4px' }}><SessionTimer start={stats.active_round.start} /></div></>
          )}
          {stats?.restart_at && (
            <><Sep /><div style={{ padding: '0 4px' }}><RestartCountdown restartAt={stats.restart_at} /></div></>
          )}
        </div>

        {/* Spacer */}
        <div style={{ flex: 1 }} />

        {/* Online pilots */}
        {stats && (
          <div style={{ display: 'flex', alignItems: 'center', gap: 8, flexShrink: 0 }}>
            <div style={{ display: 'flex', alignItems: 'center', gap: 4 }}>
              <span style={{ width: 7, height: 7, borderRadius: '50%', background: campaign.blueColor, display: 'inline-block' }} />
              <span className="font-mono-vs" style={{ fontSize: '0.8rem', color: campaign.blueColor, fontWeight: 700 }}>{stats.blue_online}</span>
            </div>
            <div style={{ display: 'flex', alignItems: 'center', gap: 4 }}>
              <span style={{ width: 7, height: 7, borderRadius: '50%', background: campaign.redColor, display: 'inline-block' }} />
              <span className="font-mono-vs" style={{ fontSize: '0.8rem', color: campaign.redColor, fontWeight: 700 }}>{stats.red_online}</span>
            </div>
          </div>
        )}

        {/* Campaign selector -- topbar copy (mobile gets the drawer copy) */}
        {hasCampaignSelect && (
          <div className="topbar-campaign">
            <Sep />
            <CampaignSelect
              {...campaignProps}
              style={{ maxWidth: multi ? 260 : 180 }}
            />
          </div>
        )}

        {/* Server IP */}
        {campaign.serverIp && (
          <div className="topbar-secondary">
            <Sep />
            <div style={{ display: 'flex', alignItems: 'center', gap: 5, flexShrink: 0 }}>
              <Server size={11} style={{ color: 'var(--text-dim)' }} />
              <span className="font-mono-vs" style={{ fontSize: '0.68rem', color: 'var(--text-dim)' }}>
                {campaign.serverIp}
              </span>
            </div>
          </div>
        )}

        {/* Notifications: round results, notices, maintenance. On every
            screen size -- it is where all of it went instead of banners. */}
        <Sep />
        <NotificationBell />

        {/* Theme toggle -- topbar copy (mobile gets the drawer copy) */}
        <div className="topbar-theme">
          <Sep />
          <ThemeToggle className="vs-touch-target" style={{ marginRight: 4 }} />
          <Sep />
        </div>

        {/* User */}
        {user ? (
          <div className="topbar-user" style={{ display: 'flex', alignItems: 'center', gap: 8, flexShrink: 0 }}>
            {user.avatar ? (
              <img
                src={`https://cdn.discordapp.com/avatars/${user.discord_id}/${user.avatar}.webp?size=32`}
                alt=""
                style={{ width: 28, height: 28, borderRadius: '50%', flexShrink: 0, border: '2px solid var(--border-light)' }}
              />
            ) : (
              <div style={{ width: 28, height: 28, borderRadius: '50%', background: 'var(--accent)', display: 'flex', alignItems: 'center', justifyContent: 'center', fontSize: '0.7rem', fontWeight: 700, color: '#000', flexShrink: 0 }}>
                {user.username[0]?.toUpperCase()}
              </div>
            )}
            <div className="topbar-user-meta" style={{ lineHeight: 1.2 }}>
              <div style={{ fontSize: '0.75rem', color: 'var(--text)', fontWeight: 600, maxWidth: 100, overflow: 'hidden', textOverflow: 'ellipsis', whiteSpace: 'nowrap' }}>
                {user.username}
              </div>
              {user.is_admin && (
                <div style={{ display: 'flex', alignItems: 'center', gap: 3, marginTop: 1 }}>
                  <Shield size={9} style={{ color: '#fbbf24' }} />
                  <span style={{ fontSize: '0.625rem', color: '#fbbf24', letterSpacing: '0.1em' }}>ADMIN</span>
                </div>
              )}
              {/* Never let a faked identity pass for a real one. */}
              {import.meta.env.DEV && isDevUser && (
                <div style={{ fontSize: '0.625rem', color: 'var(--yellow)', letterSpacing: '0.12em', marginTop: 1 }}>
                  DEV SESSION
                </div>
              )}
            </div>
            <button onClick={logout} title="Logout" aria-label="Log out" className="vs-touch-target"
              style={{ display: 'flex', alignItems: 'center', background: 'none', border: 'none', cursor: 'pointer', color: 'var(--text-dim)', padding: 0 }}>
              <LogOut size={14} />
            </button>
          </div>
        ) : (
          <button
            onClick={() => navigate('/login')}
            className="topbar-login"
            style={{
              display: 'flex', alignItems: 'center', gap: 6, flexShrink: 0,
              fontSize: '0.72rem', fontWeight: 600, color: '#7289DA',
              background: 'rgba(114,137,218,0.08)',
              border: '1px solid rgba(114,137,218,0.25)', cursor: 'pointer',
              padding: '5px 12px', borderRadius: 5, letterSpacing: '0.06em', whiteSpace: 'nowrap',
            }}
          >
            <DiscordIcon size={11} /> <span className="topbar-login-text">Login</span>
          </button>
        )}
      </header>


      {/* ══════════════════════════════════════════════════════════
          BODY
          ══════════════════════════════════════════════════════════ */}
      <div style={{ display: 'flex', flex: 1, overflow: 'hidden' }}>

        {/* Backdrop -- closes the drawer on mobile when tapped outside it */}
        <div
          className={`sidebar-backdrop${sidebarOpen ? ' open' : ''}`}
          role="presentation"
          onClick={() => setSidebarOpen(false)}
        />

        {/* SIDEBAR */}
        <aside className={`sidebar${sidebarOpen ? ' open' : ''}${sidebarCollapsed ? ' collapsed' : ''}`}>

          {/* Mobile-only: the topbar can't fit these at phone widths, so the
              campaign picker and theme toggle live at the top of the drawer
              instead of being pushed off the right edge of the header. */}
          <div className="drawer-controls">
            {hasCampaignSelect && <CampaignSelect
                {...campaignProps}
                style={{ flex: 1, minWidth: 0, height: 32 }}
              />}
            <ThemeToggle className="vs-touch-target" style={{ width: 32, height: 32 }} />
          </div>

          {/* Nav section */}
          <div className="nav-group-label">Navigation</div>
          <nav className="sidebar-nav">
            {navGroups.map((group, gi) => (
              <React.Fragment key={gi}>
                {gi > 0 && <div className="nav-divider" />}
                {group.map(({ to, icon: Icon, label, locked }) => (
                  <NavLink
                    key={label}
                    to={locked ? locked.go : to}
                    end={to === '/' || to === '/admin'}
                    onClick={() => setSidebarOpen(false)}
                    aria-disabled={locked ? true : undefined}
                    className={() => [
                      'nav-item',
                      locked ? 'locked' : '',
                      // A locked entry never highlights: it points somewhere
                      // else (login / the explainer), so matching its own
                      // route would light up the wrong row.
                      !locked && isNavActive(to, location.pathname, location.search, to === '/' || to === '/admin') ? 'active' : '',
                    ].filter(Boolean).join(' ')}
                    title={locked ? `${label} - ${locked.reason}` : sidebarCollapsed ? label : undefined}
                  >
                    <Icon size={16} style={{ flexShrink: 0 }} />
                    <span>{label}</span>
                    {locked && !sidebarCollapsed && (
                      <span style={{ marginLeft: 'auto', display: 'inline-flex', opacity: 0.55 }}>
                        <Lock size={12} />
                      </span>
                    )}
                    {!locked && to === '/kills' && !sidebarCollapsed && (
                      <span style={{ marginLeft: 'auto', opacity: 0.4 }}><ChevronRight size={12} /></span>
                    )}
                  </NavLink>
                ))}
              </React.Fragment>
            ))}
          </nav>

          {/* Wiki link */}
          {campaign.wikiUrl && (
            <div style={{ padding: '8px 10px', borderTop: '1px solid var(--border)' }}>
              <a
                href={campaign.wikiUrl}
                target="_blank"
                rel="noreferrer"
                className="nav-item"
                title={sidebarCollapsed ? 'Wiki' : undefined}
                style={{ borderRadius: 5, height: 36 }}
              >
                <Wiki size={14} style={{ flexShrink: 0 }} />
                <span>WIKI</span>
              </a>
            </div>
          )}

          {/* Donation link */}
          {campaign.donationUrl && (
            <div style={{ padding: '8px 10px', borderTop: '1px solid var(--border)' }}>
              <a
                href={campaign.donationUrl}
                target="_blank"
                rel="noreferrer"
                className="nav-item"
                title={sidebarCollapsed ? 'Support' : undefined}
                style={{ color: '#fb923c', borderRadius: 5, height: 36 }}
              >
                <Support size={14} style={{ flexShrink: 0 }} />
                <span>SUPPORT</span>
              </a>
            </div>
          )}

          {/* Footer */}
          <div style={{ padding: '8px 16px', borderTop: '1px solid var(--border)', display: 'flex', alignItems: 'center', gap: 6 }}>
            <Comms size={10} style={{ color: 'var(--accent)', opacity: 0.5 }} />
            <span className="sidebar-footer-text" style={{ fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.08em' }}>POWERED BY FOWL ENGINE</span>
            <Aircraft size={9} style={{ color: 'var(--text-dim)', opacity: 0.4, marginLeft: 'auto' }} />
          </div>

          {/* Collapse toggle (desktop only) */}
          <button
            className="sidebar-collapse-btn"
            onClick={() => setSidebarCollapsed(v => !v)}
            title={sidebarCollapsed ? 'Expand navigation' : 'Collapse navigation'}
          >
            {sidebarCollapsed ? <ChevronsRight size={14} /> : <><ChevronsLeft size={14} /><span style={{ fontSize: '0.625rem', letterSpacing: '0.1em' }}>COLLAPSE</span></>}
          </button>
        </aside>

        {/* MAIN */}
        <main className="vs-main" style={{ flex: 1, overflow: 'hidden', display: 'flex', flexDirection: 'column', minWidth: 0 }}>
          <StatusBanner />
          {/* A crashed page keeps the navigation; moving to another page resets it. */}
          <ErrorBoundary key={location.pathname}>
            <Outlet />
          </ErrorBoundary>
        </main>

      </div>
    </div>
    </div>
  )
}
