import { Link } from 'react-router-dom'
import { ArrowRight, Support } from '@icons'
import { campaign, links, wiki } from '../config/campaign'
import { roundDay, useServerStates, useTheatreLive, type FrontLine, type ServerRow } from '../live'
import { roundNo } from '../api'
import { StatusTag } from './Bits'
import GlitchFx from '@shared/web/GlitchFx'

/**
 * The front line as a score: objectives held either side of a ruled track,
 * with a marker where the two sides meet.
 */
function FrontScore({ front, loading, blueLabel, redLabel }: {
  front: FrontLine | undefined
  loading: boolean
  blueLabel: string
  redLabel: string
}) {
  const known = !!front && front.total > 0
  const pct = (n: number) => (known ? (n / front.total) * 100 : 0)
  const caption = known
    ? `objectives held${front.neutral ? ` · ${front.neutral} neutral` : ''}`
    : loading ? 'syncing front line…' : 'front line unavailable'
  return (
    <div className="fs" role={known ? 'img' : undefined}
      aria-label={known ? `${blueLabel} ${front.blue}, neutral ${front.neutral}, ${redLabel} ${front.red} objectives` : undefined}>
      <div className="fs-side b">
        <span className="fs-n">{known ? front.blue : '—'}</span>
        <span className="fs-l">{blueLabel}</span>
      </div>
      <div className="fs-mid">
        <div className={`fs-track${loading && !known ? ' is-loading' : ''}`}>
          {known && (
            <>
              <div className="b" style={{ width: `${pct(front.blue)}%` }} />
              <div className="n" style={{ width: `${pct(front.neutral)}%` }} />
              <div className="r" style={{ width: `${pct(front.red)}%` }} />
              <span className="fs-mark" style={{ left: `${pct(front.blue + front.neutral / 2)}%` }} />
            </>
          )}
        </div>
        <span className="fs-cap">{caption}</span>
      </div>
      <div className="fs-side r">
        <span className="fs-n">{known ? front.red : '—'}</span>
        <span className="fs-l">{redLabel}</span>
      </div>
    </div>
  )
}

function LiveCell({ row, index }: { row: ServerRow; index: number }) {
  const t = row.theatre
  const up = row.state === 'live' || row.state === 'standby'
  const { front, frontLoading, airborne } = useTheatreLive(up ? t.instance : undefined)
  const round = up ? t.instance?.active_round : undefined
  const day = round ? roundDay(round.start) : undefined
  const why = row.notices[0]?.title
  const when = round ? `Round ${roundNo(round)}${day ? ` · day ${day}` : ''}`
    : up ? 'Between rounds'
    : why ?? (row.state === 'unknown' ? 'Checking…' : 'No live data')
  return (
    <Link to={`/servers/${t.profile?.slug ?? ''}`} className="live-cell">
      <div className="live-head">
        <span className="live-idx">{String(index + 1).padStart(2, '0')}</span>
        <span className="live-name">{t.label}<ArrowRight size={14} className="live-go" /></span>
        <StatusTag state={row.state} />
      </div>
      <div className="live-meta">
        <span>{when}</span>
        {airborne.known && (
          <span>
            <b>{airborne.total}</b> {airborne.total === 1 ? 'pilot' : 'pilots'} up
            {airborne.total > 0 && <> · <b className="b">{airborne.blue}</b> {t.blueLabel} / <b className="r">{airborne.red}</b> {t.redLabel}</>}
          </span>
        )}
      </div>
      <FrontScore front={front} loading={frontLoading} blueLabel={t.blueLabel} redLabel={t.redLabel} />
    </Link>
  )
}

export default function Hero() {
  const { rows } = useServerStates()
  // The servers the site has a page for; a retired one bfdb still lists stays on the status page.
  const campaigns = rows.filter(r => r.theatre.profile)
  return (
    <section id="top" className="hero theme-locked-dark">
      <GlitchFx />
      <div className="hero-img" role="img" aria-label="Two jets dogfighting low over a burning battlefield at sunset" />
      <div className="hero-scrim" />
      <div className="hero-grid" />
      <div className="hud-corner tl" />
      <div className="hud-corner tr" />

      <div className="wrap hero-body">
        <div className="hero-eyebrow fade-up d1">
          <span>DCS World</span><span className="sep">/</span>
          <span>Persistent PvP</span><span className="sep">/</span>
          <span>24/7</span>
        </div>
        <h1 className="hero-title fade-up d2">
          <span>Vector</span>
          <span className="accent">Strike</span>
        </h1>
        <p className="hero-lede fade-up d3">{campaign.pitch}</p>
        <div className="hero-ctas fade-up d4">
          <a href={links.discord} target="_blank" rel="noopener noreferrer" className="vs-btn">
            <Support size={15} />
            Join the Discord
          </a>
          <a href={links.dashboard} className="vs-btn vs-btn-outline">
            See the war live
            <ArrowRight size={14} />
          </a>
          <a href={wiki('playbooks/first-sortie')} className="text-link" style={{ marginLeft: 4 }}>
            New here? Your first sortie <ArrowRight size={12} />
          </a>
        </div>
      </div>

      <div className="live-band fade-up d5">
        <div className="wrap">
          <div className="live-panel">
            <div className="live-bar">
              <span className="live-title"><span className="live-pip" />Live<span className="live-sub"><span className="sep">/</span>The war right now</span></span>
              <span className="live-links">
                <Link to="/servers" className="text-link">Servers <ArrowRight size={12} /></Link>
                <Link to="/status" className="text-link">Status <ArrowRight size={12} /></Link>
              </span>
            </div>
            <div className="live-strip" style={{ ['--cols' as string]: campaigns.length }}>
              {campaigns.map((r, i) => <LiveCell key={r.theatre.key} row={r} index={i} />)}
            </div>
          </div>
        </div>
      </div>
    </section>
  )
}
