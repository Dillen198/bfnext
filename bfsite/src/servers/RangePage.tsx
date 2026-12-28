import { useState, type ReactNode } from 'react'
import { ArrowRight, ExternalLink } from '@icons'
import type { ServerProfile } from '../config/servers'
import { links, wiki } from '../config/campaign'
import { BrowserName, NoticeBox } from '../components/Bits'
import { COMPLEX, DECKS, INTRO, MARKINGS, RULES, TANKERS, TRAINER } from '@shared/servers/range'
import ServerTiles from './ServerTiles'
import RangeChart from './RangeChart'
import '@shared/servers/themes.css'
import { FONTS, useFonts } from '@shared/servers/fonts'
import { useServerLive } from './useServerLive'
import './range.css'

const TOC = [
  ['complex', 'The complex'],
  ['chart', 'Range chart'],
  ['tankers', 'Tankers & decks'],
  ['graded', 'What is graded'],
  ['fly', 'Fly'],
] as const

/** The tanker tracks as the chart names them. */
const TRACK_SECTOR: Record<string, string> = {
  'AR RIO': 'ar-rio', 'AR MIRAGE': 'ar-mirage', 'AR LUXOR': 'ar-luxor', 'AR SHELL': 'ar-shell', Recovery: 'oparea',
}

/** The frequencies a sortie needs, as a kneeboard card. From the range briefing and layout. */
const COMMS: { who: string; what: string; where?: string }[] = [
  { who: 'AWACS', what: 'Overlord 1 · 251.5', where: 'HZ-1 Saipan' },
  { who: 'JTAC', what: 'Axeman · 133.0 AM · laser 1688', where: 'TN-1 Tinian' },
  { who: 'CVN-72', what: 'TACAN 72X · ICLS 11 · Link-4 336.0' },
  { who: 'LHA-1', what: 'TACAN 71X' },
  { who: 'Recovery', what: 'A-6E · 63Y · 261.0' },
  { who: 'Frigates', what: 'FFG-7 41X · DDG 42X', where: 'FD-1 Apra' },
  { who: 'CSAR', what: 'Beacon 350 kHz', where: 'CS-1 South Guam' },
]

/** Small line drawings in the chart's ink, one per graded drill. */
const ICON: Record<string, ReactNode> = {
  bomb: <><circle cx="12" cy="12" r="9" /><circle cx="12" cy="12" r="5" /><circle cx="12" cy="12" r="1.2" /></>,
  carrier: <><path d="M3 15 L17 15 L21 9 L7 9 Z" /><path d="M9 11.2 L15 11.2 M8.4 12.8 L14.4 12.8" /></>,
  runway: <><path d="M8 3 L6 21 M16 3 L18 21" /><path d="M12 5 V8 M12 11 V14 M12 17 V20" /></>,
  aar: <><circle cx="15" cy="15" r="5" /><path d="M15 10 V20 M10 15 H20 M3 3 L11.5 11.5" /></>,
  missile: <><path d="M4 20 L15 9 L18 6 L20 4 L18 8 L15 11 Z" /><path d="M7 14 L4 13 M10 17 L11 20" /></>,
  sead: <><path d="M5 19 L12 12" /><path d="M6 8 A8 8 0 0 0 16 18 Z" /><path d="M16 4 A6 6 0 0 1 20 8 M15 7 A3 3 0 0 1 17 9" /></>,
  cas: <><path d="M12 2 V7 M12 17 V22 M2 12 H7 M17 12 H22" /><path d="M12 8 L16 12 L12 16 L8 12 Z" /></>,
  helo: <><circle cx="12" cy="12" r="9" /><path d="M8.5 7.5 V16.5 M15.5 7.5 V16.5 M8.5 12 H15.5" /></>,
  low: <><path d="M3 19 C8 19 8 13 12 13 C16 13 16 7 21 7" strokeDasharray="2 2" /><path d="M6 15 V21 M12 9 V15 M18 4 V10" /></>,
  ship: <><path d="M2 15 L22 15 L19 19 L5 19 Z" /><path d="M8 15 V11 H14 V15 M11 11 V6" /></>,
  hot: <><path d="M12 3 L14 9 L20 9 L15 13 L17 20 L12 16 L7 20 L9 13 L4 9 L10 9 Z" /></>,
  ew: <><path d="M13 2 L5 13 H11 L10 22 L19 10 H13 Z" /></>,
}

/** What the range scores, from the engine's own modules (bfrange/src). */
const GRADED: { icon: string; title: string; what: string }[] = [
  { icon: 'bomb', title: 'Bombs and strafe', what: 'Bomb circles, the strafe pit, target arrays, convoys, coordinate and laser targets. Every impact near a station is scored.' },
  { icon: 'carrier', title: 'Carrier passes', what: 'Every pass graded: the Supercarrier LSO when it calls one, otherwise the range’s groove tracker on glideslope, lineup, AoA and groove time.' },
  { icon: 'runway', title: 'Every landing', what: 'Touchdown against the aim point and centreline, sink rate, and the approach against a 3° glideslope. Touch-and-goes count.' },
  { icon: 'aar', title: 'Air refuelling', what: 'Time in trail and in contact behind the tanker, and how steady you held it.' },
  { icon: 'missile', title: 'Missile defence', what: 'The trainer removes any missile that would have killed you and scores the shot. One that never got close, you defeated. Guns are real.' },
  { icon: 'sead', title: 'SEAD', what: 'S-1 Rota is a networked IADS: radars dark until it sees you, sites that shut down for ARMs. Every emitter and launcher you kill is scored.' },
  { icon: 'cas', title: 'CAS with a JTAC', what: 'Ask Axeman for work: time from the nine-line, miss distance, the right target, and danger close.' },
  { icon: 'helo', title: 'Helicopters', what: 'Precision, confined and pinnacle landings, sling loads and troop drops, and CSAR survivors found by beacon and smoke.' },
  { icon: 'low', title: 'Low level', what: 'LL-1 round Guam’s coast: gates made, time under the ceiling, how low you got, and how close to the planned time.' },
  { icon: 'ship', title: 'Anti-ship', what: 'SINKEX hulks and an escorted convoy. Every weapon fired at a ship is scored.' },
  { icon: 'hot', title: 'Hot zone', what: 'HZ-1 Saipan fights back with red CAP and defences. Each trip in: time inside, kills, shots taken, and whether you came home.' },
  { icon: 'ew', title: 'GPS jamming', what: 'EW-1 on Tinian: every bomb released inside the jammer is marked GPS denied. Kill the jammer and the sky clears.' },
]

export default function RangePage({ profile }: { profile: ServerProfile }) {
  useFonts(FONTS.chart)
  const live = useServerLive(profile)
  const [sector, setSector] = useState<string | null>(null)
  const showOnChart = (id: string) => {
    setSector(id)
    document.getElementById('chart')?.scrollIntoView({ behavior: 'smooth', block: 'start' })
  }
  return (
    <div className="srv srv-range">
      <header className="rg-hero">
        <div className="rg-hero-img" role="img" aria-label="A carrier group under way in heavy seas, a Hornet launching off the bow" />
        <div className="rg-hero-scrim" />
        <div className="wrap rg-hero-body">
          <div className="rg-eyebrow">VS · Range control · 13°N 145°E</div>
          <h1 className="rg-title">Training Range<span>Mariana Islands</span></h1>
          <p className="rg-lede">{INTRO}</p>
          <div className="rg-chips">
            <span>No campaign</span><span>No lives</span><span>No points</span><span>Every slot open</span><span>Everything graded</span>
          </div>
          <div className="rg-ctas">
            <a className="rg-btn" href={profile.site.url}>{profile.site.label} <ArrowRight size={14} /></a>
            <a className="rg-btn ghost" href="#fly">How to join</a>
          </div>
        </div>
        <nav className="wrap rg-toc" aria-label="On this page">
          {TOC.map(([id, label]) => <a key={id} href={`#${id}`}>{label}</a>)}
        </nav>
      </header>

      {live.notices.some(n => n.level !== 'info') && (
        <div className="wrap rg-notices">{live.notices.filter(n => n.level !== 'info').map(n => <NoticeBox key={n.id} notice={n} />)}</div>
      )}

      <section id="complex" className="rg-section">
        <div className="wrap rg-complex">
          <div>
            <h2 className="rg-h"><span>A</span>The Mariana Islands Range Complex</h2>
            <p className="rg-p">{COMPLEX}</p>
            <p className="rg-p">{MARKINGS}</p>
            <h3 className="rg-h3">Fly it like the real thing</h3>
            <ol className="rg-rules">{RULES.map(r => <li key={r}>{r}</li>)}</ol>
          </div>
          <aside className="rg-knee" aria-label="Range frequencies">
            <div className="rg-knee-clip" aria-hidden="true" />
            <div className="rg-knee-h">Kneeboard · Range comms</div>
            <dl>
              {COMMS.map(c => (
                <div key={c.who}>
                  <dt>{c.who}</dt>
                  <dd>{c.what}{c.where && <small>{c.where}</small>}</dd>
                </div>
              ))}
            </dl>
            <div className="rg-knee-foot">Tankers: RIO 51Y · MIRAGE 52Y · SHELL 53Y · LUXOR 54Y</div>
          </aside>
        </div>
      </section>

      <section id="chart" className="rg-section">
        <div className="wrap">
          <h2 className="rg-h"><span>B</span>Range chart</h2>
          <p className="rg-p rg-narrow">
            Every sector from the range’s own layout: the published airspace as thin outlines, the ranges inside it filled.
            Pick one on the chart or in the list. In the cockpit, F10 &gt; Range &gt; Sectors lists them nearest first.
          </p>
          <RangeChart selected={sector} onSelect={setSector} />
        </div>
      </section>

      <section id="tankers" className="rg-section">
        <div className="wrap rg-two">
          <div>
            <h2 className="rg-h"><span>C</span>Tankers</h2>
            <div className="rg-plates">
              {TANKERS.map(t => (
                <div key={t.track} className="rg-plate">
                  <div className="rg-plate-top">
                    <span className="rg-plate-name">{t.track}</span>
                    <button type="button" className="rg-plate-go" onClick={() => showOnChart(TRACK_SECTOR[t.track])}>On the chart <ArrowRight size={11} /></button>
                  </div>
                  <div className="rg-plate-type">{t.type}{t.note && <small> · {t.note}</small>}</div>
                  <div className="rg-plate-nums">
                    <div><small>TACAN</small>{t.tacan}</div>
                    <div><small>Freq</small>{t.freq}</div>
                    <div><small>Alt</small>{t.alt}</div>
                    <div><small>Speed</small>{t.speed}</div>
                  </div>
                </div>
              ))}
            </div>
          </div>
          <div>
            <h2 className="rg-h"><span>D</span>Decks</h2>
            <ul className="rg-decks">
              {DECKS.map(d => (
                <li key={d.aircraft}>
                  <span className="rg-hull">{d.ship}</span>
                  <span className="rg-ac">{d.aircraft}<small>{d.role}</small></span>
                  <span className="rg-cs">{d.callsign}</span>
                </li>
              ))}
            </ul>
            <div className="rg-trainer">
              <div className="rg-trainer-h">Missile trainer</div>
              <p>{TRAINER}</p>
            </div>
          </div>
        </div>
      </section>

      <section id="graded" className="rg-section">
        <div className="wrap">
          <h2 className="rg-h"><span>E</span>What is graded</h2>
          <p className="rg-p rg-narrow">
            There is no story here, by design: the range keeps your record instead. Each of these ends in a card in the cockpit and a line on the range site.
          </p>
          <div className="rg-graded">
            {GRADED.map(g => (
              <div key={g.title} className="rg-drill">
                <svg viewBox="0 0 24 24" aria-hidden="true">{ICON[g.icon]}</svg>
                <h3>{g.title}</h3>
                <p>{g.what}</p>
              </div>
            ))}
          </div>
          <a className="rg-link" href={profile.site.url}>Results and the greenie board <ArrowRight size={12} /></a>
        </div>
      </section>

      <section id="fly" className="rg-section">
        <div className="wrap rg-two">
          <div>
            <h2 className="rg-h"><span>F</span>Fly</h2>
            <ol className="rg-steps">
              <li>
                <strong>Find the server</strong>
                <span>In the DCS multiplayer browser:</span>
                <BrowserName name={profile.browserName} />
              </li>
              <li>
                <strong>Take any slot</strong>
                <span>Every one is open: Andersen or Won Pat, hot start, or a deck on CVN-72 and LHA-1.</span>
              </li>
              <li>
                <strong>Pick a sector</strong>
                <span>F10 &gt; Range &gt; Sectors lists them nearest first with bearing and range; fly in and you are told what it is for.</span>
              </li>
              <li>
                <strong>Read your card</strong>
                <span>Every drill ends in a grade in the cockpit, and on the range site afterwards.</span>
              </li>
            </ol>
          </div>
          <ul className="rg-links">
            <li><a href={profile.site.url}>{profile.site.label} <ArrowRight size={12} /></a></li>
            <li><a href={wiki(`servers/${profile.slug}`)}>Field guide in the wiki <ArrowRight size={12} /></a></li>
            <li><a href={links.discord} target="_blank" rel="noopener noreferrer">Discord <ExternalLink size={11} /></a></li>
          </ul>
        </div>
      </section>

      <section className="rg-section rg-others">
        <div className="wrap">
          <h2 className="rg-h"><span>·</span>Other servers</h2>
          <ServerTiles exclude={profile.slug} />
        </div>
      </section>
    </div>
  )
}
