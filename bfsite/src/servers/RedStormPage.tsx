import { Fragment, type CSSProperties } from 'react'
import { ArrowRight, ExternalLink } from '@icons'
import type { ServerProfile } from '../config/servers'
import { links, wiki } from '../config/campaign'
import { BrowserName, NoticeBox, StatusTag, TerritoryBar } from '../components/Bits'
import { AIRCRAFT, ENDING, FLYING, GLANCE, ORDERS, SITUATION } from '@shared/servers/redstorm'
import { STORY, WILL_COSTS } from '@shared/servers/redstormStory'
import ServerTiles from './ServerTiles'
import SituationMap from './SituationMap'
import '@shared/servers/themes.css'
import { FONTS, useFonts } from '@shared/servers/fonts'
import { useServerLive } from './useServerLive'
import './redstorm.css'

const TOC = [
  ['situation', '1. Situation'],
  ['mission', '2. Mission'],
  ['ends', '3. How it ends'],
  ['story', '4. Story'],
  ['flying', '5. Flying'],
] as const

const sideName = (s: 'Blue' | 'Red') => (s === 'Blue' ? 'NATO' : 'Soviet')

/**
 * A redaction, the way a declassified file shows one: a black bar some
 * characters wide, sometimes with the exemption it was withheld under.
 * Decoration only; nothing a player needs is behind one.
 */
function Redacted({ w, code }: { w: number; code?: string }) {
  return (
    <span className="rs-xw">
      <span className="rs-x" style={{ '--w': w } as CSSProperties} role="img" aria-label="redacted" />
      {code && <span className="rs-x-code" aria-hidden="true">{code}</span>}
    </span>
  )
}

/** "{by}" in an announcement is the pilots the engine credits: shown as a redaction. */
function Announcement({ text }: { text: string }) {
  const parts = text.split('{by}')
  return (
    <p className="rs-ev-text">
      {parts.map((p, i) => (
        <Fragment key={i}>
          {i > 0 && <span className="rs-redact" title="The pilots credited">pilots credited</span>}
          {p}
        </Fragment>
      ))}
    </p>
  )
}

export default function RedStormPage({ profile }: { profile: ServerProfile }) {
  useFonts(FONTS.staff)
  const live = useServerLive(profile)
  return (
    <div className="srv srv-redstorm">
      <div className="rs-classif" aria-hidden="true">Secret · NATO eyes only · Red Storm Rising</div>
      <header className="rs-hero">
        <div className="wrap">
          <div className="rs-folder">
            <div className="rs-folder-tab">RSR / SF-85</div>
            <div className="rs-stamp" aria-hidden="true">Secret</div>
            <div className="rs-hero-grid">
              <div>
                <div className="rs-eyebrow">Red Storm Rising · Fowl Engine dynamic campaign · Caucasus</div>
                <h1 className="rs-title">Southern Flank <span>1985</span></h1>
                <div className="rs-dtg">DTG 150600 JUN 85</div>
                <div className="rs-docline">
                  <span>Originator <Redacted w={13} /></span> · <span>Copy 3 of 14</span> · <span>Ref <Redacted w={4} code="(b)(1)" />/SF-85</span>
                </div>
                <p className="rs-lede">
                  The war in Central Europe is a week old. On its southern flank a US carrier group is in the Black Sea,
                  and <b className="nato">NATO</b> has come ashore in western Georgia to cut the supply lines of the Soviet{' '}
                  <b className="ussr">Transcaucasus Front</b>. You fly for one side in a war that carries on between
                  sessions until one side can’t go on.
                </p>
                <div className="rs-ctas">
                  <a className="rs-btn" href={profile.site.url}>{profile.site.label} <ArrowRight size={14} /></a>
                  <a className="rs-btn ghost" href="#flying">How to join</a>
                </div>
              </div>
              <SituationMap live={live.objectives} loading={live.up && live.frontLoading} />
            </div>
          </div>
          <div className="rs-sitrep" role="group" aria-label="Live state">
            <span className="rs-k">Sitrep</span>
            <StatusTag state={live.state} />
            <span>{live.round ? `Round ${live.round.n}${live.round.day ? `, day ${live.round.day}` : ''}` : 'No round on the wire'}</span>
            <span>{live.airborne.known ? `${live.airborne.total} pilots up (${live.airborne.blue} NATO / ${live.airborne.red} Soviet)` : 'Pilots: no report'}</span>
            <span>Lives {profile.livesEnforced ? 'enforced' : 'unlimited'}</span>
            <div className="rs-terr">
              <TerritoryBar front={live.up ? live.front : undefined} loading={live.up && live.frontLoading} blueLabel="NATO" redLabel="Soviet" />
            </div>
          </div>
          {live.notices.filter(n => n.level !== 'info').map(n => <NoticeBox key={n.id} notice={n} />)}
          <nav className="rs-toc" aria-label="On this page">
            {TOC.map(([id, label]) => <a key={id} href={`#${id}`}>{label}</a>)}
          </nav>
        </div>
      </header>

      <section id="situation" className="rs-section">
        <div className="wrap rs-sit">
          <div className="rs-sheet">
            <h2 className="rs-h"><span>1.</span>Situation</h2>
            <div className="rs-docline">Sheet 1 · Sources <Redacted w={11} code="(b)(3)" /> · Annex <Redacted w={2} /> withheld</div>
            {SITUATION.map((p, i) => (
              <p key={i} className="rs-para">
                <span className="rs-pn">{String.fromCharCode(97 + i)}.</span>
                {p.lead && <b>{p.lead} </b>}
                {p.body}
              </p>
            ))}
          </div>
          <aside className="rs-card rs-glance">
            <h3 className="rs-card-h">At a glance</h3>
            <dl>
              {GLANCE.map(g => (
                <div key={g.k}>
                  <dt>{g.k}</dt>
                  <dd>
                    {g.both ?? (
                      <>
                        <span className="nato">{g.blue}</span>
                        <span className="rs-sep"> · </span>
                        <span className="ussr">{g.red}</span>
                      </>
                    )}
                  </dd>
                </div>
              ))}
            </dl>
          </aside>
        </div>
      </section>

      <section id="mission" className="rs-section">
        <div className="wrap">
          <h2 className="rs-h"><span>2.</span>Mission</h2>
          <div className="rs-orders">
            {ORDERS.map(o => (
              <article key={o.side} className={`rs-order ${o.side === 'Blue' ? 'b' : 'r'}`}>
                <div className="rs-order-from">{o.from}</div>
                <div className="rs-docline">
                  To <Redacted w={o.side === 'Blue' ? 15 : 12} /> · Info <Redacted w={7} code="(b)(1)" />
                </div>
                <h3>{o.mission}</h3>
                <ol>
                  {o.tasks.map(t => <li key={t.lead}><b>{t.lead}</b> {t.body}</li>)}
                </ol>
                {o.closing.map(c => <p key={c} className="rs-closing">{c}</p>)}
              </article>
            ))}
          </div>
        </div>
      </section>

      <section id="ends" className="rs-section">
        <div className="wrap rs-ends">
          <div className="rs-sheet">
            <h2 className="rs-h"><span>3.</span>How the war ends</h2>
            <div className="rs-docline">Sheet 3 · Assessed by <Redacted w={9} /> · Confidence <Redacted w={5} code="(b)(5)" /></div>
            {ENDING.map(p => <p key={p} className="rs-para">{p}</p>)}
            <p className="rs-para">Territory, stocks, aircraft and ground forces carry over between sessions; nothing resets when you land.</p>
          </div>
          <div className="rs-card">
            <h3 className="rs-card-h">What a loss costs the side that suffers it</h3>
            <table className="rs-will">
              <tbody>
                {WILL_COSTS.map(([loss, cost]) => (
                  <tr key={loss}><td>{loss}</td><td className="rs-cost">{cost}</td></tr>
                ))}
              </tbody>
            </table>
          </div>
        </div>
      </section>

      <section id="story" className="rs-section">
        <div className="wrap">
          <h2 className="rs-h"><span>4.</span>Story events</h2>
          <p className="rs-intro">
            Eighteen moments the war can turn on. None runs on a clock: each fires once, when players or the AI make
            its condition true, and is announced to both sides with the names of the pilots who did it.
          </p>
          <div className="rs-events">
            {STORY.map(e => (
              <article key={e.title} className={`rs-ev ${e.side === 'Blue' ? 'b' : 'r'}`}>
                <div className="rs-ev-head">
                  <span className="rs-flash">Flash</span>
                  <span className="rs-ev-side">{sideName(e.side)}</span>
                </div>
                <h3>{e.title}</h3>
                <p className="rs-when"><span>When:</span> {e.when}</p>
                <Announcement text={e.text} />
                <ul className="rs-effs">{e.effects.map(f => <li key={f}>{f}</li>)}</ul>
              </article>
            ))}
          </div>
        </div>
      </section>

      <section id="flying" className="rs-section">
        <div className="wrap">
          <h2 className="rs-h"><span>5.</span>Flying on this server</h2>
          <div className="rs-rules">
            {FLYING.map(f => (
              <article key={f.title} className="rs-card">
                <h3 className="rs-card-h">{f.title}</h3>
                <p>{f.body}</p>
              </article>
            ))}
          </div>
          <div className="rs-air">
            <div className="rs-aircol b">
              <h3>NATO <small>{AIRCRAFT.blue.note}</small></h3>
              <ul>{AIRCRAFT.blue.list.map(a => <li key={a}>{a}</li>)}</ul>
            </div>
            <div className="rs-aircol n">
              <h3>Both sides</h3>
              <ul>{AIRCRAFT.both.map(a => <li key={a}>{a}</li>)}</ul>
            </div>
            <div className="rs-aircol r">
              <h3>Soviet <small>{AIRCRAFT.red.note}</small></h3>
              <ul>{AIRCRAFT.red.list.map(a => <li key={a}>{a}</li>)}</ul>
            </div>
          </div>
          <div className="rs-join">
            <div>
              <div className="rs-k">Find it in the DCS server browser</div>
              <BrowserName name={profile.browserName} />
            </div>
            <ul className="rs-links">
              <li><a href={profile.site.url}>{profile.site.label} <ArrowRight size={12} /></a></li>
              <li><a href={wiki(`servers/${profile.slug}`)}>Field guide in the wiki <ArrowRight size={12} /></a></li>
              <li><a href={wiki('gameplay/points-and-lives')}>Points &amp; lives <ArrowRight size={12} /></a></li>
              <li><a href={links.discord} target="_blank" rel="noopener noreferrer">Discord <ExternalLink size={11} /></a></li>
            </ul>
          </div>
        </div>
      </section>

      <section className="rs-section rs-others">
        <div className="wrap">
          <h2 className="rs-h"><span>--</span>Other servers</h2>
          <ServerTiles exclude={profile.slug} />
        </div>
      </section>
    </div>
  )
}
