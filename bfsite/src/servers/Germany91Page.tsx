import { Fragment, useEffect, useState, type ReactNode } from 'react'
import { ArrowRight, ExternalLink } from '@icons'
import type { ServerProfile } from '../config/servers'
import { links, wiki } from '../config/campaign'
import { BrowserName, NoticeBox, SoonTag, StatusTag, TerritoryBar } from '../components/Bits'
import { STATE_LABEL } from '../status'
import { AIRCRAFT, ENDING, FACEOFF, FLASH, FLYING, FRONTS, GLANCE, OOB, ORDERS, PLANES, SITUATION } from '@shared/servers/germany91'
import { GERMANY91_STORY } from '@shared/servers/germany91Story'
// Germany '91 runs Levant's will rules, which use the Red Storm values.
import { WILL_COSTS } from '@shared/servers/redstormStory'
import type { StoryEvent } from '@shared/servers/types'
import { BERLIN_NOTE, GERMANY_PLACES, GermanyMap } from '@shared/servers/GermanyMap'
import ServerTiles from './ServerTiles'
import '@shared/servers/themes.css'
import { FONTS, useFonts } from '@shared/servers/fonts'
import { useServerLive } from './useServerLive'
import './germany91.css'

const TOC = [
  ['situation', 'Situation'],
  ['fronts', 'Fronts'],
  ['oob', 'Order of battle'],
  ['orders', 'Orders'],
  ['story', 'Story'],
  ['ends', 'How it ends'],
  ['flying', 'Flying'],
] as const

const FRONT_STATE = { hot: 'Hot', warm: 'Contested', cold: 'Quiet' } as const
const NUMBER = ['No', 'One', 'Two', 'Three', 'Four', 'Five', 'Six', 'Seven', 'Eight', 'Nine', 'Ten', 'Eleven', 'Twelve',
  'Thirteen', 'Fourteen', 'Fifteen', 'Sixteen', 'Seventeen', 'Eighteen', 'Nineteen', 'Twenty']
const inWords = (n: number) => NUMBER[n] ?? String(n)

/** A section head: its number on a border post's plate, then its name under the floodlight. */
function Head({ n, children }: { n: number | string; children: ReactNode }) {
  return (
    <h2 className="ic-h">
      <span aria-hidden="true">{typeof n === 'number' ? String(n).padStart(2, '0') : n}</span>
      {children}
    </h2>
  )
}

/** A warning sign off the border: German on the enamel, English under it. */
function Sign({ tone, de, en }: { tone: 'red' | 'yellow'; de: string; en: string }) {
  return (
    <div className={`ic-sign ${tone}`}>
      <strong lang="de">{de}</strong>
      <span>{en}</span>
    </div>
  )
}

/** "{by}" in an announcement is the pilots the engine credits. */
function Announcement({ text }: { text: string }) {
  return (
    <p className="ic-ev-text">
      {text.split('{by}').map((part, i) => (
        <Fragment key={i}>
          {i > 0 && <span className="ic-by" title="The pilots credited">pilots credited</span>}
          {part}
        </Fragment>
      ))}
    </p>
  )
}

/** The situation map, with a readout of whatever is pointed at and the key. */
function SituationMap({ blue, red }: { blue: string; red: string }) {
  const [pick, setPick] = useState<string>()
  const place = GERMANY_PLACES.find(p => p.name === pick)
  return (
    <figure className="ic-map">
      <GermanyMap pick={pick} onPick={setPick} />
      <figcaption>
        <div className="ic-read" aria-live="polite">
          {pick === 'West Berlin' ? (
            <><b>West Berlin</b> <span>{BERLIN_NOTE}</span></>
          ) : place ? (
            <><b>{place.name}</b> <span className={place.side}>{place.side === 'nato' ? blue : red}</span> · <span>{place.note}</span></>
          ) : (
            <span>
              As briefed, 14 September 1991 · <span className="nato">{blue}</span> west of the border, <span className="pact">{red}</span> east of it · point at a place
            </span>
          )}
        </div>
        <ul className="ic-key">
          <li><svg viewBox="0 0 20 14" aria-hidden="true"><rect className="k-b" x={2} y={2} width={16} height={10} /></svg>{blue}</li>
          <li><svg viewBox="0 0 20 14" aria-hidden="true"><path className="k-r" d="M10 1 L16 7 L10 13 L4 7 Z" /></svg>{red}</li>
          <li>
            <svg viewBox="0 0 28 14" aria-hidden="true">
              <path className="k-strip" d="M1 7 H27" /><path className="k-fence" d="M1 7 H27" /><path className="k-posts" d="M1 7 H27" />
            </svg>
            The border, 14 Sep
          </li>
          <li><svg viewBox="0 0 26 14" aria-hidden="true"><path className="k-thrust" d="M2 7 H20" /><path className="k-head" d="M17 2.5 L24 7 L17 11.5 Z" /></svg>{red} thrust</li>
          <li><svg viewBox="0 0 26 14" aria-hidden="true"><path className="k-hold" d="M8 1 Q15 7 8 13" /></svg>{blue} hold</li>
          <li><svg viewBox="0 0 20 14" aria-hidden="true"><path className="k-mark" d="M10 2 Q15 8 10 12 Q5 8 10 2 Z" /></svg>Fuel</li>
          <li><svg viewBox="0 0 20 14" aria-hidden="true"><path className="k-mark" d="M7 13 L7 2 L15 4.5 L7 7.5" /></svg>HQ</li>
        </ul>
      </figcaption>
    </figure>
  )
}

function Events({ side, label, events, start }: { side: 'b' | 'r'; label: string; events: StoryEvent[]; start: number }) {
  return (
    <div className={`ic-evgroup ${side}`}>
      <h3 className="ic-evgroup-h">{label} <small>{events.length} messages</small></h3>
      <div className="ic-events">
        {events.map((e, i) => (
          <article key={e.title} className={`ic-ev ${side}`}>
            <div className="ic-ev-head">
              <span className="ic-flash-tag">Flash</span>
              <span>Msg {String(start + i).padStart(2, '0')}</span>
            </div>
            <h4>{e.title}</h4>
            <p className="ic-when"><span>When</span> {e.when}</p>
            <Announcement text={e.text} />
            <ul className="ic-effs">{e.effects.map(f => <li key={f}>{f}</li>)}</ul>
          </article>
        ))}
      </div>
    </div>
  )
}

export default function Germany91Page({ profile }: { profile: ServerProfile }) {
  useFonts(FONTS.curtain)
  // The site's own bar, footer and banner wear the look's type and its
  // yellow while this page is open (germany91.css, :root.look-curtain).
  useEffect(() => {
    const root = document.documentElement
    root.classList.add('look-curtain')
    return () => root.classList.remove('look-curtain')
  }, [])
  const live = useServerLive(profile)
  const soon = !!profile.upcoming
  const total = OOB.reduce((n, [, b, r]) => n + b + r, 0)
  const most = Math.max(...OOB.flatMap(([, b, r]) => [b, r]))
  const hq = GLANCE.find(g => g.k === 'Headquarters')
  const againstPact = GERMANY91_STORY.filter(e => e.side === 'Red')
  const againstNato = GERMANY91_STORY.filter(e => e.side === 'Blue')
  const { blueLabel: blue, redLabel: red } = profile
  return (
    <div className="srv srv-curtain ic">
      <div className="ic-posts" aria-hidden="true" />
      <header className="ic-hero">
        <div className="wrap ic-hero-grid">
          <div className="ic-hero-text">
            <div className="ic-eyebrow">Fowl Engine dynamic campaign · {profile.era}</div>
            <h1 className="ic-title">Germany <span>’91</span></h1>
            <div className="ic-dtg">DTG 140400Z SEP 91 · Inner-German border</div>
            <p className="ic-flash"><span>{FLASH}</span></p>
            <p className="ic-lede">{profile.summary}</p>
            <div className="ic-sides">
              <div className="ic-side b">
                <strong>{blue}</strong>
                <span>{hq?.blue ?? 'CENTAG'}</span>
              </div>
              <div className="ic-vs" aria-hidden="true">v</div>
              <div className="ic-side r">
                <strong>{red}</strong>
                <span>{hq?.red ?? 'Western Group of Forces'}</span>
              </div>
            </div>
            <div className="ic-ctas">
              {soon
                ? <a className="ic-btn" href="#situation">Read the briefing <ArrowRight size={14} /></a>
                : <a className="ic-btn" href={profile.site.url}>{profile.site.label} <ArrowRight size={14} /></a>}
              {soon
                ? <a className="ic-btn ghost" href={links.discord} target="_blank" rel="noopener noreferrer">Hear first on Discord <ExternalLink size={12} /></a>
                : <a className="ic-btn ghost" href="#flying">How to join</a>}
            </div>
          </div>
          <div className="ic-hero-side">
            <Sign tone="red" de="Halt! Grenzgebiet" en="Stop · Border zone" />
            <SituationMap blue={blue} red={red} />
          </div>
        </div>

        <div className="wrap">
          <figure className="ic-faceoff">
            <img src={FACEOFF.src} alt={FACEOFF.alt} width={3000} height={1000} decoding="async" />
            <figcaption>
              <span className="b">{blue} · {FACEOFF.blue}</span>
              <span className="r">{red} · {FACEOFF.red}</span>
            </figcaption>
          </figure>
          <div className="ic-sitrep" role="group" aria-label={soon ? 'Server' : 'Live state'}>
            <span className="ic-k">Checkpoint</span>
            {soon ? (
              <>
                <SoonTag />
                <span>Announced, not running yet</span>
                <span>{total} objectives</span>
                <span>1991 weapons</span>
                <span>Lives {profile.livesEnforced ? 'enforced' : 'unlimited'}</span>
                <span className="ic-soon">The front line, the round and who is flying show here once it opens.</span>
              </>
            ) : (
              <>
                <StatusTag state={live.state} />
                <span>{live.round ? `Round ${live.round.n}${live.round.day ? `, day ${live.round.day}` : ''}` : 'No round on the wire'}</span>
                <span>{live.airborne.known ? `${live.airborne.total} pilots up (${live.airborne.blue} ${blue} / ${live.airborne.red} ${red})` : 'Pilots: no report'}</span>
                <span>Lives {profile.livesEnforced ? 'enforced' : 'unlimited'}</span>
                <div className="ic-terr">
                  <TerritoryBar front={live.up ? live.front : undefined} loading={live.up && live.frontLoading} blueLabel={blue} redLabel={red} />
                </div>
              </>
            )}
          </div>
          {live.notices.filter(n => n.level !== 'info').map(n => <NoticeBox key={n.id} notice={n} />)}
          {!soon && !live.up && live.state !== 'unknown' && (
            <p className="ic-note">{STATE_LABEL[live.state]}: live numbers return when the server does.</p>
          )}
          <nav className="ic-toc" aria-label="On this page">
            {TOC.map(([id, label], i) => <a key={id} href={`#${id}`}><span>{String(i + 1).padStart(2, '0')}</span>{label}</a>)}
          </nav>
        </div>
      </header>

      <section id="situation" className="ic-section">
        <div className="wrap ic-sit">
          <div className="ic-slab">
            <Head n={1}>Situation</Head>
            {SITUATION.map((p, i) => (
              <p key={i} className="ic-para">
                {p.lead && <b>{p.lead} </b>}
                {p.body}
              </p>
            ))}
          </div>
          <aside className="ic-card ic-glance">
            <h3 className="ic-card-h">At a glance</h3>
            <dl>
              {GLANCE.map(g => (
                <div key={g.k}>
                  <dt>{g.k}</dt>
                  <dd>
                    {g.both ?? (
                      <>
                        <span className="nato">{g.blue}</span>
                        <span className="ic-sep"> · </span>
                        <span className="pact">{g.red}</span>
                      </>
                    )}
                  </dd>
                </div>
              ))}
            </dl>
          </aside>
        </div>
      </section>

      <section id="fronts" className="ic-section">
        <div className="wrap">
          <div className="ic-head-row">
            <Head n={2}>Fronts</Head>
            <Sign tone="yellow" de="Achtung! Staatsgrenze" en="Caution · State border" />
          </div>
          <p className="ic-intro">Four corridors carry the war west, north to south, and the rear feeds them. The letters match the map.</p>
          <div className="ic-fronts">
            {FRONTS.map(f => (
              <article key={f.code} className={`ic-front ${f.status}`}>
                <div className="ic-front-head">
                  <span className="ic-code">{f.code}</span>
                  <span className="ic-heat">{FRONT_STATE[f.status]}</span>
                </div>
                <h3>{f.name}</h3>
                <p>{f.body}</p>
              </article>
            ))}
          </div>
        </div>
      </section>

      <section id="oob" className="ic-section">
        <div className="wrap ic-oob">
          <div className="ic-slab">
            <Head n={3}>Order of battle</Head>
            <p className="ic-para">{total} objectives at the start of a round, the same on each side. The count is the design’s until the mission is built.</p>
            <table className="ic-table">
              <thead><tr><th scope="col">Objective</th><th scope="col" className="nato">{blue}</th><th scope="col" className="pact">{red}</th></tr></thead>
              <tbody>
                {OOB.map(([kind, b, r]) => (
                  <tr key={kind}>
                    <th scope="row">{kind}</th>
                    <td className="n b"><span className="ic-bar" style={{ width: `${(b / most) * 100}%` }} /><span>{b}</span></td>
                    <td className="n r"><span className="ic-bar" style={{ width: `${(r / most) * 100}%` }} /><span>{r}</span></td>
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
          <aside className="ic-card ic-glance">
            <h3 className="ic-card-h">What each side runs on</h3>
            <dl>
              <div><dt className="pact">{red} fuel</dt><dd>Leuna and Schwedt refineries, the port of Rostock</dd></div>
              <div><dt className="nato">{blue} fuel</dt><dd>Rhein-Main, and the hubs at Hamburg, Kassel and Mannheim</dd></div>
              <div><dt className="pact">{red} HQ</dt><dd>{hq?.red}</dd></div>
              <div><dt className="nato">{blue} HQ</dt><dd>{hq?.blue}</dd></div>
            </dl>
            <ul className="ic-links ic-more">
              <li><a href={wiki('gameplay/war-economy')}>How the war economy works <ArrowRight size={12} /></a></li>
            </ul>
          </aside>
        </div>
      </section>

      <section id="orders" className="ic-section">
        <div className="wrap">
          <Head n={4}>Orders</Head>
          <div className="ic-orders">
            {ORDERS.map(o => (
              <article key={o.side} className={`ic-order ${o.side === 'Blue' ? 'b' : 'r'}`}>
                <div className="ic-order-from">{o.from}</div>
                <h3>{o.mission}</h3>
                <ol>{o.tasks.map(t => <li key={t.lead}><b>{t.lead}</b> {t.body}</li>)}</ol>
                {o.closing.map(c => <p key={c} className="ic-closing">{c}</p>)}
              </article>
            ))}
          </div>
        </div>
      </section>

      <section id="story" className="ic-section">
        <div className="wrap">
          <Head n={5}>Story events</Head>
          <p className="ic-intro">
            {inWords(GERMANY91_STORY.length)} moments the war can turn on. None runs on a clock: each fires once, when
            players or the AI make its condition true, and is announced to both sides with the names of the pilots who did it.
          </p>
          <Events side="r" label={`Blows against the ${red}`} events={againstPact} start={1} />
          <Events side="b" label={`Blows against ${blue}`} events={againstNato} start={againstPact.length + 1} />
        </div>
      </section>

      <section id="ends" className="ic-section">
        <div className="wrap ic-ends">
          <div className="ic-slab">
            <Head n={6}>How the war ends</Head>
            {ENDING.map(p => <p key={p} className="ic-para">{p}</p>)}
            <p className="ic-para">Territory, stocks, aircraft and ground forces carry over between sessions; nothing resets when you land.</p>
          </div>
          <div className="ic-card">
            <h3 className="ic-card-h">What a loss costs the side that suffers it</h3>
            <table className="ic-will">
              <tbody>{WILL_COSTS.map(([k, v]) => <tr key={k}><td>{k}</td><td className="ic-cost">{v}</td></tr>)}</tbody>
            </table>
          </div>
        </div>
      </section>

      <section id="flying" className="ic-section">
        <div className="wrap">
          <Head n={7}>Flying on this server</Head>
          <div className="ic-rules">
            {FLYING.map(f => (
              <article key={f.title} className="ic-card">
                <h3 className="ic-card-h">{f.title}</h3>
                <p>{f.body}</p>
              </article>
            ))}
          </div>
          <ul className="ic-planes" aria-label="Some of what flies">
            {PLANES.map(a => (
              <li key={a.name} className={a.side}>
                <img src={a.src} alt="" width={807} height={440} loading="lazy" decoding="async" />
                <div>
                  <strong>{a.name}</strong>
                  <span>{a.side === 'b' ? blue : red} · {a.role}</span>
                </div>
              </li>
            ))}
          </ul>
          <div className="ic-air">
            <div className="ic-aircol b">
              <h3>{blue} <small>{AIRCRAFT.blue.note}</small></h3>
              <ul>{AIRCRAFT.blue.list.map(a => <li key={a}>{a}</li>)}</ul>
            </div>
            <div className="ic-aircol n">
              <h3>Both sides</h3>
              <ul>{AIRCRAFT.both.map(a => <li key={a}>{a}</li>)}</ul>
            </div>
            <div className="ic-aircol r">
              <h3>{red} <small>{AIRCRAFT.red.note}</small></h3>
              <ul>{AIRCRAFT.red.list.map(a => <li key={a}>{a}</li>)}</ul>
            </div>
          </div>
          <div className="ic-join">
            <div>
              <div className="ic-k">{soon ? 'Its name in the DCS server browser, once it opens' : 'Find it in the DCS server browser'}</div>
              <BrowserName name={profile.browserName} />
            </div>
            <ul className="ic-links">
              {!soon && <li><a href={profile.site.url}>{profile.site.label} <ArrowRight size={12} /></a></li>}
              <li><a href={wiki(`servers/${profile.slug}`)}>Field guide in the wiki <ArrowRight size={12} /></a></li>
              <li><a href={wiki('playbooks/first-sortie')}>Your first sortie <ArrowRight size={12} /></a></li>
              <li><a href={wiki('reference/aircraft-roster')}>Aircraft roster <ArrowRight size={12} /></a></li>
              <li><a href={links.discord} target="_blank" rel="noopener noreferrer">Discord <ExternalLink size={11} /></a></li>
            </ul>
          </div>
        </div>
      </section>

      <section className="ic-section ic-others">
        <div className="wrap">
          <Head n="··">Other servers</Head>
          <ServerTiles exclude={profile.slug} />
        </div>
      </section>
    </div>
  )
}
