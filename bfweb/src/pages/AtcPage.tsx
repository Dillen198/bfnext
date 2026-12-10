/**
 * `/atc` -- the campaign's military ATC, your coalition's only: every
 * field your side holds, its frequencies, what is being said on them, a
 * replay of each transmission and a live listen (LiveATC style).
 *
 * Coalition-locked server-side (`/api/atc*` resolve the session to a side),
 * so a browser never receives the other side's radio. Only a dashboard
 * admin can switch sides.
 */
import { useCallback, useEffect, useMemo, useRef, useState } from 'react'
import { api, atcLiveUrl, type AtcLine, type AtcStation } from '../api'
import PageHeader from '../components/PageHeader'
import Panel from '../components/Panel'
import QueryState from '../components/QueryState'
import { useAuth } from '../context/AuthContext'
import {
  busyStations, filterFields, groupByField, linesFor, mergeLines, positionName,
  skipStation, stationName, theatreStations, tuneTo, type AtcField,
} from '../lib/atc'
import { ClipPlayer, LiveFeed, type OnAir } from '../lib/atcAudio'
import { Comms, Headphones, Play, Search, Square } from '@icons'

type Side = 'blue' | 'red'

const KEEP = 800
const POLL_MS = 2000
/** How often to look again when this server has no ATC on the air. */
const OFF_POLL_MS = 60_000

const clock = (t: number) =>
  new Date(t).toLocaleTimeString(undefined, { hour: '2-digit', minute: '2-digit', second: '2-digit', hour12: false })

const SIDE_BG: Record<Side, string> = { blue: '#1d4ed8', red: '#b91c1c' }

/** The transcript so far for one side, polled for what is new. The page
 *  remounts per side, so nothing here carries over from the other one. */
function useTranscript(side: Side | undefined) {
  const [stations, setStations] = useState<AtcStation[] | null>(null)
  const [lines, setLines] = useState<AtcLine[]>([])
  const [error, setError] = useState<unknown>(null)
  const [mySide, setMySide] = useState<Side | null>(null)
  const since = useRef(0)
  useEffect(() => {
    let dead = false
    let timer: ReturnType<typeof setTimeout> | undefined
    const tick = async () => {
      let wait = POLL_MS
      try {
        const d = await api.atc.transcript(since.current, side)
        if (dead) return
        setStations(d.stations)
        setMySide(d.side)
        setError(null)
        if (d.lines.length) {
          since.current = d.lines[d.lines.length - 1].t
          setLines(prev => mergeLines(prev, d.lines, KEEP))
        }
        // nothing on the air: no point asking every two seconds
        if (!d.stations.length) wait = OFF_POLL_MS
      } catch (e) {
        if (dead) return
        setError(e)
        wait = POLL_MS * 5
      }
      if (!dead) timer = setTimeout(tick, document.hidden ? Math.max(wait, POLL_MS * 5) : wait)
    }
    void tick()
    return () => {
      dead = true
      if (timer) clearTimeout(timer)
    }
  }, [side])
  return { stations, lines, error, mySide }
}

function loadVolume(): number {
  try {
    const v = Number(localStorage.getItem('atc-volume'))
    return v > 0 && v <= 1 ? v : 0.8
  } catch {
    return 0.8
  }
}

const dot = (color: string) => (
  <span style={{ display: 'inline-block', width: 7, height: 7, borderRadius: 9, background: color, flexShrink: 0 }} />
)

function Transcript({
  lines, byId, showStation, playing, onPlay,
}: {
  lines: AtcLine[]
  byId: Map<string, AtcStation>
  showStation: boolean
  playing: number | null
  onPlay: (id: number) => void
}) {
  const end = useRef<HTMLDivElement>(null)
  const box = useRef<HTMLDivElement>(null)
  // Follow the conversation, unless the reader has scrolled up to read back.
  useEffect(() => {
    const b = box.current
    if (!b) return
    if (b.scrollHeight - b.scrollTop - b.clientHeight < 120) end.current?.scrollIntoView({ block: 'end' })
  }, [lines.length])
  if (!lines.length) {
    return (
      <div style={{ padding: '24px 16px', color: 'var(--text-dim)', fontSize: '0.78rem', lineHeight: 1.6 }}>
        Quiet on frequency. Call a controller on SRS and the exchange shows up here as it is spoken.
      </div>
    )
  }
  return (
    <div ref={box} style={{ maxHeight: '62vh', overflowY: 'auto' }}>
      {lines.map((l, i) => {
        const st = byId.get(l.station)
        const now = playing !== null && l.audio === playing
        return (
          <div
            key={`${l.t}-${i}`}
            style={{
              display: 'flex', gap: 12, alignItems: 'flex-start', padding: '6px 12px',
              borderBottom: '1px solid var(--border)', fontSize: '0.8rem',
              background: now ? 'var(--accent-glow)' : undefined,
            }}
          >
            <span style={{ fontFamily: 'var(--font-mono)', fontSize: '0.7rem', color: 'var(--text-dim)', width: 62, flexShrink: 0, paddingTop: 2 }}>
              {clock(l.t)}
            </span>
            {showStation && (
              <span
                title={st ? `${st.name} ${st.freq}` : l.station}
                style={{ fontFamily: 'var(--font-mono)', fontSize: '0.66rem', color: 'var(--text-dim)', width: 190, flexShrink: 0, paddingTop: 2, overflow: 'hidden', textOverflow: 'ellipsis', whiteSpace: 'nowrap' }}
              >
                {st ? `${stationName(st).toUpperCase()} ${st.freq}` : l.station}
              </span>
            )}
            <div style={{ minWidth: 0, flex: 1, lineHeight: 1.5 }}>
              <span style={{ fontWeight: 700, color: l.pilot ? 'var(--text)' : 'var(--accent)' }}>{l.who}</span>
              {l.pilot && l.aircraft && (
                <span style={{ fontFamily: 'var(--font-mono)', fontSize: '0.62rem', marginLeft: 6, padding: '0 4px', border: '1px solid var(--border-light)', color: 'var(--text-dim)' }} title="Aircraft type">
                  {l.aircraft}
                </span>
              )}
              {l.ai && (
                <span style={{ fontFamily: 'var(--font-mono)', fontSize: '0.62rem', marginLeft: 6, padding: '0 4px', background: 'var(--bg-elevated)', color: 'var(--text-dim)' }}>AI</span>
              )}
              {!l.pilot && l.aircraft && <span style={{ fontSize: '0.7rem', marginLeft: 6, color: 'var(--text-dim)' }}>to {l.aircraft}</span>}
              <span style={{ color: 'var(--text-dim)' }}>: </span>
              <span>{l.text}</span>
            </div>
            <span style={{ width: 28, flexShrink: 0 }}>
              {l.audio !== undefined && (
                <button
                  className="vs-btn-ghost"
                  onClick={() => onPlay(l.audio!)}
                  aria-label={`Play ${l.who}'s transmission`}
                  title="Play this transmission"
                  style={{ padding: '2px 6px', cursor: 'pointer', display: 'inline-flex' }}
                >
                  {now ? <Square size={11} /> : <Play size={11} />}
                </button>
              )}
            </span>
          </div>
        )
      })}
      <div ref={end} />
    </div>
  )
}

function FieldRow({
  label, sub, active, live, busy, onClick,
}: { label: string; sub?: string; active: boolean; live: boolean; busy: boolean; onClick: () => void }) {
  return (
    <button
      onClick={onClick}
      aria-pressed={active}
      style={{
        display: 'flex', alignItems: 'center', gap: 8, width: '100%', textAlign: 'left',
        padding: '7px 12px', border: 'none', borderBottom: '1px solid var(--border)', cursor: 'pointer',
        background: active ? 'var(--accent-glow)' : 'transparent',
        color: active ? 'var(--text)' : 'var(--text-muted)', fontSize: '0.76rem',
        borderLeft: `2px solid ${active ? 'var(--accent)' : 'transparent'}`,
      }}
    >
      {live ? dot('var(--accent)') : busy ? dot('var(--yellow, #eab308)') : dot('transparent')}
      <span style={{ flex: 1, minWidth: 0, overflow: 'hidden', textOverflow: 'ellipsis', whiteSpace: 'nowrap' }}>{label}</span>
      {sub && <span style={{ fontFamily: 'var(--font-mono)', fontSize: '0.66rem', color: 'var(--text-dim)' }}>{sub}</span>}
    </button>
  )
}

export default function AtcPage() {
  const { user } = useAuth()
  const ownSide: Side | null = user?.side === 'Red' ? 'red' : user?.side === 'Blue' ? 'blue' : null
  const canSwitch = !!user?.is_admin
  const [adminSide, setAdminSide] = useState<Side>(ownSide ?? 'blue')
  const sideParam: Side | undefined = canSwitch ? adminSide : undefined
  // One side's radio at a time: switching remounts it, so no pick, listen or
  // line of the other side's carries over.
  return (
    <AtcRadio
      key={sideParam ?? 'own'}
      sideParam={sideParam}
      ownSide={ownSide}
      canSwitch={canSwitch}
      onSide={setAdminSide}
    />
  )
}

function AtcRadio({
  sideParam, ownSide, canSwitch, onSide,
}: { sideParam: Side | undefined; ownSide: Side | null; canSwitch: boolean; onSide: (s: Side) => void }) {
  const adminSide = sideParam ?? ownSide ?? 'blue'
  const { stations, lines, error, mySide } = useTranscript(sideParam)
  const side: Side = mySide ?? sideParam ?? ownSide ?? 'blue'

  const [field, setField] = useState<string | null>(null)
  const [station, setStation] = useState<string | null>(null)
  const [query, setQuery] = useState('')
  const [picked, setPicked] = useState<string[]>([])
  const [withAtis, setWithAtis] = useState(false)
  const [listen, setListen] = useState(false)
  const [connected, setConnected] = useState(false)
  const [onAir, setOnAir] = useState<OnAir>({})
  const [volume, setVolume] = useState(loadVolume)
  const [playing, setPlaying] = useState<number | null>(null)
  const audioUrl = useCallback((id: number) => api.atc.audioUrl(id, sideParam), [sideParam])
  const clips = useMemo(() => new ClipPlayer(audioUrl, setPlaying), [audioUrl])
  const feed = useRef<LiveFeed | null>(null)
  // The clock the "spoken in the last minute" dots read, ticking every 10 s.
  const [now, setNow] = useState(() => Date.now())
  useEffect(() => {
    const t = setInterval(() => setNow(Date.now()), 10_000)
    return () => clearInterval(t)
  }, [])
  useEffect(() => () => clips.close(), [clips])
  useEffect(() => () => feed.current?.close(), [])
  useEffect(() => {
    clips.setVolume(volume)
    feed.current?.setVolume(volume)
    try {
      localStorage.setItem('atc-volume', String(volume))
    } catch { /* storage blocked */ }
  }, [clips, volume])
  const all = useMemo(() => stations ?? [], [stations])
  const fields = useMemo(() => groupByField(all), [all])
  const theatre = useMemo(() => theatreStations(all), [all])
  const shownFields = useMemo(() => filterFields(fields, query), [fields, query])
  const byId = useMemo(() => new Map(all.map(s => [s.id, s])), [all])
  const current: AtcField | null = fields.find(f => f.name === field) ?? null
  // picks that went off the air (a field lost) drop out
  const tunedPicks = useMemo(() => picked.filter(id => byId.has(id)), [picked, byId])
  const tuned = tuneTo(tunedPicks, current, withAtis)

  // Retune when what is picked (or the side) changes while listening.
  useEffect(() => {
    if (listen) feed.current?.start(atcLiveUrl(tuned, sideParam), s => skipStation(tuned, s, all, withAtis))
  }, [listen, tuned, sideParam, all, withAtis])

  const toggleListen = () => {
    if (listen) {
      feed.current?.stop()
      setListen(false)
      return
    }
    // made inside the click, so the browser lets it play
    if (!feed.current) {
      feed.current = new LiveFeed(volume, (a, c) => {
        setOnAir(a)
        setConnected(c)
      })
    }
    clips.stop()
    feed.current.unlock()
    setListen(true) // the retune effect connects
  }
  const replay = (id: number) => {
    if (playing === id) clips.stop()
    else void clips.play(id)
  }
  const pick = (id: string) => setPicked(p => (p.includes(id) ? p.filter(x => x !== id) : [...p, id]))

  const busy = useMemo(() => busyStations(lines, now), [lines, now])
  const fieldBusy = (f: AtcField) => f.stations.some(s => busy.has(s.id))
  const fieldLive = (f: AtcField) => f.stations.some(s => onAir[s.id])
  const shown = linesFor(lines, all, station, station ? null : field)
  const talking = Object.entries(onAir)
  const listening =
    tuned === 'all'
      ? `every frequency${withAtis ? '' : ' except ATIS'}`
      : tunedPicks.length
        ? tunedPicks.map(id => (byId.get(id) ? stationName(byId.get(id)!) : id)).join(', ')
        : `${current?.name ?? ''}${withAtis ? '' : ', all but ATIS'}`

  const sideControl = canSwitch ? (
    <div style={{ display: 'flex', border: '1px solid var(--border)', borderRadius: 4, overflow: 'hidden' }}>
      {(['blue', 'red'] as Side[]).map(s => (
        <button
          key={s}
          onClick={() => onSide(s)}
          aria-pressed={adminSide === s}
          style={{
            padding: '4px 12px', fontSize: '0.68rem', fontWeight: 700, letterSpacing: '0.06em', border: 'none', cursor: 'pointer',
            background: adminSide === s ? SIDE_BG[s] : 'var(--bg-elevated)', color: adminSide === s ? '#fff' : 'var(--text-dim)',
          }}
        >
          {s.toUpperCase()}
        </button>
      ))}
    </div>
  ) : (
    <span style={{ padding: '4px 12px', fontSize: '0.68rem', fontWeight: 700, letterSpacing: '0.06em', borderRadius: 4, background: SIDE_BG[side], color: '#fff' }}>
      {side.toUpperCase()}
    </span>
  )

  return (
    <div style={{ display: 'flex', flexDirection: 'column', flex: 1, minWidth: 0, minHeight: 0, overflow: 'hidden' }}>
      <PageHeader
        art="hornet"
        icon={Comms}
        title="ATC RADIO"
        sub={
          stations?.length
            ? `${fields.length} field${fields.length === 1 ? '' : 's'} on the air · ${all.length} frequencies · your coalition only`
            : 'your coalition\'s airfield controllers'
        }
        right={
          <div style={{ display: 'flex', gap: 8, alignItems: 'center', flexWrap: 'wrap' }}>
            {sideControl}
            {!!stations?.length && (
              <>
                <button className={listen ? 'vs-btn' : 'vs-btn vs-btn-outline'} onClick={toggleListen} aria-pressed={listen} title={listen ? 'Stop listening' : 'Listen to the frequencies live'}>
                  {listen ? <Square size={12} /> : <Headphones size={12} />}
                  {listen ? 'STOP' : 'LISTEN LIVE'}
                </button>
                <label style={{ display: 'flex', alignItems: 'center', gap: 6, fontSize: '0.66rem', color: 'var(--text-dim)' }} title="Volume">
                  VOL
                  <input type="range" min={0.05} max={1} step={0.05} value={volume} onChange={e => setVolume(Number(e.target.value))} style={{ width: 80 }} />
                </label>
              </>
            )}
          </div>
        }
      />
      <div style={{ flex: 1, minHeight: 0, overflow: 'auto', padding: '1.25rem', display: 'flex', flexDirection: 'column', gap: 12 }}>
        {stations === null || (error != null && !stations.length) ? (
          <QueryState
            isLoading={stations === null && error == null}
            isError={error != null}
            error={error}
            what="your coalition's ATC"
            onRetry={() => location.reload()}
            hint="The running bfdb may predate campaign ATC, or the dashboard cannot tell which side you are on."
          />
        ) : !stations.length ? (
          <Panel title="ATC IS OFF" icon={Comms}>
            <div style={{ fontSize: '0.8rem', color: 'var(--text-muted)', lineHeight: 1.6 }}>
              No controllers are on the air for your coalition. Campaign ATC is optional and this server may not run it;
              its fields come on the air as your side holds them. This page checks again every minute.
            </div>
          </Panel>
        ) : (
          <div style={{ display: 'grid', gridTemplateColumns: 'minmax(220px, 280px) minmax(0, 1fr)', gap: 12, alignItems: 'start' }}>
            <Panel title="FIELDS" icon={Comms} count={fields.length} bodyStyle={{ padding: 0 }}>
              <div style={{ padding: 8, borderBottom: '1px solid var(--border)', display: 'flex', alignItems: 'center', gap: 6 }}>
                <Search size={12} style={{ color: 'var(--text-dim)' }} />
                <input className="vs-input" style={{ flex: 1, minWidth: 0 }} placeholder="Field or frequency" value={query} onChange={e => setQuery(e.target.value)} aria-label="Find a field" />
              </div>
              <div style={{ maxHeight: '64vh', overflowY: 'auto' }}>
                <FieldRow label="All fields" active={!field && !station} live={talking.length > 0} busy={busy.size > 0} onClick={() => { setField(null); setStation(null) }} />
                {theatre.map(s => (
                  <FieldRow
                    key={s.id}
                    label={s.name}
                    sub={s.freq}
                    active={station === s.id}
                    live={!!onAir[s.id]}
                    busy={busy.has(s.id)}
                    onClick={() => { setField(null); setStation(s.id) }}
                  />
                ))}
                {shownFields.map(f => (
                  <FieldRow
                    key={f.name}
                    label={f.name}
                    sub={f.stations.find(s => s.position === 'tower')?.freq ?? f.stations[0]?.freq}
                    active={field === f.name && !station}
                    live={fieldLive(f)}
                    busy={fieldBusy(f)}
                    onClick={() => { setField(f.name); setStation(null) }}
                  />
                ))}
                {!shownFields.length && <div style={{ padding: 12, fontSize: '0.72rem', color: 'var(--text-dim)' }}>No field matches.</div>}
              </div>
            </Panel>

            <div style={{ display: 'flex', flexDirection: 'column', gap: 12, minWidth: 0 }}>
              {current && (
                <Panel title={current.name.toUpperCase()} icon={Comms} count={`${current.stations.length} freqs`}>
                  <div style={{ display: 'flex', flexWrap: 'wrap', gap: 6 }} role="group" aria-label={`${current.name} frequencies`}>
                    {current.stations.map(s => {
                      const on = tunedPicks.includes(s.id)
                      return (
                        <button
                          key={s.id}
                          onClick={() => pick(s.id)}
                          onDoubleClick={() => setStation(st => (st === s.id ? null : s.id))}
                          aria-pressed={on}
                          title={`${s.name} ${s.freq}: click to listen to it, double-click to show only it`}
                          style={{
                            display: 'flex', flexDirection: 'column', alignItems: 'flex-start', gap: 2, minWidth: 104,
                            padding: '6px 10px', cursor: 'pointer', borderRadius: 2,
                            border: `1px solid ${on ? 'var(--accent)' : station === s.id ? 'var(--accent-border)' : 'var(--border-light)'}`,
                            background: on ? 'var(--accent-glow)' : 'var(--bg-elevated)', color: 'var(--text)',
                          }}
                        >
                          <span style={{ display: 'flex', alignItems: 'center', gap: 6, fontSize: '0.66rem', letterSpacing: '0.08em', color: 'var(--text-muted)' }}>
                            {onAir[s.id] ? dot('var(--accent)') : busy.has(s.id) ? dot('var(--yellow, #eab308)') : null}
                            {positionName(s).toUpperCase()}
                          </span>
                          <span style={{ fontFamily: 'var(--font-mono)', fontSize: '0.86rem' }}>{s.freq}</span>
                        </button>
                      )
                    })}
                  </div>
                  <div style={{ marginTop: 8, fontSize: '0.7rem', color: 'var(--text-dim)', lineHeight: 1.5 }}>
                    Tune these in SRS to talk to {current.name}. Click a frequency to listen to just it; double-click to
                    show only its transcript. Departure releases you to Control (or GCI) after takeoff.
                  </div>
                </Panel>
              )}

              <Panel
                title="LIVE"
                icon={Headphones}
                size="sm"
                right={
                  <label style={{ display: 'flex', alignItems: 'center', gap: 6, fontSize: '0.66rem', color: 'var(--text-dim)' }}>
                    <input type="checkbox" checked={withAtis} onChange={e => setWithAtis(e.target.checked)} />
                    ATIS TOO
                  </label>
                }
              >
                <div style={{ display: 'flex', alignItems: 'center', gap: 10, flexWrap: 'wrap', fontSize: '0.76rem' }}>
                  {listen && (
                    <span style={{
                      fontFamily: 'var(--font-mono)', fontSize: '0.62rem', padding: '1px 6px',
                      background: connected ? 'var(--accent)' : 'var(--bg-elevated)', color: connected ? '#0a0d07' : 'var(--text-dim)',
                    }}>
                      {connected ? 'LIVE' : 'CONNECTING'}
                    </span>
                  )}
                  {listen && talking.length ? (
                    talking.map(([id, a]) => (
                      <span key={id}>
                        <span style={{ fontFamily: 'var(--font-mono)', fontSize: '0.66rem', color: 'var(--text-dim)', marginRight: 4 }}>
                          {byId.get(id) ? stationName(byId.get(id)!).toUpperCase() : ''}
                        </span>
                        <b>{a.who}</b>
                      </span>
                    ))
                  ) : (
                    <span style={{ color: 'var(--text-dim)' }}>
                      {listen ? `Listening to ${listening}. Quiet on frequency.` : `Press Listen live to hear ${listening}.`}
                    </span>
                  )}
                  {tunedPicks.length > 0 && (
                    <button className="vs-btn-ghost" style={{ padding: '2px 8px', fontSize: '0.62rem', cursor: 'pointer' }} onClick={() => setPicked([])}>
                      CLEAR PICKS
                    </button>
                  )}
                </div>
              </Panel>

              <Panel
                title={station ? `${byId.get(station)?.name ?? station} ${byId.get(station)?.freq ?? ''}` : current ? `${current.name.toUpperCase()} TRANSCRIPT` : 'TRANSCRIPT'}
                icon={Comms}
                count={shown.length}
                bodyStyle={{ padding: 0 }}
                right={station ? (
                  <button className="vs-btn-ghost" style={{ padding: '2px 8px', fontSize: '0.62rem', cursor: 'pointer' }} onClick={() => setStation(null)}>
                    SHOW ALL
                  </button>
                ) : undefined}
              >
                <Transcript lines={shown} byId={byId} showStation={!station} playing={playing} onPlay={replay} />
              </Panel>
            </div>
          </div>
        )}
      </div>
    </div>
  )
}
