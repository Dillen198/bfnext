import React, { useState, useMemo, useRef, useCallback } from 'react'
import { BRAND } from '../config/redstorm'
import { useQuery, useQueryClient } from '@tanstack/react-query'
import QueryState from '../components/QueryState'
import { kd, sl, fmtHours, fmtDuration, shownTag } from '../lib/format'
import { Link as RouterLink, useSearchParams } from 'react-router-dom'
import type { FlightRow } from '../replay/data'
import { api, type Pilot, type PilotSortie, type TheaterBreakdown, type PilotKill, type PilotDeploy, type PilotProgression, type Challenge } from '../api'
import PageHeader from '../components/PageHeader'
import { unitName, weaponName } from '@shared/web/names'
import SortieDetail from './SortieDetail'
import PilotCharts from './PilotCharts'
import { RivalsCard, CompareCard } from './PilotRivals'
import LogbookCard from '@shared/pilot/LogbookCard'
import { OUTCOME, outcomeOf, replayFor } from '../lib/sortie'
import { useAuth } from '../context/AuthContext'
import { useRoundNo } from '../lib/rounds'
import {
  Pilot as PilotIcon,
  KillFeed as KillIcon,
  Award,
  Aircraft,
  Shield,
  Supply,
  Search,
  Clock,
  ChevronLeft,
  ChevronRight,
  Link,
  RotateCcw,
  ChevronDown,
  ChevronUp,
  PlayCircle,
} from '@icons'

// ── Helpers ──────────────────────────────────────────────────────────────────

function fmtTime(iso: string): string {
  return new Date(iso).toLocaleTimeString([], { hour: '2-digit', minute: '2-digit', hour12: false })
}

function fmtDate(iso: string): string {
  const d = new Date(iso)
  return `${d.getFullYear()}-${String(d.getMonth() + 1).padStart(2, '0')}-${String(d.getDate()).padStart(2, '0')}`
}

function bestStreak(sorties: PilotSortie[]): number {
  let best = 0, cur = 0
  for (const s of sorties) {
    if (s.landed) { cur++; best = Math.max(best, cur) } else { cur = 0 }
  }
  return best
}

function curStreak(sorties: PilotSortie[]): number {
  let cur = 0
  for (let i = sorties.length - 1; i >= 0; i--) {
    if (sorties[i].landed) cur++; else break
  }
  return cur
}

function mostFlownAircraft(sorties: PilotSortie[]): string | null {
  const counts: Record<string, number> = {}
  for (const s of sorties) counts[s.aircraft] = (counts[s.aircraft] ?? 0) + 1
  let best: string | null = null, bestN = 0
  for (const [ac, n] of Object.entries(counts)) {
    if (n > bestN) { bestN = n; best = ac }
  }
  return best
}

// Aircraft image: served from /images/aircraft/{type}.jpg
// Falls back to a placeholder icon if not found
function AircraftImage({ type }: { type: string }) {
  const [err, setErr] = useState(false)
  const src = `/images/aircraft/${encodeURIComponent(type)}.jpg`
  if (err) {
    return (
      <div style={{ width: '100%', aspectRatio: '16 / 9', display: 'flex', alignItems: 'center', justifyContent: 'center', opacity: 0.15 }}>
        <Aircraft size={64} />
      </div>
    )
  }
  return (
    <img
      src={src}
      alt={unitName(type)}
      onError={() => setErr(true)}
      style={{ width: '100%', aspectRatio: '16 / 9', objectFit: 'cover', display: 'block' }}
    />
  )
}

// ── Sub-components ────────────────────────────────────────────────────────────

type SortDir = 'asc' | 'desc'

function SortHeader<T extends string>({
  col, label, sort, setSort,
}: {
  col: T
  label: string
  sort: { col: T; dir: SortDir }
  setSort: (s: { col: T; dir: SortDir }) => void
}) {
  const active = sort.col === col
  return (
    <th
      onClick={() => setSort({ col, dir: active && sort.dir === 'desc' ? 'asc' : 'desc' })}
      style={{
        padding: '6px 10px', fontSize: '0.625rem', color: active ? 'var(--accent)' : 'var(--text-dim)',
        letterSpacing: '0.14em', textTransform: 'uppercase', textAlign: 'left',
        fontWeight: 600, cursor: 'pointer', userSelect: 'none', whiteSpace: 'nowrap',
        borderBottom: '1px solid var(--border)',
      }}
    >
      <span className="flex items-center gap-1">
        {label}
        {active
          ? sort.dir === 'desc'
            ? <ChevronDown size={9} />
            : <ChevronUp size={9} />
          : <ChevronDown size={9} style={{ opacity: 0.3 }} />}
      </span>
    </th>
  )
}

// ── Flight log ────────────────────────────────────────────────────────────────

type SortieCol = 'date' | 'aircraft' | 'duration' | 'kills' | 'outcome'

// Sorts best-to-worst ending.
const OUTCOME_RANK = { landed: 3, no_landing: 2, lost: 1, killed: 0 } as const

function FlightLog({ ucid, sorties, breakdown, replays }: { ucid: string; sorties: PilotSortie[]; breakdown: TheaterBreakdown[]; replays: FlightRow[] }) {
  const [sort, setSort] = useState<{ col: SortieCol; dir: SortDir }>({ col: 'date', dir: 'desc' })
  const [page, setPage] = useState(0)
  const [open, setOpen] = useState<number | null>(null)
  // The table scrolls sideways in a narrow card; an open sortie is pinned to
  // the visible width instead of the table's, so none of it scrolls away.
  // A callback ref, since the table mounts only once the sorties arrive.
  const [boxW, setBoxW] = useState<number | null>(null)
  const observer = useRef<ResizeObserver | null>(null)
  const scrollRef = useCallback((el: HTMLDivElement | null) => {
    observer.current?.disconnect()
    observer.current = null
    if (!el) return
    observer.current = new ResizeObserver(() => setBoxW(el.clientWidth))
    observer.current.observe(el)
  }, [])
  const PER_PAGE = 10

  const roundNum = useRoundNo()
  const ridToScenario = useMemo(() => {
    const m: Record<number, string> = {}
    for (const r of breakdown) m[r.round_id] = r.scenario
    return m
  }, [breakdown])

  const sorted = useMemo(() => {
    const arr = [...sorties]
    arr.sort((a, b) => {
      let v = 0
      if (sort.col === 'date')     v = a.takeoff.localeCompare(b.takeoff)
      if (sort.col === 'aircraft') v = unitName(a.aircraft).localeCompare(unitName(b.aircraft))
      if (sort.col === 'duration') v = a.duration_secs - b.duration_secs
      if (sort.col === 'outcome')  v = OUTCOME_RANK[outcomeOf(a)] - OUTCOME_RANK[outcomeOf(b)]
      if (sort.col === 'kills')    v = ((a.air_kills ?? 0) + (a.ground_kills ?? 0)) - ((b.air_kills ?? 0) + (b.ground_kills ?? 0))
      return sort.dir === 'desc' ? -v : v
    })
    return arr
  }, [sorties, sort])

  const totalPages = Math.ceil(sorted.length / PER_PAGE)
  const page_sorties = sorted.slice(page * PER_PAGE, (page + 1) * PER_PAGE)

  const cell: React.CSSProperties = { padding: '5px 10px', fontSize: '0.67rem', color: 'var(--text-muted)', borderBottom: '1px solid var(--border)' }

  return (
    <div className="vs-card">
      <div className="flex items-center gap-2 px-4 pt-4 pb-3" style={{ borderBottom: '1px solid var(--border)' }}>
        <Clock size={12} style={{ color: 'var(--accent)' }} />
        <span style={{ fontSize: '0.65rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase' }}>
          Flight Log
        </span>
        <span className="ml-auto font-mono" style={{ fontSize: '0.625rem', color: 'var(--text-dim)' }}>
          {sorties.length} sorties
        </span>
        {/* Pagination */}
        {totalPages > 1 && (
          <div className="flex items-center gap-1 ml-2">
            <button aria-label="Previous page" className="vs-touch-target" onClick={() => setPage(p => Math.max(0, p - 1))} disabled={page === 0}
              style={{ background: 'none', border: 'none', color: page === 0 ? 'var(--border-light)' : 'var(--text-dim)', cursor: page === 0 ? 'default' : 'pointer', padding: 0 }}>
              <ChevronLeft size={12} />
            </button>
            <span style={{ fontSize: '0.625rem', color: 'var(--text-dim)', fontFamily: 'monospace' }}>
              {page + 1} / {totalPages}
            </span>
            <button aria-label="Next page" className="vs-touch-target" onClick={() => setPage(p => Math.min(totalPages - 1, p + 1))} disabled={page === totalPages - 1}
              style={{ background: 'none', border: 'none', color: page === totalPages - 1 ? 'var(--border-light)' : 'var(--text-dim)', cursor: page === totalPages - 1 ? 'default' : 'pointer', padding: 0 }}>
              <ChevronRight size={12} />
            </button>
          </div>
        )}
      </div>
      {sorties.length === 0 ? (
        <div style={{ padding: '1.5rem', textAlign: 'center', color: 'var(--text-dim)', fontSize: '0.7rem' }}>No sorties recorded</div>
      ) : (
        <div ref={scrollRef} style={{ overflowX: 'auto', WebkitOverflowScrolling: 'touch' }}>
        <table style={{ width: '100%', minWidth: 620, borderCollapse: 'collapse' }}>
          <thead>
            <tr style={{ background: 'rgba(0,0,0,0.2)' }}>
              <SortHeader col="date" label="Date" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="aircraft" label="Aircraft" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <th style={{ padding: '6px 10px', fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase', fontWeight: 600, textAlign: 'left', borderBottom: '1px solid var(--border)' }}>Theater</th>
              <th style={{ padding: '6px 10px', fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase', fontWeight: 600, textAlign: 'left', borderBottom: '1px solid var(--border)' }}>Takeoff</th>
              <th style={{ padding: '6px 10px', fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase', fontWeight: 600, textAlign: 'left', borderBottom: '1px solid var(--border)' }}>End</th>
              <SortHeader col="duration" label="Duration" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="kills" label="Kills" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="outcome" label="Outcome" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <th style={{ padding: '6px 10px', fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase', fontWeight: 600, textAlign: 'left', borderBottom: '1px solid var(--border)' }}>Replay</th>
            </tr>
          </thead>
          <tbody>
            {page_sorties.map((s, i) => {
              const id = s.sortie_id
              const isOpen = id !== undefined && open === id
              const out = OUTCOME[outcomeOf(s)]
              const replay = replayFor(s, replays)
              return (
              <React.Fragment key={id ?? i}>
              <tr
                onClick={id === undefined ? undefined : () => setOpen(isOpen ? null : id)}
                aria-expanded={id === undefined ? undefined : isOpen}
                title={id === undefined ? undefined : isOpen ? 'Hide sortie details' : 'Show sortie details'}
                style={{
                  background: isOpen ? 'var(--accent-glow)' : i % 2 === 0 ? 'transparent' : 'rgba(0,0,0,0.12)',
                  cursor: id === undefined ? undefined : 'pointer',
                }}>
                <td style={{ ...cell, fontFamily: 'monospace', color: 'var(--text-dim)' }}>{fmtDate(s.takeoff)}</td>
                <td style={{ ...cell, color: 'var(--blue)' }} title={s.aircraft}>{unitName(s.aircraft)}</td>
                <td style={{ ...cell, color: 'var(--text-muted)' }}>{ridToScenario[s.round_id] ?? `Round ${roundNum(s.round_id)}`}</td>
                <td style={{ ...cell, fontFamily: 'monospace' }}>{fmtTime(s.takeoff)}</td>
                <td style={{ ...cell, fontFamily: 'monospace' }}>{s.land ? fmtTime(s.land) : '—'}</td>
                <td style={{ ...cell, fontFamily: 'monospace', color: s.duration_secs > 0 ? 'var(--text)' : 'var(--text-dim)' }}>{fmtDuration(s.duration_secs)}</td>
                <td style={{ ...cell, fontFamily: 'monospace', whiteSpace: 'nowrap' }}>
                  {s.air_kills === undefined ? '—' : (
                    <>
                      <span style={{ color: s.air_kills ? 'var(--blue)' : 'var(--text-dim)' }} title="Air-to-air">{s.air_kills}</span>
                      <span style={{ color: 'var(--text-dim)' }}> / </span>
                      <span style={{ color: s.ground_kills ? 'var(--orange)' : 'var(--text-dim)' }} title="Air-to-ground">{s.ground_kills ?? 0}</span>
                    </>
                  )}
                </td>
                <td style={cell}>
                  <span style={{ color: out.color, fontSize: '0.62rem', letterSpacing: '0.06em', whiteSpace: 'nowrap' }}>{out.label}</span>
                </td>
                <td style={cell}>
                  {(() => {
                    const r = replay
                    return r ? (
                      <RouterLink
                        onClick={e => e.stopPropagation()}
                        to={`/replay/${encodeURIComponent(r.rec)}?focus=${r.i}`}
                        style={{ display: 'inline-flex', alignItems: 'center', gap: 4, color: 'var(--accent-bright)', fontSize: '0.62rem', letterSpacing: '0.08em', textDecoration: 'none' }}
                      >
                        <PlayCircle size={12} /> WATCH
                      </RouterLink>
                    ) : <span style={{ color: 'var(--text-dim)' }}>—</span>
                  })()}
                </td>
              </tr>
              {isOpen && (
                <tr>
                  <td colSpan={9} style={{ padding: 0, borderBottom: '1px solid var(--border)' }}>
                    <div style={{ position: 'sticky', left: 0, width: boxW ?? undefined }}>
                      <SortieDetail ucid={ucid} sortieId={id} replay={replay} />
                    </div>
                  </td>
                </tr>
              )}
              </React.Fragment>
              )
            })}
          </tbody>
        </table>
        </div>
      )}
    </div>
  )
}

// ── Kill log ──────────────────────────────────────────────────────────────────

type KillCol = 'time' | 'target_type' | 'weapon' | 'victim'

function KillLog({ kills, allPilots, breakdown }: {
  kills: PilotKill[]
  allPilots: Pilot[]
  breakdown: TheaterBreakdown[]
}) {
  const [sort, setSort] = useState<{ col: KillCol; dir: SortDir }>({ col: 'time', dir: 'desc' })
  const [page, setPage] = useState(0)
  const PER_PAGE = 15

  const roundNum = useRoundNo()
  const ridToScenario = useMemo(() => {
    const m: Record<number, string> = {}
    for (const r of breakdown) m[r.round_id] = r.scenario
    return m
  }, [breakdown])

  const ucidToName = useMemo(() => {
    const m: Record<string, string> = {}
    for (const p of allPilots) m[p.ucid] = p.name
    return m
  }, [allPilots])

  const sorted = useMemo(() => {
    const arr = [...kills]
    arr.sort((a, b) => {
      let v = 0
      if (sort.col === 'time')        v = a.time.localeCompare(b.time)
      if (sort.col === 'target_type') v = unitName(a.target_type).localeCompare(unitName(b.target_type))
      if (sort.col === 'weapon')      v = weaponName(a.weapon).localeCompare(weaponName(b.weapon))
      if (sort.col === 'victim')      v = (a.victim_ucid ?? '').localeCompare(b.victim_ucid ?? '')
      return sort.dir === 'desc' ? -v : v
    })
    return arr
  }, [kills, sort])

  const victimSideColor = (side: string) => side === 'Blue' ? 'var(--blue)' : side === 'Red' ? 'var(--red)' : 'var(--text-dim)'

  const totalPages = Math.ceil(sorted.length / PER_PAGE)
  const page_kills = sorted.slice(page * PER_PAGE, (page + 1) * PER_PAGE)

  const cell: React.CSSProperties = { padding: '5px 10px', fontSize: '0.67rem', color: 'var(--text-muted)', borderBottom: '1px solid var(--border)' }

  return (
    <div className="vs-card">
      <div className="flex items-center gap-2 px-4 pt-4 pb-3" style={{ borderBottom: '1px solid var(--border)' }}>
        <KillIcon size={12} style={{ color: 'var(--accent)' }} />
        <span style={{ fontSize: '0.65rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase' }}>
          Kill Log
        </span>
        <span className="ml-auto font-mono" style={{ fontSize: '0.625rem', color: 'var(--text-dim)' }}>
          {kills.length} kills
        </span>
        {totalPages > 1 && (
          <div className="flex items-center gap-1 ml-2">
            <button aria-label="Previous page" className="vs-touch-target" onClick={() => setPage(p => Math.max(0, p - 1))} disabled={page === 0}
              style={{ background: 'none', border: 'none', color: page === 0 ? 'var(--border-light)' : 'var(--text-dim)', cursor: page === 0 ? 'default' : 'pointer', padding: 0 }}>
              <ChevronLeft size={12} />
            </button>
            <span style={{ fontSize: '0.625rem', color: 'var(--text-dim)', fontFamily: 'monospace' }}>
              {page + 1} / {totalPages}
            </span>
            <button aria-label="Next page" className="vs-touch-target" onClick={() => setPage(p => Math.min(totalPages - 1, p + 1))} disabled={page === totalPages - 1}
              style={{ background: 'none', border: 'none', color: page === totalPages - 1 ? 'var(--border-light)' : 'var(--text-dim)', cursor: page === totalPages - 1 ? 'default' : 'pointer', padding: 0 }}>
              <ChevronRight size={12} />
            </button>
          </div>
        )}
      </div>
      {kills.length === 0 ? (
        <div style={{ padding: '1.5rem', textAlign: 'center', color: 'var(--text-dim)', fontSize: '0.7rem' }}>No kills recorded</div>
      ) : (
        <div style={{ overflowX: 'auto', WebkitOverflowScrolling: 'touch' }}>
        <table style={{ width: '100%', minWidth: 560, borderCollapse: 'collapse' }}>
          <thead>
            <tr style={{ background: 'rgba(0,0,0,0.2)' }}>
              <SortHeader col="time" label="Zulu" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="target_type" label="Target Unit" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="victim" label="Victim Pilot" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <th style={{ padding: '6px 10px', fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase', fontWeight: 600, textAlign: 'left', borderBottom: '1px solid var(--border)' }}>Airframe</th>
              <SortHeader col="weapon" label="Weapon" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <th style={{ padding: '6px 10px', fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase', fontWeight: 600, textAlign: 'left', borderBottom: '1px solid var(--border)' }}>Theater</th>
            </tr>
          </thead>
          <tbody>
            {page_kills.map((k, i) => {
              const victimName = k.victim_ucid ? (ucidToName[k.victim_ucid] ?? 'Unknown') : null
              return (
                <tr key={i} style={{ background: i % 2 === 0 ? 'transparent' : 'rgba(0,0,0,0.12)' }}>
                  <td style={{ ...cell, fontFamily: 'monospace', color: 'var(--text-dim)', whiteSpace: 'nowrap' }}>
                    {fmtDate(k.time)} {fmtTime(k.time)}
                  </td>
                  <td style={{ ...cell }}>
                    <span style={{ color: victimSideColor(k.victim_side), fontSize: '0.6em' }}>●</span>
                    {' '}
                    <span style={{ color: 'var(--text-muted)' }} title={k.target_type ?? undefined}>{k.target_type ? unitName(k.target_type) : '—'}</span>
                  </td>
                  <td style={cell}>
                    {victimName ? (
                      <span style={{ color: 'var(--accent)', fontWeight: 600 }}>{victimName}</span>
                    ) : (
                      <span style={{ color: 'var(--text-dim)' }}>AI / env</span>
                    )}
                  </td>
                  <td style={{ ...cell, color: 'var(--blue)', fontFamily: 'monospace', whiteSpace: 'nowrap' }}>
                    {k.killer_airframe ? (
                      <span style={{ display: 'flex', alignItems: 'center', gap: 3 }} title={k.killer_airframe}>
                        <Aircraft size={9} style={{ opacity: 0.6 }} />
                        {unitName(k.killer_airframe)}
                      </span>
                    ) : <span style={{ color: 'var(--text-dim)' }}>—</span>}
                  </td>
                  <td style={{ ...cell, color: 'var(--yellow)', fontFamily: 'monospace' }} title={k.weapon ?? undefined}>{k.weapon ? weaponName(k.weapon) : <span style={{ color: 'var(--text-dim)' }}>—</span>}</td>
                  <td style={{ ...cell, color: 'var(--text-dim)' }}>{ridToScenario[k.round_id] ?? `Round ${roundNum(k.round_id)}`}</td>
                </tr>
              )
            })}
          </tbody>
        </table>
        </div>
      )}
    </div>
  )
}

// ── Deploy log ────────────────────────────────────────────────────────────────

type DeployCol = 'time' | 'deployable' | 'aircraft' | 'method'

function DeployLog({ deploys, total }: { deploys: PilotDeploy[]; total: number }) {
  const [sort, setSort] = useState<{ col: DeployCol; dir: SortDir }>({ col: 'time', dir: 'desc' })
  const [page, setPage] = useState(0)
  const PER_PAGE = 15

  const sorted = useMemo(() => {
    const arr = [...deploys]
    arr.sort((a, b) => {
      let v = 0
      if (sort.col === 'time')       v = a.time.localeCompare(b.time)
      if (sort.col === 'deployable') v = a.deployable.localeCompare(b.deployable)
      if (sort.col === 'aircraft')   v = unitName(a.aircraft).localeCompare(unitName(b.aircraft))
      if (sort.col === 'method')     v = (a.method ?? '').localeCompare(b.method ?? '')
      return sort.dir === 'desc' ? -v : v
    })
    return arr
  }, [deploys, sort])

  const totalPages = Math.ceil(sorted.length / PER_PAGE)
  const page_deploys = sorted.slice(page * PER_PAGE, (page + 1) * PER_PAGE)

  const cell: React.CSSProperties = { padding: '5px 10px', fontSize: '0.67rem', color: 'var(--text-muted)', borderBottom: '1px solid var(--border)' }

  const methodBadge = (method: string | null) => {
    if (method === 'AirDrop') return <span style={{ color: 'var(--blue)', fontSize: '0.62rem', letterSpacing: '0.06em' }}>▼ Air Drop</span>
    if (method === 'ManualUnpack') return <span style={{ color: 'var(--accent)', fontSize: '0.62rem', letterSpacing: '0.06em' }}>✋ Manual Unpack</span>
    return <span style={{ color: 'var(--text-dim)' }}>—</span>
  }

  return (
    <div className="vs-card">
      <div className="flex items-center gap-2 px-4 pt-4 pb-3" style={{ borderBottom: '1px solid var(--border)' }}>
        <Supply size={12} style={{ color: 'var(--accent)' }} />
        <span style={{ fontSize: '0.65rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase' }}>
          Deploy Log
        </span>
        <span className="ml-auto font-mono" style={{ fontSize: '0.625rem', color: 'var(--text-dim)' }}>
          {deploys.length} deploys
          {total > deploys.length && ` (+${total - deploys.length} before logging)`}
        </span>
        {totalPages > 1 && (
          <div className="flex items-center gap-1 ml-2">
            <button aria-label="Previous page" className="vs-touch-target" onClick={() => setPage(p => Math.max(0, p - 1))} disabled={page === 0}
              style={{ background: 'none', border: 'none', color: page === 0 ? 'var(--border-light)' : 'var(--text-dim)', cursor: page === 0 ? 'default' : 'pointer', padding: 0 }}>
              <ChevronLeft size={12} />
            </button>
            <span style={{ fontSize: '0.625rem', color: 'var(--text-dim)', fontFamily: 'monospace' }}>
              {page + 1} / {totalPages}
            </span>
            <button aria-label="Next page" className="vs-touch-target" onClick={() => setPage(p => Math.min(totalPages - 1, p + 1))} disabled={page === totalPages - 1}
              style={{ background: 'none', border: 'none', color: page === totalPages - 1 ? 'var(--border-light)' : 'var(--text-dim)', cursor: page === totalPages - 1 ? 'default' : 'pointer', padding: 0 }}>
              <ChevronRight size={12} />
            </button>
          </div>
        )}
      </div>
      {deploys.length === 0 ? (
        <div style={{ padding: '1.5rem', textAlign: 'center', color: 'var(--text-dim)', fontSize: '0.7rem' }}>
          {total > 0 ? `${total} deploy${total === 1 ? '' : 's'} recorded before per-deploy logging was added` : 'No deploys recorded'}
        </div>
      ) : (
        <div style={{ overflowX: 'auto', WebkitOverflowScrolling: 'touch' }}>
        <table style={{ width: '100%', minWidth: 420, borderCollapse: 'collapse' }}>
          <thead>
            <tr style={{ background: 'rgba(0,0,0,0.2)' }}>
              <SortHeader col="time" label="When" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="deployable" label="What" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="aircraft" label="Aircraft" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
              <SortHeader col="method" label="Method" sort={sort} setSort={s => { setSort(s); setPage(0) }} />
            </tr>
          </thead>
          <tbody>
            {page_deploys.map((d, i) => (
              <tr key={i} style={{ background: i % 2 === 0 ? 'transparent' : 'rgba(0,0,0,0.12)' }}>
                <td style={{ ...cell, fontFamily: 'monospace', color: 'var(--text-dim)', whiteSpace: 'nowrap' }}>
                  {fmtDate(d.time)} {fmtTime(d.time)}
                </td>
                <td style={{ ...cell, color: 'var(--text)' }}>{d.deployable}</td>
                <td style={{ ...cell, color: 'var(--blue)', fontFamily: 'monospace' }} title={d.aircraft ?? undefined}>
                  {d.aircraft ? unitName(d.aircraft) : <span style={{ color: 'var(--text-dim)' }}>—</span>}
                </td>
                <td style={cell}>{methodBadge(d.method)}</td>
              </tr>
            ))}
          </tbody>
        </table>
        </div>
      )}
    </div>
  )
}

// ── Progression ───────────────────────────────────────────────────────────────

function ChallengeRow({ c }: { c: Challenge }) {
  const pct = Math.min(100, (c.progress / Math.max(1, c.goal)) * 100)
  return (
    <div style={{ display: 'grid', gap: 3 }}>
      <div className="flex items-center gap-2" style={{ fontSize: '0.68rem' }}>
        <span style={{ color: c.done ? 'var(--accent)' : 'var(--text)' }}>{c.done ? '✓ ' : ''}{c.label}</span>
        <span className="ml-auto font-mono" style={{ color: 'var(--text-dim)' }}>{c.progress}/{c.goal} · +{c.xp} XP</span>
      </div>
      <div style={{ height: 4, background: 'var(--border)', borderRadius: 2 }}>
        <div style={{ width: `${pct}%`, height: '100%', background: 'var(--accent)', borderRadius: 2 }} />
      </div>
    </div>
  )
}

/** The pilot card, drawn in the page's own theme. bfdb renders the same card
 *  as a PNG for sharing (Discord `/card`); the page links to that rather than
 *  showing it, so the card here follows the theme and never shows a stale
 *  image from an older server. */
function PilotCardView({ pilot, p }: { pilot: Pilot; p: PilotProgression }) {
  const logistics = pilot.repairs + pilot.supply_transfers + pilot.troops + pilot.farps + pilot.deploys
  const badges = p.achievements.filter(a => a.tier > 0).length
  const stats: [string, string | number][] = [
    ['Air kills', pilot.air_kills],
    ['Ground kills', pilot.ground_kills],
    ['Captures', pilot.captures],
    ['Logistics', logistics],
    ['K/D', kd(pilot.air_kills, pilot.ground_kills, pilot.deaths)],
    ['Flight time', fmtHours(pilot.hours)],
  ]
  return (
    <div style={{
      position: 'relative', background: 'var(--bg-card-solid)', border: '1px solid var(--border-light)',
      borderLeft: '3px solid var(--accent)', borderRadius: 2, padding: '14px 16px 12px',
      boxShadow: 'inset 0 2px 0 var(--accent-border)',
    }}>
      <div className="flex items-start gap-3">
        <div style={{ minWidth: 0 }}>
          <div style={{ fontFamily: 'var(--font-display)', fontSize: '1.7rem', letterSpacing: '0.06em', lineHeight: 1.05, color: 'var(--text)', overflowWrap: 'anywhere' }}>
            {p.squadron && <span style={{ color: 'var(--accent-bright)' }}>{shownTag(p.squadron)} </span>}
            {pilot.name}
          </div>
          <div className="font-mono" style={{ fontSize: '0.62rem', letterSpacing: '0.12em', color: 'var(--accent-bright)', marginTop: 4 }}>
            LEVEL {p.level} · {p.xp.toLocaleString()} XP · {badges} ACHIEVEMENT{badges === 1 ? '' : 'S'}
          </div>
        </div>
        <span className="ml-auto" style={{ fontSize: '0.625rem', letterSpacing: '0.24em', color: 'var(--text-dim)', whiteSpace: 'nowrap' }}>{BRAND.name.toUpperCase()}</span>
      </div>
      <div style={{ height: 1, background: 'var(--border-light)', margin: '12px 0 10px' }} />
      <div style={{ display: 'grid', gridTemplateColumns: 'repeat(auto-fit, minmax(84px, 1fr))', gap: '10px 12px' }}>
        {stats.map(([name, value]) => (
          <div key={name}>
            <div className="rsr-fig" style={{ fontSize: '1.45rem', whiteSpace: 'nowrap' }}>{value}</div>
            <div style={{ fontSize: '0.625rem', letterSpacing: '0.12em', textTransform: 'uppercase', color: 'var(--text-dim)', marginTop: 1 }}>{name}</div>
          </div>
        ))}
      </div>
    </div>
  )
}

function ProgressionCard({ p, dim, ucid, pilot }: { p: PilotProgression; dim: React.CSSProperties; ucid: string; pilot: Pilot }) {
  const span = Math.max(1, p.next_level_xp - p.level_xp)
  const pct = Math.min(100, ((p.xp - p.level_xp) / span) * 100)
  return (
    <div className="vs-card p-0">
      <div className="flex items-center gap-2 px-4 pt-4 pb-3" style={{ borderBottom: '1px solid var(--border)' }}>
        <Shield size={12} style={{ color: 'var(--accent)' }} />
        <span style={dim}>Progression</span>
        <span className="ml-auto font-mono" style={{ fontSize: '0.7rem', color: 'var(--text)' }}>
          {p.squadron ? `${shownTag(p.squadron)} · ` : ''}LEVEL {p.level} · {p.xp.toLocaleString()} XP
        </span>
        <a href={api.pilotCardUrl(ucid)} target="_blank" rel="noreferrer" title="Open the card image to share (Discord /card posts the same one)"
          style={{ fontSize: '0.625rem', letterSpacing: '0.1em', color: 'var(--accent-bright)', textDecoration: 'none', whiteSpace: 'nowrap' }}>
          SHARE CARD ↗
        </a>
      </div>
      <div className="p-3 space-y-3">
        <PilotCardView pilot={pilot} p={p} />
        <div>
          <div style={{ height: 6, background: 'var(--border)', borderRadius: 3 }}>
            <div style={{ width: `${pct}%`, height: '100%', background: 'var(--accent)', borderRadius: 3 }} />
          </div>
          <div className="font-mono" style={{ fontSize: '0.625rem', color: 'var(--text-dim)', marginTop: 3 }}>
            {(p.next_level_xp - p.xp).toLocaleString()} XP to level {p.level + 1}
          </div>
        </div>
        <div className="grid gap-3" style={{ gridTemplateColumns: 'repeat(auto-fit, minmax(220px, 1fr))' }}>
          <div className="space-y-2">
            <span style={dim}>Today</span>
            {p.daily.map(c => <ChallengeRow key={c.label} c={c} />)}
          </div>
          <div className="space-y-2">
            <span style={dim}>This week</span>
            {p.weekly.map(c => <ChallengeRow key={c.label} c={c} />)}
          </div>
        </div>
        <div className="grid gap-2" style={{ gridTemplateColumns: 'repeat(auto-fit, minmax(180px, 1fr))' }}>
          {p.achievements.map(a => (
            <div key={a.key} className="vs-card" style={{ padding: '6px 8px', fontSize: '0.66rem', opacity: a.tier > 0 ? 1 : 0.55 }}>
              <div style={{ color: 'var(--text)' }}>{a.label}</div>
              <div className="font-mono" style={{ color: 'var(--text-dim)' }}>
                Tier {a.tier}/{a.max_tier} · {a.value}{a.next != null ? ` (next ${a.next})` : ''}
              </div>
            </div>
          ))}
        </div>
      </div>
    </div>
  )
}

// ── Theater breakdown ─────────────────────────────────────────────────────────

function TheaterCard({ td }: { td: TheaterBreakdown }) {
  const roundNum = useRoundNo()
  const kd_val = kd(td.air_kills, td.ground_kills, td.deaths)
  const kd_color = td.deaths === 0 ? 'var(--green)' : parseFloat(kd_val) >= 5 ? 'var(--green)' : parseFloat(kd_val) >= 2 ? 'var(--accent)' : 'var(--red)'
  const dim: React.CSSProperties = { fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.1em', textTransform: 'uppercase' }
  const statRow = (label: string, value: string | number, highlight?: string) => (
    <div className="flex justify-between items-center" style={{ padding: '3px 0', borderBottom: '1px solid var(--border)' }}>
      <span style={dim}>{label}</span>
      <span style={{ fontSize: '0.7rem', color: highlight ?? 'var(--text-muted)', fontFamily: 'monospace', fontWeight: 600 }}>{value}</span>
    </div>
  )

  return (
    <div className="vs-card p-0" style={{ overflow: 'hidden' }}>
      {/* Header */}
      <div className="px-3 py-2.5" style={{ background: 'rgba(0,0,0,0.25)', borderBottom: '1px solid var(--border)' }}>
        <div style={{ fontSize: '0.78rem', color: 'var(--text)', fontWeight: 700, letterSpacing: '0.04em' }}>
          {td.scenario || `Round ${roundNum(td.round_id)}`}
        </div>
        <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', marginTop: '0.1rem' }}>
          Round #{roundNum(td.round_id)}
        </div>
      </div>
      <div className="px-3 py-2">
        {statRow('A/A Kills', td.air_kills, 'var(--blue)')}
        {statRow('A/G Kills', td.ground_kills, 'var(--orange)')}
        {statRow('Total Kills', td.air_kills + td.ground_kills, 'var(--text)')}
        {statRow('AA K/D', td.deaths > 0 ? (td.air_kills / td.deaths).toFixed(2) : td.air_kills > 0 ? '∞' : '0.00')}
        {statRow('AG K/D', td.deaths > 0 ? (td.ground_kills / td.deaths).toFixed(2) : td.ground_kills > 0 ? '∞' : '0.00')}
        {statRow('K/D Ratio', kd_val, kd_color)}
        {statRow('Deaths', td.deaths, td.deaths > 0 ? 'var(--red)' : 'var(--text-dim)')}
        {statRow('Captures', td.captures, td.captures > 0 ? 'var(--yellow)' : undefined)}
        {statRow('Hours', fmtHours(td.hours))}
      </div>
    </div>
  )
}

// ── Main component ────────────────────────────────────────────────────────────

export default function Pilots() {
  const { user } = useAuth()
  const queryClient = useQueryClient()
  const [searchParams] = useSearchParams()
  const { data: pilots = [], isLoading, isError, error, refetch } = useQuery({
    queryKey: ['leaderboard'],
    queryFn: api.leaderboard,
    refetchInterval: 60_000,
  })
  // What the user picked or typed; null until they do. Until then the page
  // shows the pilot from ?ucid=, else the signed-in user's own record.
  const [picked, setSelected] = useState<string | null>(null)
  const [typed, setSearch] = useState<string | null>(null)
  // Set once the user empties the box, so the default does not come back.
  const [cleared, setCleared] = useState(false)
  const [searchFocus, setSearchFocus] = useState(false)

  const paramUcid = searchParams.get('ucid')
  const auto = useMemo(() => {
    if (pilots.length === 0) return null
    const ucid = paramUcid ?? user?.ucid
    return ucid ? { ucid, name: pilots.find(p => p.ucid === ucid)?.name ?? '' } : null
  }, [pilots, paramUcid, user?.ucid])
  const followAuto = picked === null && !cleared
  const selected = followAuto ? auto?.ucid ?? null : picked
  const search = typed ?? (followAuto ? auto?.name ?? '' : '')
  const clearSelection = () => { setSelected(null); setCleared(true) }

  const pilot = pilots.find(p => p.ucid === selected) ?? null
  const pilotRank = pilot ? pilots.findIndex(p => p.ucid === pilot.ucid) + 1 : null

  // Search results shown as dropdown
  const showDropdown = searchFocus && search.length > 0
  const filtered = pilots.filter(p => p.name.toLowerCase().includes(search.toLowerCase())).slice(0, 12)

  // Pilot detail queries (only when pilot selected)
  const { data: sorties = [] } = useQuery({
    queryKey: ['pilot-sorties', selected],
    queryFn: () => api.pilotSorties(selected!),
    enabled: !!selected,
  })
  const { data: breakdown = [] } = useQuery({
    queryKey: ['pilot-breakdown', selected],
    queryFn: () => api.pilotBreakdown(selected!),
    enabled: !!selected,
  })
  const { data: progression } = useQuery({
    queryKey: ['pilot-progression', selected],
    queryFn: () => api.pilotProgression(selected!),
    enabled: !!selected,
    // An older bfdb has no progression route.
    retry: false,
  })
  const { data: kills = [] } = useQuery({
    queryKey: ['pilot-kills', selected],
    queryFn: () => api.pilotKills(selected!),
    enabled: !!selected,
  })
  const { data: replays = [] } = useQuery({
    queryKey: ['pilot-replays', selected],
    queryFn: () => api.pilotReplays(selected!),
    enabled: !!selected,
    // An older bfdb has no replay routes; the Flight Log just shows no links.
    retry: false,
  })
  const { data: deploys = [] } = useQuery({
    queryKey: ['pilot-deploys', selected],
    queryFn: () => api.pilotDeploys(selected!),
    enabled: !!selected,
  })

  // Derived stats
  const totalLandings = sorties.filter(s => s.landed).length
  const totalSorties  = sorties.length
  const bestStreakVal  = bestStreak(sorties)
  const curStreakVal   = curStreak(sorties)
  const mostFlown     = mostFlownAircraft(sorties)
  const bestAA        = breakdown.length > 0 ? Math.max(...breakdown.map(t => t.air_kills)) : 0
  const bestAG        = breakdown.length > 0 ? Math.max(...breakdown.map(t => t.ground_kills)) : 0

  const dim: React.CSSProperties = { fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.14em', textTransform: 'uppercase' }

  return (
    <div className="flex flex-col flex-1 overflow-hidden">
      <PageHeader art="hornet-top" icon={PilotIcon} title="PERSONNEL FILES" stamp={<span className="stamp stamp--blue">On file</span>} sub={`${pilots.length} aircrew on file`} />

      <div className="flex-1 overflow-auto p-4 space-y-4">
        {/* ── Search ── */}
        <div className="vs-card p-0" style={{ overflow: 'visible', position: 'relative', zIndex: 10 }}>
          <div className="flex items-center gap-2 px-3 py-2.5" style={{ borderBottom: '1px solid var(--border)' }}>
            <Search size={11} style={{ color: 'var(--accent)', flexShrink: 0 }} />
            <span style={dim}>PILOT SEARCH</span>
          </div>
          <div style={{ position: 'relative', padding: '0.75rem' }}>
            <input
              type="text"
              placeholder="Search pilots by name…"
              value={search}
              onChange={e => { setSearch(e.target.value); if (!e.target.value) clearSelection() }}
              onFocus={() => setSearchFocus(true)}
              onBlur={() => setTimeout(() => setSearchFocus(false), 150)}
              className="vs-input w-full"
              style={{ fontSize: '0.8rem', padding: '0.5rem 0.75rem' }}
            />
            {/* Search dropdown */}
            {showDropdown && filtered.length > 0 && (
              <div style={{
                position: 'absolute', top: '100%', left: '0.75rem', right: '0.75rem',
                background: 'var(--bg-elevated)', border: '1px solid var(--border)', borderRadius: '3px',
                boxShadow: '0 8px 24px rgba(0,0,0,0.5)', zIndex: 50, maxHeight: 300, overflowY: 'auto',
              }}>
                {filtered.map((p, i) => {
                  const isMe = user?.ucid === p.ucid
                  return (
                    <button
                      key={p.ucid}
                      onMouseDown={() => { setSelected(p.ucid); setSearch(p.name) }}
                      style={{
                        width: '100%', textAlign: 'left', background: 'none', border: 'none',
                        borderBottom: i < filtered.length - 1 ? '1px solid var(--border)' : 'none',
                        padding: '0.5rem 0.75rem', cursor: 'pointer',
                        display: 'flex', alignItems: 'center', gap: '0.75rem',
                      }}
                      onMouseEnter={e => (e.currentTarget.style.background = 'var(--accent-glow)')}
                      onMouseLeave={e => (e.currentTarget.style.background = 'none')}
                    >
                      <span style={{ fontSize: '0.62rem', color: 'var(--text-dim)', fontFamily: 'monospace', width: 20, textAlign: 'right' }}>
                        {pilots.indexOf(p) + 1}
                      </span>
                      <div style={{ flex: 1, minWidth: 0 }}>
                        <div style={{ fontSize: '0.75rem', color: 'var(--text)', fontWeight: 600 }}>
                          {p.name}
                          {isMe && <span style={{ fontSize: '0.625rem', color: 'var(--accent)', border: '1px solid var(--accent)', padding: '0 3px', borderRadius: 2, marginLeft: 6 }}>YOU</span>}
                        </div>
                        <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', fontFamily: 'monospace', marginTop: 1 }}>
                          {p.air_kills + p.ground_kills}k · {p.hours.toFixed(1)}h · {p.deaths}d
                        </div>
                      </div>
                    </button>
                  )
                })}
              </div>
            )}
          </div>
        </div>

        {/* ── Link account banner ── */}
        {user && !user.ucid && (
          <div className="vs-card px-4 py-3 flex items-center gap-3" style={{ borderColor: 'var(--accent)', background: 'var(--accent-glow)' }}>
            <Link size={14} style={{ color: 'var(--accent)', flexShrink: 0 }} />
            <div style={{ flex: 1, fontSize: '0.7rem', color: 'var(--text-muted)' }}>
              Not linked yet — run <code style={{ color: 'var(--text)' }}>/linkme</code> in Discord for a token, then <code style={{ color: 'var(--text)' }}>-linkme &lt;token&gt;</code> in DCS chat to see your profile highlighted.
            </div>
            <button
              onClick={() => queryClient.invalidateQueries({ queryKey: ['auth', 'me'] })}
              style={{ fontSize: '0.65rem', color: 'var(--accent)', background: 'none', border: '1px solid var(--accent)', padding: '2px 10px', borderRadius: 2, cursor: 'pointer', letterSpacing: '0.08em', fontFamily: 'var(--font-display)' }}
            >
              CHECK AGAIN
            </button>
          </div>
        )}

        {isError && (
          <QueryState what="the pilot roster" isLoading={false} isError error={error} onRetry={refetch} />
        )}

        {!pilot && !isLoading && !isError && (
          <div className="flex flex-col items-center justify-center py-20 gap-3" style={{ color: 'var(--text-dim)' }}>
            <PilotIcon size={40} style={{ opacity: 0.15 }} />
            <div style={{ fontSize: '0.72rem', letterSpacing: '0.16em', textTransform: 'uppercase' }}>Search for a pilot above</div>
          </div>
        )}

        {pilot && (
          <div className="grid grid-cols-1 lg:grid-cols-[360px_1fr] gap-4 items-start">

            {/* ══════════ LEFT — profile sidebar ══════════ */}
            <div className="space-y-4">

              {/* ── Pilot name card ── */}
              <div className="vs-card px-4 py-3 flex items-center gap-3">
                <div style={{ width: 32, height: 32, background: 'var(--accent-glow)', border: '1px solid var(--accent-border)', borderRadius: 2, display: 'flex', alignItems: 'center', justifyContent: 'center', flexShrink: 0 }}>
                  <PilotIcon size={14} style={{ color: 'var(--accent)' }} />
                </div>
                <div style={{ flex: 1, minWidth: 0 }}>
                  <div style={{ fontSize: '1.1rem', fontWeight: 700, color: 'var(--text)', letterSpacing: '0.03em', overflow: 'hidden', textOverflow: 'ellipsis', whiteSpace: 'nowrap' }}>{pilot.name}</div>
                  <div className="flex items-center gap-2 mt-0.5">
                    {pilotRank && pilotRank <= 3 && (
                      <span style={{ fontSize: '0.9rem' }}>{['🥇', '🥈', '🥉'][pilotRank - 1]}</span>
                    )}
                    {pilotRank && (
                      <span style={{ fontSize: '0.625rem', color: 'var(--text-dim)', fontFamily: 'monospace' }}>
                        Rank #{pilotRank}
                      </span>
                    )}
                    {user?.ucid === pilot.ucid && (
                      <span style={{ fontSize: '0.625rem', color: 'var(--accent)', border: '1px solid var(--accent)', padding: '0 4px', borderRadius: 2, letterSpacing: '0.08em' }}>YOU</span>
                    )}
                  </div>
                </div>
                <button
                  onClick={() => { clearSelection(); setSearch('') }}
                  className="vs-touch-target"
                  style={{ background: 'none', border: 'none', color: 'var(--text-dim)', cursor: 'pointer', display: 'flex', alignItems: 'center', gap: 4, fontSize: '0.62rem', flexShrink: 0 }}
                >
                  <RotateCcw size={10} /> Clear
                </button>
              </div>

              {/* ── Most flown airframe (hero) ── */}
              {mostFlown && (
                <div className="vs-card p-0" style={{ overflow: 'hidden' }}>
                  <AircraftImage type={mostFlown} />
                  <div className="px-4 py-3">
                    <div style={dim}>Most Flown Airframe</div>
                    <div style={{ fontSize: '1.15rem', color: 'var(--text)', fontWeight: 700, letterSpacing: '0.05em', marginTop: 2 }} title={mostFlown}>{unitName(mostFlown)}</div>
                  </div>
                </div>
              )}

              {/* ── Career stats ── */}
              <div className="vs-card p-0">
                <div className="flex items-center gap-2 px-4 pt-3.5 pb-2.5" style={{ borderBottom: '1px solid var(--border)' }}>
                  <KillIcon size={12} style={{ color: 'var(--accent)' }} />
                  <span style={dim}>Career Stats</span>
                </div>
                <div className="px-4 py-1">
                  {[
                    { label: 'A/A Victories', value: pilot.air_kills },
                    { label: 'A/G Victories', value: pilot.ground_kills },
                    { label: 'V/L Ratio', value: kd(pilot.air_kills, pilot.ground_kills, pilot.deaths) },
                    { label: 'S/L Ratio', value: sl(totalSorties, totalLandings) },
                    { label: 'Flight Time', value: fmtHours(pilot.hours) },
                    { label: 'Current Streak', value: curStreakVal },
                    { label: 'Best Streak', value: bestStreakVal },
                    { label: 'Best A/A (round)', value: bestAA },
                    { label: 'Best A/G (round)', value: bestAG },
                  ].map(s => (
                    <div key={s.label} className="flex justify-between items-center" style={{ padding: '0.5rem 0', borderBottom: '1px solid var(--border)' }}>
                      <span style={{ fontSize: '0.65rem', color: 'var(--text-dim)', letterSpacing: '0.08em' }}>{s.label}</span>
                      <span className="rsr-fig" style={{ fontSize: '1.3rem' }}>{s.value}</span>
                    </div>
                  ))}
                </div>
              </div>

              {/* ── Contributions ── */}
              <div className="vs-card p-0">
                <div className="flex items-center gap-2 px-4 pt-3.5 pb-2.5" style={{ borderBottom: '1px solid var(--border)' }}>
                  <Award size={12} style={{ color: 'var(--accent)' }} />
                  <span style={dim}>Contributions</span>
                </div>
                <div className="grid grid-cols-2 gap-0">
                  {[
                    { label: 'Captures',     value: pilot.captures },
                    { label: 'Repairs',      value: pilot.repairs },
                    { label: 'Supply Runs',  value: pilot.supply_transfers },
                    { label: 'Troops',       value: pilot.troops },
                    { label: 'FARPs',        value: pilot.farps },
                    { label: 'Deploys',      value: pilot.deploys },
                    { label: 'Actions',      value: pilot.actions },
                    { label: 'Donated Pts',  value: pilot.donated_points },
                  ].map((s, i) => (
                    <div key={s.label} style={{ padding: '0.65rem 1rem', borderRight: i % 2 === 0 ? '1px solid var(--border)' : 'none', borderBottom: i < 6 ? '1px solid var(--border)' : 'none' }}>
                      <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', letterSpacing: '0.1em', textTransform: 'uppercase', marginBottom: '0.2rem' }}>{s.label}</div>
                      <div style={{ fontSize: '0.95rem', fontWeight: 700, color: 'var(--text-muted)', fontFamily: 'monospace' }}>{s.value}</div>
                    </div>
                  ))}
                </div>
              </div>
            </div>

            {/* ══════════ RIGHT — detail tables ══════════ */}
            <div className="space-y-4" style={{ minWidth: 0 }}>

              {/* ── Progression ── */}
              {progression && selected && <ProgressionCard p={progression} dim={dim} ucid={selected} pilot={pilot} />}

              {/* ── Career overview ── */}
              <PilotCharts key={pilot.ucid} sorties={sorties} />

              {/* ── Rivals & compare ── */}
              <RivalsCard ucid={pilot.ucid} sorties={sorties} kills={kills} pilots={pilots} />
              <CompareCard key={`cmp-${pilot.ucid}`} pilot={pilot} pilots={pilots} />

              {/* ── Theater breakdown ── */}
              {breakdown.length > 0 && (
                <div className="vs-card p-0">
                  <div className="flex items-center gap-2 px-4 pt-4 pb-3" style={{ borderBottom: '1px solid var(--border)' }}>
                    <Shield size={12} style={{ color: 'var(--accent)' }} />
                    <span style={dim}>Theater Breakdown</span>
                    <span className="ml-auto font-mono" style={{ fontSize: '0.625rem', color: 'var(--text-dim)' }}>{breakdown.length}</span>
                  </div>
                  <div className="p-3 grid gap-3" style={{ gridTemplateColumns: 'repeat(auto-fit, minmax(200px, 1fr))' }}>
                    {breakdown.map(td => (
                      <TheaterCard key={td.round_id} td={td} />
                    ))}
                  </div>
                </div>
              )}

              {/* ── Flight log ── */}
              {/* Keyed by pilot: a different pilot starts on page one, nothing open. */}
              <LogbookCard sorties={sorties} pilotName={pilot.name} nameOf={unitName} style={{ marginBottom: 12 }} />
              <FlightLog key={pilot.ucid} ucid={pilot.ucid} sorties={sorties} breakdown={breakdown} replays={replays} />

              {/* ── Kill log ── */}
              <KillLog kills={kills} allPilots={pilots} breakdown={breakdown} />

              {/* ── Deploy log ── */}
              <DeployLog deploys={deploys} total={pilot.deploys} />
            </div>
          </div>
        )}
      </div>
    </div>
  )
}
