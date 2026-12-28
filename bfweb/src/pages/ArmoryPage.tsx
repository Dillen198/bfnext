import { useMemo, useState } from 'react'
import { useSearchParams } from 'react-router-dom'
import { useQuery } from '@tanstack/react-query'
import { api, type DbWeapon, type EraView, type WeaponDb } from '../api'
import PageHeader from '../components/PageHeader'
import Panel from '../components/Panel'
import QueryState from '../components/QueryState'
import { Aircraft, Ban, Rocket, Search } from '@icons'

/**
 * The armory: every DCS airframe and what it can hang on its pylons, from the
 * Lua datamine build bfdb ships (`/api/weapondb`), checked against this
 * campaign's era rules (`/api/era`, resolved by bfdb with the engine's own
 * matching, so a weapon shown banned here is one bflib will refuse).
 */

type Era = NonNullable<EraView['era']>

const KIND_ORDER: Record<string, number> = { missile: 0, bomb: 1, rocket: 2, torpedo: 3 }

interface Row {
  type: string
  w: DbWeapon
  /** The era entry that bans it, if one does. */
  ban?: string
  /** How many of the selected airframe's stores carry it. */
  stores: number
}

function rangeKm(m?: number): string {
  if (!m) return ''
  return m >= 10_000 ? `${Math.round(m / 1000)} km` : `${(m / 1000).toFixed(1)} km`
}

/** Weapon type -> the store count, for one airframe (or every airframe's pylons). */
function weaponsOf(db: WeaponDb, aircraft: string | null): Map<string, number> {
  const out = new Map<string, number>()
  const stores = aircraft ? db.aircraft[aircraft]?.stores ?? [] : Object.keys(db.stores)
  for (const clsid of stores) {
    for (const t of db.stores[clsid]?.weapons ?? []) out.set(t, (out.get(t) ?? 0) + 1)
  }
  return out
}

function StatusBadge({ ban, era }: { ban?: string; era: Era | null }) {
  if (!era) return <span className="vs-badge vs-badge-neutral">NO ERA</span>
  if (ban) {
    return (
      <span className="vs-badge vs-badge-red" title={`Banned by the entry "${ban}"`}>
        <Ban size={10} /> BANNED
      </span>
    )
  }
  return <span className="vs-badge vs-badge-live">ALLOWED</span>
}

export default function ArmoryPage() {
  const db = useQuery({ queryKey: ['weapondb'], queryFn: api.weapondb, staleTime: Infinity })
  const eraQ = useQuery({ queryKey: ['era'], queryFn: api.era, staleTime: 60_000 })
  const [params, setParams] = useSearchParams()
  const selected = params.get('ac')
  const [acQuery, setAcQuery] = useState('')
  const [wQuery, setWQuery] = useState('')
  const [allAirframes, setAllAirframes] = useState(false)
  const [bannedOnly, setBannedOnly] = useState(false)

  const era: Era | null = eraQ.data?.era ?? null
  const banned = useMemo(() => era?.banned ?? {}, [era])

  const airframes = useMemo(() => {
    if (!db.data) return []
    const d = db.data
    const q = acQuery.trim().toLowerCase()
    return Object.entries(d.aircraft)
      .filter(([, a]) => allAirframes || a.player)
      .filter(([t, a]) => !q || t.toLowerCase().includes(q) || a.display_name.toLowerCase().includes(q))
      .map(([t, a]) => {
        const ws = [...weaponsOf(d, t).keys()]
        return { type: t, a, weapons: ws.length, banned: ws.filter(w => banned[w]).length }
      })
      .sort((x, y) => x.a.display_name.localeCompare(y.a.display_name))
  }, [db.data, acQuery, allAirframes, banned])

  const rows: Row[] = useMemo(() => {
    if (!db.data) return []
    const d = db.data
    const q = wQuery.trim().toLowerCase()
    return [...weaponsOf(d, selected).entries()]
      .filter(([t]) => d.weapons[t])
      .map(([t, n]) => ({ type: t, w: d.weapons[t], ban: banned[t], stores: n }))
      .filter(r => !bannedOnly || r.ban)
      .filter(r => !q || r.type.toLowerCase().includes(q) || r.w.display_name.toLowerCase().includes(q))
      .sort((x, y) =>
        (KIND_ORDER[x.w.kind] ?? 9) - (KIND_ORDER[y.w.kind] ?? 9) || x.w.display_name.localeCompare(y.w.display_name))
  }, [db.data, selected, wQuery, bannedOnly, banned])

  const select = (t: string | null) => {
    const next = new URLSearchParams(params)
    if (t) next.set('ac', t)
    else next.delete('ac')
    setParams(next, { replace: true })
  }

  const src = db.data?.source
  const flyable = db.data ? Object.values(db.data.aircraft).filter(a => a.player).length : 0
  const sub = db.data
    ? `${Object.keys(db.data.weapons).length} weapons · ${flyable} flyable airframes · DCS ${src?.dcs_version}` +
      (era ? ` · era ${era.current}: ${Object.keys(banned).length} weapon types banned` : '')
    : 'every airframe, its weapons, and what this campaign bans'
  const current = selected ? db.data?.aircraft[selected] : null
  const shownBanned = rows.filter(r => r.ban).length

  return (
    <div style={{ display: 'flex', flexDirection: 'column', flex: 1, minWidth: 0, minHeight: 0, overflow: 'hidden' }}>
      <PageHeader
        icon={Rocket}
        title="ARMORY"
        sub={sub}
        right={
          era ? (
            <span className="vs-badge vs-badge-red">ERA {era.current}</span>
          ) : eraQ.isSuccess ? (
            <span className="vs-badge vs-badge-neutral">NO ERA RULES</span>
          ) : null
        }
      />
      <div style={{ flex: 1, minHeight: 0, overflow: 'auto', padding: '1.25rem', display: 'flex', flexDirection: 'column', gap: 12 }}>
        {!db.data ? (
          <QueryState
            isLoading={db.isLoading}
            isError={db.isError}
            error={db.error}
            what="weapon database"
            onRetry={() => db.refetch()}
          />
        ) : (
          <>
            <Panel title="RULES" icon={Ban} size="sm">
              <div style={{ fontSize: '0.78rem', color: 'var(--text-muted)', lineHeight: 1.6 }}>
                {era ? (
                  <>
                    Era <b style={{ color: 'var(--text)' }}>{era.current}</b>.{' '}
                    {era.all_aircraft
                      ? 'Every airframe may fly; only weapons are restricted.'
                      : `Only these airframes may fly: ${era.aircraft.join(', ')}.`}{' '}
                    A banned weapon on the pylons blocks the slot, and firing one
                    {era.banned_weapon_land_secs > 0
                      ? ` gives you ${Math.round(era.banned_weapon_land_secs / 60)} min to land before you are removed.`
                      : ' is punished.'}{' '}
                    Targeting pods DCS does not report as ammo are kept out of the warehouses instead.
                  </>
                ) : eraQ.isError ? (
                  <>Could not read this campaign's era rules ({String(eraQ.error)}).</>
                ) : eraQ.isLoading ? (
                  <>Loading the era rules&#8230;</>
                ) : (
                  <>This campaign has no era rules: every weapon below is allowed.{eraQ.data?.error ? ` (The era block did not parse: ${eraQ.data.error}.)` : ''}</>
                )}
                <div style={{ marginTop: 6, fontSize: '0.68rem', color: 'var(--text-dim)' }}>
                  Data: <a href={src?.repo} target="_blank" rel="noreferrer">DCS Lua datamine</a> release{' '}
                  {src?.release ?? src?.dcs_version} ({src?.commit.slice(0, 10)}).
                </div>
              </div>
            </Panel>

            <div style={{ display: 'grid', gridTemplateColumns: 'minmax(220px, 300px) minmax(0, 1fr)', gap: 12, alignItems: 'start' }}>
              <Panel title="AIRFRAMES" icon={Aircraft} count={airframes.length} bodyStyle={{ padding: 0 }}>
                <div style={{ padding: 8, borderBottom: '1px solid var(--border)', display: 'flex', flexDirection: 'column', gap: 6 }}>
                  <div style={{ display: 'flex', alignItems: 'center', gap: 6 }}>
                    <Search size={12} style={{ color: 'var(--text-dim)' }} />
                    <input className="vs-input" style={{ flex: 1, minWidth: 0 }} placeholder="Find an airframe" value={acQuery} onChange={e => setAcQuery(e.target.value)} aria-label="Find an airframe" />
                  </div>
                  <label style={{ fontSize: '0.68rem', color: 'var(--text-dim)', display: 'flex', alignItems: 'center', gap: 6 }}>
                    <input type="checkbox" checked={allAirframes} onChange={e => setAllAirframes(e.target.checked)} />
                    Include AI-only airframes
                  </label>
                </div>
                <div style={{ maxHeight: '64vh', overflowY: 'auto' }}>
                  <AirframeRow label="All pylon weapons" sub="every store in DCS" active={!selected} onClick={() => select(null)} />
                  {airframes.map(r => (
                    <AirframeRow
                      key={r.type}
                      label={r.a.display_name}
                      sub={`${r.weapons} weapons${r.a.player ? '' : ' · AI only'}`}
                      banned={era ? r.banned : undefined}
                      active={selected === r.type}
                      onClick={() => select(r.type)}
                    />
                  ))}
                </div>
              </Panel>

              <Panel
                title={current ? current.display_name.toUpperCase() : 'ALL PYLON WEAPONS'}
                icon={Rocket}
                count={era ? `${rows.length} · ${shownBanned} banned` : rows.length}
                bodyStyle={{ padding: 0 }}
                right={
                  <div style={{ display: 'flex', alignItems: 'center', gap: 10 }}>
                    {era && (
                      <label style={{ fontSize: '0.68rem', color: 'var(--text-dim)', display: 'flex', alignItems: 'center', gap: 6 }}>
                        <input type="checkbox" checked={bannedOnly} onChange={e => setBannedOnly(e.target.checked)} />
                        Banned only
                      </label>
                    )}
                    <input className="vs-input" style={{ width: 180 }} placeholder="Find a weapon" value={wQuery} onChange={e => setWQuery(e.target.value)} aria-label="Find a weapon" />
                  </div>
                }
              >
                {selected && !current ? (
                  <div style={{ padding: 12, fontSize: '0.8rem', color: 'var(--text-muted)' }}>No airframe "{selected}" in the database.</div>
                ) : (
                  <div style={{ maxHeight: '70vh', overflowY: 'auto' }}>
                    <table className="vs-table">
                      <thead>
                        <tr>
                          <th>WEAPON</th>
                          <th>TYPE</th>
                          <th>KIND</th>
                          <th style={{ textAlign: 'right' }}>RANGE</th>
                          <th style={{ textAlign: 'right' }} title="Pylon stores that carry it">STORES</th>
                          <th>STATUS</th>
                        </tr>
                      </thead>
                      <tbody>
                        {rows.length === 0 ? (
                          <tr><td colSpan={6} style={{ color: 'var(--text-dim)', textAlign: 'center', padding: 16 }}>Nothing matches.</td></tr>
                        ) : rows.map(r => (
                          <tr key={r.type} style={r.ban ? { opacity: 0.85 } : undefined}>
                            <td style={{ color: r.ban ? 'var(--red)' : 'var(--text)' }}>{r.w.display_name}</td>
                            <td style={{ fontFamily: 'var(--font-mono)', fontSize: '0.7rem', color: 'var(--text-dim)' }}>{r.type}</td>
                            <td style={{ textTransform: 'uppercase', fontSize: '0.68rem', color: 'var(--text-muted)' }}>{r.w.kind}</td>
                            <td style={{ textAlign: 'right', fontFamily: 'var(--font-mono)', fontSize: '0.7rem' }}>{rangeKm(r.w.range_max_m)}</td>
                            <td style={{ textAlign: 'right', fontFamily: 'var(--font-mono)', fontSize: '0.7rem' }}>{r.stores}</td>
                            <td><StatusBadge ban={r.ban} era={era} /></td>
                          </tr>
                        ))}
                      </tbody>
                    </table>
                  </div>
                )}
              </Panel>
            </div>
          </>
        )}
      </div>
    </div>
  )
}

function AirframeRow({ label, sub, banned, active, onClick }: {
  label: string
  sub: string
  banned?: number
  active: boolean
  onClick: () => void
}) {
  return (
    <button
      onClick={onClick}
      aria-pressed={active}
      style={{
        display: 'flex', alignItems: 'center', gap: 8, width: '100%', textAlign: 'left', padding: '7px 10px',
        border: 'none', borderBottom: '1px solid var(--border)', cursor: 'pointer',
        background: active ? 'var(--bg-hover)' : 'transparent', color: 'var(--text)',
        borderLeft: active ? '2px solid var(--accent)' : '2px solid transparent',
      }}
    >
      <span style={{ flex: 1, minWidth: 0 }}>
        <span style={{ display: 'block', fontSize: '0.78rem', overflow: 'hidden', textOverflow: 'ellipsis', whiteSpace: 'nowrap' }}>{label}</span>
        <span style={{ display: 'block', fontSize: '0.64rem', color: 'var(--text-dim)' }}>{sub}</span>
      </span>
      {banned != null && banned > 0 && (
        <span className="vs-badge vs-badge-red" title={`${banned} of its weapons are banned`}>{banned}</span>
      )}
    </button>
  )
}
