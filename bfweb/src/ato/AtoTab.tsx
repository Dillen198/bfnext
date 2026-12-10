import { useMemo, useState, type CSSProperties, type ReactNode } from 'react'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { Comms, Plus, Save, Search, Trash2 as Trash, X } from '@icons'
import { api, type PilotName } from '../api'
import Panel from '../components/Panel'
import type { StoredPlan } from '../planner/types'
import {
  addMember, flightCallsign, fromLocalInput, MAX_MEMBERS, memberCallsign, moveMember, newSortie,
  normaliseCallsign, removeMember, searchPilots, sortieProblem, spokenCallsign, toLocalInput,
  windowLabel, windowState, type AtoList, type Sortie, type StoredSortie,
} from './model'

type Side = 'Blue' | 'Red'

interface Props {
  side: Side
  /** Pass `side` to the API: an admin with no in-game side picking one. */
  adminSide: boolean
}

interface Editing {
  id?: string
  sortie: Sortie
  mine: boolean
  dirty: boolean
}

const fresh = (): Editing => ({ sortie: newSortie(), mine: true, dirty: false })

const input: CSSProperties = { padding: '4px 6px', fontSize: '0.72rem', minWidth: 0 }
const label: CSSProperties = {
  display: 'flex', flexDirection: 'column', gap: 3, fontSize: '0.6rem',
  color: 'var(--text-dim)', letterSpacing: '0.06em', textTransform: 'uppercase',
}
const mono: CSSProperties = { fontFamily: 'var(--font-mono)', fontSize: '0.68rem' }
const dim: CSSProperties = { fontSize: '0.66rem', color: 'var(--text-dim)' }

function Field({ name, children, grow = 1 }: { name: string; children: ReactNode; grow?: number }) {
  return <label style={{ ...label, flex: `${grow} 1 0`, minWidth: 0 }}>{name}{children}</label>
}

const STATE_COLOR = { active: 'var(--accent)', upcoming: 'var(--text-dim)', done: 'var(--text-dim)' } as const

/**
 * The ATO: put your friends into a flight with a callsign. While the window
 * is open the AI AWACS calls each of you by it ("Viper 1-2, Magic, ...")
 * instead of your pilot name, and knows who is calling when you say it.
 */
export default function AtoTab({ side, adminSide }: Props) {
  const qc = useQueryClient()
  const apiSide = adminSide ? side : undefined
  const [ed, setEd] = useState<Editing>(fresh)
  const [query, setQuery] = useState('')
  const [msg, setMsg] = useState<{ kind: 'ok' | 'err'; text: string } | null>(null)

  const { data, error: listError } = useQuery<AtoList>({
    queryKey: ['ato', side],
    queryFn: () => api.ato.list(apiSide),
    refetchInterval: 60_000,
  })
  const { data: pilots = [] } = useQuery<PilotName[]>({
    queryKey: ['all-pilots'],
    queryFn: api.allPilots,
    staleTime: 120_000,
  })
  const { data: plans = [] } = useQuery<StoredPlan[]>({
    queryKey: ['plans', side],
    queryFn: () => api.plans.list(apiSide),
    staleTime: 60_000,
  })

  const sortie = ed.sortie
  const readOnly = !ed.mine
  const edit = (f: (s: Sortie) => Sortie) => setEd(e => ({ ...e, sortie: f(e.sortie), dirty: true }))
  const problem = sortieProblem(sortie)
  const callsignOk = normaliseCallsign(sortie.callsign)
  const found = useMemo(
    () => searchPilots(pilots, query, sortie.members.map(m => m.ucid)),
    [pilots, query, sortie.members],
  )

  const refresh = () => qc.invalidateQueries({ queryKey: ['ato', side] })
  const save = useMutation({
    mutationFn: () => api.ato.save({ id: ed.id, sortie }, apiSide),
    onSuccess: s => {
      setEd({ id: s.id, sortie: s.sortie, mine: s.mine, dirty: false })
      setMsg({ kind: 'ok', text: `${flightCallsign(s.sortie)} saved for ${side}.` })
      refresh()
    },
    onError: (e: Error) => setMsg({ kind: 'err', text: e.message }),
  })
  const remove = useMutation({
    mutationFn: (id: string) => api.ato.del(id, apiSide),
    onSuccess: (_, id) => {
      if (ed.id === id) setEd(fresh())
      setMsg({ kind: 'ok', text: 'Sortie deleted.' })
      refresh()
    },
    onError: (e: Error) => setMsg({ kind: 'err', text: e.message }),
  })
  const leave = useMutation({
    mutationFn: (id: string) => api.ato.leave(id, apiSide),
    onSuccess: (_, id) => {
      if (ed.id === id) setEd(fresh())
      setMsg({ kind: 'ok', text: 'You left the flight.' })
      refresh()
    },
    onError: (e: Error) => setMsg({ kind: 'err', text: e.message }),
  })

  const open = (s: StoredSortie) => {
    setEd({ id: s.id, sortie: s.sortie, mine: s.mine, dirty: false })
    setMsg(null)
  }
  const sorties = data?.sorties ?? []
  const planName = (id?: string | null) => plans.find(p => p.id === id)?.plan.name

  return (
    <div style={{ display: 'flex', gap: 12, flexWrap: 'wrap', alignItems: 'flex-start' }}>
      {/* ── The side's sorties ─────────────────────────────────────── */}
      <div style={{ flex: '1 1 320px', minWidth: 0, display: 'flex', flexDirection: 'column', gap: 12 }}>
        <Panel title="Your callsign" icon={Comms} size="sm">
          <div style={{ padding: 10, fontSize: '0.72rem' }}>
            {data?.callsign ? (
              <>The AWACS calls you <b style={mono}>{data.callsign}</b> right now.</>
            ) : (
              <span style={dim}>
                You aren't in a flight that's up now, so the AWACS calls you by your pilot name.
              </span>
            )}
          </div>
        </Panel>
        <Panel title={`${side} ATO`} size="sm" count={sorties.length}>
          {listError ? (
            <div style={{ padding: 10, ...dim, color: '#e06060' }}>{(listError as Error).message}</div>
          ) : sorties.length === 0 ? (
            <div style={{ padding: 10, ...dim }}>No sorties planned. Make one and add your flight.</div>
          ) : (
            <div style={{ display: 'flex', flexDirection: 'column' }}>
              {sorties.map(s => {
                const st = windowState(s.sortie)
                return (
                  <button key={s.id} type="button" onClick={() => open(s)}
                    style={{
                      all: 'unset', cursor: 'pointer', padding: '7px 10px', borderTop: '1px solid var(--border)',
                      background: ed.id === s.id ? 'var(--accent-glow, rgba(106,171,31,0.12))' : undefined,
                    }}>
                    <div style={{ display: 'flex', gap: 8, alignItems: 'baseline', flexWrap: 'wrap' }}>
                      <b style={{ fontSize: '0.78rem' }}>{flightCallsign(s.sortie)}</b>
                      <span style={{ ...mono, color: STATE_COLOR[st] }}>{windowLabel(s.sortie)}</span>
                      {st === 'active' && <span style={{ fontSize: '0.58rem', color: 'var(--accent)', fontWeight: 700 }}>UP</span>}
                      {s.position != null && <span style={{ fontSize: '0.58rem', fontWeight: 700 }}>YOU: {memberCallsign(s.sortie, s.position)}</span>}
                    </div>
                    {s.sortie.task && <div style={{ fontSize: '0.68rem' }}>{s.sortie.task}</div>}
                    <div style={dim}>
                      {s.sortie.members.map(m => `${s.sortie.number}-${m.position} ${m.name}`).join(' · ')}
                    </div>
                  </button>
                )
              })}
            </div>
          )}
        </Panel>
      </div>

      {/* ── Editor ─────────────────────────────────────────────────── */}
      <div style={{ flex: '1 1 380px', maxWidth: 620, minWidth: 0, display: 'flex', flexDirection: 'column', gap: 12 }}>
        <Panel
          title={ed.id ? (readOnly ? 'Sortie (read only)' : 'Sortie') : 'New sortie'}
          size="sm"
          right={
            <div style={{ display: 'flex', gap: 6 }}>
              <button type="button" className="vs-btn-ghost" style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                onClick={() => { setEd(fresh()); setMsg(null) }}>
                <Plus size={11} /> New
              </button>
              {ed.id && data?.sorties.find(s => s.id === ed.id)?.position != null && (
                <button type="button" className="vs-btn-ghost" style={input} disabled={leave.isPending}
                  onClick={() => ed.id && leave.mutate(ed.id)}>Leave</button>
              )}
              {ed.id && !readOnly && (
                <button type="button" className="vs-btn-ghost" style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                  disabled={remove.isPending}
                  onClick={() => ed.id && window.confirm(`Delete ${flightCallsign(sortie)}?`) && remove.mutate(ed.id)}>
                  <Trash size={11} /> Delete
                </button>
              )}
              {!readOnly && (
                <button type="button" className="vs-btn" disabled={!!problem || save.isPending} onClick={() => save.mutate()}
                  title={problem ?? `Save and share with ${side}`}
                  style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}>
                  <Save size={11} /> {save.isPending ? 'Saving…' : ed.dirty || !ed.id ? 'Save' : 'Saved'}
                </button>
              )}
            </div>
          }
        >
          <div style={{ display: 'flex', flexDirection: 'column', gap: 8, padding: 10 }}>
            <div style={{ display: 'flex', gap: 8, flexWrap: 'wrap' }}>
              <Field name="Callsign" grow={2}>
                <input className="vs-input" style={input} disabled={readOnly} maxLength={16} placeholder="Viper"
                  value={sortie.callsign} onChange={e => edit(s => ({ ...s, callsign: e.target.value }))} />
              </Field>
              <Field name="Flight #">
                <select className="vs-input" style={{ ...input, ...mono }} disabled={readOnly} value={sortie.number}
                  onChange={e => edit(s => ({ ...s, number: Number(e.target.value) }))}>
                  {[1, 2, 3, 4, 5, 6, 7, 8, 9].map(n => <option key={n} value={n}>{n}</option>)}
                </select>
              </Field>
              <Field name="Task" grow={3}>
                <input className="vs-input" style={input} disabled={readOnly} maxLength={40} placeholder="e.g. CAP north"
                  value={sortie.task} onChange={e => edit(s => ({ ...s, task: e.target.value }))} />
              </Field>
            </div>
            <div style={{ display: 'flex', gap: 8, flexWrap: 'wrap' }}>
              <Field name="From (your time)">
                <input className="vs-input" style={{ ...input, ...mono }} disabled={readOnly} type="datetime-local"
                  value={toLocalInput(sortie.start)}
                  onChange={e => { const v = fromLocalInput(e.target.value); if (v) edit(s => ({ ...s, start: v })) }} />
              </Field>
              <Field name="To (your time)">
                <input className="vs-input" style={{ ...input, ...mono }} disabled={readOnly} type="datetime-local"
                  value={toLocalInput(sortie.end)}
                  onChange={e => { const v = fromLocalInput(e.target.value); if (v) edit(s => ({ ...s, end: v })) }} />
              </Field>
              <Field name="Flight plan" grow={2}>
                <select className="vs-input" style={input} disabled={readOnly} value={sortie.plan_id ?? ''}
                  onChange={e => edit(s => ({ ...s, plan_id: e.target.value || null }))}>
                  <option value="">None</option>
                  {plans.map(p => <option key={p.id} value={p.id}>{p.plan.name} ({p.by_name})</option>)}
                </select>
              </Field>
            </div>
            <div style={dim}>
              The AWACS uses the callsign from 30 minutes before the window until an hour after it.
              {sortie.plan_id && planName(sortie.plan_id) && <> Route: open “{planName(sortie.plan_id)}” in the Planner.</>}
            </div>
          </div>
        </Panel>

        <Panel title="Flight" size="sm" count={`${sortie.members.length}/${MAX_MEMBERS}`}>
          <div style={{ display: 'flex', flexDirection: 'column', gap: 6, padding: 10 }}>
            {sortie.members.length === 0 && <div style={dim}>Find your pilots below and add them; the first is the lead.</div>}
            {sortie.members.map(m => (
              <div key={m.ucid} style={{ display: 'flex', gap: 8, alignItems: 'center' }}>
                <select className="vs-input" style={{ ...input, ...mono, width: 64 }} disabled={readOnly} value={m.position}
                  title="Position in the flight"
                  onChange={e => edit(s => moveMember(s, m.ucid, Number(e.target.value)))}>
                  {[1, 2, 3, 4].map(p => <option key={p} value={p}>{sortie.number}-{p}</option>)}
                </select>
                <span style={{ flex: 1, minWidth: 0, fontSize: '0.74rem' }}>{m.name}</span>
                {callsignOk && (
                  <span style={{ ...mono, color: 'var(--text-dim)' }} title={`Spoken "${spokenCallsign({ ...sortie, callsign: callsignOk }, m.position)}"`}>
                    {memberCallsign({ ...sortie, callsign: callsignOk }, m.position)}
                  </span>
                )}
                {!readOnly && (
                  <button type="button" className="vs-btn-ghost" style={input} title="Take out of the flight"
                    onClick={() => edit(s => removeMember(s, m.ucid))}><X size={11} /></button>
                )}
              </div>
            ))}
            {!readOnly && sortie.members.length < MAX_MEMBERS && (
              <div style={{ display: 'flex', flexDirection: 'column', gap: 4, marginTop: 4 }}>
                <div style={{ display: 'flex', gap: 6, alignItems: 'center' }}>
                  <Search size={12} />
                  <input className="vs-input" style={{ ...input, flex: 1 }} placeholder="Find a pilot by name"
                    value={query} onChange={e => setQuery(e.target.value)} />
                </div>
                {found.map(p => (
                  <button key={p.ucid} type="button" className="vs-btn-ghost"
                    style={{ ...input, textAlign: 'left', display: 'flex', gap: 6, alignItems: 'center' }}
                    onClick={() => { edit(s => addMember(s, p.ucid, p.name)); setQuery('') }}>
                    <Plus size={11} /> {p.name}
                  </button>
                ))}
                {query.trim().length >= 2 && found.length === 0 && (
                  <div style={dim}>No pilot by that name has flown on this server.</div>
                )}
              </div>
            )}
          </div>
        </Panel>

        <Panel title="Notes" size="sm">
          <div style={{ padding: 10 }}>
            <textarea className="vs-input" style={{ ...input, width: '100%', minHeight: 60, resize: 'vertical' }}
              disabled={readOnly} maxLength={500} placeholder="Push time, tanker, fallback…"
              value={sortie.notes} onChange={e => edit(s => ({ ...s, notes: e.target.value }))} />
          </div>
        </Panel>

        {(msg || (problem && !readOnly && ed.dirty)) && (
          <div style={{ fontSize: '0.68rem', color: msg?.kind === 'ok' ? 'var(--accent)' : '#e0a030' }}>
            {msg?.text ?? problem}
          </div>
        )}
      </div>
    </div>
  )
}
