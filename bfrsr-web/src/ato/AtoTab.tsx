import { useMemo, useRef, useState, type CSSProperties, type ReactNode } from 'react'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { Comms, Download, ExternalLink, Plus, Save, Search, Trash2 as Trash, Upload, X } from '@icons'
import { api, type PilotName, type SituationReport } from '../api'
import Panel from '../components/Panel'
import { download } from '../planner/exports'
import { AIRCRAFT, aircraftDef, type NativeType, type StoredPlan } from '../planner/types'
import { buildNative } from '../planner/native'
import { loadModel, targetsFor } from '../planner/targets'
import type { Overrides } from '../planner/model'
import { CELL_NAME, handoffText, missionType, reportLines, teletype, type TaskLink } from '@shared/ato/ato'
import MissionPicker from '@shared/ato/MissionPicker'
import StatusBadge from '@shared/ato/StatusBadge'
import Collapse from '@shared/web/Collapse'
import { useToast } from '@shared/web/toastContext'
import { buildPack } from '@shared/ato/pack'
import { buildPackPdf, packFileName } from './briefingPack'
import Teletype from '@shared/ato/Teletype'
import AtoTable from '@shared/ato/AtoTable'
import {
  addMember, compactJson, dtcLabel, dtcProblem, flightCallsign, fromLocalInput, MAX_MEMBERS, memberCallsign, moveMember, newSortie,
  normaliseCallsign, removeMember, searchPilots, sortieProblem, spokenCallsign, toLocalInput,
  windowLabel, windowState, type AtoList, type PlanRequest, type Sortie, type StoredSortie,
} from './model'

/** The aircraft picker's groups, in order. */
const GROUPS = [...new Set(AIRCRAFT.map(a => a.group))]

type Side = 'Blue' | 'Red'

interface Props {
  side: Side
  /** Pass `side` to the API: an admin with no in-game side picking one. */
  adminSide: boolean
  /** Take the flight to the Planner: its plan, or a new one. */
  onPlan?: (req: Omit<PlanRequest, 'n'>) => void
  /** A flight to start from (the Tasking list's "Plan flight"), or one to
   *  open; `n` changes each time it is asked for. */
  draft?: { n: number; link?: TaskLink; role?: string; task?: string; open?: string }
  /** The view before the pilot has picked one. */
  defaultView?: View
  /** The side's situation report, for the briefing pack. */
  situation?: SituationReport
}

export type View = 'list' | 'table' | 'tty'
const VIEW_KEY = 'ato-view'

interface Editing {
  id?: string
  sortie: Sortie
  mine: boolean
  dirty: boolean
}

const fresh = (): Editing => ({ sortie: newSortie(), mine: true, dirty: false })

const input: CSSProperties = { padding: '4px 6px', fontSize: '0.72rem', minWidth: 0 }
const label: CSSProperties = {
  display: 'flex', flexDirection: 'column', gap: 3, fontSize: '0.625rem',
  color: 'var(--text-dim)', letterSpacing: '0.06em', textTransform: 'uppercase',
}
const mono: CSSProperties = { fontFamily: 'var(--font-mono)', fontSize: '0.68rem' }
const dim: CSSProperties = { fontSize: '0.66rem', color: 'var(--text-dim)' }

/** `min` is the narrowest the field gets before the row wraps it onto its own line. */
function Field({ name, children, grow = 1, min = 0 }: { name: string; children: ReactNode; grow?: number; min?: number }) {
  return <label style={{ ...label, flex: `${grow} 1 ${min}px`, minWidth: 0 }}>{name}{children}</label>
}

const STATE_COLOR = { active: 'var(--accent)', upcoming: 'var(--text-dim)', done: 'var(--text-dim)' } as const

/**
 * The ATO: put your friends into a flight with a callsign. While the window
 * is open the AI AWACS calls each of you by it ("Viper 1-2, Magic, ...")
 * instead of your pilot name, and knows who is calling when you say it.
 */
export default function AtoTab({ side, adminSide, onPlan, draft, defaultView = 'list', situation }: Props) {
  const qc = useQueryClient()
  const apiSide = adminSide ? side : undefined
  const [ed, setEd] = useState<Editing>(fresh)
  const [query, setQuery] = useState('')
  const [msg, setMsg] = useState<{ kind: 'ok' | 'err'; text: string } | null>(null)
  // Results go to the page's toast stack too, so they are seen wherever you scrolled.
  const toast = useToast()
  const say = (m: { kind: 'ok' | 'err'; text: string }) => {
    setMsg(m)
    toast(m.text, m.kind === 'ok' ? 'ok' : 'error')
  }
  // Sorties being deleted: they collapse out at once, before the server answers.
  const [gone, setGone] = useState<ReadonlySet<string>>(new Set())
  const [view, setView] = useState<View>(() => {
    const v = localStorage.getItem(VIEW_KEY)
    return v === 'tty' || v === 'list' || v === 'table' ? v : defaultView
  })
  const pickView = (v: View) => {
    setView(v)
    localStorage.setItem(VIEW_KEY, v)
  }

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
      say({ kind: 'ok', text: `${flightCallsign(s.sortie)} saved for ${side}.` })
      refresh()
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })
  const remove = useMutation({
    mutationFn: (id: string) => api.ato.del(id, apiSide),
    onMutate: id => setGone(g => new Set(g).add(id)),
    onSuccess: (_, id) => {
      if (ed.id === id) setEd(fresh())
      say({ kind: 'ok', text: 'Sortie deleted.' })
      refresh()
    },
    onError: (e: Error, id) => {
      setGone(g => { const n = new Set(g); n.delete(id); return n })
      say({ kind: 'err', text: e.message })
    },
  })
  const leave = useMutation({
    mutationFn: (id: string) => api.ato.leave(id, apiSide),
    onSuccess: (_, id) => {
      if (ed.id === id) setEd(fresh())
      say({ kind: 'ok', text: 'You left the flight.' })
      refresh()
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })

  // The flight's cartridge. Anyone in the flight (or who made it) attaches
  // it, and attaches it again after changing it in DCS; the whole side can
  // download it.
  const fileInput = useRef<HTMLInputElement>(null)
  const dtcPut = useMutation({
    mutationFn: async (f: File) => {
      // sent without DCS's indentation, which is most of the file
      const text = compactJson(await f.text())
      const bad = dtcProblem(text)
      if (bad) throw new Error(bad)
      return api.ato.dtc.put({ id: ed.id!, filename: f.name, text }, apiSide)
    },
    onSuccess: s => {
      say({ kind: 'ok', text: `${s.dtc?.filename ?? 'Cartridge'} attached to ${flightCallsign(s.sortie)}.` })
      refresh()
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })
  // The cartridge made here from the flight's linked route: the Planner's own
  // DCS built-in export, attached in one step.
  const dtcMake = useMutation({
    mutationFn: async () => {
      const sp = plans.find(p => p.id === sortie.plan_id)
      if (!sp) throw new Error('Link a flight plan to the flight first.')
      const def = aircraftDef(sp.plan.aircraft)
      const t = targetsFor(def).find(x => x.tool === 'native')
      if (!t) throw new Error(`The ${def.label} has no DCS built-in cartridge; export a DCS-DTC preset from the Planner instead.`)
      const model = await loadModel(t)
      const out = buildNative(sp.plan, t.code as NativeType, model.defaults, (sp.plan.systems?.[t.key] ?? {}) as Overrides, () => null)
      const text = compactJson(out.text)
      const bad = dtcProblem(text)
      if (bad) throw new Error(bad)
      const s = await api.ato.dtc.put({ id: ed.id!, filename: out.filename, text }, apiSide)
      return { s, warnings: out.warnings }
    },
    onSuccess: ({ s, warnings }) => {
      say({ kind: 'ok', text: [`${s.dtc?.filename ?? 'Cartridge'} made from the route and attached to ${flightCallsign(s.sortie)}.`, ...warnings].join(' ') })
      refresh()
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })
  const dtcGet = useMutation({
    mutationFn: (id: string) => api.ato.dtc.get(id, apiSide),
    // UTF-8 without a BOM, as DCS's JSON reader expects.
    onSuccess: f => download(f.filename, f.text, 'application/json'),
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })
  const dtcDel = useMutation({
    mutationFn: (id: string) => api.ato.dtc.del(id, apiSide),
    onSuccess: () => {
      say({ kind: 'ok', text: 'Cartridge removed.' })
      refresh()
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })

  const claim = useMutation({
    mutationFn: (id: string) => api.ato.claim(id, apiSide),
    onSuccess: s => {
      setEd({ id: s.id, sortie: s.sortie, mine: s.mine, dirty: false })
      say({ kind: 'ok', text: `You are ${s.position != null ? memberCallsign(s.sortie, s.position) : flightCallsign(s.sortie)}.` })
      refresh()
      // a drafted flight's route came with it
      qc.invalidateQueries({ queryKey: ['plans', side] })
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })

  const checkIn = useMutation({
    mutationFn: (id: string) => api.ato.checkin(id, apiSide),
    onSuccess: s => {
      say({ kind: 'ok', text: `Checked in on ${flightCallsign(s.sortie)}: your package can see you are coming.` })
      refresh()
    },
    onError: (e: Error) => say({ kind: 'err', text: e.message }),
  })

  const open = (s: StoredSortie) => {
    setEd({ id: s.id, sortie: s.sortie, mine: s.mine, dirty: false })
    setMsg(null)
  }
  const sorties = data?.sorties ?? []

  // The Tasking list sent us here: a new flight on that task, or one to open
  // (once the list has it). State set while rendering, as React suggests
  // for following a prop.
  const [seen, setSeen] = useState(0)
  if (draft && draft.n !== seen) {
    const s = draft.open ? sorties.find(x => x.id === draft.open) : undefined
    if (s) {
      setSeen(draft.n)
      open(s)
    } else if (!draft.open) {
      setSeen(draft.n)
      setEd({
        sortie: { ...newSortie(), role: draft.role ?? '', task: draft.task ?? '', link: draft.link ?? null, open: true },
        mine: true,
        dirty: true,
      })
      say({ kind: 'ok', text: 'Pick a callsign, add your flight or leave the seats open, then save.' })
    }
  }
  const planName = (id?: string | null) => plans.find(p => p.id === id)?.plan.name
  const current = ed.id ? sorties.find(s => s.id === ed.id) : undefined
  const mayShare = !!current && (current.mine || current.position != null)
  const linkedPlan = sortie.plan_id && planName(sortie.plan_id) ? sortie.plan_id : null
  // The Cell's route, while it is still on file.
  const defaultPlan = sortie.default_plan_id && planName(sortie.default_plan_id) ? sortie.default_plan_id : null
  const onDefault = !!defaultPlan && sortie.plan_id === defaultPlan
  /** Off to the Planner, once unsaved changes here are dealt with. */
  const toPlanner = (plan?: string) => {
    if (!current || !onPlan) return
    if (ed.dirty && !readOnly && !window.confirm('Leave without saving the changes to this sortie?')) return
    onPlan({ flight: current, plan })
  }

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
        <Panel title={`${side} ATO`} size="sm" count={sorties.length}
          right={
            <div style={{ display: 'flex', gap: 4 }} role="group" aria-label="ATO view">
              {(['list', 'table', 'tty'] as const).map(v => (
                <button key={v} type="button" className={view === v ? 'vs-btn' : 'vs-btn-ghost'} style={input}
                  aria-pressed={view === v} onClick={() => pickView(v)}>
                  {v === 'list' ? 'List' : v === 'table' ? 'Table' : 'Teleprinter'}
                </button>
              ))}
            </div>
          }>
          {listError ? (
            <div style={{ padding: 10, ...dim, color: '#e06060' }}>{(listError as Error).message}</div>
          ) : view === 'table' ? (
            <AtoTable flights={sorties} selected={ed.id} busy={claim.isPending}
              onPick={id => { const s = sorties.find(x => x.id === id); if (s) open(s) }}
              onClaim={id => claim.mutate(id)} />
          ) : view === 'tty' ? (
            <div style={{ padding: 8 }}>
              <Teletype lines={teletype(sorties, { side })} selected={ed.id}
                onPick={id => { const s = sorties.find(x => x.id === id); if (s) open(s) }} />
            </div>
          ) : sorties.length === 0 ? (
            <div style={{ padding: 10, ...dim }}>No sorties planned. Make one and add your flight.</div>
          ) : (
            <div style={{ display: 'flex', flexDirection: 'column' }}>
              {sorties.map(s => {
                const st = windowState(s.sortie)
                return (
                  <Collapse key={s.id} gone={gone.has(s.id)}>
                  <button type="button" onClick={() => open(s)}
                    style={{
                      all: 'unset', cursor: 'pointer', padding: '7px 10px', borderTop: '1px solid var(--border)',
                      background: ed.id === s.id ? 'var(--accent-glow, rgba(106,171,31,0.12))' : undefined,
                    }}>
                    <div style={{ display: 'flex', gap: 8, alignItems: 'baseline', flexWrap: 'wrap' }}>
                      <b style={{ fontSize: '0.78rem' }}>{flightCallsign(s.sortie)}</b>
                      <span style={{ ...mono, color: STATE_COLOR[st] }}>{windowLabel(s.sortie)}</span>
                      {st === 'active' && <span style={{ fontSize: '0.625rem', color: 'var(--accent)', fontWeight: 700 }}>UP</span>}
                      {s.position != null && <span style={{ fontSize: '0.625rem', fontWeight: 700 }}>YOU: {memberCallsign(s.sortie, s.position)}</span>}
                      {s.cycle && s.by_name === CELL_NAME && (
                        <span title="Drafted by the Air Tasking Cell: claim a seat to fly it" style={{ ...mono, fontSize: '0.625rem', color: 'var(--text-dim)' }}>ATC</span>
                      )}
                      {s.ai && <span title="One of the HQ's AI flights" style={{ ...mono, fontSize: '0.625rem', color: 'var(--text-dim)' }}>AI</span>}
                      <StatusBadge flight={s} />
                    </div>
                    {(s.sortie.task || missionType(s.sortie)) && (
                      <div style={{ fontSize: '0.68rem' }}>
                        {missionType(s.sortie) && <b style={{ ...mono, marginRight: 6 }}>{missionType(s.sortie)}</b>}
                        {s.sortie.task}
                      </div>
                    )}
                    {s.sortie.link && <div style={dim}>Task: {s.sortie.link.title}</div>}
                    {s.handed_to_ai && (
                      <div style={{ ...dim, color: s.handed_to_ai.ok ? 'var(--accent)' : undefined }}>{handoffText(s.handed_to_ai)}</div>
                    )}
                    {!!s.seats && (
                      <div style={{ fontSize: '0.62rem', fontWeight: 700, color: 'var(--accent)' }}>
                        {s.seats} SEAT{s.seats > 1 ? 'S' : ''} OPEN
                      </div>
                    )}
                    {(planName(s.sortie.plan_id) || s.dtc) && (
                      <div style={dim}>
                        {[planName(s.sortie.plan_id) && `Plan: ${planName(s.sortie.plan_id)}`, s.dtc && `DTC: ${s.dtc.filename}`]
                          .filter(Boolean).join(' · ')}
                      </div>
                    )}
                    <div style={dim}>
                      {s.sortie.members.map(m => `${s.sortie.number}-${m.position} ${m.name}`).join(' · ')}
                    </div>
                  </button>
                  </Collapse>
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
              {current && current.position == null && !!current.seats && (
                <button type="button" className="vs-btn" style={input} disabled={claim.isPending}
                  title="Take the first free seat in this flight"
                  onClick={() => claim.mutate(current.id)}>{claim.isPending ? 'Claiming…' : 'Claim a seat'}</button>
              )}
              {current && (
                <button type="button" className="vs-btn-ghost" style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                  title="A kneeboard briefing for this flight: package, timing worked back from the TOT, steerpoints, threats, fields, comms, weather"
                  onClick={() => {
                    const pack = buildPack({
                      flight: current,
                      flights: sorties,
                      plan: plans.find(p => p.id === current.sortie.plan_id)?.plan ?? null,
                      situation: situation ?? null,
                    })
                    buildPackPdf(pack).save(packFileName(pack))
                  }}>
                  <Download size={11} /> Briefing pack
                </button>
              )}
              {current && current.position != null && !current.report && windowState(current.sortie) !== 'done'
                && !Object.entries(current.log ?? {}).some(([u, l]) => l.checked_in && current.sortie.members.some(m => m.ucid === u && m.position === current.position)) && (
                <button type="button" className="vs-btn" style={input} disabled={checkIn.isPending}
                  title="Tell your package you are on your way to a slot"
                  onClick={() => checkIn.mutate(current.id)}>{checkIn.isPending ? 'Checking in…' : 'Check in'}</button>
              )}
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
            <MissionPicker value={sortie} disabled={readOnly} inputStyle={input}
              onChange={m => edit(s => ({ ...s, ...m }))} />
            {sortie.link && (
              <div style={{ display: 'flex', gap: 8, alignItems: 'center', fontSize: '0.7rem' }}>
                <span style={{ flex: 1, minWidth: 0 }}>
                  Part of the package on <b>{sortie.link.title}</b>
                  <span style={dim}> · pilots of two flights over it together get +50 points each</span>
                </span>
                {!readOnly && (
                  <button type="button" className="vs-btn-ghost" style={input} title="Take this flight off the task"
                    onClick={() => edit(s => ({ ...s, link: null }))}><X size={11} /></button>
                )}
              </div>
            )}
            {current?.report && (
              <div style={{ border: '1px solid var(--border)', padding: '6px 8px', fontSize: '0.7rem' }}>
                <div style={{ display: 'flex', gap: 8, alignItems: 'center', marginBottom: 3 }}>
                  <b style={{ ...mono, fontSize: '0.62rem', letterSpacing: '0.08em' }}>MISSION REPORT</b>
                  <StatusBadge flight={current} />
                </div>
                {reportLines(current).map((l, i) => <div key={i}>{l}</div>)}
                {!!current.report?.photos?.length && (
                  <div style={{ display: 'flex', gap: 6, marginTop: 6, flexWrap: 'wrap' }}>
                    {current.report.photos.map(p => (
                      <a key={p.id} href={`/api/intel/images/${p.id}`} target="_blank" rel="noreferrer"
                        title={`${p.by}, ${(p.range_m / 1852).toFixed(1)} NM from the target`}>
                        <img src={`/api/intel/images/${p.id}`} alt={`Recon of the target by ${p.by}`} loading="lazy"
                          style={{ width: 120, height: 72, objectFit: 'cover', border: '1px solid var(--border)' }} />
                      </a>
                    ))}
                  </div>
                )}
              </div>
            )}
            {current && !current.report && <StatusBadge flight={current} style={{ alignSelf: 'flex-start' }} />}
            {current?.ai && (
              <div style={{ border: '1px solid var(--border)', padding: '6px 8px', fontSize: '0.7rem' }}>
                <div>
                  Flown by the HQ&apos;s AI{current.sortie.notes ? ` (${current.sortie.notes})` : ''}. Fly with this package:
                </div>
                <div style={{ display: 'flex', gap: 6, marginTop: 5, flexWrap: 'wrap' }}>
                  {(current.sortie.role === 'CAP' || current.sortie.role === 'AWACS' || current.sortie.role === 'TANKER'
                    ? ['CAP', 'SWEEP']
                    : ['ESCORT', 'SEAD', current.sortie.role ?? 'STRIKE']
                  ).filter((r, i, a) => r && a.indexOf(r) === i).map(r => (
                    <button key={r} type="button" className="vs-btn" style={input}
                      onClick={() => {
                        setEd({
                          sortie: {
                            ...newSortie(), role: r, task: `${r} with ${flightCallsign(current.sortie)}`,
                            link: current.sortie.link ?? null, open: true,
                            start: current.sortie.start, end: current.sortie.end,
                          },
                          mine: true,
                          dirty: true,
                        })
                        say({ kind: 'ok', text: 'Pick a callsign, add your flight or leave the seats open, then save.' })
                      }}>
                      + {r}
                    </button>
                  ))}
                </div>
              </div>
            )}
            {current?.drafted_by && <div style={dim}>Drafted by {current.drafted_by}.</div>}
            {current?.cycle && current.by_name === CELL_NAME && (
              <div style={dim}>
                The Air Tasking Cell drafted this flight and its route. Claim a seat: the first pilot in becomes its
                lead, and the flight and the route are theirs to change.
              </div>
            )}
            <div style={{ display: 'flex', gap: 8, flexWrap: 'wrap' }}>
              <Field name="From (your time)" min={170}>
                <input className="vs-input" style={{ ...input, ...mono, width: '100%', boxSizing: 'border-box' }} disabled={readOnly} type="datetime-local"
                  value={toLocalInput(sortie.start)}
                  onChange={e => { const v = fromLocalInput(e.target.value); if (v) edit(s => ({ ...s, start: v })) }} />
              </Field>
              <Field name="To (your time)" min={170}>
                <input className="vs-input" style={{ ...input, ...mono, width: '100%', boxSizing: 'border-box' }} disabled={readOnly} type="datetime-local"
                  value={toLocalInput(sortie.end)}
                  onChange={e => { const v = fromLocalInput(e.target.value); if (v) edit(s => ({ ...s, end: v })) }} />
              </Field>
            </div>
            <div style={dim}>
              The AWACS uses the callsign from 30 minutes before the window until an hour after it.
            </div>
          </div>
        </Panel>

        <Panel title="Flight" size="sm" count={`${sortie.members.length}/${MAX_MEMBERS}`}>
          <div style={{ display: 'flex', flexDirection: 'column', gap: 6, padding: 10 }}>
            <Field name="Aircraft">
              <select className="vs-input" style={input} disabled={readOnly} value={sortie.aircraft ?? ''}
                onChange={e => edit(s => ({ ...s, aircraft: e.target.value }))}>
                <option value="">Not set</option>
                {GROUPS.map(g => (
                  <optgroup key={g} label={g}>
                    {AIRCRAFT.filter(a => a.group === g).map(a => <option key={a.id} value={a.id}>{a.label}</option>)}
                  </optgroup>
                ))}
              </select>
            </Field>
            <label style={{ display: 'flex', gap: 6, alignItems: 'center', fontSize: '0.7rem' }}>
              <input type="checkbox" disabled={readOnly} checked={!!sortie.open}
                onChange={e => edit(s => ({ ...s, open: e.target.checked }))} />
              Leave the free seats open: anyone on {side} can claim one
            </label>
            {sortie.members.length === 0 && (
              <div style={dim}>
                {sortie.open
                  ? 'Nobody in it yet: the first pilot to claim a seat takes the flight over and can change it.'
                  : 'Find your pilots below and add them; the first is the lead.'}
              </div>
            )}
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

            {/* ── The flight's route ─────────────────────────────────── */}
            <div style={{ borderTop: '1px solid var(--border)', marginTop: 6, paddingTop: 8, display: 'flex', flexDirection: 'column', gap: 6 }}>
              <span style={{ ...label, flexDirection: 'row' }}>Flight plan</span>
              <Field name="Load plan">
                <select className="vs-input" style={input} disabled={readOnly} value={sortie.plan_id ?? ''}
                  onChange={e => {
                    const id = e.target.value || null
                    const p = plans.find(x => x.id === id)
                    // a flight with no type yet takes the plan's
                    edit(s => ({ ...s, plan_id: id, aircraft: s.aircraft || p?.plan.aircraft || '' }))
                  }}>
                  <option value="">None</option>
                  {plans.map(p => (
                    <option key={p.id} value={p.id}>
                      {p.id === sortie.default_plan_id ? 'Default: ' : ''}{p.plan.name} ({p.by_name})
                    </option>
                  ))}
                </select>
              </Field>
              {onPlan && (
                <div style={{ display: 'flex', gap: 6, flexWrap: 'wrap' }}>
                  {!readOnly && (
                    <button type="button" className="vs-btn-ghost" disabled={!current}
                      style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                      title={current ? 'A new plan in the Planner, started from this flight' : 'Save the flight first'}
                      onClick={() => toPlanner()}>
                      <Plus size={11} /> New plan
                    </button>
                  )}
                  {defaultPlan && !onDefault && !readOnly && (
                    <button type="button" className="vs-btn-ghost" style={input}
                      title="Go back to the route the Air Tasking Cell drafted with this flight"
                      onClick={() => edit(s => ({ ...s, plan_id: defaultPlan }))}>
                      Default plan
                    </button>
                  )}
                  {linkedPlan && (
                    <button type="button" className="vs-btn" disabled={!current}
                      style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                      title={current ? `Open “${planName(linkedPlan)}” in the Planner to change it` : 'Save the flight first'}
                      onClick={() => toPlanner(linkedPlan)}>
                      <ExternalLink size={11} /> {readOnly ? 'View plan' : 'Modify plan'}
                    </button>
                  )}
                </div>
              )}
              {onDefault && (
                <div style={dim}>
                  The Air Tasking Cell&apos;s route. Modify plan opens it in the Planner; your changes save as your
                  own plan and Default plan brings this one back.
                </div>
              )}
              {sortie.plan_id && !planName(sortie.plan_id) && (
                <div style={{ ...dim, color: '#e0a030' }}>The linked flight plan has been deleted.</div>
              )}
            </div>
          </div>
        </Panel>

        {ed.id && current && (
          <Panel title="Flight cartridge (DTC)" size="sm">
            <div style={{ display: 'flex', flexDirection: 'column', gap: 8, padding: 10, fontSize: '0.72rem' }}>
              {current.dtc ? (
                <div style={{ display: 'flex', gap: 8, alignItems: 'center', flexWrap: 'wrap' }}>
                  <div style={{ flex: '1 1 160px', minWidth: 0 }}>
                    <div style={mono}>{current.dtc.filename}</div>
                    <div style={dim}>
                      {dtcLabel(current.dtc)} · from {current.dtc.by_name}, {new Date(current.dtc.at).toLocaleString()}
                    </div>
                  </div>
                  <button type="button" className="vs-btn" disabled={dtcGet.isPending}
                    style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                    onClick={() => dtcGet.mutate(current.id)}>
                    <Download size={11} /> Download
                  </button>
                  {mayShare && (
                    <button type="button" className="vs-btn-ghost" disabled={dtcDel.isPending}
                      style={{ ...input, display: 'flex', gap: 4, alignItems: 'center' }}
                      onClick={() => window.confirm(`Remove ${current.dtc!.filename} from ${flightCallsign(current.sortie)}?`) && dtcDel.mutate(current.id)}>
                      <Trash size={11} />
                    </button>
                  )}
                </div>
              ) : (
                <div style={dim}>No cartridge attached yet.</div>
              )}
              {mayShare && (
                <>
                  <input ref={fileInput} type="file" accept=".dtc,application/json" style={{ display: 'none' }}
                    onChange={e => {
                      const f = e.target.files?.[0]
                      e.target.value = ''
                      if (f) dtcPut.mutate(f)
                    }} />
                  <button type="button" className="vs-btn-ghost" disabled={dtcPut.isPending}
                    style={{ ...input, alignSelf: 'flex-start', display: 'flex', gap: 5, alignItems: 'center' }}
                    onClick={() => fileInput.current?.click()}>
                    <Upload size={11} /> {dtcPut.isPending ? 'Uploading…' : current.dtc ? 'Replace with a newer .dtc' : 'Attach a .dtc'}
                  </button>
                  {linkedPlan && (
                    <button type="button" className="vs-btn" disabled={dtcMake.isPending || ed.dirty}
                      title={ed.dirty ? 'Save the flight first' : 'Build the DCS cartridge from the linked flight plan and attach it'}
                      style={{ ...input, alignSelf: 'flex-start', display: 'flex', gap: 5, alignItems: 'center' }}
                      onClick={() => (!current.dtc || window.confirm(`Replace ${current.dtc.filename} with a cartridge made from the route?`)) && dtcMake.mutate()}>
                      <Download size={11} /> {dtcMake.isPending ? 'Building…' : 'Make it from the flight plan'}
                    </button>
                  )}
                  <div style={dim}>
                    Build it in the Planner or in DCS, change it in DCS if you like, then attach the
                    file from Saved Games\DCS\DTC. Attaching again replaces it; your flight downloads the latest.
                  </div>
                </>
              )}
            </div>
          </Panel>
        )}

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
