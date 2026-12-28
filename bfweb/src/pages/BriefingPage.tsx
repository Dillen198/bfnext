import { useState } from 'react'
import QueryState from '../components/QueryState'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { api, type Briefing, type SituationReport } from '../api'
import PageHeader from '../components/PageHeader'
import { useAuth } from '../context/AuthContext'
import KneeboardTab, { buildPdf } from './KneeboardTab'
import { mockBriefing, mockSituation } from './briefingMocks'
import SituationTab from './SituationTab'
import PlannerTab from '../planner/PlannerTab'
import AtoTab from '../ato/AtoTab'
import { flightCallsign, memberCallsign, windowState, type AtoList, type PlanRequest } from '../ato/model'
import { taskLine, taskLink } from '@shared/ato/ato'
import { useToast } from '@shared/web/toastContext'
import {
  Briefing as BriefingIcon,
  Download,
  RefreshCw,
} from '@icons'

type Side = 'Blue' | 'Red'
// The order a pilot works in: what is going on, take a flight, plan its
// route, build the cartridge, print the kneeboard. Airfields and their
// stock are on the ORDER OF BATTLE page.
type Tab = 'situation' | 'ato' | 'planner' | 'dtc' | 'kneeboard'
const TABS: { id: Tab; label: string }[] = [
  { id: 'situation', label: 'Sitrep' },
  { id: 'ato', label: 'ATO' },
  { id: 'planner', label: 'Planner' },
  { id: 'dtc', label: 'DTC' },
  { id: 'kneeboard', label: 'Kneeboard' },
]

const MOCK = import.meta.env.DEV && new URLSearchParams(location.search).has('mock')

/**
 * The pre-flight briefing, coalition-locked.
 *
 * Two halves, because they go stale at completely different rates:
 *
 * * **Situation** — the engine's auto-generated read of right now: where the
 *   round stands, ranked tasking, hotspots, the air-defence areas *your* side
 *   has actually earned intel on, the air picture, logistics and the comms
 *   card, all laid over a map. Refreshes on a timer.
 * * **Kneeboard** — navaids, radios, artillery, deployables and HARM codes.
 *   Reference you print once and fly with.
 *
 * Both come from endpoints that resolve the session cookie to a coalition
 * server-side, so a browser never receives the other side's picture. Only a
 * dashboard admin with no in-game side of their own can switch sides.
 */
export default function BriefingPage() {
  const { user } = useAuth()
  const ownSide: Side | null = user?.side === 'Red' ? 'Red' : user?.side === 'Blue' ? 'Blue' : null
  const canSwitch = !!user?.is_admin && !ownSide
  const [adminSide, setAdminSide] = useState<Side>('Blue')
  const side: Side = canSwitch ? adminSide : (ownSide ?? 'Blue')
  const [tab, setTab] = useState<Tab>('situation')
  const toast = useToast()
  // The ATO sending a flight to the Planner: its plan, or a new one.
  const [planReq, setPlanReq] = useState<PlanRequest | null>(null)
  const toPlanner = (r: Omit<PlanRequest, 'n'>) => {
    setPlanReq(o => ({ ...r, n: (o?.n ?? 0) + 1 }))
    setTab('planner')
  }

  const {
    data: fetchedSituation,
    isLoading: sitLoading,
    error: sitError,
    isFetching: sitFetching,
    refetch: refetchSit,
  } = useQuery<SituationReport>({
    queryKey: ['situation', side],
    queryFn: () => api.situation(canSwitch ? side : undefined),
    // The tasking and the air picture move on a minute scale; anything faster
    // just costs the engine an RPC per viewer.
    refetchInterval: 45_000,
    enabled: !MOCK,
  })
  const situation = MOCK ? mockSituation(side) : fetchedSituation

  const { data: fetchedBrief, isLoading: briefLoading, error: briefError } = useQuery<Briefing>({
    queryKey: ['briefing', side],
    queryFn: () => api.briefing(canSwitch ? side : undefined),
    refetchInterval: 120_000,
    enabled: !MOCK,
  })
  const briefing = MOCK ? mockBriefing(side) : fetchedBrief

  // The side's ATO, joined to the Tasking list: a task's flights and open
  // seats show under it, and "Plan a flight" starts one in the ATO tab.
  const qc = useQueryClient()
  const { data: ato } = useQuery<AtoList>({
    queryKey: ['ato', side],
    queryFn: () => api.ato.list(canSwitch ? side : undefined),
    refetchInterval: 60_000,
    enabled: !MOCK && !!user,
  })
  // The pilot's own next flight: the Planner starts a new plan from it.
  const myFlight = ato?.sorties
    .filter(s => s.position != null && !s.ai && windowState(s.sortie) !== 'done')
    .sort((a, b) => a.sortie.start.localeCompare(b.sortie.start))[0]
  const [atoDraft, setAtoDraft] = useState<React.ComponentProps<typeof AtoTab>['draft']>()
  const toAto = (d: Omit<NonNullable<typeof atoDraft>, 'n'>) => {
    setAtoDraft(o => ({ ...d, n: (o?.n ?? 0) + 1 }))
    setTab('ato')
  }
  const claim = useMutation({
    mutationFn: (id: string) => api.ato.claim(id, canSwitch ? side : undefined),
    onSuccess: s => {
      // the reply is the flight as it now is: the editor opens it from the
      // list, so put it there before the list is fetched again
      qc.setQueryData<AtoList>(['ato', side], old =>
        old && { ...old, sorties: old.sorties.map(x => (x.id === s.id ? s : x)) })
      qc.invalidateQueries({ queryKey: ['ato', side] })
      qc.invalidateQueries({ queryKey: ['plans', side] })
      // Stay on the tasking: the ATO button by the flight is the next step.
      toast(`You are ${s.position != null ? memberCallsign(s.sortie, s.position) : flightCallsign(s.sortie)}. ATO opens your flight.`, 'ok')
    },
    onError: (e: Error) => window.alert(e.message),
  })

  const tabBtn = (id: Tab, label: string, badge?: string) => (
    <button
      key={id}
      // A tab picked by hand opens as it was, not on a plan the ATO asked for.
      onClick={() => { setTab(id); setPlanReq(null); setAtoDraft(undefined) }}
      aria-pressed={tab === id}
      style={{
        padding: '5px 14px', fontSize: '0.68rem', fontWeight: 700, letterSpacing: '0.08em',
        border: 'none', cursor: 'pointer', textTransform: 'uppercase',
        background: tab === id ? 'var(--accent)' : 'var(--bg-elevated)',
        color: tab === id ? '#0b0f08' : 'var(--text-dim)',
      }}
    >
      {label}
      {badge && (
        <span style={{ marginLeft: 6, fontFamily: 'var(--font-mono)', fontWeight: 800, opacity: 0.85 }}>
          {badge}
        </span>
      )}
    </button>
  )

  const critical = situation?.tasking.filter(t => t.urgency === 'critical').length ?? 0

  return (
    <div style={{ display: 'flex', flexDirection: 'column', flex: 1, minWidth: 0, minHeight: 0, overflow: 'hidden' }}>
      <PageHeader art="apache"
        icon={BriefingIcon}
        title="BRIEFING"
        sub={
          tab === 'situation'
            ? situation
              ? `${situation.tasking.length} tasks · ${situation.hotspots.length} hotspots · ${situation.threats.length} known threats`
              : 'live situation'
            : tab === 'planner'
              ? 'plan the route and its radios, and share it with your side'
              : tab === 'dtc'
                ? 'the cartridge for your jet, a last look, and the downloads'
              : tab === 'ato'
                ? 'put your flight together under one callsign; the AWACS calls you by it'
              : briefing
                ? `${briefing.navaids.length} navaids · ${briefing.radios.length} stations · ${briefing.threats.length} threat types`
                : 'kneeboard data'
        }
        right={
          <div className="briefing-header-controls" style={{ display: 'flex', gap: 8, alignItems: 'center' }}>
            {canSwitch ? (
              <div style={{ display: 'flex', border: '1px solid var(--border)', borderRadius: 4, overflow: 'hidden' }}>
                {(['Blue', 'Red'] as Side[]).map(s => (
                  <button
                    key={s}
                    onClick={() => setAdminSide(s)}
                    style={{
                      padding: '4px 12px', fontSize: '0.68rem', fontWeight: 700, letterSpacing: '0.06em',
                      border: 'none', cursor: 'pointer',
                      background: side === s ? (s === 'Blue' ? '#1d4ed8' : '#b91c1c') : 'var(--bg-elevated)',
                      color: side === s ? '#fff' : 'var(--text-dim)',
                    }}
                  >{s.toUpperCase()}</button>
                ))}
              </div>
            ) : (
              <span className="briefing-side-badge" style={{
                padding: '4px 12px', fontSize: '0.68rem', fontWeight: 700, letterSpacing: '0.06em',
                borderRadius: 4, background: side === 'Blue' ? '#1d4ed8' : '#b91c1c', color: '#fff',
                display: 'inline-flex', alignItems: 'center',
              }}>{side.toUpperCase()}</span>
            )}
            <button
              onClick={() => refetchSit()}
              disabled={sitFetching}
              className="vs-btn"
              title="Rebuild the situation from the engine now"
              style={{ display: 'flex', alignItems: 'center', gap: 6, fontSize: '0.68rem', padding: '5px 10px' }}
            >
              <RefreshCw size={12} style={{ animation: sitFetching ? 'spin 1s linear infinite' : undefined }} />
            </button>
            <button
              onClick={() => briefing && buildPdf(briefing, situation)}
              disabled={!briefing}
              className="vs-btn briefing-pdf-btn"
              title="Situation, tasking, comms card and the full kneeboard reference"
              style={{ display: 'flex', alignItems: 'center', gap: 6, fontSize: '0.68rem', padding: '5px 12px' }}
            >
              <Download size={12} /> KNEEBOARD PDF
            </button>
          </div>
        }
      />

      {/* The sections, in the order they are worked through: top left. */}
      <nav aria-label="Briefing section" style={{ display: 'flex', padding: '10px 1.25rem 0', flexShrink: 0 }}>
        <div className="briefing-tabgroup" style={{ display: 'flex', border: '1px solid var(--border)', borderRadius: 4, overflow: 'hidden' }}>
          {TABS.map(t => tabBtn(t.id, t.label, t.id === 'situation' && critical > 0 ? `${critical}!` : undefined))}
        </div>
      </nav>

      <div className="briefing-body" style={{
        flex: 1, minHeight: 0, minWidth: 0, overflowY: tab === 'situation' ? 'hidden' : 'auto',
        overflowX: 'hidden', padding: '1.25rem', display: 'flex', flexDirection: 'column', gap: 12,
      }}>
        {tab === 'situation' && (
          <>
            {/* The hint is usually right, but not always -- a coalition/auth
                rejection looks identical from here, so bfdb's own message
                shows above it. */}
            <QueryState
              isLoading={sitLoading} isError={!!sitError} error={sitError} what="the situation from the engine"
              onRetry={() => refetchSit()}
              hint="The engine may be unreachable, no round is active, or the running bflib.dll predates this feature. The Kneeboard tab still works."
            />
            {situation && (
              <SituationTab
                report={situation}
                ato={ato && {
                  flights: ato.sorties,
                  claiming: claim.isPending,
                  onPlan: (t, role) => toAto({ link: taskLink(t), role, task: taskLine(role, t) }),
                  onClaim: id => claim.mutate(id),
                  onOpen: id => toAto({ open: id }),
                }}
              />
            )}
          </>
        )}

        {tab === 'kneeboard' && (
          <>
            <QueryState
              isLoading={briefLoading} isError={!!briefError} error={briefError} what="kneeboard"
              hint="The engine may be unreachable or no round is active."
            />
            {briefing && <KneeboardTab briefing={briefing} />}
          </>
        )}

        {/* One editor for both: the route here, its cartridge on the DTC tab. */}
        {(tab === 'planner' || tab === 'dtc') && (
          <PlannerTab side={side} adminSide={canSwitch} report={situation} briefing={briefing} request={planReq}
            flights={ato?.sorties} myFlight={myFlight}
            section={tab === 'dtc' ? 'dtc' : 'route'} onSection={s => setTab(s === 'dtc' ? 'dtc' : 'planner')} />
        )}

        {tab === 'ato' && <AtoTab situation={situation} side={side} adminSide={canSwitch} onPlan={toPlanner} draft={atoDraft} />}
      </div>
    </div>
  )
}
