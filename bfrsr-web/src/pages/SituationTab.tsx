import { useState } from 'react'
import {
  Aircraft,
  Alert,
  Capture,
  Cas,
  Comms,
  Csar,
  Defend,
  Intercept,
  Logistics,
  Objective,
  Recon,
  Sam,
  Sead,
  Strike,
  Supply,
  Tacmap,
  type IconComponent,
  Clock,
  Explosion,
} from '@icons'
import type { SituationReport, Task, Hotspot, Urgency, Side } from '../api'
import Panel from '../components/Panel'
import BriefingMap from './BriefingMap'
import TaskPackage from '@shared/ato/TaskPackage'
import type { FlightLike } from '@shared/ato/ato'

/** The ATO joined to the Tasking list (all optional: without them the
 *  list is as it was). */
export interface TaskingAto {
  flights: FlightLike[]
  claiming?: boolean
  onPlan: (task: Task, role: string) => void
  onClaim: (id: string) => void
  onOpen: (id: string) => void
}

const URGENCY_COLOR = (u: Urgency) =>
  u === 'critical' ? 'var(--red)' : u === 'high' ? 'var(--orange)' : 'var(--green)'

const KIND_ICON: Record<Task['kind'], IconComponent> = {
  defend: Defend,
  capture: Capture,
  strike: Strike,
  sead: Sead,
  cas: Cas,
  intercept: Intercept,
  logistics: Logistics,
  recon: Recon,
  csar: Csar,
}


const dim: React.CSSProperties = { fontSize: '0.7rem', color: 'var(--text-dim)', padding: '10px 13px' }
const mono: React.CSSProperties = { fontFamily: 'var(--font-mono)' }

function Bar({ value, warn }: { value: number; warn?: boolean }) {
  return (
    <span
      style={{
        display: 'inline-block', width: 42, height: 5, borderRadius: 3,
        background: 'var(--bg-elevated)', overflow: 'hidden', verticalAlign: 'middle',
      }}
    >
      <span
        style={{
          display: 'block', height: '100%', width: `${Math.max(0, Math.min(100, value))}%`,
          background: warn || value < 25 ? 'var(--red)' : value < 60 ? 'var(--orange)' : 'var(--green)',
        }}
      />
    </span>
  )
}

// ── Tasking ────────────────────────────────────────────────────────────────

function TaskRow({
  task, index, selected, onSelect,
}: { task: Task; index: number; selected: boolean; onSelect: () => void }) {
  const Icon = KIND_ICON[task.kind] ?? Objective
  const color = URGENCY_COLOR(task.urgency)
  return (
    <button
      onClick={onSelect}
      style={{
        display: 'block', width: '100%', textAlign: 'left', border: 'none', cursor: 'pointer',
        padding: '9px 13px', borderBottom: '1px solid var(--border)',
        background: selected ? 'var(--bg-elevated)' : 'transparent',
        borderLeft: `3px solid ${color}`,
        color: 'var(--text)',
      }}
    >
      <div style={{ display: 'flex', alignItems: 'center', gap: 7 }}>
        <span
          style={{
            ...mono, minWidth: 17, height: 17, borderRadius: 3, background: color, color: 'var(--on-accent)',
            fontSize: '0.625rem', fontWeight: 800, display: 'inline-flex',
            alignItems: 'center', justifyContent: 'center',
          }}
        >
          {index}
        </span>
        <Icon size={12} style={{ color, flexShrink: 0 }} />
        <span style={{ fontSize: '0.74rem', fontWeight: 700, letterSpacing: '0.02em' }}>{task.title}</span>
        {task.range_nm != null && task.bearing_deg != null && (
          <span style={{ ...mono, marginLeft: 'auto', fontSize: '0.64rem', color: 'var(--text-dim)' }}>
            {String(task.bearing_deg).padStart(3, '0')}°/{task.range_nm.toFixed(0)}nm
          </span>
        )}
      </div>
      <div style={{ fontSize: '0.7rem', color: 'var(--text-muted)', lineHeight: 1.5, marginTop: 4 }}>
        {task.detail}
      </div>
      {selected && (
        <div style={{ marginTop: 6, paddingTop: 6, borderTop: '1px solid var(--border)' }}>
          {task.success && (
            <div style={{ fontSize: '0.68rem', color: 'var(--text-muted)' }}>
              <strong style={{ color: 'var(--text)' }}>Done when:</strong> {task.success}
            </div>
          )}
          {task.roles.length > 0 && (
            <div style={{ fontSize: '0.66rem', color: 'var(--text-dim)', marginTop: 3 }}>
              Wants: {task.roles.join(', ')}
            </div>
          )}
          <div style={{ ...mono, fontSize: '0.62rem', color: 'var(--text-dim)', marginTop: 3 }}>
            {task.lat.toFixed(4)}, {task.lon.toFixed(4)}
          </div>
        </div>
      )}
    </button>
  )
}

// ── Hotspots ───────────────────────────────────────────────────────────────

function HotspotRow({ h, side: ourSide }: { h: Hotspot; side: Side }) {
  const color = URGENCY_COLOR(h.risk)
  const side = h.owner === 'Blue' ? 'var(--blue)' : h.owner === 'Red' ? 'var(--red)' : 'var(--text-dim)'
  // Same two-tier rule the briefing map uses: a running enemy capture timer
  // is the loud case, plain `threatened` is hostiles in the area.
  const beingTaken = !!h.capture_progress && h.capture_progress[0] !== ourSide
  const underAttack = h.threatened || beingTaken
  return (
    <div style={{ padding: '8px 13px', borderBottom: '1px solid var(--border)', borderLeft: `3px solid ${color}` }}>
      <div style={{ display: 'flex', alignItems: 'center', gap: 7, flexWrap: 'wrap' }}>
        <span style={{ width: 7, height: 7, borderRadius: '50%', background: side, flexShrink: 0 }} />
        {underAttack && (
          <span
            className={'vs-underattack' + (beingTaken ? ' vs-underattack-urgent' : '')}
            title={beingTaken ? 'Under attack - enemy capture in progress' : 'Under attack'}
            style={{
              display: 'inline-flex', flexShrink: 0,
              color: beingTaken ? 'var(--red)' : 'var(--orange)',
            }}
          >
            <Explosion size={13} />
          </span>
        )}
        <span style={{ fontSize: '0.73rem', fontWeight: 700 }}>{h.objective}</span>
        <span style={{ fontSize: '0.62rem', color: 'var(--text-dim)' }}>{h.kind}</span>
        {h.capture_progress && (
          <span style={{ ...mono, fontSize: '0.62rem', color: 'var(--red)', fontWeight: 700 }}>
            {h.capture_progress[0].toUpperCase()} TIMER {h.capture_progress[1]}s / ~{h.capture_progress[2]}s
          </span>
        )}
        {h.captureable && !h.capture_progress && (
          <span style={{ ...mono, fontSize: '0.62rem', color: 'var(--orange)', fontWeight: 700 }}>CAPTURABLE</span>
        )}
        {h.in_capture_hold && (
          <span style={{ ...mono, fontSize: '0.62rem', color: 'var(--text-dim)' }}>CONSOLIDATING</span>
        )}
      </div>
      <div style={{ display: 'flex', gap: 12, marginTop: 5, ...mono, fontSize: '0.63rem', color: 'var(--text-dim)' }}>
        <span>HP <Bar value={h.health} /> {h.health}%</span>
        <span>LOGI <Bar value={h.logi} /> {h.logi}%</span>
        <span>SUP <Bar value={h.supply} /> {h.supply}%</span>
      </div>
      <div style={{ fontSize: '0.69rem', color: 'var(--text-muted)', marginTop: 5, lineHeight: 1.5 }}>
        {h.status}
      </div>
      {h.repair_outlook && (
        <div style={{ fontSize: '0.66rem', color: 'var(--text-dim)', marginTop: 2 }}>{h.repair_outlook}</div>
      )}
    </div>
  )
}

// ── Tab ────────────────────────────────────────────────────────────────────

export default function SituationTab({ report, ato }: { report: SituationReport; ato?: TaskingAto }) {
  const [selectedTaskId, setSelectedTaskId] = useState<string | null>(null)
  // The map is supporting material; the tasking list is what the page is
  // for. Folded by default so the list gets the height, on every screen --
  // open it when you need to see where something is.
  const [mapOpen, setMapOpen] = useState(false)
  const p = report.posture
  const a = report.air
  const l = report.logistics

  const stat = (label: string, value: React.ReactNode, tint?: string) => (
    <div style={{ minWidth: 84 }}>
      <div style={{ fontSize: '0.625rem', letterSpacing: '0.1em', textTransform: 'uppercase', color: 'var(--text-dim)' }}>
        {label}
      </div>
      <div style={{ ...mono, fontSize: '0.92rem', fontWeight: 700, color: tint ?? 'var(--text)' }}>{value}</div>
    </div>
  )

  return (
    <div style={{ display: 'flex', flex: 1, minHeight: 0, minWidth: 0, flexDirection: 'column', gap: 12 }}>
      {/* ── Headline ─────────────────────────────────────────────── */}
      <div className="vs-card" style={{ padding: '12px 14px', flexShrink: 0 }}>
        <div style={{ fontSize: '0.82rem', lineHeight: 1.65, color: 'var(--text)' }}>{report.headline}</div>
        {p.last_stand && (
          <div
            style={{
              marginTop: 8, padding: '6px 10px', borderRadius: 4,
              background: 'var(--red-bg)', border: '1px solid var(--red)',
              color: 'var(--red)', fontSize: '0.72rem', fontWeight: 700,
            }}
          >
            <Alert size={12} style={{ verticalAlign: -2, marginRight: 5 }} />
            {p.last_stand}
          </div>
        )}
        <div style={{ display: 'flex', gap: 20, flexWrap: 'wrap', marginTop: 11 }}>
          {stat('Territory', `${p.territory_pct.toFixed(0)}%`)}
          {stat('Yours', `${p.friendly_objectives} (${p.friendly_primary}P)`, 'var(--blue)')}
          {stat('Enemy', `${p.enemy_objectives} (${p.enemy_primary}P)`, 'var(--red)')}
          {stat('Neutral', p.neutral_objectives)}
          {stat('Treasury', `${p.treasury} pts`)}
          {stat('Pilots', `${p.players_friendly} v ${p.players_enemy}`)}
          {p.war_effort != null && stat('War effort', `${p.war_effort}/100${p.war_effort_tier ? ` · tier ${p.war_effort_tier}` : ''}`)}
          {stat('Convoys', l.convoys_active)}
          {report.mission_time && stat('Mission', report.mission_time)}
        </div>
        {report.weather && (
          <div style={{ fontSize: '0.7rem', color: 'var(--text-muted)', marginTop: 10 }}>
            <strong style={{ color: 'var(--text)' }}>WX</strong> {report.weather.summary} · QNH{' '}
            {report.weather.qnh_inhg.toFixed(2)} inHg / {report.weather.qnh_hpa.toFixed(0)} hPa ·{' '}
            {report.weather.temp_c.toFixed(0)}°C
          </div>
        )}
        {p.victory_condition && (
          <div style={{ fontSize: '0.68rem', color: 'var(--text-dim)', marginTop: 4 }}>
            Victory: {p.victory_condition}
          </div>
        )}
      </div>

      {/* ── Map + panels ─────────────────────────────────────────── */}
      <div
        style={{
          display: 'grid', gridTemplateColumns: 'minmax(0, 1.15fr) minmax(340px, 1fr)',
          gap: 12, flex: 1, minHeight: 0,
        }}
        className={`briefing-split${mapOpen ? '' : ' briefing-split-nomap'}`}
      >
        <div className={`vs-card briefing-map-card${mapOpen ? '' : ' briefing-map-card-collapsed'}`} style={{ overflow: 'hidden', minHeight: 380, position: 'relative' }}>
          <button
            type="button"
            className="intel-panel-toggle briefing-map-toggle"
            onClick={() => setMapOpen(v => !v)}
            aria-expanded={mapOpen}
            title={mapOpen ? 'Hide the map' : 'Show the map'}
          >
            <span className="panel-toggle-label">{mapOpen ? 'Hide map' : 'Show map'}</span>
            <span aria-hidden="true">{mapOpen ? '\u25B2' : '\u25BC'}</span>
          </button>
          <BriefingMap
            report={report}
            selectedTaskId={selectedTaskId}
            onSelectTask={setSelectedTaskId}
          />
          <div
            style={{
              position: 'absolute', bottom: 8, left: 8, padding: '6px 9px', borderRadius: 4,
              background: 'var(--bg-card)', border: '1px solid var(--border)',
              fontSize: '0.625rem', color: 'var(--text-dim)', lineHeight: 1.7, pointerEvents: 'none',
            }}
          >
            <div><span style={{ color: 'var(--blue)' }}>●</span> blue · <span style={{ color: 'var(--red)' }}>●</span> red · hollow = damaged</div>
            <div><span style={{ color: 'var(--red)' }}>◌</span> known SAM ring (your intel) · <span style={{ color: 'var(--yellow)' }}>▲</span> hub</div>
            <div>numbered pins = tasking, click to expand</div>
          </div>
        </div>

        <div style={{ overflowY: 'auto', minHeight: 0, display: 'flex', flexDirection: 'column', gap: 12, paddingRight: 2 }}>
          <Panel title="Tasking" icon={Objective} count={report.tasking.length}>
            {report.tasking.length === 0 ? (
              <div style={dim}>
                Nothing pressing. Soften an enemy objective before it can be taken, or resupply your own.
              </div>
            ) : (
              report.tasking.map((t, i) => (
                <div key={t.id}>
                  <TaskRow
                    task={t}
                    index={i + 1}
                    selected={selectedTaskId === t.id}
                    onSelect={() => setSelectedTaskId(selectedTaskId === t.id ? null : t.id)}
                  />
                  {ato && (
                    <TaskPackage
                      task={t}
                      flights={ato.flights}
                      expanded={selectedTaskId === t.id}
                      busy={ato.claiming}
                      onPlan={role => ato.onPlan(t, role)}
                      onClaim={ato.onClaim}
                      onOpen={ato.onOpen}
                    />
                  )}
                </div>
              ))
            )}
          </Panel>

          <Panel title="Hotspots" icon={Alert} count={report.hotspots.length}>
            {report.hotspots.length === 0 ? (
              <div style={dim}>No objective is in contact or takeable right now.</div>
            ) : (
              report.hotspots.map((h) => <HotspotRow key={h.objective} h={h} side={report.side} />)
            )}
          </Panel>

          <Panel
            title="Air Picture"
            icon={Aircraft}
            count={a.radar_blind ? 'BLIND' : `${a.hostile_tracks} hostile`}
            iconColor={a.radar_blind ? 'var(--red)' : undefined}
          >
            <div style={{ padding: '9px 13px', fontSize: '0.71rem', lineHeight: 1.6 }}>
              {a.radar_blind ? (
                <span style={{ color: 'var(--red)' }}>
                  Your radar net is reporting nothing — that is <strong>blind</strong>, not clear. Assume
                  hostile air is up and unobserved.
                </span>
              ) : (
                <>
                  <div style={mono}>
                    {a.hostile_tracks} hostile ({a.stale_tracks} coasting) · {a.friendly_airborne} friendly airborne
                  </div>
                  {a.axis && <div style={{ color: 'var(--text-muted)', marginTop: 3 }}>{a.axis}</div>}
                  {a.nearest && (
                    <div style={{ color: 'var(--text-muted)', marginTop: 5 }}>
                      Nearest: <strong style={{ color: 'var(--text)' }}>{a.nearest.class}</strong>{' '}
                      <span style={mono}>
                        {String(a.nearest.bearing_deg).padStart(3, '0')}°/{a.nearest.range_nm.toFixed(0)}nm
                      </span>{' '}
                      off {a.nearest.near}, {a.nearest.alt_ft.toLocaleString()} ft, {a.nearest.speed_kts} kt
                    </div>
                  )}
                </>
              )}
            </div>
          </Panel>

          <Panel title="Known Air Defence" icon={Sam} count={report.threats.length} iconColor="var(--red)">
            {report.threats.length === 0 ? (
              <div style={dim}>
                Nothing held — no recon, SF, JTAC or ELINT contact on enemy air defence. Every strike you
                plan right now flies into an unmapped SAM picture.
              </div>
            ) : (
              report.threats.map((t, i) => (
                <div key={i} style={{ padding: '7px 13px', borderBottom: '1px solid var(--border)' }}>
                  <div style={{ display: 'flex', gap: 8, alignItems: 'baseline', flexWrap: 'wrap' }}>
                    <span style={{ fontSize: '0.72rem', fontWeight: 700 }}>{t.label}</span>
                    {t.near && <span style={{ fontSize: '0.65rem', color: 'var(--text-dim)' }}>near {t.near}</span>}
                  </div>
                  <div style={{ ...mono, fontSize: '0.63rem', color: 'var(--text-muted)', marginTop: 3 }}>
                    {t.radius_m ? `${(t.radius_m / 1852).toFixed(0)}nm ring` : 'ring unknown'} ·{' '}
                    {(t.confidence * 100).toFixed(0)}% conf · ±{(t.uncertainty_m / 1000).toFixed(1)}km ·{' '}
                    {t.source} · {t.age_s}s old
                  </div>
                </div>
              ))
            )}
          </Panel>

          <Panel title="Logistics" icon={Logistics} count={`${l.hubs.length} hubs`}>
            <div style={{ padding: '8px 13px' }}>
              {l.hubs.length === 0 ? (
                <div style={{ fontSize: '0.7rem', color: 'var(--text-dim)' }}>No logistics hub held.</div>
              ) : (
                l.hubs.map((h) => (
                  <div key={h.objective} style={{ fontSize: '0.7rem', marginBottom: 5 }}>
                    <span style={{ fontWeight: 700 }}>{h.objective}</span>
                    {h.threatened && <span style={{ color: 'var(--red)', marginLeft: 6, fontSize: '0.62rem', fontWeight: 700 }}>THREAT</span>}
                    <div style={{ ...mono, fontSize: '0.63rem', color: 'var(--text-dim)', marginTop: 2 }}>
                      supply <Bar value={h.supply} /> {h.supply}% · fuel <Bar value={h.fuel} /> {h.fuel}% · feeding {h.feeding}
                    </div>
                  </div>
                ))
              )}
            </div>
            <div style={{ padding: '8px 13px', borderTop: '1px solid var(--border)' }}>
              <div style={{ fontSize: '0.625rem', letterSpacing: '0.1em', textTransform: 'uppercase', color: 'var(--text-dim)', marginBottom: 4 }}>
                Cannot sustain themselves ({l.gaps.length})
              </div>
              {l.gaps.length === 0 ? (
                <div style={{ fontSize: '0.69rem', color: 'var(--text-muted)' }}>
                  Every objective can pay for its own repairs.
                </div>
              ) : (
                l.gaps.slice(0, 12).map((g) => (
                  <div key={g.objective} style={{ fontSize: '0.69rem', color: 'var(--text-muted)', marginBottom: 3 }}>
                    <strong style={{ color: 'var(--text)' }}>{g.objective}</strong> — {g.note}
                  </div>
                ))
              )}
            </div>
          </Panel>

          <Panel title="Comms Card" icon={Comms} count={report.comms.length}>
            <div style={{ overflowX: 'auto' }}>
              <table style={{ borderCollapse: 'collapse', width: '100%', minWidth: 320 }}>
                <thead>
                  <tr>
                    {['CH', 'FREQ', 'MOD', 'STATION'].map((h) => (
                      <th
                        key={h}
                        style={{
                          padding: '6px 10px', fontSize: '0.625rem', letterSpacing: '0.09em',
                          textTransform: 'uppercase', color: 'var(--text-dim)', textAlign: 'left',
                          borderBottom: '1px solid var(--border)',
                        }}
                      >
                        {h}
                      </th>
                    ))}
                  </tr>
                </thead>
                <tbody>
                  {report.comms.map((c, i) => (
                    <tr key={i}>
                      <td style={{ ...mono, padding: '5px 10px', fontSize: '0.68rem', color: 'var(--text-dim)', borderBottom: '1px solid var(--border)' }}>
                        {c.preset ?? '—'}
                      </td>
                      <td style={{ ...mono, padding: '5px 10px', fontSize: '0.7rem', color: 'var(--yellow)', borderBottom: '1px solid var(--border)', whiteSpace: 'nowrap' }}>
                        {c.freq_mhz.toFixed(3)}
                      </td>
                      <td style={{ ...mono, padding: '5px 10px', fontSize: '0.66rem', color: 'var(--text-dim)', borderBottom: '1px solid var(--border)' }}>
                        {c.modulation}
                      </td>
                      <td style={{ padding: '5px 10px', fontSize: '0.7rem', borderBottom: '1px solid var(--border)' }}>
                        {c.label}
                        {c.live && (
                          <span style={{ ...mono, color: 'var(--green)', fontSize: '0.625rem', fontWeight: 800, marginLeft: 6 }}>
                            UP
                          </span>
                        )}
                        {c.purpose && (
                          <div style={{ fontSize: '0.62rem', color: 'var(--text-dim)', marginTop: 1 }}>{c.purpose}</div>
                        )}
                        {c.note && (
                          <div style={{ fontSize: '0.62rem', color: 'var(--text-muted)', marginTop: 1 }}>{c.note}</div>
                        )}
                      </td>
                    </tr>
                  ))}
                </tbody>
              </table>
            </div>
            {report.flight_channels.length > 0 && (
              <div style={{ padding: '8px 13px', borderTop: '1px solid var(--border)' }}>
                <div style={{ fontSize: '0.625rem', letterSpacing: '0.1em', textTransform: 'uppercase', color: 'var(--text-dim)', marginBottom: 4 }}>
                  Intra-flight
                </div>
                <div style={{ ...mono, fontSize: '0.67rem', color: 'var(--text-muted)' }}>
                  {report.flight_channels.map(([n, f]) => `${n} ${f.toFixed(3)}`).join('   ')}
                </div>
              </div>
            )}
          </Panel>

          <Panel title="On Station" icon={Supply} count={report.support.length}>
            {report.support.length === 0 ? (
              <div style={dim}>No AWACS, tanker or JTAC up for your coalition.</div>
            ) : (
              report.support.map((s, i) => (
                <div key={i} style={{ padding: '6px 13px', borderBottom: '1px solid var(--border)', fontSize: '0.7rem' }}>
                  <span style={{ fontWeight: 700 }}>{s.label}</span>
                  <span style={{ ...mono, color: 'var(--yellow)', marginLeft: 8 }}>
                    {s.freq_mhz != null ? s.freq_mhz.toFixed(3) : '—'}
                  </span>
                  {s.tacan && <span style={{ ...mono, color: 'var(--text-dim)', marginLeft: 8 }}>{s.tacan}</span>}
                  {s.note && (
                    <div style={{ fontSize: '0.64rem', color: 'var(--text-muted)', marginTop: 1 }}>{s.note}</div>
                  )}
                </div>
              ))
            )}
          </Panel>

          <Panel title="Last Hour" icon={Clock} count={report.recent.length}>
            {report.recent.length === 0 ? (
              <div style={dim}>Nothing has changed hands or taken damage recently.</div>
            ) : (
              report.recent.slice(0, 15).map((e, i) => (
                <div
                  key={i}
                  style={{
                    padding: '5px 13px', borderBottom: '1px solid var(--border)', fontSize: '0.69rem',
                    color: e.good === true ? 'var(--green)' : e.good === false ? 'var(--red)' : 'var(--text-muted)',
                  }}
                >
                  <span style={{ ...mono, fontSize: '0.62rem', color: 'var(--text-dim)', marginRight: 7 }}>
                    {new Date(e.at).toISOString().slice(11, 16)}Z
                  </span>
                  {e.text}
                </div>
              ))
            )}
          </Panel>

          <div style={{ fontSize: '0.625rem', color: 'var(--text-dim)', padding: '0 2px 4px', display: 'flex', gap: 5, alignItems: 'center' }}>
            <Tacmap size={10} />
            Built for {report.side} only — threat rings and the air picture are your coalition's own sensors.
          </div>
        </div>
      </div>
    </div>
  )
}
