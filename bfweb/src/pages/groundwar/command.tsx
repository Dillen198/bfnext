// The command layer over the ground war: every one of our assets -- AI
// flights, convoys, deployed units, troops, batteries, carrier groups -- live
// on the map with its own units, the enemy aircraft our side can see, and the
// panels a commander orders them from. The ground war's own formations,
// bases and battles stay where they are (`markers`, `engine`).
//
// What is ours comes from /api/command (the engine reads it out of DCS); the
// enemy only from the fog-of-war feeds. Orders go to /api/command/order and
// the engine checks every one: the asset is ours, the treasury can pay, the
// battery is in range and reloaded.
import { memo, useMemo, useState, type ReactElement, type ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { Layer, Marker, Source } from '../../components/GLMap'
import type { Feature, FeatureCollection } from 'geojson'
import { X } from '@icons'
import {
  type AirTrack, type Asset, type AssetVerb, type CommandOrder, type CommandPicture,
  type GroundObjective, type HqOpKind, type LatLon, type OrderOption,
} from '../../api'
import { FormationShop, isFormationKey } from './buyFormation'
import { QuoteCard } from './QuoteCard'
import { breakdownText } from '../../lib/price'
import { TARGET_TEXT, type AssetMode, type Layers } from './commandFeed'
import { offset } from './geo'
import { assetSvg } from './assetGlyph'
import { playerSvg } from './sprites'
import { PENCIL, SIDE_BRIGHT, SIDE_COLOR, other, type Side } from './theme'
import { pressable, type PressEvent } from '@shared/web/a11y'
import { unitName } from '@shared/web/names'
import { assetName } from './commandFeed'

// ── Layers ───────────────────────────────────────────────────────────────

const LAYER_LABELS: [keyof Layers, string, string][] = [
  ['air', 'AIR', 'Our AI flights'],
  ['ground', 'GND', 'Deployed units, troops, batteries'],
  ['naval', 'SEA', 'Carrier groups'],
  ['logi', 'LOG', 'Supply convoys'],
  ['enemyAir', 'HOS', 'Enemy aircraft our side can see'],
  ['supply', 'SUP', 'Our supply network: hub to base, red where it is cut'],
  ['cover', 'COV', 'Our air defences and radar coverage'],
  ['threats', 'THR', 'Enemy air defences we know of (faded when old or unsure)'],
]

/** Why our own assets may be missing or behind: two short lines and the long story. */
export interface AssetNote { top: string; bottom: string; title: string }

export function LayerToggles({ layers, set, note }: { layers: Layers; set: (l: Layers) => void; note: AssetNote | null }): ReactElement {
  return (
    <div className="cm-layers" role="group" aria-label="Map layers">
      {note && (
        <div className="cm-offline" title={note.title}>
          {note.top}<br />{note.bottom}
        </div>
      )}
      {LAYER_LABELS.map(([k, label, title]) => (
        <button key={k} className={layers[k] !== false ? 'on' : ''} title={title} onClick={() => set({ ...layers, [k]: layers[k] === false })}>
          {label}
        </button>
      ))}
    </div>
  )
}

/** A marker's tooltip. The engine names an AI asset by its type ("E-3A")
 *  and a player's "Player - Type" ("Viper - E-3A"): AI gets its role after
 *  the type, a player's shows as named, anything else gets its type added. */
function assetTitle(a: Asset): string {
  if (a.typ && a.name === a.typ) return `${assetName(a)} · ${a.role}`
  if (a.typ && a.name.endsWith(` - ${a.typ}`)) return assetName(a)
  return `${a.name} · ${a.role}${a.typ ? ` (${unitName(a.typ)})` : ''}`
}



const fl = (m: number) => `FL${String(Math.round((m * 3.281) / 100)).padStart(3, '0')}`

interface AProps {
  a: Asset
  side: Side
  selected: boolean
  near: boolean
  onPick: (e: PressEvent, id: number) => void
}

function AssetMarkerImpl({ a, side, selected, near, onPick }: AProps): ReactElement {
  // Selected: the unit itself takes the selection colour, no ring around it.
  const fill = selected ? PENCIL : a.live ? SIDE_BRIGHT[side] : SIDE_COLOR[side]
  const rotate = a.kind === 'air' || a.kind === 'naval'
  const sub = a.kind === 'air'
    ? `${fl(a.alt_m)} · ${Math.round(a.speed_kts)} KT`
    : a.kind === 'convoy' || a.kind === 'naval'
      ? `${Math.round(a.speed_kts)} KT`
      : `${a.alive}/${a.total}`
  return (
    <>
      {near && a.kind !== 'air' && a.units.slice(1).map((u, i) => (
        <Marker key={i} longitude={u.pos[1]} latitude={u.pos[0]} anchor="center">
          <div className="cm-unit" style={{ background: fill, transform: `rotate(${u.heading}deg)` }} title={unitName(u.typ)} />
        </Marker>
      ))}
      <Marker longitude={a.pos[1]} latitude={a.pos[0]} anchor="center">
        <div
          className={`gw-mk cm-asset cm-${a.kind}${selected ? ' sel' : ''}${a.live ? '' : ' sim'}`}
          {...pressable((e) => onPick(e, a.id))}
          title={assetTitle(a)}
        >
          {/* Raw SVG markup: safe because assetSvg builds it only from this
              file's constants -- server fields pick a branch, never land in it
              (see assetGlyph.ts and its test). */}
          <div className="cm-ico" style={rotate ? { transform: `rotate(${a.heading}deg)` } : undefined}
            dangerouslySetInnerHTML={{ __html: assetSvg(a, fill) }} />
          <div className="cm-tag">
            <b>{a.role.toUpperCase()}</b>
            <span>{sub}</span>
          </div>
        </div>
      </Marker>
    </>
  )
}
const aKey = (p: AProps) =>
  `${p.a.id}|${p.a.pos[0].toFixed(4)}|${p.a.pos[1].toFixed(4)}|${Math.round(p.a.heading / 5)}|${Math.round(p.a.alt_m / 30)}|${Math.round(p.a.speed_kts / 5)}|${p.a.alive}|${p.a.live}|${p.selected}|${p.near}|${p.side}|${p.near ? p.a.units.map((u) => u.pos[0].toFixed(4) + u.pos[1].toFixed(4)).join() : ''}`
export const AssetMarker = memo(AssetMarkerImpl, (x, y) => aKey(x) === aKey(y) && x.onPick === y.onPick)

/** An enemy aircraft our side holds a track on. */
export const EnemyAirMarker = memo(function EnemyAirMarker({ t, side }: { t: AirTrack; side: Side }): ReactElement {
  const col = t.iff === 'hostile' ? SIDE_BRIGHT[other(side)] : '#c9c4a8'
  return (
    <Marker longitude={t.lon} latitude={t.lat} anchor="center">
      <div className="gw-mk cm-hostile" title={`${t.iff} ${t.unit_type ? unitName(t.unit_type) : t.class} · ${t.age_s}s old`}>
        {/* Raw SVG markup from playerSvg: a constant path and a colour from
            our own palette, nothing from the track itself. */}
        <div className="cm-ico" style={{ transform: `rotate(${t.heading}deg)` }}
          dangerouslySetInnerHTML={{ __html: playerSvg(t.class === 'helo' ? 'helicopter' : 'plane', col) }} />
        <div className="cm-tag hostile">
          <b>{(t.unit_type ? unitName(t.unit_type) : t.class).toUpperCase()}</b>
          <span>{fl(t.alt_m)} · {Math.round(t.speed_kts)} KT</span>
        </div>
      </div>
    </Marker>
  )
}, (a, b) => a.t.id === b.t.id && a.t.lat === b.t.lat && a.t.lon === b.t.lon && a.t.heading === b.t.heading && a.t.alt_m === b.t.alt_m && a.side === b.side)

function ring(c: LatLon, m: number, n = 72): [number, number][] {
  const pts: [number, number][] = []
  for (let i = 0; i <= n; i++) {
    const b = (i / n) * 360
    const p = offset(c, b, m)
    pts.push([p[1], p[0]])
  }
  return pts
}

/** Where our assets are headed, and the reach of the selected battery. */
export function AssetLines({ assets, sel, side }: { assets: Asset[]; sel: Asset | null; side: Side }): ReactElement {
  const routes: FeatureCollection = useMemo(() => ({
    type: 'FeatureCollection',
    features: assets.filter((a) => a.dest).map((a): Feature => ({
      type: 'Feature',
      properties: { sel: sel?.id === a.id ? 1 : 0 },
      geometry: { type: 'LineString', coordinates: [[a.pos[1], a.pos[0]], [a.dest![1], a.dest![0]]] },
    })),
  }), [assets, sel])
  // The waypoint itself, at the end of each route.
  const ends: FeatureCollection = useMemo(() => ({
    type: 'FeatureCollection',
    features: assets.filter((a) => a.dest).map((a): Feature => ({
      type: 'Feature',
      properties: { sel: sel?.id === a.id ? 1 : 0 },
      geometry: { type: 'Point', coordinates: [a.dest![1], a.dest![0]] },
    })),
  }), [assets, sel])
  const reach: FeatureCollection = useMemo(() => ({
    type: 'FeatureCollection',
    features: sel?.range_m ? [{ type: 'Feature', properties: {}, geometry: { type: 'LineString', coordinates: ring(sel.pos, sel.range_m) } }] : [],
  }), [sel])
  return (
    <>
      <Source id="cm-routes" type="geojson" data={routes}>
        <Layer id="cm-routes" type="line" paint={{
          'line-color': ['match', ['get', 'sel'], 1, PENCIL, SIDE_BRIGHT[side]],
          'line-width': ['match', ['get', 'sel'], 1, 2, 1.2],
          'line-opacity': 0.75,
          'line-dasharray': [2, 2],
        }} />
      </Source>
      <Source id="cm-route-ends" type="geojson" data={ends}>
        <Layer id="cm-route-ends" type="circle" paint={{
          'circle-radius': ['match', ['get', 'sel'], 1, 5, 3.5],
          'circle-color': 'rgba(0,0,0,0)',
          'circle-stroke-color': ['match', ['get', 'sel'], 1, PENCIL, SIDE_BRIGHT[side]],
          'circle-stroke-width': ['match', ['get', 'sel'], 1, 2, 1.4],
          'circle-stroke-opacity': 0.85,
        }} />
      </Source>
      <Source id="cm-reach" type="geojson" data={reach}>
        <Layer id="cm-reach" type="line" paint={{ 'line-color': '#ff8c1a', 'line-width': 1.4, 'line-opacity': 0.8, 'line-dasharray': [4, 3] }} />
      </Source>
    </>
  )
}

// ── Asset panel ──────────────────────────────────────────────────────────

const VERB: Record<AssetVerb, { label: string; key: string; mode: AssetMode | null; hint: string }> = {
  move: { label: 'MOVE', key: 'M', mode: 'move', hint: 'Click where it should go. Costs treasury by distance.' },
  fire: { label: 'FIRE', key: 'G', mode: 'fire', hint: 'Click the target inside the orange ring.' },
  station: { label: 'STATION', key: 'S', mode: 'station', hint: 'Click where it should work.' },
  sail: { label: 'SAIL', key: 'M', mode: 'sail', hint: 'Click open water.' },
  rtb: { label: 'RTB', key: 'B', mode: null, hint: '' },
  disband: { label: 'DISBAND', key: '', mode: null, hint: '' },
}

/** What one of our assets is and what it is doing: the panel without the
 *  orders, for maps that only watch (the TacMap). */
export function AssetCard({ a, onClose, children }: { a: Asset; onClose: () => void; children?: ReactNode }): ReactElement {
  return (
    <aside className="gw-drawer cm-panel">
      <button className="gw-drawer-x" onClick={onClose} title="Deselect (Esc)"><X size={14} /></button>
      <div className="gw-drawer-sub">{a.kind.toUpperCase()}{a.base ? ` · ${a.base.toUpperCase()}` : ''}</div>
      <h2 title={assetName(a) !== a.name ? a.name : undefined}>{assetName(a)}</h2>
      <div className="gw-drawer-order">{(a.task ?? (a.dest ? 'UNDER WAY' : 'NO ORDERS')).toUpperCase()}</div>
      <dl className="gw-dl">
        <dt>WHAT</dt><dd title={a.typ || undefined}>{a.role.toUpperCase()}{a.typ ? ` · ${unitName(a.typ)}` : ''}</dd>
        <dt>STRENGTH</dt><dd className={a.alive < a.total ? 'bad' : 'ok'}>{a.alive} / {a.total}</dd>
        <dt>LOSSES / KILLS</dt><dd><span className="bad">{a.total - a.alive}</span> / <span className="ok">{a.kills ?? 0}</span></dd>
        {a.kind === 'air' && (<><dt>ALT / SPEED</dt><dd>{fl(a.alt_m)} · {Math.round(a.speed_kts)} KT</dd></>)}
        {(a.kind === 'convoy' || a.kind === 'naval' || a.kind === 'troops' || a.kind === 'deployed') && a.speed_kts > 0.5 && (
          <><dt>SPEED</dt><dd>{Math.round(a.speed_kts)} KT · HDG {String(Math.round(a.heading)).padStart(3, '0')}</dd></>
        )}
        {a.range_m != null && (<><dt>REACH</dt><dd>{(a.range_m / 1000).toFixed(1)} KM</dd></>)}
        <dt>STATUS</dt><dd>{a.live ? 'LIVE IN DCS' : 'NOT SPAWNED'}</dd>
      </dl>
      {children}
    </aside>
  )
}

export function AssetPanel({ a, canCommand, mode, setMode, onRtb, onDisband, onClose }: {
  a: Asset
  canCommand: boolean
  mode: AssetMode
  setMode: (m: AssetMode) => void
  onRtb: () => void
  onDisband: () => void
  onClose: () => void
}): ReactElement {
  return (
    <AssetCard a={a} onClose={onClose}>
      {a.orders.length > 0 ? (
        <div className="cm-orders">
          {a.orders.map((v) => {
            const d = VERB[v]
            const active = d.mode != null && mode === d.mode
            return (
              <button key={v} className={active ? 'on' : ''} disabled={!canCommand}
                title={canCommand ? (v === 'disband' ? 'Remove it for good (no refund)' : `${d.label} (${d.key})`) : 'Commanders give orders'}
                onClick={() => (d.mode ? setMode(active ? 'none' : d.mode) : v === 'disband' ? onDisband() : onRtb())}>
                {d.key && <kbd>{d.key}</kbd>} {d.label}
              </button>
            )
          })}
        </div>
      ) : (
        <p className="gw-drawer-note">Runs itself: nothing to order.</p>
      )}
      {mode !== 'none' && mode !== 'barrage' && mode !== 'fmove' && <p className="gw-drawer-note">{a.orders.map((v) => VERB[v]).find((d) => d.mode === mode)?.hint}</p>}
    </AssetCard>
  )
}

// ── Launch and logistics ─────────────────────────────────────────────────

const OP_LABEL: Partial<Record<HqOpKind, string>> = {
  cap: 'CAP', strike: 'STRIKE', sead: 'SEAD', recon: 'RECON', artillery: 'ARTILLERY', missile_strike: 'MISSILES',
  ambush: 'AMBUSH', convoy: 'CONVOY', helo_supply: 'HELO SUPPLY', helo_troops: 'HELO TROOPS', reinforce: 'REINFORCE',
  bomber: 'BOMBER', awacs: 'AWACS', tanker: 'TANKER', naval_strike: 'NAVAL STRIKE', air_repair: 'AIR REPAIR',
  anti_ship: 'ANTI-SHIP',
}

const CATEGORY_ORDER = ['Air', 'Fires', 'Ground', 'Naval', 'Logistics', 'Intel']

const fmtScale = (f: number): string => (Number.isInteger(f) ? String(f) : f.toFixed(2))

/** The order catalogue: everything this side can order, grouped. */
function OrderCatalog({ orders, armed, canCommand, busy, onArm, treasury, incomePerHour }: {
  orders: OrderOption[]
  treasury: number
  incomePerHour: number | null
  armed: string | null
  canCommand: boolean
  busy: boolean
  onArm: (o: OrderOption) => void
}): ReactElement {
  const groups = useMemo(() => {
    const by = new Map<string, OrderOption[]>()
    // Formations for sale have their own panel (`FormationShop`).
    for (const o of orders.filter((x) => !isFormationKey(x.key))) {
      const k = o.category || 'Other'
      by.set(k, [...(by.get(k) ?? []), o])
    }
    const rank = (k: string) => {
      const i = CATEGORY_ORDER.indexOf(k)
      return i < 0 ? CATEGORY_ORDER.length : i
    }
    return [...by.entries()].sort((a, b) => rank(a[0]) - rank(b[0]) || a[0].localeCompare(b[0]))
  }, [orders])
  // The order whose price is opened out, line by line.
  const [open, setOpen] = useState<string | null>(null)
  if (orders.length === 0) return <p className="gw-drawer-note">This side has nothing to order on this server.</p>
  return (
    <>
      {groups.map(([cat, list]) => (
        <div key={cat}>
          <h3>{cat.toUpperCase()}</h3>
          <div className="cm-ops">
            {list.map((o) => {
              const off = !!o.why_not
              const lines = o.breakdown ?? []
              const priced = breakdownText(o)
              return (
                <div key={o.key}>
                  <div className={`cm-op${off ? ' off' : ''}${armed === o.key ? ' armed' : ''}`}>
                    <button className="cm-op-where" disabled={!canCommand || busy || off} onClick={() => onArm(o)}
                      title={off ? o.why_not : `${o.detail}. ${TARGET_TEXT[o.target].toLowerCase()}.`}>
                      <b>{o.label.toUpperCase()}</b>
                      <span>{off ? o.why_not : o.detail}</span>
                    </button>
                    {lines.length > 0 && (
                      <button className="cm-op-more" aria-expanded={open === o.key} aria-label={`Price of ${o.label}`}
                        title={priced} onClick={() => setOpen(open === o.key ? null : o.key)}>
                        {open === o.key ? '−' : '+'}
                      </button>
                    )}
                    <button className="cm-op-go" disabled={!canCommand || busy || off} onClick={() => onArm(o)}
                      title={off ? o.why_not : `${o.cost.toLocaleString()} from the treasury${priced ? `: ${priced}` : ''}`}>
                      {o.cost.toLocaleString()}
                    </button>
                  </div>
                  {(open === o.key || armed === o.key) && (
                    <QuoteCard compact lines={lines} treasury={treasury} incomePerHour={incomePerHour} />
                  )}
                </div>
              )
            })}
          </div>
        </div>
      ))}
    </>
  )
}

export function LaunchPanel({ cp, selObj, side, canCommand, busy, armed, onArm, onArmFormation, onOrder, onFocus, onBarrage, onClose, initialBuy }: {
  cp: CommandPicture
  /** A formation picked on the price list (`?buy=<key>&n=<count>`). */
  initialBuy?: { key: string; count?: number }
  selObj: GroundObjective | null
  side: Side
  canCommand: boolean
  busy: boolean
  armed: string | null
  onArm: (o: OrderOption) => void
  onArmFormation: (o: OrderOption, count: number) => void
  onOrder: (o: CommandOrder, confirm?: string) => void
  onFocus: (p: LatLon) => void
  onBarrage: () => void
  onClose: () => void
}): ReactElement {
  const ours = selObj && selObj.owner === side
  const forSale = (cp.orders ?? []).filter((o) => isFormationKey(o.key))
  return (
    <aside className="cm-launch">
      <button className="gw-drawer-x" onClick={onClose} title="Close (L)"><X size={14} /></button>
      <h2>COMMAND</h2>
      <div className="cm-treasury">TREASURY <b>{cp.treasury.toLocaleString()}</b></div>
      {!canCommand && <p className="gw-drawer-note">Commanders give orders. You can watch.</p>}

      <h3>FIRES</h3>
      <div className="cm-orders">
        <button disabled={!canCommand || busy} onClick={onBarrage} title="Every battery of ours in range fires on a point (V)"><kbd>V</kbd> BARRAGE</button>
      </div>

      <div className="cm-pricelink">
        <Link to={`/prices${location.search.includes('mock') ? '?mock' : ''}`}>PRICE LIST</Link>
        {cp.prices && cp.prices.scale !== 1 && <span title="Every price on this server is multiplied by this">prices ×{fmtScale(cp.prices.scale)}</span>}
      </div>

      <OrderCatalog orders={cp.orders ?? []} armed={armed} canCommand={canCommand} busy={busy} onArm={onArm}
        treasury={cp.treasury} incomePerHour={cp.prices?.income_per_hour ?? null} />

      {cp.buy_formation && forSale.length > 0 && (
        <>
          <h3>BUY A FORMATION</h3>
          <FormationShop opts={forSale} limits={cp.buy_formation} treasury={cp.treasury} canCommand={canCommand}
            busy={busy} armed={armed} onArm={onArmFormation} incomePerHour={cp.prices?.income_per_hour ?? null}
            initialKey={initialBuy?.key} initialCount={initialBuy?.count} />
        </>
      )}

      <h3>LOGISTICS{selObj ? ` · ${selObj.name.toUpperCase()}` : ''}</h3>
      {!selObj ? (
        <p className="gw-drawer-note">Select a base to send supplies or troops to it.</p>
      ) : (
        <div className="cm-orders">
          <button disabled={!canCommand || busy || !ours} title={ours ? 'A supply convoy by road' : 'Supplies go to our own bases'}
            onClick={() => onOrder({ convoy: { to: selObj.id } }, `Send a supply convoy to ${selObj.name}?`)}>CONVOY</button>
          <button disabled={!canCommand || busy || !ours} title={ours ? 'A helicopter supply run' : 'Supplies go to our own bases'}
            onClick={() => onOrder({ helo_supply: { to: selObj.id } }, `Send a helicopter supply run to ${selObj.name}?`)}>HELO SUPPLY</button>
          <button disabled={!canCommand || busy} title="Helicopters put troops down there"
            onClick={() => onOrder({ helo_troops: { to: selObj.id } }, `Send helicopter troops to ${selObj.name}?`)}>HELO TROOPS</button>
        </div>
      )}

      <h3>HQ OPERATIONS</h3>
      {!cp.hq ? (
        <p className="gw-drawer-note">This server has no theatre HQ.</p>
      ) : cp.launch.length === 0 ? (
        <p className="gw-drawer-note">The HQ has nothing it can run right now.</p>
      ) : (
        <div className="cm-ops">
          {cp.launch.map((l) => (
            <div key={`${l.kind}-${l.objective}`} className={`cm-op${l.ready ? '' : ' off'}`}>
              <button className="cm-op-where" onClick={() => onFocus(l.pos)} title="Show on the map">
                <b>{OP_LABEL[l.kind] ?? l.kind.toUpperCase()}</b> {l.objective_name.toUpperCase()}
                <span>{l.why}</span>
              </button>
              <button className="cm-op-go" disabled={!canCommand || busy || !l.ready}
                title={l.ready ? `Launch, ${l.cost} from the treasury` : 'Not enough in the treasury, or the HQ is at its limit'}
                onClick={() => onOrder({ launch: { kind: l.kind, objective: l.objective } },
                  `Launch ${OP_LABEL[l.kind] ?? l.kind} on ${l.objective_name} for ${l.cost.toLocaleString()} treasury points?`)}>
                {l.cost.toLocaleString()}
              </button>
            </div>
          ))}
        </div>
      )}
    </aside>
  )
}

// ── Orders to a base ─────────────────────────────────────────────────────

/** Beside a selected base in the command bar: what can be sent to it. */
export function BaseOrders({ obj, side, cp, canCommand, busy, onOrder }: {
  obj: GroundObjective
  side: Side
  cp: CommandPicture | null
  canCommand: boolean
  busy: boolean
  onOrder: (o: CommandOrder, confirm?: string) => void
}): ReactElement | null {
  // Nothing to order until the server has the command map (the layer
  // buttons say so).
  if (!cp) return null
  const ours = obj.owner === side
  const ops = cp.launch.filter((l) => l.objective === obj.id)
  const off = !canCommand || busy
  return (
    <div className="cm-bord">
      <div className="cm-bord-title">ORDERS · TREASURY {cp.treasury.toLocaleString()}</div>
      <div className="cm-orders">
        {ours && (
          <>
            <button disabled={off} title="A supply convoy by road"
              onClick={() => onOrder({ convoy: { to: obj.id } }, `Send a supply convoy to ${obj.name}?`)}>CONVOY</button>
            <button disabled={off} title="A helicopter supply run"
              onClick={() => onOrder({ helo_supply: { to: obj.id } }, `Send a helicopter supply run to ${obj.name}?`)}>HELO SUPPLY</button>
          </>
        )}
        <button disabled={off} title="Helicopters put troops down there"
          onClick={() => onOrder({ helo_troops: { to: obj.id } }, `Send helicopter troops to ${obj.name}?`)}>HELO TROOPS</button>
        {ops.map((l) => (
          <button key={l.kind} disabled={off || !l.ready} className="cm-op-btn"
            title={`${l.why}${l.ready ? '' : ' (not enough in the treasury, or the HQ is at its limit)'}`}
            onClick={() => onOrder({ launch: { kind: l.kind, objective: l.objective } },
              `Launch ${OP_LABEL[l.kind] ?? l.kind} on ${l.objective_name} for ${l.cost.toLocaleString()} treasury points?`)}>
            {OP_LABEL[l.kind] ?? l.kind.toUpperCase()} <span>{l.cost.toLocaleString()}</span>
          </button>
        ))}
      </div>
      {!canCommand && <div className="cm-bord-note">Commanders give orders.</div>}
    </div>
  )
}
