import { CHANGELOG_SLUG } from '@shared/web/changelog'
import {
  createInstanceStore, deadline, errorMessage, LONG_TIMEOUT_MS, REQUEST_TIMEOUT_MS,
  wsUrl as sharedWsUrl, type AuthUser,
} from '@shared/web/api'
import type { Plan, StoredPlan } from './planner/types'
import type { AtoList, Sortie, StoredSortie } from './ato/model'
import { createSnapshotSource, fetchWithSnapshot } from '@shared/web/snapshot'

// ── API/WS base URLs ────────────────────────────────────────────────
// Default: relative '/api' and same-origin WS, for when bfweb is embedded
// directly in bfdb (rust-embed) and served from the same origin. Set
// VITE_API_BASE (e.g. "https://api.example.com") at build time to point a
// standalone-hosted dashboard at a remotely-hosted bfdb instead — see
// deploy/README.md. VITE_API_BASE must NOT have a trailing slash.
export const API_ROOT: string = import.meta.env.VITE_API_BASE ?? ''

// ── Selected DCS server instance ────────────────────────────────────
// One bfdb can front several DCS servers (see deploy/multi-instance.md).
// Every instance-scoped API route takes `?instance=<id>`; rather than thread
// that through ~80 call sites, it is appended centrally by `withInstance`,
// which `get`/`post`/`wsUrl` and the raw `fetch` calls all run through.
//
// The in-DCS cockpit overlay knows which DCS server the player is connected
// to by its *name*, not by bfdb's short instance id -- a player installs one
// Hooks script and joins whichever of our servers they like. So cockpit.lua
// sends `?server=<name>` and bfdb's `with_instance` resolves it against each
// instance's `dcs_server_name`; `serverParam` carries it through here.
const instanceStore = createInstanceStore({ storageKey: 'bfweb.instance', serverParam: true })

/** The instance every request is currently scoped to, if any. */
export const getInstance = instanceStore.get
/** Switch which DCS server the dashboard is looking at. Callers are expected
 *  to drop their query cache afterwards -- nothing here is reactive. */
export const setInstance = instanceStore.set
/** Append `instance=<id>` (or the cockpit's `server=<name>`) to a path. */
export const withInstance = instanceStore.withInstance
/** The store itself, for InstanceContext. */
export { instanceStore }

// The in-DCS overlay's identity: its player id plus the key it registered with
// the engine (see bfcockpit.lua). Read once from the page URL.
const COCKPIT_KEY: string | undefined = (() => {
  try {
    return new URLSearchParams(window.location.search).get('ckey') ?? undefined
  } catch {
    return undefined
  }
})()

/** `playerid=..&ckey=..` for a cockpit call, led by `lead` ('?' or '&'), or
 *  '' when the page was not opened by the overlay. */
function cockpitIdent(playerId: string | undefined, lead: '?' | '&'): string {
  if (!playerId) return ''
  return `${lead}playerid=${encodeURIComponent(playerId)}&ckey=${encodeURIComponent(COCKPIT_KEY ?? '')}`
}

function wsUrl(path: string): string {
  return sharedWsUrl(API_ROOT, withInstance(path))
}

// ── Public snapshot ─────────────────────────────────────────────────
// Where bfdb publishes the last known public state (VITE_SNAPSHOT_URL, see
// deploy/snapshot-fallback.md). A public GET that bfdb does not answer is
// answered from there, and the banner says how old it is. Unset: off.
export const snapshot = createSnapshotSource(import.meta.env.VITE_SNAPSHOT_URL)

// ── JSON Schema (draft-07, as produced by the `schemars` crate) ───────
export interface JsonSchema {
  $schema?: string
  title?: string
  description?: string
  type?: string | string[]
  format?: string
  enum?: (string | number)[]
  const?: string | number | boolean
  default?: unknown
  properties?: Record<string, JsonSchema>
  required?: string[]
  additionalProperties?: JsonSchema | boolean
  items?: JsonSchema
  anyOf?: JsonSchema[]
  oneOf?: JsonSchema[]
  allOf?: JsonSchema[]
  $ref?: string
  minimum?: number
  maximum?: number
  definitions?: Record<string, JsonSchema>
}

export interface Challenge {
  label: string
  progress: number
  goal: number
  xp: number
  done: boolean
}

export interface Achievement {
  key: string
  label: string
  value: number
  tier: number
  max_tier: number
  next: number | null
}

/** GET /api/pilot/{ucid}/progression. */
export interface PilotProgression {
  /** The pilot's squadron tag, if any. */
  squadron?: string | null
  xp: number
  level: number
  level_xp: number
  next_level_xp: number
  daily: Challenge[]
  weekly: Challenge[]
  achievements: Achievement[]
}

export interface SquadronMember {
  ucid: string
  name: string
  joined: string
  /** XP earned for the squadron while a member. */
  xp: number
}

export interface XpRow {
  ucid: string
  name: string
  xp: number
  level: number
}

export interface Squadron {
  tag: string
  name: string
  owner: string
  owner_name: string
  created: string
  member_count: number
  xp: number
  members?: SquadronMember[]
}

export interface RoundSummaryPilot {
  ucid: string
  name: string
  air_kills: number
  ground_kills: number
  captures: number
  logistics: number
  deaths: number
  hours: number
}

/** The best pilot in one line of work over a round, and their count. */
export interface RoundLeader {
  name: string
  value: number
}

/** GET /api/rounds/{id}/summary: one round's totals and its top pilots. */
export interface RoundSummary {
  id: number
  /** The round's number on its server; see `Round.number`. */
  number?: number | null
  start?: string | null
  end?: string | null
  winner?: string | null
  /** Who led each line of work; null where nobody did any of it. */
  leaders?: {
    air: RoundLeader | null
    ground: RoundLeader | null
    captures: RoundLeader | null
    logistics: RoundLeader | null
  }
  pilots: number
  air_kills: number
  ground_kills: number
  captures: number
  supply_runs: number
  hours: number
  top: RoundSummaryPilot[]
}

/** GET /api/rounds/{id}/report: the round over time. Ownership before an
 *  objective's first recorded capture is inferred (the loser held it), so
 *  the held counts are close rather than exact. */
export interface RoundReport {
  start: string
  end: string | null
  winner: string | null
  bucket_secs: number
  objectives: number
  buckets: RoundReportBucket[]
  contested: { name: string; captures: number }[]
}

export interface RoundReportBucket {
  /** bucket start */
  t: string
  blue_air: number
  blue_ground: number
  red_air: number
  red_ground: number
  blue_caps: number
  red_caps: number
  /** objectives held at the bucket's end */
  blue_held: number
  red_held: number
  neutral_held: number
}

export interface Round {
  /** A database key: sled's ids jump in blocks of a million, so it is no
   *  name to show anyone. Use `roundNo`. */
  id: number
  /** The round's number on its own server, 1 for the first. Missing from a
   *  bfdb older than the field. */
  number?: number | null
  /** Which DCS server instance ran this round. */
  instance?: string
  /** An admin's name for the round; null (or missing) shows `scenario`. */
  name?: string | null
  scenario: string
  start: string
  end: string | null
  active: boolean
  winner: string | null
}

export interface Objective {
  id: string
  name: string
  kind: string
  owner: 'Red' | 'Blue' | 'Neutral'
  lat: number
  lon: number
  health: number
  logi: number
  supply: number
  fuel: number
  last_change: string
  priority?: boolean
  threatened?: boolean
  captureable?: boolean
  /** Stocks that never run dry — drawn as a gold outline, like the F10 map. */
  unlimited_supply?: boolean
  unlimited_aircraft?: boolean
}

/** The frontline as three independent sets of [lat, lon] polylines: the
 *  white centre (no man's land), the blue-dominance edge and the
 *  red-dominance edge. Same geometry the engine draws on the F10 map. */
// ── Theatre HQ (from /api/hq) ───────────────────────────────────────────
// Mirrors `bfprotocols::hq`. The engine builds the view for the viewer's own
// coalition from what that coalition can see, exactly as the HQ (and the
// strategist) plan from it.
export type HqPosture = 'offensive' | 'balanced' | 'defensive'
export type HqLine = 'air' | 'fires' | 'logistics' | 'troops' | 'ground'
export type HqOpKind =
  | 'cap' | 'strike' | 'sead' | 'recon' | 'artillery' | 'missile_strike' | 'ambush'
  | 'convoy' | 'helo_supply' | 'helo_troops' | 'reinforce'
  | 'bomber' | 'awacs' | 'tanker' | 'naval_strike' | 'air_repair' | 'anti_ship'
export type HqRequestKind =
  | 'cas' | 'cap' | 'sead' | 'recon' | 'fires' | 'supply' | 'troops' | 'tanker' | 'awacs'

export interface HqDirective {
  posture?: HqPosture | null
  main_effort?: number | null
  defend?: number[]
  supply_priority?: number[]
  avoid?: number[]
  weights?: Partial<Record<HqLine, number>>
  intent?: string | null
  rationale?: string | null
  ttl_secs?: number | null
}
export interface HqObjRef { id: number; name: string; pos: LatLon }
export interface HqOp {
  id: number
  kind: HqOpKind
  line: HqLine
  target: number | null
  target_name: string
  pos: LatLon
  started: string
  cost: number
  status: 'active' | 'succeeded' | 'failed' | 'cancelled'
  detail: string
  request: number | null
  /** Flights flying with it: "escort" | "sead". */
  support: string[]
}
export interface HqRequest {
  id: number
  kind: HqRequestKind
  by: string
  target: number
  target_name: string
  created: string
  status: 'open' | 'answered' | 'declined' | 'expired'
  answer: string
}
export interface HqObjective {
  id: number
  name: string
  kind: string
  owner: 'own' | 'enemy' | 'neutral'
  pos: LatLon
  health: number
  logi: number
  supply: number
  fuel: number
  threatened: boolean
  being_captured: boolean
  capturable: boolean
  front_km: number
  inbound: boolean
}
export interface HqContact { pos: LatLon; class: string; count: number; near: string; near_km: number; age_mins: number }
/** How hard a side's AI fights, from both sides' pilots in a slot (`ai_fill`). */
export interface HqAiFill {
  pilots: number
  enemy_pilots: number
  /** What the other side's pilots call for, 0..1. */
  enemy_match: number
  /** AI packages' and ground AI's pressure, 0..1. */
  pressure: number
  /** The HQ's pressure (gap_factor), 0..1. */
  hq_pressure: number
  /** The side's own pilots don't hold its AI back: "AI-led". */
  ai_led: boolean
}

export interface HqView {
  side: 'Blue' | 'Red'
  enabled: boolean
  paused: boolean
  posture: HqPosture | null
  source: 'rules' | 'story' | 'strategist' | 'human' | ''
  main_effort: HqObjRef | null
  defend: HqObjRef[]
  supply_priority: HqObjRef[]
  avoid: HqObjRef[]
  weights: Partial<Record<HqLine, number>>
  intent: string
  reasons: string[]
  directive: { directive: HqDirective; received: string; expires: string } | null
  override: {
    by: string; set: string; expires: string; directive: HqDirective
    disabled_ops: HqOpKind[]; paused: boolean
  } | null
  treasury: number
  reserve: number
  gap_factor: number
  /** PvP AI fill-in (`ai_fill`); absent or null when it is off. */
  ai_fill?: HqAiFill | null
  /** The side's will to fight, 0-100 (`war_will`); absent or null when it is off. */
  will?: number | null
  available: Partial<Record<HqOpKind, number>>
  ops: HqOp[]
  requests: HqRequest[]
  record: { kind: HqOpKind; launched: number; succeeded: number; failed: number }[]
  log: { at: string; text: string }[]
  picture: {
    territory_pct: number
    own_objectives: number
    enemy_objectives: number
    objectives: HqObjective[]
    humans: number
    humans_fixed_wing_airborne: number
    humans_helo_airborne: number
    enemy_air_detected: number
    enemy_ground: HqContact[]
    enemy_sams: HqContact[]
    formations: number
    formations_idle: number
    enemy_formations_in_contact: number
    ai_air_up: number
    logistics_out: number
    troops_out: number
  }
  next_think_secs: number
  /** Added by bfdb. */
  can_command: boolean
  can_request: boolean
  god_mode: boolean
}
export type HqCommand =
  | { kind: 'override'; directive: HqDirective; disabled_ops?: HqOpKind[]; paused?: boolean }
  | { kind: 'clear_override' }
  | { kind: 'cancel_op'; op: number }
  | { kind: 'request'; request: HqRequestKind; objective?: number }
  | { kind: 'cancel_request'; request_id: number }
export interface HqReply { ok: boolean; message: string }

// ── Ground war (from /api/groundwar, /ws/groundwar) ─────────────────────
// Mirrors `bfprotocols::groundwar`. Built by the engine for the viewer's own
// coalition only: its formations in full (every vehicle where it really is),
// enemy formations only where our forces have spotted them -- or where they
// were last seen -- the battles being fought, and our human players, live.
export type LatLon = [number, number]

export type GroundRole =
  | 'tank' | 'ifv' | 'apc' | 'recon' | 'aaa' | 'sam' | 'artillery' | 'infantry' | 'truck'
export type GroundKind = 'armour' | 'mechanised' | 'motorised' | 'infantry'

export interface GroundUnit {
  pos: LatLon
  heading: number
  role: GroundRole
  typ: string
}

/** Rules of engagement for ground forces; 'auto' = the doctrine. */
export type Roe = 'auto' | 'free' | 'return' | 'hold'
export type Pace = 'slow' | 'normal' | 'fast'

export interface GroundFormation {
  id: number
  /** A commander's ROE; absent = doctrine. */
  roe?: Roe | null
  pace?: Pace
  name: string
  pos: LatLon
  heading: number
  order: 'hold' | 'attack' | 'defend' | 'withdraw'
  target: number | null
  target_name: string | null
  posture: 'moving' | 'holding' | 'assaulting'
  alive: number
  total: number
  has_infantry: boolean
  live: boolean
  halted: boolean
  engaged: boolean
  home: number
  home_name: string
  commander: string | null
  locked_mins: number | null
  path: LatLon[]
  km_to_go: number
  eta_mins: number | null
  kind: GroundKind
  units: GroundUnit[]
  make_up: Partial<Record<GroundRole, number>>
  power: number
  power_full: number
  supply_pct: number
  in_supply: boolean
  morale_pct: number
  broken: boolean
  deployment: 'column' | 'deploying' | 'deployed' | 'dug_in'
  speed_kph: number
  trail: LatLon[]
  losses: number
  kills: number
  /** Bought from the treasury: a disband removes it rather than sending it home. */
  purchased?: boolean
  /** Its regiment (GroundRegiment.id); 0 or absent = not assigned yet. */
  regiment?: number
  /** Its place in that regiment: "1st Bn". */
  battalion?: string
  /** One per DCS group. */
  companies?: GroundCompany[]
}

/** One of a battalion's companies: one of the formation's DCS groups. */
export interface GroundCompany {
  name: string
  alive: number
  total: number
  role: string
  typ: string
}

/** Up to three formations (battalions) the engine groups as a regiment. */
export interface GroundRegiment {
  id: number
  name: string
  /** "attacking HJ01", "defending Damascus", "holding"... */
  task: string
  order: 'attack' | 'defend' | 'withdraw' | 'hold' | string
  objective: number | null
  objective_name: string | null
  /** Its task is the HQ's main effort. */
  main_effort?: boolean
  /** Formation ids, first raised first. */
  battalions: number[]
  alive: number
  total: number
  pos: LatLon
  engaged?: number
}

export interface GroundEnemyContact {
  id: number
  pos: LatLon
  kind: GroundKind
  approx_vehicles: number
  heading: number
  /** 0 = in sight now; otherwise `pos` is where it was that long ago. */
  last_seen_secs: number
  moving: boolean
  /** Its vehicles, only while in sight and close. */
  units: GroundUnit[]
}

export interface GroundBattle {
  id: number
  pos: LatLon
  radius_m: number
  near: string | null
  since: number
  live: boolean
  ours: number[]
  intensity: number
  our_losses: number
  enemy_losses: number
  kind: 'meeting' | 'assault'
  objective: number | null
}

export interface GroundObjective {
  id: number
  name: string
  pos: LatLon
  owner: 'Blue' | 'Red' | 'Neutral'
  kind: string
  health: number | null
  threatened: boolean | null
  can_raise: number | null
  being_captured: boolean
  supply: number | null
  garrison: number | null
}

export interface LivePlayer {
  name: string
  typ: string
  category: 'plane' | 'helicopter' | 'ground' | 'ship'
  pos: LatLon
  alt_m: number
  heading: number
  speed_kts: number
  in_air: boolean
  /** The viewer's own unit. */
  is_self: boolean
}

export interface GroundEvent {
  at: number
  kind:
    | 'contact' | 'battle' | 'loss' | 'kill' | 'assault' | 'capture'
    | 'broken' | 'supply' | 'arrived' | 'raised' | 'order' | 'destroyed'
  text: string
  pos: LatLon | null
  formation: number | null
}

/** GET /api/command/log: a saved combat-log line (kept for the whole round). */
export interface CombatLogLine extends GroundEvent {
  /** Unix nanos: the cursor for the next (older) page. */
  ns: number
}

export interface GroundPicture {
  side: 'Blue' | 'Red'
  enabled: boolean
  max_formations: number
  live: number
  max_live: number
  player_lock_secs: number
  formations: GroundFormation[]
  enemy: GroundEnemyContact[]
  battles: GroundBattle[]
  objectives: GroundObjective[]
  players: LivePlayer[]
  events: GroundEvent[]
  /** Server time the picture was built, unix seconds. */
  time: number
  spot_m: number
  engage_m: number
  /** The side's formations grouped into regiments (engines from Nov 2026). */
  regiments?: GroundRegiment[]
  /** Added by bfdb: this viewer may give orders. */
  can_command: boolean
  /** Added by bfdb: an admin looking in at a side with ?side=. */
  god_mode: boolean
  /** Added by bfdb (GET /api/groundwar only): the viewer's commander standing. */
  commander?: CommanderStatus | null
}

/** One pilot's commander standing on a server (`bfprotocols::command`). */
export interface CommanderStatus {
  ucid: string
  name: string
  side: 'Blue' | 'Red' | null
  score: number
  tier: number
  /** The tier that unlocks command, and the score it starts at. */
  commander_rank: number
  commander_score: number
  /** An admin's override. */
  grant: 'granted' | 'revoked' | null
  grant_by: string | null
  grant_at: string | null
  /** A dashboard admin: commands whatever their rank. */
  admin?: boolean
  commander: boolean
}

/** GET /api/command/me */
export interface CommandMe {
  can_command: boolean
  is_admin: boolean
  god_mode: boolean
  side: 'Blue' | 'Red'
  require_commander: boolean
  commander_rank: number
  commander_score: number
  status: CommanderStatus | null
}

// ── Command map (bfprotocols::command) ─────────────────────────────────

export type AssetKind = 'air' | 'convoy' | 'deployed' | 'troops' | 'artillery' | 'naval' | 'ground'
export type AssetVerb = 'move' | 'fire' | 'station' | 'rtb' | 'sail' | 'disband'

export interface AssetUnit {
  typ: string
  pos: LatLon
  heading: number
  alt_m: number
  speed_kts: number
}

/** One of our groups the command map shows and can order. */
export interface Asset {
  id: number
  name: string
  kind: AssetKind
  role: string
  typ: string
  pos: LatLon
  heading: number
  alt_m: number
  speed_kts: number
  alive: number
  total: number
  /** Enemy units it has destroyed in DCS (absent from an older engine). */
  kills?: number
  /** Positions are live from DCS. */
  live: boolean
  task: string | null
  dest: LatLon | null
  base: string | null
  range_m: number | null
  orders: AssetVerb[]
  units: AssetUnit[]
}

/** An HQ operation a commander can launch now. */
export interface LaunchOption {
  kind: HqOpKind
  objective: number
  objective_name: string
  pos: LatLon
  cost: number
  why: string
  ready: boolean
}

/** GET /api/command */
export interface CommandPicture {
  side: 'Blue' | 'Red'
  time: number
  treasury: number
  assets: Asset[]
  launch: LaunchOption[]
  hq: boolean
  /** Added by bfdb. */
  can_command: boolean
  god_mode: boolean
  commander?: CommanderStatus | null
  /** Set when the engine missed the last refreshes: how old this picture is. */
  stale_secs?: number
  /** Everything this side can order at a place of the commander's choosing. */
  orders?: OrderOption[]
  /** Our supply network: each base and the hub that feeds it. */
  supply?: SupplyLine[]
  /** Our air defences and their reach. */
  defences?: DefenceRing[]
  /** Formations bought from the treasury: the limits on an order. Absent
   *  when the server doesn't sell them; what can be bought is in `orders`
   *  under "formation:<deployable>", priced per copy. */
  buy_formation?: FormationPurchase | null
  /** How this server prices things (the price list). Absent from an engine
   *  that does not itemise. */
  prices?: PriceSheet | null
}

/** `command.prices` as configured (`bfprotocols::cfg::PricesCfg`). */
export interface PricesCfg {
  enabled: boolean
  follow_income: boolean
  reference_income_per_hour: number
  baseline: number
  classes: Record<string, number>
  /** Exact prices by DCS type, before the scale. */
  units: Record<string, number>
  deploy_fee: number
  formation_fee: number
  action_factor: number
}

/** The price list for one side (`bfprotocols::command::PriceSheet`). */
export interface PriceSheet {
  enabled: boolean
  /** What every price is multiplied by. */
  scale: number
  /** The HQ's own cost scale (1 without an HQ); `scale` is never below it. */
  cost_scale: number
  /** The regular treasury income per hour, before underdog pay. */
  income_per_hour: number | null
  /** What a class multiple of 1 costs, after the scale. */
  baseline_each: number
  deploy_fee: number
  formation_fee: number
  classes: PriceClassRow[]
  vehicles: VehiclePrice[]
  settings: PricesCfg
}

export interface PriceClassRow {
  /** The `command.prices.classes` key. */
  key: string
  label: string
  multiple: number
  each: number
}

export interface VehiclePrice {
  typ: string
  class: string
  /** Empty for a type with a fixed price. */
  class_key: string
  each: number
  fixed: boolean
  used_in: string[]
}

/** POST /api/admin/prices: what happened to the new prices. */
export interface PricesSaveReply {
  ok: boolean
  /** In force in the running mission. */
  live: boolean
  live_error: string | null
  /** Written into the engine config file, so a restart keeps them. */
  saved: boolean
  saved_error: string | null
}

export interface FormationPurchase {
  min_count: number
  max_count: number
  /** Our formations in the field now, and the most we may have. */
  in_field: number
  max_in_field: number
  /** How far our base may be from the first point of the route, metres. */
  range_m: number
}

export interface SupplyLine {
  from: LatLon
  to: LatLon
  from_name: string
  to_name: string
  cut: boolean
  why: string
}

export interface DefenceRing {
  name: string
  pos: LatLon
  range_m: number
  kind: 'sam' | 'aaa'
  live: boolean
}

/** What an order is aimed at: how the map asks for it. */
export type OrderTarget = 'land' | 'point' | 'sea' | 'own_base' | 'enemy_base' | 'transfer'

/** One entry of the order catalogue. */
export interface OrderOption {
  /** "action:<name>", "deploy:<name>", "formation:<name>", "op:ambush", "op:missile", "op:hunt". */
  key: string
  label: string
  category: string
  target: OrderTarget
  cost: number
  detail: string
  /** Empty when it can be ordered now. */
  why_not: string
  /** How `cost` is made up; for a formation, one copy's lines plus the fee
   *  (`per_order`). Absent from an engine that does not itemise. */
  breakdown?: PriceLine[]
}

/** One line of an order's price (`bfprotocols::command::PriceLine`). */
export interface PriceLine {
  /** A DCS unit type, "deployment fee", an action's name. */
  label: string
  /** How it was priced: "MBT", "fixed", "the HQ's CAP", "150 x 2". */
  basis: string
  count: number
  /** Treasury points each, after every scale. */
  each: number
  /** Paid once per order, not once per copy (a formation's fee). */
  per_order: boolean
}

/** POST /api/command/order (externally tagged, as the engine parses it). */
export type CommandOrder =
  | { move: { group: number; to: LatLon } }
  | { move_formation: { formation: number; to: LatLon; via?: LatLon[] } }
  | { posture: { formations?: number[]; groups?: number[]; roe?: Roe; pace?: Pace } }
  | { fire: { group: number; at: LatLon } }
  | { barrage: { at: LatLon } }
  | { station: { group: number; at: LatLon } }
  | { rtb: { group: number } }
  | { disband: { group: number } }
  | { disband_formation: { formation: number } }
  | { sail: { group: number; to: LatLon } }
  | { convoy: { to: number } }
  | { helo_supply: { to: number } }
  | { helo_troops: { to: number } }
  | { launch: { kind: HqOpKind; objective: number } }
  | { order: { key: string; at?: LatLon; objective?: number; to_objective?: number } }
  | { buy_formation: { key: string; count: number; to: LatLon; via?: LatLon[] } }

export interface CommandReply {
  ok: boolean
  message: string
}

/** GET /api/admin/commanders */
export interface CommanderRoster {
  instance: string
  require_commander: boolean
  commander_rank: number
  commander_score: number
  pilots: CommanderStatus[]
}

/** One frame of /ws/groundwar. */
export interface GroundFrame {
  picture?: GroundPicture
  /** Why there is no picture: "login" | "nocoalition" | "unavailable" | "disabled" */
  reason?: string
}

export type GroundCommand =
  | { kind: 'attack' | 'defend' | 'withdraw'; formation: number; objective: number }
  | { kind: 'hold' | 'release'; formation: number }
  | { kind: 'raise'; objective: number }

export interface GroundCommandReply {
  ok: boolean
  message: string
  formation: number | null
}

export interface Frontlines {
  mid: [number, number][][]
  blue: [number, number][][]
  red: [number, number][][]
}

export interface Pilot {
  ucid: string
  name: string
  /** Coalition on record, for rank insignia. Null if the pilot never
   *  registered a side (bfdb resolves it from Register/Sideswitch stats). */
  side?: 'Blue' | 'Red' | null
  air_kills: number
  ground_kills: number
  captures: number
  repairs: number
  supply_transfers: number
  troops: number
  farps: number
  deploys: number
  actions: number
  deaths: number
  hours: number
  donated_points: number
}

export interface Kill {
  time: string
  victim: { ucid: string | null; side: string }
  killer: { ucid: string | null; side: string; weapon: string | null; airframe: string | null } | null
  target_type: string | null
  /** bfdb's own call, from the engine's unit tags (AIRCRAFT, HELO, AIR DEF, ...); absent from an older bfdb. */
  category?: string
  is_air?: boolean
}

// ── Briefing (navaids / radios / artillery / deployables / threats) ──
export interface NavaidEntry {
  objective: string
  kind: string
  deck: string | null
  lat: number
  lon: number
  tacan: string | null
  ndb_khz: number | null
  icls: number | null
  link4_mhz: number | null
  acls: boolean
  brc: number | null
}
export interface RadioEntry {
  label: string
  kind: string
  freq_mhz: number | null
  tacan: string | null
  extra: string | null
}
export interface ArtilleryEntry {
  group: string
  typ: string
  lat: number
  lon: number
  min_range_m: number
  max_range_m: number
  alive: number
}
export interface DeployableEntry {
  name: string
  cost: number
  crates_required: number
  limit: number
  deployed: number
  tags: string[]
}
export interface ThreatEntry {
  typ: string
  count: number
  band: string | null
  harm_code: string | null
  max_range_km: number | null
}
export interface Briefing {
  side: 'Blue' | 'Red' | 'Neutral'
  generated: string
  navaids: NavaidEntry[]
  radios: RadioEntry[]
  artillery: ArtilleryEntry[]
  deployables: DeployableEntry[]
  threats: ThreatEntry[]
}

// ── Auto-generated situational briefing (from /api/situation) ─────────
// Mirrors `bfprotocols::situation` -- the golden JSON test there
// (`situation_json_shape`) is what keeps these two in sync.

export type Side = 'Blue' | 'Red' | 'Neutral'
export type Urgency = 'critical' | 'high' | 'routine'
export type TaskKind =
  | 'defend' | 'capture' | 'strike' | 'sead' | 'cas'
  | 'intercept' | 'logistics' | 'recon' | 'csar'

export interface Task {
  id: string
  kind: TaskKind
  urgency: Urgency
  title: string
  detail: string
  success?: string
  objective?: string
  lat: number
  lon: number
  bearing_deg?: number
  range_nm?: number
  roles: string[]
}

export interface Posture {
  friendly_objectives: number
  enemy_objectives: number
  neutral_objectives: number
  friendly_primary: number
  enemy_primary: number
  territory_pct: number
  gained_recent: number
  lost_recent: number
  treasury: number
  players_friendly: number
  players_enemy: number
  last_stand?: string
  victory_condition?: string
  /** War-effort bar from this side's view, 0-100, and its perk tier (0-3). */
  war_effort?: number
  war_effort_tier?: number
}

export interface SituationWeather {
  wind_from_deg: number
  wind_kts: number
  temp_c: number
  qnh_inhg: number
  qnh_hpa: number
  cloud_base_m?: number
  visibility_m?: number
  precip: boolean
  summary: string
}

export interface Hotspot {
  objective: string
  kind: string
  owner: Side
  lat: number
  lon: number
  health: number
  logi: number
  supply: number
  threatened: boolean
  /** [capturing side, seconds held, seconds needed] */
  capture_progress?: [Side, number, number]
  captureable: boolean
  in_capture_hold: boolean
  status: string
  repair_outlook?: string
  risk: Urgency
}

export interface ThreatArea {
  label: string
  lat: number
  lon: number
  radius_m?: number
  uncertainty_m: number
  confidence: number
  source: string
  age_s: number
  count: number
  near?: string
}

export interface SitAirThreat {
  lat: number
  lon: number
  alt_ft: number
  heading: number
  speed_kts: number
  class: string
  near: string
  bearing_deg: number
  range_nm: number
}

export interface AirPicture {
  hostile_tracks: number
  friendly_airborne: number
  stale_tracks: number
  axis?: string
  nearest?: SitAirThreat
  radar_blind: boolean
}

export interface HubState {
  objective: string
  lat: number
  lon: number
  supply: number
  fuel: number
  health: number
  logi: number
  feeding: number
  threatened: boolean
}

export interface SupplyGap {
  objective: string
  lat: number
  lon: number
  supply: number
  fuel: number
  health: number
  note: string
}

export interface LogisticsPosture {
  hubs: HubState[]
  gaps: SupplyGap[]
  convoys_active: number
  stage: string
}

export interface SupportStation {
  label: string
  kind: string
  freq_mhz?: number
  tacan?: string
  note?: string
  lat?: number
  lon?: number
}

export interface CommsChannel {
  preset?: number
  label: string
  freq_mhz: number
  modulation: string
  purpose?: string
  live: boolean
  note?: string
}

export interface SituationEvent {
  at: string
  text: string
  good?: boolean
  lat?: number
  lon?: number
}

export interface MapObjective {
  name: string
  kind: string
  owner: Side
  lat: number
  lon: number
  health: number
  logi: number
  supply?: number
  fuel?: number
  threatened: boolean
  captureable: boolean
  priority: boolean
  primary: boolean
  /**
   * Stocks that never run dry. Drawn as a gold outline on the supply hex
   * (materiel) and a gold ring (aircraft), matching the F10 map.
   *
   * Optional because bfweb and bfdb deploy independently -- Vercel builds this
   * from git, bfdb ships to the server box on its own schedule -- so a newer
   * dashboard can talk to an older engine that predates these fields. That is
   * the same reason `bfprotocols::situation::MapObjective` marks them
   * `#[serde(default)]`. Read them as falsy when absent.
   */
  unlimited_supply?: boolean
  unlimited_aircraft?: boolean
}

export interface SituationReport {
  side: Side
  generated: string
  mission_time?: string
  headline: string
  posture: Posture
  weather?: SituationWeather
  tasking: Task[]
  hotspots: Hotspot[]
  threats: ThreatArea[]
  air: AirPicture
  logistics: LogisticsPosture
  support: SupportStation[]
  comms: CommsChannel[]
  /** [label, MHz] */
  flight_channels: [string, number][]
  recent: SituationEvent[]
  map: MapObjective[]
}

export interface Weather {
  temp_c: number
  wind_speed_kts: number
  wind_from_deg: number
  cloud_base_m: number
  qnh_hpa: number
  cloud_density: number | null
  visibility_m: number | null
}

export interface Stats {
  total_pilots: number
  total_rounds: number
  active_round: { id: number; number?: number | null; scenario: string; start: string } | null
  objective_count: number
  total_kills: number
  restart_at: string | null
  weather: Weather | null
  blue_registered: number
  red_registered: number
  blue_online: number
  red_online: number
}

/** One aircraft type in a side's order of battle (`/api/oob`, ENGINE.md 3.1, E6). */
export interface OobEntry {
  /** DCS type name, e.g. "Tu-22M3". */
  type: string
  /** Airframes in the side's warehouses; null when the caller may not see
   *  this side's stock (not their coalition, not logged in). */
  stock: number | null
  /** Lost this round: player aircraft and AI aircraft drawn from stock. */
  lost: number
  /** An unlimited-aircraft base of the side holds it (never runs out). */
  unlimited: boolean
}

/** Both sides' air orders of battle for a round (`ai_air_stock`). Empty
 *  lists while the engine has sent none. */
export interface OrderOfBattle {
  round: number | null
  blue: OobEntry[]
  red: OobEntry[]
}

export interface MapUnit {
  id: string
  owner: 'Red' | 'Blue' | 'Neutral'
  typ: string
  tags: string[]
  lat: number
  lon: number
  alt: number
  heading: number
  speed: number
  detected_by: string[]
}

// ── Live unit types (from Export.lua → bfdb UDP → WebSocket) ──────────
export interface LiveUnit {
  id:   string
  nm:   string   // unit name / callsign
  typ:  string   // DCS type string
  cat:  number   // 1=Plane 2=Helo 3=Ground 4=Ship
  coa:  number   // 1=Red 2=Blue
  lat:  number
  lon:  number
  alt:  number   // metres
  hdg:  number   // degrees true
  spd:  number   // knots
  vspd?: number  // vertical speed m/s (positive = climbing)
  pilot?: string // occupying player's name, absent for AI-flown units
}

export interface Bullseye {
  side: number   // 1=Red 2=Blue
  lat:  number
  lon:  number
}

export interface WsUnitsMsg {
  t:     number        // DCS model time (seconds)
  units: LiveUnit[]
  bull:  Bullseye[]
}

// ── Fog-of-war tactical picture (from /ws/tacmap) ────────────────────
// Server-authoritative: the engine fuses each coalition's own EWR / AWACS /
// JTAC / recon sensor state, bfdb streams the caller only their side's
// picture. `picture` is null for a viewer who is not logged in or has no
// coalition — the page then renders the territory map only.

export type TacIff = 'friendly' | 'hostile' | 'unknown'
export type TacAirClass =
  | 'fighter' | 'bomber' | 'attack' | 'helo' | 'awacs' | 'tanker' | 'transport' | 'unknown'
export type TacTrackSource = 'groundradar' | 'awacs' | 'fused' | 'datalink'
export type TacGroundClass =
  | 'armor' | 'airdefense' | 'artillery' | 'infantry' | 'airbase' | 'naval' | 'unknown'
/** One contact a JTAC sees (bfprotocols `CasUnit`). `key` goes back in
 *  `lase <key>`. */
export interface CockpitJtacUnit {
  key: string
  typ: string
  lat: number
  lon: number
  brg: number
  rng_m: number
  lasable: boolean
  threat: boolean
  target: boolean
}

/** One JTAC (bfprotocols `CasJtac`), the fields the JTAC tab reads. */
export interface CockpitJtac {
  id: string
  callsign: string
  lat: number
  lon: number
  laser_code: number
  ir_pointer: boolean
  location_name: string
  target: { typ: string; lat: number; lon: number; elev_ft: number; brg: number; rng_m: number; lasing: boolean; group_size: number } | null
  contact_count: number
  autoshift?: boolean
  focused?: boolean
  units?: CockpitJtacUnit[]
}

export interface CockpitJtacs {
  side: string
  jtacs: CockpitJtac[]
  me: { nearest_jtac: string | null; jtac_brg: number; jtac_rng_m: number } | null
}

export type TacGroundSource = 'recon' | 'sf' | 'awacs' | 'ewr' | 'jtac' | 'humint'
export type TacSide = 'Blue' | 'Red' | 'Neutral'

export interface AirTrack {
  id:         number
  side:       TacSide | null
  lat:        number
  lon:        number
  alt_m:      number
  heading:    number
  speed_kts:  number
  vspd_ms:    number
  iff:        TacIff
  class:      TacAirClass
  /** Exact DCS type name (e.g. "F-16C_50") when the engine can identify it. */
  unit_type:  string | null
  age_s:      number
  stale:      boolean
  jammed:     boolean
  source:     TacTrackSource
  label:      string | null
}

export interface GroundContact {
  id:            number
  side:          TacSide | null
  lat:           number
  lon:           number
  class:         TacGroundClass
  count:         number
  confidence:    number
  uncertainty_m: number
  source:        TacGroundSource
  age_s:         number
  /** SAM/AAA engagement range in metres when the emitter is identified —
   *  the client auto-draws the threat ring from this. null otherwise. */
  threat_range_m: number | null
}

export interface RadarRing {
  lat:      number
  lon:      number
  range_m:  number
  airborne: boolean
  alive:    boolean
}

export interface TacBullseye {
  side: TacSide
  lat:  number
  lon:  number
}

export interface TacPicture {
  side:        TacSide | null
  time:        string
  bullseye:    TacBullseye[]
  air:         AirTrack[]
  ground:      GroundContact[]
  radar_rings: RadarRing[]
}

export interface TacFrame {
  picture: TacPicture | null
  /** Why `picture` is absent: 'login' | 'nocoalition'. */
  reason:  'login' | 'nocoalition' | null
}

/** Connect to the fog-of-war tactical picture WebSocket. Returns a cleanup fn. */
export function connectTacmap(
  onFrame: (frame: TacFrame) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
): () => void {
  const ws = new WebSocket(wsUrl('/ws/tacmap'))
  ws.onopen  = () => onStatus('open')
  ws.onclose = () => onStatus('closed')
  ws.onerror = () => onStatus('error')
  ws.onmessage = (e) => {
    try { onFrame(JSON.parse(e.data as string) as TacFrame) } catch { /* ignore */ }
  }
  return () => ws.close()
}

/** Keep the coalition-locked ground-war stream open (/ws/groundwar), with
 *  reconnect and backoff. bfdb pushes a `GroundFrame` about every 2 s, built
 *  for the session's own side; `side` is honoured only for an admin with no
 *  side of their own. Returns a cleanup function. */
export function connectGroundwar(
  onFrame: (f: GroundFrame) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
  side?: 'Blue' | 'Red',
): () => void {
  const path = side ? `/ws/groundwar?side=${side.toLowerCase()}` : '/ws/groundwar'
  return reconnectingSocket(path, (d) => {
    try { onFrame(JSON.parse(d) as GroundFrame) } catch { /* ignore */ }
  }, onStatus)
}

export interface LogLine {
  ts:     string   // ISO timestamp with millis
  level:  string   // ERROR | WARN | INFO | DEBUG | TRACE
  target: string   // Rust module path
  msg:    string
}

/** Keep an admin WebSocket open: reconnect with exponential backoff and
 *  jitter whenever it drops (bfdb restart, network blip), until the returned
 *  cleanup is called. Each of these streams replays its recent history on
 *  connect, so `onReset` runs on every (re)open to let the caller drop what it
 *  already has instead of showing it twice. */
function reconnectingSocket(
  path: string,
  onMessage: (data: string) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
  onReset?: () => void,
): () => void {
  let stopped = false
  let attempt = 0
  let ws: WebSocket | null = null
  let timer: number | null = null
  const open = () => {
    if (stopped) return
    ws = new WebSocket(wsUrl(path))
    ws.onopen = () => {
      attempt = 0
      onReset?.()
      onStatus('open')
    }
    ws.onerror = () => onStatus('error')
    ws.onclose = () => {
      onStatus('closed')
      if (stopped) return
      const delay = Math.min(60_000, 1000 * 2 ** Math.min(attempt, 6)) + Math.random() * 1000
      attempt++
      timer = window.setTimeout(open, delay)
    }
    ws.onmessage = (e) => onMessage(e.data as string)
  }
  open()
  return () => {
    stopped = true
    if (timer !== null) window.clearTimeout(timer)
    ws?.close()
  }
}

/** Connect to the admin log WebSocket. Returns a cleanup function. Requires admin session. */
export function connectLiveLogs(
  onLine: (line: LogLine) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
  onReset?: () => void,
): () => void {
  return reconnectingSocket('/ws/logs', (d) => {
    try { onLine(JSON.parse(d) as LogLine) } catch { /* ignore */ }
  }, onStatus, onReset)
}

/** Connect to the live bflib engine log WebSocket (raw text lines from the
 *  running DCS mission, distinct from bfdb's own process log). Requires
 *  admin session and bfdb started with --base. */
export function connectEngineLogs(
  onLine: (line: string) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
  onReset?: () => void,
): () => void {
  return reconnectingSocket('/ws/engine-logs', onLine, onStatus, onReset)
}

// ── Live GCI transcript (from /ws/gci) ──────────────────────────────────
export interface GciCall {
  time: string
  side: 'blue' | 'red'
  text: string
}

/** Connect to the live GCI transcript WebSocket (every AWACS-style call the
 *  engine's GCI makes). Admin session required. */
export function connectGciTranscript(
  onCall: (c: GciCall) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
  onReset?: () => void,
): () => void {
  return reconnectingSocket('/ws/gci', (d) => {
    try { onCall(JSON.parse(d) as GciCall) } catch { /* ignore */ }
  }, onStatus, onReset)
}

// ── Campaign ATC (coalition-locked: /api/atc, /api/atc/audio, /api/atc/live) ──
/** One ATC frequency: a field's position, or a theatre-wide controller. */
export interface AtcStation {
  id: string
  /** The field ("Incirlik"); a theatre-wide controller's area. */
  field: string
  /** "atis" | "clearance" | "ground" | "tower" | "departure" | "approach" | "final" | "control" | ... */
  position: string
  /** What the controller calls itself: "Incirlik Tower". */
  name: string
  /** The tab's name ("Tower"). */
  label?: string
  freq: string
}

/** One transmission, as transcribed. */
export interface AtcLine {
  /** Unix ms. */
  t: number
  station: string
  who: string
  text: string
  pilot: boolean
  ai: boolean
  /** The aircraft it is from or to ("F-16C"). */
  aircraft?: string
  /** Its kept audio (`api.atc.audioUrl`), while bfdb still has it. */
  audio?: number
}

export interface AtcTranscript {
  /** Whose controllers these are: always the caller's own, unless an admin picked. */
  side: 'blue' | 'red'
  /** A dashboard admin may pick the side. */
  can_switch: boolean
  stations: AtcStation[]
  lines: AtcLine[]
}

/** The WebSocket URL of the caller's side's live ATC feed. `station` is a
 *  station id, several comma-separated, or `all`. */
export function atcLiveUrl(station: string, side?: 'blue' | 'red'): string {
  return wsUrl(`/api/atc/live?station=${encodeURIComponent(station)}${side ? `&side=${side}` : ''}`)
}

/** Connect to the live unit WebSocket.
 *  Returns a cleanup function to close the socket.
 *  @param onMsg  called each time a full unit snapshot arrives
 *  @param onStatus  called with 'open' | 'closed' | 'error'
 */
export function connectLiveUnits(
  onMsg: (msg: WsUnitsMsg) => void,
  onStatus: (s: 'open' | 'closed' | 'error') => void,
): () => void {
  const ws = new WebSocket(wsUrl('/ws/units'))
  ws.onopen  = () => onStatus('open')
  ws.onclose = () => onStatus('closed')
  ws.onerror = () => onStatus('error')
  ws.onmessage = (e) => {
    try { onMsg(JSON.parse(e.data as string) as WsUnitsMsg) } catch { /* ignore */ }
  }
  return () => ws.close()
}

export interface CarpSolution {
  pi_lat: number
  pi_lon: number
  pi_mgrs: string
  pi_elevation_ft: number
  dz_elevation_ft: number
  obstr_elevation_ft: number
  drop_altitude_ft: number
  alt_wind_dir_deg: number
  alt_wind_speed_kt: number
  sfc_wind_dir_deg: number
  sfc_wind_speed_kt: number
  bal_wind_dir_deg: number
  bal_wind_speed_kt: number
  alt_temp_c: number
  sfc_temp_c: number
}

/** bfdb's own build identity, compiled in by its build.rs. Useful for
 *  answering "did the binary I just staged actually get deployed?" without
 *  shelling into the box. */
export interface BuildInfo {
  version: string
  git:     string
  built:   string
}

/** One objective changing hands, with the pilots bfdb credited for it.
 *  Distinct from /api/captures, which is only a per-objective running total
 *  with no timeline and no attribution. */
export interface CaptureEvent {
  time: string
  objective: string
  side: Side
  /** Display names, falling back to the raw ucid when unknown. */
  by: string[]
  by_ucid: string[]
}

/** A cfg artillery range override that no longer agrees with the unit data
 *  bflib harvested from DCS -- either the type vanished from `_G.db.Units`
 *  or its ranges moved under it. Silent drift until someone looks. */
export interface StaleOverride {
  typ: string
  cfg_max_range_m: number
  cfg_min_range_m: number
  dcs_max_range_m: number | null
  dcs_min_range_m: number | null
}

/** Live health of bfdb AND the DCS server behind it. `ok` means the engine
 *  actually answered an RPC -- an active round alone proves nothing, since
 *  the round row outlives the server dying. */
export interface Health {
  ok: boolean
  bfdb: string
  instance: string
  engine: {
    reachable: boolean
    latency_ms: number | null
    error: string | null
  }
  active_round: { id: number; number?: number | null; start: string } | null
  build: BuildInfo
}

/** One stock line. `stored` alone is unreadable -- 40 rounds is full for one
 *  base and nearly dry for another -- so capacity comes with it. */
export interface WarehouseItem {
  stored: number
  capacity: number
}

/** A neighbour on the supply forest the engine maintains. */
export interface SupplyLink {
  id: string
  name: string
  owner: 'Red' | 'Blue' | 'Neutral'
  /** An enemy objective physically sits on this leg -- the route is cut. */
  interdicted: boolean
}

/** Warehouse + supply topology for one objective.
 *
 *  `visibility` is decided by the ENGINE, not here: own objectives come back
 *  `full`, enemy objectives `intel` (coarse, with an age stamp) or `hidden`.
 *  Enemy stock and edges are never put on the wire at all, so this cannot be
 *  used to read the other coalition's logistics for free. */
export interface Warehouse {
  objective_id: string
  objective_name: string
  kind: string
  owner: 'Red' | 'Blue' | 'Neutral'
  visibility: 'full' | 'intel' | 'hidden'
  /** When recon last saw it, for an enemy objective. */
  intel_as_of: string | null
  health: number
  logi: number
  /** Null when the asking side has not earned it. Withheld, not zero -- a
   *  zero would read as "this base is dry". */
  supply: number | null
  fuel: number | null
  damaged: boolean
  equipment: Record<string, WarehouseItem>
  liquids: Record<string, WarehouseItem>
  supplier: SupplyLink | null
  destinations: SupplyLink[]
  /** Why it can or can't be captured right now. Absent from an older engine. */
  capture?: CaptureReport
}

export type CaptureBlockerKind =
  | 'health' | 'infantry' | 'defenders_destroyed' | 'nothing_to_destroy'
  | 'consolidation_hold' | 'cooldown' | 'no_troops_in_zone' | 'contested'

export interface CaptureBlocker {
  kind: CaptureBlockerKind
  text: string
  /** What to do about it; empty when players can't do anything. */
  action: string
}

/** Something still standing that counts against the objective's health. */
export interface CaptureTarget {
  kind: 'unit' | 'building'
  /** Unit type or building name; null when intel hasn't identified it. */
  label: string | null
  class: string
  /** Units this entry stands for: 1 when located, more for an unlocated group. */
  count: number
  infantry: boolean
  lat: number | null
  lon: number | null
  grid: string | null
}

/** Built by the engine from the same checks its capture tick runs, scoped
 *  to the asking side: enemy units are located only where its intel has
 *  them. */
export interface CaptureReport {
  perspective: 'attacker' | 'defender' | 'admin'
  open: boolean
  summary: string
  health_threshold: number
  kills_needed: number
  infantry_left: number
  blockers: CaptureBlocker[]
  targets: CaptureTarget[]
  unlocated: number
  cooldown_secs?: number
  in_progress?: { side: 'Red' | 'Blue' | 'Neutral'; held_secs: number; needed_secs: number }
  troops: { name: string; can_capture: boolean; in_zone: boolean; outside_by_m: number }[]
  notes: string[]
}

export type { AuthUser }

// ── Recon intel (TARPS) ─────────────────────────────────────────────────
export interface IntelAdjust {
  /** 4 ground corners (TL, TR, BR, BL) as [lat, lon] the photo is pinned to,
   *  overriding the automatic projection. Set by the warp editor. */
  corners: [[number, number], [number, number], [number, number], [number, number]] | null
  /** Overlay opacity 0..1 for peeling stacked photos. */
  opacity: number | null
}

export type IntelMarkupKind = 'pencil' | 'line' | 'rect' | 'circle' | 'x' | 'text'
export interface IntelMarkup {
  id:      string
  kind:    IntelMarkupKind
  points:  [number, number][]   // [lat, lon]; meaning depends on kind
  color:   string
  width:   number
  text:    string | null
  by_name: string
  at:      string
  mine:    boolean
}

export interface IntelCapture {
  id:               string
  side:             'Blue' | 'Red'
  image_url:        string   // server path, prefix with API_ROOT
  uploaded_by_name: string
  uploaded_at:      string
  captured_at:      string | null
  filename:         string
  placed:           boolean
  lat:              number
  lon:              number
  alt_ft:           number | null
  heading_deg:      number | null
  pitch_deg:        number | null
  roll_deg:         number | null
  adjust:           IntelAdjust | null
  note:             string | null
  mine:             boolean   // may the current viewer edit/delete it
}

export interface AdminSession {
  discord_id: string
  username:   string
  avatar:     string | null
  is_admin:   boolean
  expires:    string
}

export interface TrailPoint {
  id:  string   // unit id
  lat: number
  lon: number
  alt: number
  hdg: number
  ts:  number   // unix timestamp seconds
}

export interface OnlinePilot {
  ucid: string
  name: string
  side: 'Blue' | 'Red' | 'Neutral'
  aircraft: string | null
}

export interface PilotPoints {
  name: string
  points: number
  side: string
}

export interface CaptureCount {
  name: string
  count: number
}

export interface AircraftUsage {
  vehicle: string
  sorties: number
  hours: number
}

/** How a sortie ended. "killed" = shot down, "lost" = died with no shooter
 *  (crash, collision), "no_landing" = despawned, disconnected or still up at
 *  round end. */
export type SortieOutcome = 'landed' | 'killed' | 'lost' | 'no_landing'

export interface PilotSortie {
  round_id: number
  aircraft: string
  takeoff: string
  land: string | null
  /** Takeoff to landing, or to death when the pilot never landed. */
  duration_secs: number
  landed: boolean
  // Per-sortie stats. Optional: an older bfdb serves only the fields above.
  sortie_id?: number
  outcome?: SortieOutcome
  air_kills?: number
  ground_kills?: number
  /** Shots fired at targets that died -- a miss on a survivor never reaches
   *  bfdb, so this is not a true accuracy figure. */
  shots?: number
  hits?: number
  deploys?: number
  /** Who shot them down, if they were (a pilot's name, else the unit type). */
  killed_by?: string | null
  killed_by_ucid?: string | null
}

export interface SortieKill {
  time: string
  victim_ucid: string | null
  victim_name: string | null
  victim_side: string
  target_type: string
  weapon: string | null
  air: boolean
}

export interface SortieWeapon {
  weapon: string
  shots: number
  hits: number
  kills: number
}

export interface SortieDeath {
  time: string
  killer_ucid: string | null
  killer_name: string | null
  killer_side: string | null
  killer_type: string | null
  weapon: string | null
  teamkill: boolean
}

export interface SortieDeployEvent {
  time: string
  deployable: string
  method: string | null
}

/** One sortie with everything that happened on it (GET /pilot/:ucid/sortie/:id). */
export interface SortieDetail {
  round_id: number
  sortie_id: number
  aircraft: string
  takeoff: string
  land: string | null
  duration_secs: number
  landed: boolean
  outcome: SortieOutcome
  air_kills: number
  ground_kills: number
  shots: number
  hits: number
  kills: SortieKill[]
  weapons: SortieWeapon[]
  death: SortieDeath | null
  deploys: SortieDeployEvent[]
}

export interface TheaterBreakdown {
  round_id: number
  scenario: string
  air_kills: number
  ground_kills: number
  captures: number
  repairs: number
  supply_transfers: number
  troops: number
  farps: number
  deploys: number
  actions: number
  deaths: number
  hours: number
}

export interface PilotKill {
  round_id: number
  time: string
  victim_ucid: string | null
  victim_side: string
  target_type: string | null
  weapon: string | null
  killer_airframe: string | null
}

export interface PilotDeploy {
  round_id: number
  time: string
  deployable: string
  aircraft: string | null
  method: string | null  // "AirDrop" | "ManualUnpack" | null (unknown / non-physical-cargo deploy)
}

export interface PilotName {
  ucid: string
  name: string
}

export interface SrsRadio {
  freq:       number  // Hz
  modulation: number  // 0=AM, 1=FM, 2=intercom, 3=disabled
  name:       string
  secFreq:    number
}

export interface SrsClient {
  ClientGuid: string
  Name:       string
  Coalition:  number  // 0=spectator, 1=red, 2=blue
  RadioInfo:  {
    radios:        SrsRadio[]
    inAircraft:    boolean
    intercomHotMic: boolean
  } | null
}

export interface SrsStatus {
  version: string | null
  clients: SrsClient[]
}

export interface PerfRow {
  name:  string
  unit:  string
  n:     number
  mean:  number
  p50:   number
  p90:   number
  p99:   number
  p999:  number
}

export interface PerfData {
  available:       boolean
  time?:           string
  engine?:         PerfRow[]
  api?:            PerfRow[]
  logistics_items?: number
}

export interface BanRecord {
  ucid:      string
  name:      string
  banned_at: string | null
  until:     string | null
  reason:    string
  source:    'web' | 'engine'
}

export interface BotStatus {
  configured: boolean
  name:       string | null
  status:     string | null  // e.g. "running" | "stopped" | "paused", per DCSServerBot
}

export interface BotActionResult {
  message: string
  status:  string
}

// ── Bot console (bfdb /api/admin/ops/console/* → the FowlEngine plugin's
//    console.py → DCSServerBot's own @action functions) ────────────────────

export type BotRole = 'ops' | 'moderation' | 'admin'

/** One parameter of an action, read off the bot's own function signature. */
export interface BotParam {
  name: string
  required: boolean
  default?: unknown
  /** The Python annotation as text ("str", "bool", "int | str", ...). */
  type?: string
}

export interface BotActionInfo {
  name: string
  kind: 'read' | 'write'
  /** The dashboard role it needs. */
  role: BotRole
  /** The DCSServerBot plugin that provides it. */
  plugin: string
  /** Loaded on this bot. */
  available: boolean
  /** The signed-in caller holds the role. */
  allowed: boolean
  params: BotParam[]
}

export interface BotCatalog {
  available: boolean
  reason?: string | null
  bot_version: string | null
  roles: string[]
  actions: BotActionInfo[]
}

/** What any action answers: the bot's own message, and its data. */
export interface BotResult<D = Record<string, unknown>> {
  ok: boolean
  message: string
  data: D
}

export interface BotPlayer {
  name: string | null
  ucid: string | null
  id: number | null
  side: string | null
  slot: number | null
  sub_slot: number | null
  unit_type: string | null
  unit_callsign: string | null
  unit_name: string | null
  group_name: string | null
  active: boolean
  verified: boolean
  watchlist: boolean
  banned: boolean
  muted: boolean
  vip: boolean
  /** The linked Discord member's display name. */
  discord: string | null
}

export interface BotMission {
  name: string | null
  map: string | null
  filename: string | null
  date: string | null
  start_time: number | null
  /** Seconds since the mission started. */
  mission_time: number | null
  real_time: number | null
}

export interface BotServer {
  name: string
  display_name: string | null
  /** DCSServerBot's Status name: RUNNING, PAUSED, STOPPED, SHUTDOWN, LOADING, ... */
  status: string | null
  node: string | null
  instance: string | null
  maintenance: boolean
  is_remote: boolean
  managed_by: unknown
  max_players: number | null
  password: boolean
  port: number | null
  restart_time: string | null
  mission: BotMission | null
  players: BotPlayer[]
}

export interface BotInstance {
  name: string | null
  server: string | null
  dcs_port: number | null
  webgui_port: number | null
}

export interface BotNode {
  name: string
  online: boolean
  master?: boolean
  dcs_version?: string | null
  dcs_branch?: string | null
  bot_version?: string | null
  is_remote?: boolean
  instances?: BotInstance[]
}

export interface BotFleet {
  generated: string
  nodes: BotNode[]
  servers: BotServer[]
}

/** One of the bot's config files the Settings tab may edit. */
export interface BotConfigFile {
  /** Relative to the bot's config dir: main.yaml, plugins/scheduler.yaml, ... */
  path: string
  kind: 'main' | 'nodes' | 'servers' | 'presets' | 'plugin' | 'service' | string
  size: number
  mtime: number
  /** services/<name>.yaml.disabled: the service is off. */
  disabled: boolean
  /** The bot has a schema for it, and checks every save against it. */
  schema: boolean
  /** When a save takes effect: the plugin reloads now, at the next mission launch, or at a bot restart. */
  applies: 'reload' | 'launch' | 'restart'
}

export interface BotConfigDoc {
  path: string
  kind: string
  /** sha256 of the file as read: a save sends it back, and is refused if the file moved since. */
  revision: string
  /** The file as text, secrets replaced by `secret_mask`. */
  yaml: string
  /** The same, parsed; null when the file doesn't parse (`parse_error`). */
  doc: unknown
  masked: number
  secret_mask?: string
  parse_error?: string
  schema: boolean
  applies: 'reload' | 'launch' | 'restart'
}

export interface BotConfigSaved {
  ok: boolean
  changed: boolean
  revision: string
  backup?: string
  applies: 'reload' | 'launch' | 'restart'
  /** For a plugin: whether the bot reloaded it (null: this bot can't; it applies at a restart). */
  reloaded?: boolean | null
}

/** One action's row on the Access tab. */
export interface BotAccessRow {
  name: string
  kind: 'read' | 'write'
  plugin: string
  default: BotRole
  role: BotRole
  /** Stays with full admins (whole nodes, servers added or deleted, ...). */
  locked: boolean
}

/** What console/server adds to a fleet row: weather, extensions, schedule. */
export interface BotServerOverview {
  name: string
  weather: Record<string, unknown> | null
  clouds: Record<string, unknown> | null
  /** Live visibility (m) from the running mission, when it answered. */
  visibility: number | null
  fog: Record<string, unknown> | null
  /** The server's extensions as the bot renders them (SRS, Tacview, ...). */
  extensions: { name?: string; value?: string; [k: string]: unknown }[]
  /** scheduler.yaml's `schedule` for this server, e.g. {"00-24": "YYYYYYY"}. */
  schedule: Record<string, string> | null
  restart: unknown
  /** DCS's export switches from serverSettings.lua and the preset they match. */
  exports?: BotExports
}

export type BotExportPreset = 'competitive' | 'open' | 'locked'
export interface BotExports {
  preset: BotExportPreset | 'custom'
  values: { allow_ownship_export: boolean; allow_object_export: boolean; allow_sensor_export: boolean }
}

/** A row of the bot's `audit` table (its columns vary by bot version). */
export type BotAuditRow = Record<string, unknown> & { time?: string; event?: string }

// ── OPS page (bfdb /api/admin/ops/* → the FowlEngine bot plugin's OPS API) ──

/** A binary waiting in a staging dir (`<name>.pending` + its sidecar). */
export interface OpsPending {
  path: string
  size: number
  sha256: string | null
  uploader?: string
  utc?: string
  /** "autoupdate" | "rollback" | absent for a Discord drag-and-drop upload */
  source?: string
  tag?: string
  git?: string
  notes?: string
  rollback?: boolean
}

export interface OpsServer {
  name: string
  status: string
  node: string | null
  remote: boolean
  kind: string
  players: number | null
  restart_time: string | null
  mission?: string | null
  map?: string | null
  dll_name?: string
  dll_path?: string
  staging_dir?: string
  has_bfbinaries?: boolean
  dll_sha256?: string | null
  dll_mtime?: number | null
  pending?: OpsPending | null
  loaded_build?: { name?: string; version?: string; git?: string; built?: string; seen_at?: number }
  backups?: string[]
  error?: string
}

export interface OpsProbation {
  server: string | null
  dll: string
  tag: string | null
  source: string
  loaded: boolean
  running_secs: number
  crashes: number
  passes_in_secs: number | null
}

export type OpsApplyPolicy = 'next_restart' | 'when_idle' | 'immediately'

export interface OpsUpdateConfig {
  enabled: boolean
  source: 'github' | 'folder'
  repo: string | null
  folder: string | null
  has_token: boolean
  tag_prefix: string
  channel: 'stable' | 'beta'
  check_minutes: number
  files: string[]
  apply: OpsApplyPolicy
  bfdb_apply: OpsApplyPolicy
  idle_minutes: number
  apply_window: string | null
  probation_minutes: number
  load_timeout_minutes: number
  rollback_on_crash: boolean
  bot_plugin: boolean
  /** campaign packs (cfg + mission) are staged and applied -- fowlengine.yaml only */
  campaigns?: boolean
  paused: boolean
}

export interface OpsRelease {
  tag: string
  git: string | null
  built: string | null
  channel: string
  notes: string
  html_url?: string
  files: Record<string, { sha256: string; size: number; git: string | null; built: string | null }>
}

export interface OpsHistoryEntry { ts: string; event: string; detail: string; tag?: string | null; server?: string }

/** staged → (DCS start) → probation → applied; held waits for Apply / Keep. */
export type OpsCampaignStatus = 'staged' | 'held' | 'probation' | 'failed' | 'cancelled'

/** One DCS server's campaign pack state (autoupdate.py campaign_status). */
export interface OpsCampaignRow {
  server: string
  /** the pack keys that mean this server: bfdb instance id, then DCSServerBot instance name */
  keys: string[]
  key: string | null
  remote: boolean
  installed: { tag: string; at: string; files: Record<string, string>; cfg_name?: string; partial?: boolean } | null
  pack: {
    tag: string
    git: string | null
    built: string | null
    status: OpsCampaignStatus
    reason: string | null
    /** files edited on the server that the pack would overwrite */
    held: string[] | null
    decision: 'overwrite' | 'keep' | null
    apply_only: string[] | null
    staged_at: string
    cfg_name: string
    files: string[]
  } | null
  probation: { tag: string; running_secs: number; loaded: boolean; crashes: number; passes_in_secs: number | null } | null
  last_applied: { tag: string; at: string; result: 'passed' | 'failed'; reason?: string; backup?: string; files?: string[] } | null
  failed: string[]
  dismissed: string[]
  restore_pending: boolean
  last_error: string | null
  backups: string[]
}

export interface OpsCampaigns { enabled: boolean; servers: OpsCampaignRow[] }

export interface OpsUpdates {
  config: OpsUpdateConfig
  busy: string | null
  last_check: { ok: boolean; at: string; message?: string; error?: string; latest?: string | null; reason?: string } | null
  latest: OpsRelease | null
  installed: Record<string, { tag: string | null; git: string | null; sha256: string | null; at: string; source: string }>
  bad: string[]
  probation: OpsProbation[]
  idle_since: Record<string, string>
  campaigns?: OpsCampaigns
  history: OpsHistoryEntry[]
}

export interface OpsStatus {
  generated: string
  host: {
    hostname: string
    os: string
    python: string
    boot_time?: string
    uptime_secs?: number
    cpu_percent?: number
    memory?: { total: number; available: number; percent: number }
    disk?: { path: string; total: number; free: number }
    service: {
      name: string
      installed: boolean
      state?: string
      start_type?: string
      account?: string
      restart_on_failure?: boolean
      this_process_is_service: boolean
    }
    auto_reboot_on_bsod: boolean | null
    reboot_pending: boolean
    unexpected_shutdowns: { date?: string; id?: string; kind?: string; source?: string }[]
  }
  bot: { pid: number; plugin_started_at: string; dcsserverbot_version: string | null; node: string | null; cwd: string }
  bfdb: {
    managed: boolean
    exe?: string
    home?: string
    running?: boolean
    pid?: number | null
    healthy?: boolean | null
    started_at?: number | null
    uptime_secs?: number | null
    relaunches?: number
    last_exit_code?: number | null
    failing_checks?: number
    resolver_listening?: boolean
    resolver_owned?: boolean
    last_swap?: string | null
    probation?: { tag: string | null; source: string; swapped_at: number; healthy_at: number | null; db_snapshot: string | null } | null
    exe_sha256?: string | null
    pending?: OpsPending | null
  }
  bfdb_build: { version?: string; git?: string; built?: string } | null
  servers: OpsServer[]
  bftools: { path: string; sha256: string | null; pending: OpsPending | null } | null
  updates: OpsUpdates | null
  issues?: OpsIssuesSummary | null
  backups: { bfdb_exe: { name: string; size: number; mtime: number }[]; db_snapshots: { name: string; mtime: number }[] } | null
}

export interface OpsResult { ok: boolean; message?: string; error?: string }

export interface OpsConfigDoc { path: string; yaml: string; mtime: number; masked: number; mask: string; backups: string[] }

export type OpsLogName = 'bot' | 'service' | 'bfdb' | 'bfdb_boot' | 'netidx'

export type OpsIssueStatus = 'new' | 'open' | 'acknowledged' | 'ignored' | 'fixed' | 'regressed' | 'quiet'

/** One distinct problem the bot's log analyzer found (many log lines, one fingerprint). */
export interface OpsIssue {
  id: string
  source: string
  kind: string
  level: 'CRASH' | 'PANIC' | 'ERROR' | 'WARN'
  signature: string
  first_seen: string
  last_seen: string
  count: number
  status: OpsIssueStatus
  samples: { at: string; source: string; context: string[]; text: string }[]
  builds: string[]
  sources: string[]
  note?: string
  github_url?: string
}

export interface OpsIssuesSummary {
  enabled: boolean
  last_scan: string | null
  open: number
  new: number
  errors: number
  github: boolean
  sources: { source: string; path: string; exists: boolean }[]
}

export interface OpsArchiveIndex {
  root: string | null
  keep_days: number
  sources: { source: string; days: { date: string; size: number; compressed: boolean }[] }[]
}

export interface PerfTimelinePoint {
  time:            string
  frame:           { mean: number; p99: number }
  timed_events:    { mean: number; p99: number }
  slow_timed:      { mean: number; p99: number }
  dcs_events:      { mean: number; p99: number }
  spawn:           { mean: number; p99: number }
  despawn:         { mean: number; p99: number }
  logistics:       { mean: number; p99: number }
  logistics_deliver: { mean: number; p99: number }
  frontline:       { mean: number; p99: number }
  unit_positions:  { mean: number; p99: number }
  ewr_tracks:      { mean: number; p99: number }
  snapshot:        { mean: number; p99: number }
}

export interface PerfSession {
  time:    string
  metrics: PerfRow[]
}

export interface PerfHistory {
  timeline: PerfTimelinePoint[]
  sessions: PerfSession[]
}

const BASE = `${API_ROOT}/api`

/**
 * How requests reach the backend. Normally `fetch` against bfdb; Fowl Engine
 * Manager (the desktop app, src/manager) swaps in its own so the same pages
 * -- the OPS page -- talk to the local bot over Tauri IPC instead. `path` is
 * relative to /api, with the instance already applied.
 */
export type Transport = (method: 'GET' | 'POST', path: string, body?: unknown) => Promise<Response>

let transport: Transport | null = null

export function setTransport(t: Transport | null): void {
  transport = t
}

function send(method: 'GET' | 'POST', path: string, body?: unknown): Promise<Response> {
  const p = withInstance(path)
  if (transport) return transport(method, p, body)
  // Admin operations are proxied by bfdb to the bot, which may take minutes
  // (an update, a restart); everything else gets the ordinary deadline.
  const signal = deadline(path.startsWith('/admin/') ? LONG_TIMEOUT_MS : REQUEST_TIMEOUT_MS)
  if (method === 'GET') return fetchWithSnapshot(`${BASE}${p}`, `/api${p}`, { credentials: 'include', signal }, snapshot)
  return fetch(`${BASE}${p}`, {
    method: 'POST',
    credentials: 'include',
    headers: { 'content-type': 'application/json' },
    body: JSON.stringify(body),
    signal,
  })
}

/** POST a file as the raw body to the bot console (mission, music). */
async function uploadFile(what: 'mission' | 'music', query: string, file: Blob): Promise<BotResult> {
  if (transport) throw new Error('Uploads work from the web dashboard, not the Manager')
  const res = await fetch(`${BASE}${withInstance(`/admin/ops/console/${what}?${query}`)}`, {
    method: 'POST',
    credentials: 'include',
    headers: { 'content-type': 'application/octet-stream' },
    body: file,
    signal: deadline(LONG_TIMEOUT_MS),
  })
  if (!res.ok) throw new Error(await errorMessage(res))
  return res.json()
}

async function get<T>(path: string): Promise<T> {
  const res = await send('GET', path)
  if (!res.ok) throw new Error(await errorMessage(res))
  return res.json()
}

async function post<T>(path: string, body: unknown): Promise<T> {
  const res = await send('POST', path, body)
  if (!res.ok) throw new Error(await errorMessage(res))
  return res.json()
}

/** One entry in the player's live F10 menu, mirrored out of the engine.
 *  `path` is both its address and its position in the tree -- a child's path
 *  is its parent's path plus one segment. */
export interface CockpitMenuItem {
  path: string[]
  name: string
  /** true = clickable command, false = submenu. */
  command: boolean
  order: number
}

export interface CockpitNearby {
  name: string
  owner: 'blue' | 'red' | 'neutral'
  distance_m: number
  bearing_deg: number
}

export interface CockpitSlot {
  unit_name: string
  airframe: string
  in_air: boolean
  lat: number
  lon: number
  alt_ft: number
  heading_deg: number
  speed_kts: number
  home_objective: string | null
  at_objective: string | null
  nearest: CockpitNearby | null
  takeoff_ok_in_secs: number | null
}

export interface CockpitContext {
  ucid: string
  name: string
  side: 'blue' | 'red' | 'neutral'
  points: number
  lives: [string, number][]
  crates: number
  /** null in spectators or a non-flying slot. */
  slot: CockpitSlot | null
}

/** An instance's most recently finished round and who won it. */
export interface LastRound {
  id: number
  number: number | null
  scenario: string
  start: string
  end: string
  /** "Blue", "Red", or null: a draw, or a reset that named no winner. */
  winner: string | null
  /** The sides as the war diary names them. */
  winner_name: string | null
  loser_name: string | null
}

/** What to call a round: its number on its server (see `numberRounds`). */
export const roundNo = (r: { id: number; number?: number | null }) => r.number ?? r.id

/** A round's title: the name an admin gave it, else its scenario, else "Round N". */
export const roundTitle = (r: { id: number; number?: number | null; name?: string | null; scenario?: string }) =>
  r.name || r.scenario || `Round ${roundNo(r)}`

/**
 * Fill in `number` where bfdb did not send it -- a bfdb from before v2.7,
 * which a server keeps running until its auto-update applies the new one.
 * Same rule as bfdb's `round_numbers`: 1, 2, 3 per server in start order.
 * Without this an older bfdb's rounds read as their database ids (0, then
 * 108000656).
 */
export function numberRounds<T extends { id: number; number?: number | null; instance?: string; start: string }>(rounds: T[]): T[] {
  if (rounds.every(r => r.number != null)) return rounds
  const byServer = new Map<string, T[]>()
  for (const r of rounds) {
    const k = r.instance ?? ''
    byServer.set(k, [...(byServer.get(k) ?? []), r])
  }
  const n = new Map<number, number>()
  for (const list of byServer.values()) {
    [...list].sort((a, b) => a.start.localeCompare(b.start)).forEach((r, i) => n.set(r.id, i + 1))
  }
  return rounds.map(r => (r.number != null ? r : { ...r, number: n.get(r.id) ?? null }))
}

/** One DCS server instance this bfdb fronts. */
export interface ServerInstance {
  id: string
  label: string
  default: boolean
  /** false for a stats-only instance with no live engine to query. */
  live: boolean
  /** The mission currently publishing, or null when the server is down. */
  sortie: string | null
  active_round: { id: number; number?: number | null; scenario: string; start: string } | null
  /** The most recently finished round, for the "round over" notification. */
  last_round?: LastRound | null
  /** This server's own names for its sides; null where it has none, and
   *  the campaign-wide labels apply. */
  blue_label?: string | null
  red_label?: string | null
  dcs_server_name: string | null
  /** The campaign's look by theme id ("desert", "curtain"), from
   *  bfdb's instance config; null where unset (lib/elsewhere lookProfile). */
  theme?: string | null
  /** The campaign's own name for its masthead; null where unset. */
  brand_name?: string | null
  /** Its masthead art, a site path or http(s) URL; null is the theme's own. */
  art?: string | null
  /** false = a test/staging server. Only ever returned to an admin: it is
   *  filtered out of /api/instances for everyone else, and its rounds are
   *  excluded from the all-time leaderboard and pilot profiles. */
  public: boolean
}

export interface InstanceList {
  default: string
  instances: ServerInstance[]
}


/**
 * A day of the war, as written by `bfdb/src/news.rs`.
 *
 * `angle` and `facts` are the structured claim behind the prose — kept so the
 * renderer can change (a model could write these sentences later) without the
 * client needing to know.
 */
export interface NewsItem {
  angle: string
  subject: string
  /** 0-100. The server has already ordered by this; it drives emphasis only. */
  weight: number
  /** The numbers behind the claim -- the same ones the writer was given. */
  vars?: Record<string, string>
  /** Fallback sentence from the template bank, shown when `body` is empty. */
  text: string
}

/** Losses in one category, split by who lost them. */
export interface LossTally {
  blue: number
  red: number
}

export interface NewsFacts {
  blue_captures: number
  red_captures: number
  objectives_traded: number
  air_kills: number
  ground_kills: number
  blue_held: number
  red_held: number
  neutral_held: number
  changed_hands: string[]
  /** 1-based day of the campaign. */
  campaign_day?: number
  /** Today's losses, category -> per-side count. Categories match the kill feed's. */
  losses?: Record<string, LossTally>
  /** The same accumulated since the campaign opened. */
  losses_total?: Record<string, LossTally>
  blue_airbases?: number
  red_airbases?: number
  /** Mean logistics health per side, 0-100. */
  blue_logi?: number
  red_logi?: number
  /**
   * The DCS terrain the campaign is fought on ("Syria", "Caucasus"), worked
   * out server-side from where the objectives actually are.
   */
  theatre?: string
  /** The countries whose territory is in play, busiest first. */
  territory?: string[]
  /** Objectives held tonight, keyed by the country they stand in. */
  held_by_country?: Record<string, LossTally>
  /** Today's captures, keyed by the country they happened in. */
  fighting_in?: Record<string, number>
}

/**
 * What the two sides are called in this campaign's dispatches. Stored on each
 * day rather than looked up, so an old dispatch keeps reading the way it was
 * filed after someone renames a faction.
 */
export interface NewsFactions {
  blue: string
  red: string
  blue_adj: string
  red_adj: string
  /**
   * The countries whose ground the side started the campaign holding. One
   * entry for a national army, several when the side is a coalition.
   */
  blue_members?: string[]
  red_members?: string[]
}

export interface NewsDay {
  /** YYYY-MM-DD, UTC. */
  day: string
  generated: string
  round: number
  headline: string
  /**
   * The written dispatch, one entry per paragraph. Empty when bfdb has no
   * writer configured, in which case fall back to the per-item sentences.
   */
  body?: string[]
  /** Model id that wrote `body`, or `templates`. */
  written_by?: string
  items: NewsItem[]
  facts: NewsFacts
  factions?: NewsFactions
  /** False while the day is still running and the digest is being rebuilt. */
  final_: boolean
  /**
   * The picture filed with this dispatch, as a path under the API root
   * (`/api/news/image/<day>?instance=..&v=..`), or null when there is none.
   * The running day gets an early-edition picture a few hours in, redrawn
   * when the day is filed; only when bfdb has an image endpoint configured.
   */
  image?: string | null
  /**
   * Pictures are on and this day is still expected to get one -- or, for a
   * filed day still showing its early-edition picture, its final one.
   */
  image_pending?: boolean
  /** `image` is the running day's early-edition picture, redrawn once filed. */
  image_provisional?: boolean
}

export interface NewsArchive {
  days: NewsDay[]
  /** Whether bfdb draws pictures for dispatches at all. */
  images?: boolean
}

/** One DCS weapon (a missile, bomb, rocket or torpedo), from the Lua datamine. */
export interface DbWeapon {
  display_name: string
  short_name: string
  kind: 'missile' | 'bomb' | 'rocket' | 'torpedo'
  /** `weapons.<cat>.<type>`: what getAmmo reports. */
  resource: string
  origin: string
  head_type?: number
  range_max_m?: number
  /** Some pylon store carries it (the rest are AI- or ground-only). */
  on_stores: boolean
}

/** A pylon store (CLSID): a rack, pod, tank or single weapon. */
export interface DbStore {
  display_name: string
  kind: string
  count: number
  weight_kg: number
  /** Weapon types it carries, keys of `WeaponDb.weapons`. */
  weapons: string[]
  linked_by: string
  origin: string
}

export interface DbAircraft {
  display_name: string
  kind: 'plane' | 'helicopter'
  /** Has a player cockpit. */
  player: boolean
  origin: string
  /** Store CLSIDs its pylons take. */
  stores: string[]
}

/** `/api/weapondb`: data/weapondb-baseline.json, the same for every instance. */
export interface WeaponDb {
  source: { repo: string; commit: string; dcs_version: string; committed: string; release?: string; built: string }
  weapons: Record<string, DbWeapon>
  stores: Record<string, DbStore>
  aircraft: Record<string, DbAircraft>
}

/** `/api/era`: the instance's era rules, resolved with the engine's own matching. */
export interface EraView {
  era: null | {
    current: string
    /** No aircraft list: every airframe may fly. */
    all_aircraft: boolean
    aircraft: string[]
    /** The config's ban entries as written (`=TYPE` exact, else substring). */
    entries: string[]
    banned_weapon_land_secs: number
    /** Weapon type -> the entry that bans it. */
    banned: Record<string, string>
  }
  error?: string
}

export const api = {
  /** The DCS servers this bfdb fronts. Never instance-scoped itself. */
  instances: async (): Promise<InstanceList> => {
    const res = await fetchWithSnapshot(`${BASE}/instances`, '/api/instances', { credentials: 'include', signal: deadline() }, snapshot)
    if (!res.ok) throw new Error(await errorMessage(res))
    return res.json()
  },
  gciTranscript: () => get<GciCall[]>('/gci/transcript'),
  /** The players' changelog, a wiki page (see @shared/web/changelog). Not instance-scoped. */
  changelog: () => get<{ content: string; updated_at: string }>(`/wiki/pages/${CHANGELOG_SLUG}`),
  /** Round history for the selected instance, or every instance's when
   *  `all` is set (each row carries its own `instance` id either way). */
  rounds: (all = false) => get<Round[]>(all ? '/rounds?instance=all' : '/rounds').then(numberRounds),
  roundSummary: (id: number) => get<RoundSummary | null>(`/rounds/${id}/summary`),
  roundReport: (id: number) => get<RoundReport | null>(`/rounds/${id}/report`),
  leaderboard: () => get<Pilot[]>('/leaderboard'),
  /** One round's leaderboard (needs a bfdb that takes ?round=). */
  leaderboardRound: (round: number) => get<Pilot[]>(`/leaderboard?round=${round}`),
  /** The 50 pilots with the most XP. */
  xpTop: () => get<XpRow[]>('/progression/top'),
  allPilots: () => get<PilotName[]>('/pilots'),
  objectives: (roundId?: number) =>
    get<Objective[]>(roundId ? `/objectives?round=${roundId}` : '/objectives'),
  frontline: (roundId?: number) =>
    get<Frontlines | unknown>(roundId ? `/frontline?round=${roundId}` : '/frontline')
      // The engine-less / fresh-campaign response is `[]`, not the object
      // shape — normalize so callers can always read `.blue/.red/.mid`.
      .then((f): Frontlines =>
        f && !Array.isArray(f) ? (f as Frontlines) : { mid: [], blue: [], red: [] }),
  // Coalition-locked server-side: omit `side` to get your own coalition's
  // briefing; only admins may request a specific side.
  briefing: (side?: 'Blue' | 'Red') =>
    get<Briefing>(side ? `/briefing?side=${side}` : '/briefing'),
  // Same coalition lock as `briefing`: the engine builds the report for the
  // side the session resolves to, so the enemy's intel never reaches a browser.
  situation: (side?: 'Blue' | 'Red') =>
    get<SituationReport>(side ? `/situation?side=${side}` : '/situation'),
  // The Planner's flight plans, shared with the caller's coalition. Same
  // lock: `side` only counts for an admin with no in-game side of their own.
  plans: {
    list: (side?: 'Blue' | 'Red') => get<StoredPlan[]>(side ? `/plans?side=${side}` : '/plans'),
    /** Create (no `id`) or overwrite a plan the caller owns. */
    save: (body: { id?: string; plan: Plan }, side?: 'Blue' | 'Red') =>
      post<StoredPlan>(side ? `/plans?side=${side}` : '/plans', body),
    del: (id: string, side?: 'Blue' | 'Red') =>
      post<{ ok: boolean }>(side ? `/plans/delete?side=${side}` : '/plans/delete', { id }),
  },
  // The ATO: sorties with flight callsigns the voice GCI uses. Same coalition
  // lock as `plans`.
  ato: {
    list: (side?: 'Blue' | 'Red') => get<AtoList>(side ? `/ato?side=${side}` : '/ato'),
    /** Create (no `id`) or change a sortie the caller made. */
    save: (body: { id?: string; sortie: Sortie }, side?: 'Blue' | 'Red') =>
      post<StoredSortie>(side ? `/ato?side=${side}` : '/ato', body),
    del: (id: string, side?: 'Blue' | 'Red') =>
      post<{ ok: boolean }>(side ? `/ato/delete?side=${side}` : '/ato/delete', { id }),
    /** Take yourself out of a sortie. */
    leave: (id: string, side?: 'Blue' | 'Red') =>
      post<{ ok: boolean }>(side ? `/ato/leave?side=${side}` : '/ato/leave', { id }),
    /** Take the first free seat in an open flight. */
    claim: (id: string, side?: 'Blue' | 'Red') =>
      post<StoredSortie>(side ? `/ato/claim?side=${side}` : '/ato/claim', { id }),
    /** Say you are on your way to fly it: the package sees it on the ATO. */
    checkin: (id: string, side?: 'Blue' | 'Red') =>
      post<StoredSortie>(side ? `/ato/checkin?side=${side}` : '/ato/checkin', { id }),
    /** The flight's shared cartridge: attach or replace, fetch, remove. */
    dtc: {
      put: (body: { id: string; filename: string; text: string }, side?: 'Blue' | 'Red') =>
        post<StoredSortie>(side ? `/ato/dtc?side=${side}` : '/ato/dtc', body),
      get: (id: string, side?: 'Blue' | 'Red') =>
        get<{ filename: string; text: string }>(`/ato/dtc/${encodeURIComponent(id)}${side ? `?side=${side}` : ''}`),
      del: (id: string, side?: 'Blue' | 'Red') =>
        post<StoredSortie>(side ? `/ato/dtc/delete?side=${side}` : '/ato/dtc/delete', { id }),
    },
  },
  // Coalition-locked like `situation`; orders are checked again by the engine
  // against the side the caller's own pilot is on.
  /** Commander access: earned by rank, or granted by an admin. */
  command: {
    me: () => get<CommandMe>('/command/me'),
    picture: (side?: 'Blue' | 'Red') => get<CommandPicture>(side ? `/command?side=${side}` : '/command'),
    order: (o: CommandOrder, side?: 'Blue' | 'Red') =>
      post<CommandReply>(side ? `/command/order?side=${side}` : '/command/order', o),
    /** The side's combat log for the round, newest first; `before` pages back. */
    log: (side?: 'Blue' | 'Red', before?: number, limit = 200) => {
      const q = new URLSearchParams({ limit: String(limit) })
      if (side) q.set('side', side)
      if (before != null) q.set('before', String(before))
      return get<{ lines: CombatLogLine[] }>(`/command/log?${q}`)
    },
    roster: () => get<CommanderRoster>('/admin/commanders'),
    /** grant = null goes back to what the pilot's rank says. */
    setGrant: (ucid: string, grant: 'granted' | 'revoked' | null) =>
      post<{ ok: boolean; status: CommanderStatus | null }>('/admin/commanders', { ucid, grant }),
  },
  hq: {
    view: (side?: 'Blue' | 'Red') => get<HqView>(side ? `/hq?side=${side}` : '/hq'),
    command: (cmd: HqCommand, side?: 'Blue' | 'Red') =>
      post<HqReply>(side ? `/hq/command?side=${side}` : '/hq/command', cmd),
  },
  groundwar: {
    picture: (side?: 'Blue' | 'Red') =>
      get<GroundPicture>(side ? `/groundwar?side=${side}` : '/groundwar'),
    command: (cmd: GroundCommand) => post<GroundCommandReply>('/groundwar/command', cmd),
  },
  kills: (roundId?: number, limit = 50) =>
    get<Kill[]>(`/kills?limit=${limit}${roundId ? `&round=${roundId}` : ''}`),
  pilot: (ucid: string) => get<Pilot>(`/pilot/${ucid}`),
  pilotSorties: (ucid: string) => get<PilotSortie[]>(`/pilot/${ucid}/sorties`),
  pilotSortie: (ucid: string, sortieId: number) => get<SortieDetail>(`/pilot/${ucid}/sortie/${sortieId}`),
  /** Flight replay (Tacview recordings): a pilot's recorded flights, newest
   *  first. Not instance-scoped -- one pilot flies on every server. */
  pilotReplays: (ucid: string) => get<import('./replay/data').FlightRow[]>(`/replay/pilot/${ucid}?instance=all`),
  replayRecordings: () => get<import('./replay/data').RecSummary[]>('/replay/recordings'),
  replayStatus: () => get<import('./replay/data').ReplayStatus>('/replay/status'),
  pilotBreakdown: (ucid: string) => get<TheaterBreakdown[]>(`/pilot/${ucid}/breakdown`),
  pilotProgression: (ucid: string) => get<PilotProgression>(`/pilot/${ucid}/progression`),
  pilotCardUrl: (ucid: string) => `${BASE}/pilot/${ucid}/card.png`,
  /** Human GCI seat: speak `text` on the caller's side's GCI frequency. */
  gciTransmit: (text: string) => post<{ ok: boolean }>('/gci/transmit', { text }),
  squadrons: () => get<Squadron[]>('/squadrons'),
  squadron: (tag: string) => get<Squadron>(`/squadrons/${encodeURIComponent(tag)}`),
  createSquadron: (tag: string, name: string) => post<Squadron>('/squadrons', { tag, name }),
  joinSquadron: (tag: string) => post<{ ok: boolean }>(`/squadrons/${encodeURIComponent(tag)}/join`, {}),
  leaveSquadron: () => post<{ ok: boolean }>('/squadrons/leave', {}),
  kickFromSquadron: (ucid: string) => post<{ ok: boolean }>('/squadrons/kick', { ucid }),
  pilotKills: (ucid: string) => get<PilotKill[]>(`/pilot/${ucid}/kills`),
  pilotDeploys: (ucid: string) => get<PilotDeploy[]>(`/pilot/${ucid}/deploys`),
  stats: () => get<Stats>('/stats'),
  /** Each side's airframes by type and losses this round (`ai_air_stock`). */
  oob: (round?: number) => get<OrderOfBattle>('/oob' + (round != null ? '?round=' + round : '')),
  /** Build identity of the bfdb serving this dashboard. Not instance-scoped. */
  version: () => get<BuildInfo>('/version'),
  /** Probes the engine, so it is slower than most calls -- poll it, do not
   *  put it on a hot path. */
  health: () => get<Health>('/health'),
  /** Warehouse + supply lines for one objective (id or exact name). Hits the
   *  engine, so it is slower than the cached list routes. */
  warehouse: (objective: string) =>
    get<Warehouse>('/warehouse?objective=' + encodeURIComponent(objective)),
  /** Capture timeline for a round (default: the active one), newest first. */
  captureEvents: (round?: number, limit = 200) =>
    get<CaptureEvent[]>(
      '/capture-events?limit=' + limit + (round != null ? '&round=' + round : ''),
    ),
  online: () => get<OnlinePilot[]>('/online'),
  points: () => get<PilotPoints[]>('/points'),
  captures: () => get<CaptureCount[]>('/captures'),
  aircraftUsage: () => get<AircraftUsage[]>('/aircraft-usage'),
  /** cfg range overrides that disagree with the harvested DCS unit db. */
  unitdbStale: () => get<StaleOverride[]>('/unitdb/stale-overrides'),
  /** Every DCS weapon, store and aircraft (the datamine build). Same for all instances. */
  weapondb: () => get<WeaponDb>('/weapondb'),
  /** This instance's era: which weapons it bans. */
  era: () => get<EraView>('/era'),
  srs:   () => get<SrsStatus>('/srs'),
  /** Daily war dispatches, newest first. Public and not side-scoped. */
  news:  (limit = 30) => get<NewsArchive>(`/news?limit=${limit}`),
  units: () => get<MapUnit[]>('/units'),
  trails: () => get<TrailPoint[]>('/trails'),
  auth: {
    me:           () => get<{ user: AuthUser | null }>('/auth/me').then(r => r.user),
    // POST: bfdb no longer ends a session on a GET, which any <img> on any
    // site could fire.
    logout:       () => fetch(`${BASE}/auth/logout`, { method: 'POST', credentials: 'include', signal: deadline() }),
    loginUrl:     () => `${BASE}/auth/login?return_to=${encodeURIComponent(window.location.origin + '/')}`,
    // No local username/password helper on purpose: Discord is the only sign-in
    // a person gets. bfdb's /api/auth/local-login stays, but as a machine
    // credential for DCSServerBot -- the dashboard must not offer it.
  },
  admin: {
    sessions:    () => get<AdminSession[]>('/admin/sessions'),
    reset:       () => post<{ ok: boolean }>('/admin/reset', {}),
    /** Give every player all their lives back (proxies bflib's reset-lives-all
     *  RPC, so it needs a live engine connection). */
    resetLivesAll: () => post<{ ok: boolean; message: string }>('/admin/reset-lives-all', {}),
    /** Run an `-admin` chat command on the selected server without being in
     *  the game (bfdb /api/admin/command; lib/adminCommands has the forms).
     *  Its replies, one per line; `ok` is false when the engine refused. */
    command: (command: string) => post<{ ok: boolean; lines: string[] }>('/admin/command', { command }),
    perf:        () => get<PerfData>('/admin/perf'),
    perfHistory: () => get<PerfHistory>('/admin/perf-history'),
    banned:      () => get<BanRecord[]>('/admin/banned'),
    engineErrors: () => get<string[]>('/admin/engine-errors'),
    ban:         (ucid: string, name: string, reason = '', until?: string) =>
                   post<{ ok: boolean }>('/admin/ban', { ucid, name, reason, until: until ?? null }),
    unban:       (ucid: string) => post<{ ok: boolean }>('/admin/unban', { ucid }),
    botStatus:          () => get<BotStatus>('/admin/bot/status'),
    botStart:           () => post<BotActionResult>('/admin/bot/start', {}),
    botStop:            () => post<BotActionResult>('/admin/bot/stop', {}),
    botRestart:         () => post<BotActionResult>('/admin/bot/restart', {}),
    botMissionRestart:  () => post<BotActionResult>('/admin/bot/mission/restart', {}),
    botMissionPause:    () => post<BotActionResult>('/admin/bot/mission/pause', {}),
    botMissionUnpause:  () => post<BotActionResult>('/admin/bot/mission/unpause', {}),
    cfg:         () => get<Record<string, unknown>>('/admin/cfg'),
    cfgSchema:   () => get<JsonSchema>('/admin/cfg/schema'),
    cfgSave:     (cfg: Record<string, unknown>) => post<{ ok: boolean }>('/admin/cfg', { cfg }),
    /** The frequency sheet: gci.json's frequencies and the live ATC plan. */
    freqs:       () => get<import('./freqs/model').FreqsInfo>('/admin/freqs'),
    freqsGciSave: (gci: Record<string, unknown>) => post<{ ok: boolean }>('/admin/freqs/gci', { gci }),
    /** New treasury prices: in force at once, and saved to the config. */
    pricesSave:  (prices: PricesCfg) => post<PricesSaveReply>('/admin/prices', { prices }),
    /** Name a round (null or blank goes back to its scenario). */
    renameRound: (id: number, name: string | null) =>
                   post<{ ok: boolean; name: string | null }>(`/admin/rounds/${id}/rename`, { name }),
    /** Delete a finished round and everything in it; pilots' totals lose its share. */
    deleteRound: (id: number) => post<{ ok: boolean }>(`/admin/rounds/${id}/delete`, {}),
    /** Merge round `id` into round `into`; answers with the surviving round's id
     *  (`into`, unless `id` is the live round). */
    mergeRound:  (id: number, into: number) =>
                   post<{ ok: boolean; id: number }>(`/admin/rounds/${id}/merge`, { into }),
  },
  /** The OPS page: server box, processes, engine updates, bot config. bfdb
   *  forwards these to the DCSServerBot plugin, which owns all of it. */
  ops: {
    status:      () => get<OpsStatus>('/admin/ops/status'),
    bfdbRestart: () => post<OpsResult>('/admin/ops/bfdb/restart', {}),
    botRestart:  () => post<OpsResult>('/admin/ops/bot/restart', {}),
    check:       () => post<OpsResult>('/admin/ops/update/check', {}),
    settings:    (changes: Partial<OpsUpdateConfig>) => post<OpsResult>('/admin/ops/update/settings', { changes }),
    resetSettings: () => post<OpsResult>('/admin/ops/update/settings', { reset: true }),
    apply:       (target: 'bfdb' | 'dll' | 'bftools', server?: string) =>
                   post<OpsResult>('/admin/ops/update/apply', { target, server }),
    rollback:    (target: 'bfdb' | 'dll', server?: string) =>
                   post<OpsResult>('/admin/ops/update/rollback', { target, server }),
    unmark:      (tag: string) => post<OpsResult>('/admin/ops/update/unmark', { tag }),
    /** A held campaign pack: overwrite the server's edited copy at its next start (backup kept)... */
    campaignApply: (server: string) => post<OpsResult>('/admin/ops/campaign/apply', { server }),
    /** ...or keep the server's cfg (its other missions still go in) and dismiss the pack. */
    campaignKeep:  (server: string) => post<OpsResult>('/admin/ops/campaign/keep', { server }),
    cancelStaged: (name: string, server?: string) => post<OpsResult>('/admin/ops/stage/cancel', { name, server }),
    config:      () => get<OpsConfigDoc>('/admin/ops/config'),
    saveConfig:  (yaml: string, baseMtime: number, restartBfdb: boolean) =>
                   post<OpsResult & { mtime?: number }>('/admin/ops/config', { yaml, base_mtime: baseMtime, restart_bfdb: restartBfdb }),
    logs:        (which: OpsLogName, lines = 300) =>
                   get<{ which: string; path: string | null; lines: string[]; missing?: boolean }>(`/admin/ops/logs?which=${which}&lines=${lines}`),
    issues:      (closed = false) =>
                   get<{ summary: OpsIssuesSummary; issues: OpsIssue[] }>(`/admin/ops/issues?closed=${closed ? 1 : 0}`),
    issuesScan:  () => post<OpsResult>('/admin/ops/issues/scan', {}),
    issueStatus: (id: string, status: 'open' | 'acknowledged' | 'ignored' | 'fixed', note?: string) =>
                   post<OpsResult>('/admin/ops/issues/status', { id, status, note }),
    issuesStatusMany: (ids: string[], status: 'open' | 'acknowledged' | 'ignored' | 'fixed') =>
                   post<OpsResult>('/admin/ops/issues/status', { ids, status }),
    issuesClear: (which: 'closed' | 'all') => post<OpsResult>('/admin/ops/issues/clear', { which }),
    /** Delete these issues outright (they come back as new if they happen again). */
    issuesForget: (ids: string[]) => post<OpsResult>('/admin/ops/issues/clear', { ids }),
    /** The Markdown report -- the same text bfdb serves at /api/logs/issues. */
    issuesReport: async (closed = false): Promise<string> => {
      const res = await send('GET', `/admin/ops/issues/report?closed=${closed ? 1 : 0}`)
      if (!res.ok) throw new Error(await errorMessage(res))
      return res.text()
    },
    archive:     () => get<OpsArchiveIndex>('/admin/ops/archive'),
    archiveRead: (source: string, date: string, lines = 1000, grep = '') =>
                   get<{ source: string; date: string; lines: string[] }>(
                     `/admin/ops/archive/read?source=${encodeURIComponent(source)}&date=${date}&lines=${lines}&grep=${encodeURIComponent(grep)}`),
  },
  /** The bot console: DCSServerBot's own actions, through bfdb and the
   *  FowlEngine plugin (console.py). bfdb names the caller and its roles;
   *  the plugin checks each action against them, and the bot audits it. */
  bot: {
    catalog: () => get<BotCatalog>('/admin/ops/console/catalog'),
    read:    <D = Record<string, unknown>>(name: string, params: Record<string, unknown> = {}) =>
               post<BotResult<D>>(`/admin/ops/console/read/${name}`, { params }),
    act:     <D = Record<string, unknown>>(name: string, params: Record<string, unknown> = {}) =>
               post<BotResult<D>>(`/admin/ops/console/act/${name}`, { params }),
    fleet:   () => get<BotFleet>('/admin/ops/console/fleet'),
    /** Whether files (mission and music uploads and downloads, screenshots)
     *  can move here. Not in Fowl Engine Manager: its channel to the bot
     *  carries text, so those stay on the web dashboard. */
    files: (): boolean => !transport,
    audit:   (q = '', limit = 200, before?: string) =>
               get<{ rows: BotAuditRow[]; limit: number }>(
                 `/admin/ops/console/audit?limit=${limit}&q=${encodeURIComponent(q)}${before ? `&before=${encodeURIComponent(before)}` : ''}`),
    /** Where the browser downloads a mission file from (a plain link: the
     *  session cookie goes along). */
    missionUrl: (server: string, mission: number | string) =>
      `${BASE}${withInstance(`/admin/ops/console/mission?server=${encodeURIComponent(server)}&mission=${encodeURIComponent(String(mission))}`)}`,
    /** Upload a .miz into a server's missions folder, the file as the body. */
    uploadMission: (server: string, file: Blob, name: string,
                    opts: { force?: boolean; load?: boolean; autostart?: boolean } = {}): Promise<BotResult> =>
      uploadFile('mission', `server=${encodeURIComponent(server)}&name=${encodeURIComponent(name)}` +
        `&force=${!!opts.force}&load=${!!opts.load}&autostart=${!!opts.autostart}`, file),
    /** Upload a .mp3/.ogg into the music library (a folder of it). */
    uploadMusic: (file: Blob, name: string, folder = '', node = ''): Promise<BotResult> =>
      uploadFile('music', `name=${encodeURIComponent(name)}&folder=${encodeURIComponent(folder)}&node=${encodeURIComponent(node)}`, file),
    /** A screenshot screenshot_player took (`key` from its answer), as an <img> src. */
    screenshotUrl: (server: string, key: string) =>
      `${BASE}${withInstance(`/admin/ops/console/screenshot?server=${encodeURIComponent(server)}&key=${encodeURIComponent(key)}`)}`,
    server:  (name: string) => get<BotServerOverview>(`/admin/ops/console/server?name=${encodeURIComponent(name)}`),
    /** Set a stopped server's export switches to a preset. */
    setExports: (server: string, preset: BotExportPreset) =>
      post<{ ok: boolean; server: string } & BotExports>('/admin/ops/console/exports', { server, preset }),
    /** The live feed (server-sent events, `fleet`), or null where there is
     *  none to open (the Manager talks to the bot another way). */
    streamUrl: (): string | null => transport ? null : `${BASE}${withInstance('/admin/ops/console/stream')}`,
    access:  () => get<{ actions: BotAccessRow[]; editable: boolean }>('/admin/ops/console/access'),
    setAccess: (action: string, role: BotRole | null) =>
      post<{ ok: boolean; action: string; role: BotRole }>('/admin/ops/console/access', { action, role }),
    config: {
      files:    () => get<{ files: BotConfigFile[] }>('/admin/ops/console/config/files'),
      read:     (path: string) => get<BotConfigDoc>(`/admin/ops/console/config/file?path=${encodeURIComponent(path)}`),
      /** Save the whole file as text, or (`set`/`delete`) replace or drop top-level keys and leave the rest. */
      save:     (path: string, revision: string, change: { yaml: string } | { set?: Record<string, unknown>; delete?: string[] }) =>
                  post<BotConfigSaved>('/admin/ops/console/config/file', { path, revision, ...change }),
      validate: (path: string, revision: string, change: { yaml: string } | { set?: Record<string, unknown>; delete?: string[] }) =>
                  post<{ ok: boolean; errors: string[] }>('/admin/ops/console/config/validate', { path, revision, ...change }),
      service:  (name: string, enabled: boolean) =>
                  post<{ ok: boolean; changed: boolean }>('/admin/ops/console/config/service', { name, enabled }),
    },
  },
  cockpit: {
    // playerId comes from bfcockpit/Scripts/Hooks/bfcockpit.lua's net.get_my_player_id(),
    // passed as ?playerid= on the page URL when loaded inside DCS, together
    // with ?ckey= -- the key the overlay registered with the engine over chat.
    // The id alone is guessable; bfdb refuses it without the key. When both
    // are absent (e.g. testing standalone in a browser), these fall back to
    // the Discord-linked session cookie server-side.
    ewrReport: (friendly: boolean, playerId?: string) =>
      get<{ report: string }>(`/cockpit/ewr/report?friendly=${friendly}${cockpitIdent(playerId, '&')}`),
    ewrToggle: (playerId?: string) =>
      post<{ state: string }>(`/cockpit/ewr/toggle${cockpitIdent(playerId, '?')}`, {}),
    ewrUnits:  (imperial: boolean, playerId?: string) =>
      post<{ units: string }>(`/cockpit/ewr/units${cockpitIdent(playerId, '?')}`, { imperial }),
    ewrIntel:  (playerId?: string) =>
      get<{ report: string }>(`/cockpit/ewr/intel${cockpitIdent(playerId, '?')}`),
    carpSolve: (markKey: string, dropAltAglFt: number, playerId?: string) => {
      const params = new URLSearchParams({ key: markKey, altft: String(dropAltAglFt) })
      return get<CarpSolution>(`/cockpit/carp/solve?${params.toString()}${cockpitIdent(playerId, '&')}`)
    },
    carpSolveLatLon: (lat: number, lon: number, dropAltAglFt: number, playerId?: string) => {
      const params = new URLSearchParams({ lat: String(lat), lon: String(lon), altft: String(dropAltAglFt) })
      return get<CarpSolution>(`/cockpit/carp/solve-latlon?${params.toString()}${cockpitIdent(playerId, '&')}`)
    },
    // Queues qty copies of a crate for the player's current slot -- same
    // logic the F10 "Spawn N Crates" menu items call, just with a free
    // quantity field instead of a fixed menu list of preset amounts.
    cargoSpawn: (crateName: string, qty: number, c130: boolean, playerId?: string) =>
      post<{ message: string }>(`/cockpit/cargo/spawn${cockpitIdent(playerId, '?')}`, { crate_name: crateName, qty, c130 }),
    /** Who the player is, what they're flying and where. Polled, so the panel
     *  follows them from ramp to target without being told anything. */
    context: (playerId?: string) =>
      get<CockpitContext>(`/cockpit/context${cockpitIdent(playerId, '?')}`),
    /** The player's whole live F10 menu tree. */
    menu: (playerId?: string) =>
      get<CockpitMenuItem[]>(`/cockpit/menu${cockpitIdent(playerId, '?')}`),
    /** Click one F10 item -- fires the engine's own handler for it. */
    menuInvoke: (path: string[], playerId?: string) =>
      post<{ message: string }>(`/cockpit/menu/invoke${cockpitIdent(playerId, '?')}`, { path }),
    /** Your side's JTACs: code, target, and every contact each one sees. */
    jtacs: (playerId?: string) =>
      get<CockpitJtacs>(`/cockpit/jtac${cockpitIdent(playerId, '?')}`),
    /** One `-jtac <id> <cmd>` order, run as if typed in your chat. */
    jtacCommand: (jtac: string, cmd: string, playerId?: string) =>
      post<{ message: string }>(`/cockpit/jtac/command${cockpitIdent(playerId, '?')}`, { jtac, cmd }),
    /** The overlay plugin version this server ships, for the in-panel
     *  "your copy is out of date" notice. Unauthenticated -- a player needs it
     *  before anything knows who they are. */
    pluginVersion: () => get<{ version: string }>('/cockpit/plugin/version'),
    /** Direct link to the plugin script. */
    pluginDownloadUrl: () => `${BASE}/cockpit/plugin/download`,
    /** The installer for that version (a redirect to its GitHub release). */
    pluginInstallerUrl: () => `${BASE}/cockpit/plugin/installer`,
  },
  /** The campaign's military ATC for the caller's coalition. `side` is
   *  admin-only; a pilot always gets their own side's controllers. */
  atc: {
    transcript: (since: number, side?: 'blue' | 'red') =>
      get<AtcTranscript>(`/atc?since=${since}${side ? `&side=${side}` : ''}`),
    audioUrl: (id: number, side?: 'blue' | 'red') =>
      `${BASE}${withInstance(`/atc/audio/${id}${side ? `?side=${side}` : ''}`)}`,
  },
  intel: {
    /** Recon captures visible to the caller's coalition in the active round.
     *  `side` is admin-only ('all' | 'blue' | 'red'). */
    captures: (side?: 'all' | 'blue' | 'red') =>
      get<IntelCapture[]>(`/intel/captures${side ? `?side=${side}` : ''}`),
    /** Absolute URL for a capture's photo (same-coalition gated server-side). */
    imageUrl: (id: string) => `${BASE}${withInstance(`/intel/images/${id}`)}`,
    upload: async (file: File, side?: 'blue' | 'red'): Promise<IntelCapture> => {
      const res = await fetch(`${BASE}${withInstance(`/intel/upload${side ? `?side=${side}` : ''}`)}`, {
        method: 'POST',
        credentials: 'include',
        headers: {
          'content-type': file.type || 'image/png',
          'x-intel-filename': encodeURIComponent(file.name),
        },
        body: file,
        signal: deadline(LONG_TIMEOUT_MS),
      })
      if (!res.ok) throw new Error(await errorMessage(res))
      return res.json()
    },
    adjust: (body: {
      id: string
      lat?: number
      lon?: number
      placed?: boolean
      note?: string | null
      adjust?: IntelAdjust | null
    }) => post<IntelCapture>('/intel/adjust', body),
    del:   (id: string) => post<{ ok: boolean }>('/intel/delete', { id }),
    purge: () => post<{ ok: boolean }>('/intel/purge', {}),
    markup: {
      list: (side?: 'all' | 'blue' | 'red') =>
        get<IntelMarkup[]>(`/intel/markup${side ? `?side=${side}` : ''}`),
      add: (body: {
        kind: IntelMarkupKind
        points: [number, number][]
        color: string
        width: number
        text?: string | null
      }) => post<IntelMarkup>('/intel/markup', body),
      del: (id: string) => post<{ ok: boolean }>('/intel/markup/delete', { id }),
    },
  },
}
