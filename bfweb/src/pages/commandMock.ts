// A dev-only stand-in for /api/command and /api/command/order, set in the
// same corner of Georgia as `groundwarMock`, so the command layer can be
// built and checked with `?mock` and no server. Assets move: the tanker
// orbits, the convoy drives, ordered units go where they are sent.
import type { Asset, AssetUnit, CommandOrder, CommandPicture, CommandReply, LatLon, LaunchOption, OrderOption, PriceLine } from '../api'
import { CLASS_LABEL, DEFAULT_PRICES, orderTotal } from '../lib/price'

/** An order priced as one HQ operation. */
const op = (label: string, basis: string, each: number): PriceLine => ({ label, basis, count: 1, each, per_order: true })

export interface CommandMock {
  picture(): CommandPicture
  step(dtSecs: number): void
  order(o: CommandOrder): CommandReply
}

/** The ground war mock, where a bought formation turns up. */
export interface FormationSink {
  buy(label: string, count: number, route: LatLon[]): { ok: boolean; message: string }
}

const KM_LAT = 1 / 110.6
const KM_LON = 1 / 82.5

function unit(typ: string, pos: LatLon, heading: number, alt_m = 300, speed_kts = 0): AssetUnit {
  return { typ, pos, heading, alt_m, speed_kts }
}

function offset(p: LatLon, east_km: number, north_km: number): LatLon {
  return [p[0] + north_km * KM_LAT, p[1] + east_km * KM_LON]
}

function bearing(a: LatLon, b: LatLon): number {
  const dx = (b[1] - a[1]) / KM_LON
  const dy = (b[0] - a[0]) / KM_LAT
  return ((Math.atan2(dx, dy) * 180) / Math.PI + 360) % 360
}

function dist_km(a: LatLon, b: LatLon): number {
  return Math.hypot((b[1] - a[1]) / KM_LON, (b[0] - a[0]) / KM_LAT)
}

interface Sim {
  a: Asset
  /** km/s */
  speed: number
  orbit?: { c: LatLon; r: number; t: number }
}

export function createCommandMock(ground?: FormationSink): CommandMock {
  let treasury = 2400
  const sims: Sim[] = []
  const add = (a: Omit<Asset, 'units' | 'alive' | 'total' | 'live'>, units: AssetUnit[], speed = 0, orbit?: Sim['orbit']) => {
    sims.push({ a: { ...a, units, alive: units.length, total: units.length, live: true }, speed, orbit })
  }
  const tankerC: LatLon = [42.05, 42.7]
  add({ id: 501, name: 'Texaco 1', kind: 'air', role: 'Tanker', typ: 'KC-135', pos: tankerC, heading: 90, alt_m: 7000, speed_kts: 420, task: 'Tanker track', dest: null, base: 'Kutaisi', range_m: null, orders: ['station', 'rtb'] },
    [unit('KC-135', tankerC, 90, 7000, 420)], 0, { c: tankerC, r: 18, t: 0 })
  const awacsC: LatLon = [41.95, 42.45]
  add({ id: 502, name: 'Magic 1', kind: 'air', role: 'AWACS', typ: 'E-3A', pos: awacsC, heading: 0, alt_m: 9000, speed_kts: 380, task: 'AWACS orbit', dest: null, base: 'Kutaisi', range_m: null, orders: ['station', 'rtb'] },
    [unit('E-3A', awacsC, 0, 9000, 380)], 0, { c: awacsC, r: 22, t: 1.2 })
  const capP: LatLon = [42.25, 43.35]
  add({ id: 503, name: 'Enfield 2', kind: 'air', role: 'Fighters', typ: 'F-15C', pos: capP, heading: 70, alt_m: 8000, speed_kts: 450, task: 'CAP over Sachkhere', dest: null, base: 'Kutaisi', range_m: null, orders: ['station', 'rtb'] },
    [unit('F-15C', capP, 70, 8000, 450), unit('F-15C', offset(capP, -1.2, -0.8), 70, 8000, 450)], 0, { c: capP, r: 9, t: 2 })
  const convoyP: LatLon = [42.06, 43.12]
  add({ id: 504, name: 'Supply convoy 7', kind: 'convoy', role: 'Supply convoy', typ: 'Ural-375', pos: convoyP, heading: 40, alt_m: 300, speed_kts: 22, task: 'Supplies to Chiatura', dest: [42.29, 43.285], base: 'Chiatura', range_m: null, orders: [] },
    [0, 1, 2, 3].map((i) => unit('Ural-375', offset(convoyP, -0.08 * i, -0.08 * i), 40, 300, 22)), 0.011)
  const arty: LatLon = [42.13, 43.06]
  add({ id: 505, name: 'Zestaponi battery', kind: 'artillery', role: 'Artillery', typ: 'M-109', pos: arty, heading: 90, alt_m: 260, speed_kts: 0, task: null, dest: null, base: 'Zestaponi', range_m: 22000, orders: ['fire'] },
    [unit('M-109', arty, 90), unit('M-109', offset(arty, 0.12, 0), 90), unit('M-109', offset(arty, 0.24, 0), 90)])
  const troops: LatLon = [42.31, 43.38]
  add({ id: 506, name: 'Infantry squad (Viper)', kind: 'troops', role: 'Standard Squad', typ: 'Soldier M4', pos: troops, heading: 120, alt_m: 500, speed_kts: 0, task: null, dest: null, base: null, range_m: null, orders: ['move'] },
    [0, 1, 2, 3, 4].map((i) => unit('Soldier M4', offset(troops, 0.03 * i, 0.02 * (i % 2)), 120, 500)))
  const sam: LatLon = [42.16, 42.9]
  add({ id: 507, name: 'Hawk site (Rook)', kind: 'deployed', role: 'Hawk', typ: 'Hawk ln', pos: sam, heading: 80, alt_m: 200, speed_kts: 0, task: null, dest: null, base: null, range_m: null, orders: ['move'], kills: 3 },
    [unit('Hawk ln', sam, 80), unit('Hawk sr', offset(sam, 0.2, 0.1), 80), unit('Hawk tr', offset(sam, -0.15, 0.12), 80)])
  const dismounts: LatLon = [42.27, 43.46]
  add({ id: 509, name: 'Dismounts (M-2 Bradley)', kind: 'troops', role: 'Dismounts', typ: 'Soldier M4', pos: dismounts, heading: 60, alt_m: 520, speed_kts: 0, task: null, dest: null, base: null, range_m: null, orders: ['disband'] },
    [0, 1, 2, 3].map((i) => unit('Soldier M4', offset(dismounts, 0.02 * i, 0.015 * (i % 2)), 60, 520)))
  const cvn: LatLon = [41.9, 41.45]
  add({ id: 508, name: 'CVN-74 group', kind: 'naval', role: 'Carrier group', typ: 'Stennis', pos: cvn, heading: 300, alt_m: 0, speed_kts: 18, task: null, dest: null, base: 'CVN-74 group', range_m: null, orders: ['sail'] },
    [unit('Stennis', cvn, 300, 0, 18), unit('TICONDEROG', offset(cvn, 1.5, 0.8), 300, 0, 18)], 0.005)

  const orders: OrderOption[] = [
    { key: 'action:E-3A AWACS', label: 'E-3A AWACS', category: 'Air', target: 'point', cost: 200, detail: 'an AWACS flies out and orbits over the point', why_not: '', breakdown: [op('E-3A AWACS', "the HQ's AWACS", 200)] },
    { key: 'action:KC-135 Boom', label: 'KC-135 Boom', category: 'Air', target: 'point', cost: 150, detail: 'a tanker flies out and holds over the point', why_not: '', breakdown: [op('KC-135 Boom', "the HQ's tanker", 150)] },
    { key: 'action:B-1B Attack', label: 'B-1B Attack', category: 'Air', target: 'point', cost: 350, detail: 'heavy bombers on the JTAC target nearest the point', why_not: '', breakdown: [op('B-1B Attack', "the HQ's bomber", 350)] },
    { key: 'op:missile', label: 'Missile strike', category: 'Fires', target: 'point', cost: 225, detail: 'our deployed missile launchers in range fire on the point', why_not: 'we have no missile launchers deployed', breakdown: [op('Missile strike', "the HQ's missile strike", 225)] },
    { key: 'deploy:Artillery / M109', label: 'M109', category: 'Artillery', target: 'land', cost: 525, detail: 'drives out from our nearest base, by road, to the point (within 25 km of a base)', why_not: '',
      breakdown: [{ label: 'M-109', basis: 'artillery', count: 4, each: 125, per_order: false }, { label: 'deployment fee', basis: 'per order', count: 1, each: 25, per_order: true }] },
    { key: 'op:ambush', label: 'Ambush convoy', category: 'Ground', target: 'point', cost: 100, detail: 'a force drives out from our nearest base to cut off the enemy convoy nearest the point', why_not: '', breakdown: [op('Ambush convoy', "the HQ's ambush", 100)] },
    { key: 'action:Reinforcements', label: 'Reinforcements', category: 'Ground', target: 'own_base', cost: 250, detail: "a transporter convoy rebuilds the base's lost units", why_not: '', breakdown: [op('Reinforcements', "the HQ's reinforcement", 250)] },
    { key: 'action:Naval Strike', label: 'Naval Strike', category: 'Naval', target: 'enemy_base', cost: 250, detail: 'our ships launch cruise missiles at the base', why_not: '', breakdown: [op('Naval Strike', "the HQ's naval strike", 250)] },
    { key: 'op:hunt', label: 'Surface action group', category: 'Naval', target: 'sea', cost: 300, detail: 'USS_Arleigh_Burke_IIa sail out and attack the enemy ships they find there', why_not: '', breakdown: [op('Surface action group (USS_Arleigh_Burke_IIa)', '300 x 1', 300)] },
    ...([['MBT / M1A2C Abrams', 'M1A2C_SEP_V3', 'MBT', 150], ['IFV / M2A2 Bradley', 'M-2 Bradley', 'IFV / ATGM', 100], ['APC / MRAP MaxxPro', 'MaxxPro_MRAP', 'APC', 75], ['AAA / Flakpanzergepard', 'Gepard', 'AAA', 50]] as const)
      .map(([name, typ, basis, each]): OrderOption => ({
        key: `formation:${name}`, label: name.split(' / ')[1], category: 'Formations', target: 'land', cost: each,
        detail: '2-8 of them set out together from our nearest base, as one formation, along the route you draw', why_not: '',
        breakdown: [{ label: typ, basis, count: 1, each, per_order: false }, { label: 'formation fee', basis: 'per order', count: 1, each: 100, per_order: true }],
      })),
  ]
  let inField = 5
  const launch: LaunchOption[] = [
    { kind: 'strike', objective: 8, objective_name: 'Borjomi', pos: [41.842, 43.387], cost: 520, why: 'enemy factory feeding the Khashuri front', ready: true },
    { kind: 'sead', objective: 12, objective_name: 'Java', pos: [42.398, 43.928], cost: 300, why: 'SA-11 covering the northern approach', ready: true },
    { kind: 'cap', objective: 5, objective_name: 'Sachkhere', pos: [42.343, 43.415], cost: 180, why: 'enemy air seen near our base', ready: true },
    { kind: 'artillery', objective: 7, objective_name: 'Khashuri', pos: [41.994, 43.6], cost: 120, why: 'enemy armour assembling', ready: true },
    { kind: 'convoy', objective: 5, objective_name: 'Sachkhere', pos: [42.343, 43.415], cost: 90, why: 'supply at 27%', ready: true },
    { kind: 'bomber', objective: 10, objective_name: 'Gori', pos: [41.984, 44.112], cost: 3400, why: 'enemy command centre', ready: false },
  ]

  const byId = (id: number) => sims.find((s) => s.a.id === id)
  const send = (s: Sim, to: LatLon, speed: number) => {
    s.orbit = undefined
    s.a.dest = to
    s.speed = speed
    s.a.task = 'Under orders'
  }

  return {
    picture(): CommandPicture {
      return {
        side: 'Blue',
        time: Math.floor(Date.now() / 1000),
        treasury,
        assets: sims.map((s) => structuredClone(s.a)),
        launch: launch.map((l) => ({ ...l, ready: l.ready && l.cost <= treasury })),
        hq: true,
        orders: orders.map((o) => ({ ...o, why_not: o.why_not || (o.cost > treasury ? `the treasury has ${treasury} of ${o.cost}` : '') })),
        supply: [
          { from: [42.176, 42.482], to: [42.29, 43.28], from_name: 'Kutaisi', to_name: 'Chiatura', cut: false, why: '' },
          { from: [42.176, 42.482], to: [41.99, 43.6], from_name: 'Kutaisi', to_name: 'Khashuri', cut: false, why: '' },
          { from: [41.99, 43.6], to: [42.23, 43.97], from_name: 'Khashuri', to_name: 'Tskhinvali', cut: true, why: 'an enemy base sits on the route' },
        ],
        defences: [
          { name: 'Kutaisi SA-11', pos: [42.18, 42.5], range_m: 32000, kind: 'sam', live: true },
          { name: 'Chiatura Tor', pos: [42.29, 43.28], range_m: 12000, kind: 'sam', live: false },
          { name: 'Khashuri ZSU', pos: [41.99, 43.6], range_m: 3000, kind: 'aaa', live: true },
        ],
        can_command: true,
        prices: {
          enabled: true, scale: 1, cost_scale: 1, income_per_hour: 6000, baseline_each: 50, deploy_fee: 25, formation_fee: 100,
          classes: Object.entries(DEFAULT_PRICES.classes).map(([key, multiple]) => ({ key, label: CLASS_LABEL[key], multiple, each: Math.round(50 * multiple) })),
          vehicles: ([
            ['Hawk ln', 'sam_medium', ['Air Defence / Hawk Battery']], ['M1A2C_SEP_V3', 'armor', ['MBT / M1A2C Abrams']],
            ['M-109', 'artillery', ['Artillery / M109']], ['M-2 Bradley', 'atgm', ['IFV / M2A2 Bradley']],
            ['MaxxPro_MRAP', 'apc', ['APC / MRAP MaxxPro']], ['Gepard', 'aaa', ['AAA / Flakpanzergepard']],
            ['M 818', 'logistics', ['Logistics / Supply Truck']], ['Soldier M4', 'infantry', ['Troops / Standard Squad']],
          ] as const).map(([typ, key, used]) => ({
            typ, class: CLASS_LABEL[key], class_key: key, each: Math.round(50 * DEFAULT_PRICES.classes[key]), fixed: false, used_in: [...used],
          })),
          settings: DEFAULT_PRICES,
        },
        god_mode: false,
        commander: null,
        buy_formation: { min_count: 2, max_count: 8, in_field: inField, max_in_field: 8, range_m: 25000 },
      }
    },
    step(dt: number) {
      for (const s of sims) {
        const a = s.a
        if (s.orbit) {
          s.orbit.t += (dt * (a.speed_kts / 3600) * 1.852) / s.orbit.r
          const p = offset(s.orbit.c, Math.sin(s.orbit.t) * s.orbit.r, Math.cos(s.orbit.t) * s.orbit.r)
          const hdg = (((s.orbit.t * 180) / Math.PI) + 90) % 360
          const shift: LatLon = [p[0] - a.pos[0], p[1] - a.pos[1]]
          a.pos = p
          a.heading = hdg
          a.units = a.units.map((u) => ({ ...u, pos: [u.pos[0] + shift[0], u.pos[1] + shift[1]] as LatLon, heading: hdg }))
          continue
        }
        if (!a.dest || !s.speed) continue
        const d = dist_km(a.pos, a.dest)
        if (d < 0.3) {
          a.dest = null
          a.task = a.kind === 'convoy' ? 'Delivered' : 'Holding'
          continue
        }
        const hdg = bearing(a.pos, a.dest)
        const step = Math.min(d, s.speed * dt)
        const rad = (hdg * Math.PI) / 180
        const dE = Math.sin(rad) * step
        const dN = Math.cos(rad) * step
        a.pos = offset(a.pos, dE, dN)
        a.heading = hdg
        a.units = a.units.map((u) => ({ ...u, pos: offset(u.pos, dE, dN), heading: hdg }))
      }
    },
    order(o: CommandOrder): CommandReply {
      const pay = (n: number) => {
        if (n > treasury) return false
        treasury -= n
        return true
      }
      if ('move' in o) {
        const s = byId(o.move.group)
        if (!s) return { ok: false, message: 'no such group' }
        if (!pay(40)) return { ok: false, message: 'the treasury can’t pay for that' }
        send(s, o.move.to, 0.006)
        return { ok: true, message: `${s.a.name} moving (40 from the treasury)` }
      }
      if ('station' in o) {
        const s = byId(o.station.group)
        if (!s) return { ok: false, message: 'no such flight' }
        s.orbit = { c: o.station.at, r: s.a.role === 'Fighters' ? 9 : 18, t: 0 }
        s.a.task = 'New station'
        return { ok: true, message: `${s.a.name} retasked` }
      }
      if ('rtb' in o) {
        const s = byId(o.rtb.group)
        if (!s) return { ok: false, message: 'no such flight' }
        send(s, [42.176, 42.482], 0.2)
        return { ok: true, message: `${s.a.name} returning to base` }
      }
      if ('disband' in o) {
        const i = sims.findIndex((x) => x.a.id === o.disband.group)
        if (i < 0) return { ok: false, message: 'no such group' }
        const [s] = sims.splice(i, 1)
        return { ok: true, message: `${s.a.name} disbanded` }
      }
      if ('sail' in o) {
        const s = byId(o.sail.group)
        if (!s) return { ok: false, message: 'no such group' }
        send(s, o.sail.to, 0.01)
        return { ok: true, message: 'carrier group under way' }
      }
      if ('fire' in o) {
        const s = byId(o.fire.group)
        if (!s) return { ok: false, message: 'no such battery' }
        if (dist_km(s.a.pos, o.fire.at) * 1000 > (s.a.range_m ?? 0)) return { ok: false, message: `${s.a.name} can't reach that` }
        if (!pay(120)) return { ok: false, message: 'the treasury can’t pay for that' }
        return { ok: true, message: `${s.a.name} firing (120 from the treasury)` }
      }
      if ('posture' in o) return { ok: true, message: `posture set${o.posture.roe ? `: ${o.posture.roe}` : ''}${o.posture.pace ? `, ${o.posture.pace}` : ''}` }
      if ('order' in o) {
        const opt = orders.find((x) => x.key === o.order.key)
        if (!opt) return { ok: false, message: 'no such order' }
        if (!pay(opt.cost)) return { ok: false, message: 'the treasury can’t pay for that' }
        return { ok: true, message: `${opt.label} ordered (${opt.cost} from the treasury)` }
      }
      if ('buy_formation' in o) {
        const b = o.buy_formation
        const opt = orders.find((x) => x.key === b.key)
        if (!opt) return { ok: false, message: 'no such formation' }
        if (b.count < 2 || b.count > 8) return { ok: false, message: 'a formation is 2 to 8 of them' }
        if (inField >= 8) return { ok: false, message: 'Blue already has 8 formations in the field, the most it can have' }
        const cost = orderTotal(opt, b.count)
        if (cost > treasury) return { ok: false, message: `that costs ${cost} and the treasury has ${treasury}` }
        const r = ground ? ground.buy(opt.label, b.count, [...(b.via ?? []), b.to]) : { ok: true, message: `${b.count} x ${opt.label} bought` }
        if (!r.ok) return r
        treasury -= cost
        inField += 1
        return { ok: true, message: `${r.message} (${cost} from the treasury)` }
      }
      if ('barrage' in o) return pay(120) ? { ok: true, message: 'barrage on the marked point (120 from the treasury)' } : { ok: false, message: 'the treasury can’t pay for that' }
      if ('move_formation' in o) return { ok: true, message: 'formation moving to the marked position' }
      if ('convoy' in o) return pay(90) ? { ok: true, message: 'supplies on the road (90 from the treasury)' } : { ok: false, message: 'the treasury can’t pay for that' }
      if ('helo_supply' in o) return pay(150) ? { ok: true, message: 'helicopter supplies (150 from the treasury)' } : { ok: false, message: 'the treasury can’t pay for that' }
      if ('helo_troops' in o) return pay(200) ? { ok: true, message: 'helicopter troops (200 from the treasury)' } : { ok: false, message: 'the treasury can’t pay for that' }
      if ('launch' in o) {
        const l = launch.find((x) => x.kind === o.launch.kind && x.objective === o.launch.objective)
        if (!l) return { ok: false, message: 'the HQ has nothing like that it can run there now' }
        if (!pay(l.cost)) return { ok: false, message: `that costs ${l.cost} and the treasury has ${treasury}` }
        return { ok: true, message: `you ordered ${l.kind} on ${l.objective_name}` }
      }
      return { ok: false, message: 'unknown order' }
    },
  }
}
