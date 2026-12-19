/**
 * The ATO's shared pieces, used by both dashboards (bfweb and bfrsr-web):
 * mission types, flights planned against a Tasking item ("packages"), the
 * seats a flight leaves open for anyone on the side to claim, and the ATO
 * printed as a teleprinter message.
 *
 * Mirrors bfdb's `ato.rs`; the checks here only save a round trip.
 */

/**
 * The air tasks of AJP-3.3 (Ed. B, sec. 1.5) and the wider NATO list, in the six
 * categories pilots asked for (counter-maritime and EW split out of
 * AJP-3.3's attack role; personnel recovery folded into mobility): pick a category,
 * then a task. The codes are what bfdb stores on the MSNTYPE line; the
 * older ones keep their names (INTERCEPT, ESCORT, STRIKE, RECON, AWACS,
 * TANKER, LOGISTICS) so flights already planned still read right.
 */
export const MISSION_GROUPS = [
  {
    name: 'Counter-Air',
    tasks: [
      ['OCA', 'Offensive Counter-Air: airfield attack, sweep and escort over enemy territory'],
      ['DCA', 'Defensive Counter-Air: defending friendly airspace'],
      ['CAP', 'Combat Air Patrol'],
      ['SWEEP', 'Fighter Sweep: clearing an airspace sector'],
      ['ESCORT', 'Escort: fighter cover for strike or high-value assets'],
      ['SEAD', 'Suppression of Enemy Air Defences'],
      ['DEAD', 'Destruction of Enemy Air Defences'],
      ['INTERCEPT', 'Air Intercept of hostile tracks'],
      ['AP', 'Air Policing: airspace sovereignty patrol'],
      ['BMD', 'Ballistic Missile / Integrated Air and Missile Defence'],
    ],
  },
  {
    name: 'Counter-Land',
    tasks: [
      ['AI', 'Air Interdiction: forces, logistics and infrastructure away from friendly troops'],
      ['CAS', 'Close Air Support under JTAC/FAC control'],
      ['XINT', 'Airborne Alert Interdiction: on call for time-sensitive targets'],
      ['XCAS', 'Airborne Alert CAS: stacked, waiting for JTAC tasking'],
      ['SCAR', 'Strike Coordination and Reconnaissance in a kill box'],
      ['STRIKE', 'Strategic Attack / Deep Strike'],
      ['FACA', 'Forward Air Controller (Airborne): marking for CAS'],
    ],
  },
  {
    name: 'Counter-Maritime',
    tasks: [
      ['TASMO', 'Tactical Air Support for Maritime Operations'],
      ['ASUW', 'Anti-Surface Warfare: striking surface vessels'],
      ['ASW', 'Anti-Submarine Warfare'],
      ['MPA', 'Maritime Patrol: surface and subsurface search'],
      ['MCM', 'Aerial Mine Warfare / Mine Countermeasures'],
    ],
  },
  {
    name: 'ISR',
    tasks: [
      ['RECON', 'Tactical Reconnaissance of specific targets'],
      ['ISR', 'Persistent Intelligence, Surveillance and Reconnaissance'],
      ['AWACS', 'Airborne Early Warning and Control'],
      ['ISTAR', 'ISR and Target Acquisition'],
      ['ELINT', 'Electronic / Signals Intelligence'],
      ['BDA', 'Battle Damage Assessment after a strike'],
    ],
  },
  {
    name: 'Electronic Warfare',
    tasks: [
      ['EW', 'Electronic Warfare'],
      ['SOJ', 'Standoff Jamming from outside SAM range'],
      ['ESJ', 'Escort Jamming inside the strike package'],
    ],
  },
  {
    name: 'Air Mobility & Support',
    tasks: [
      ['TANKER', 'Air-to-Air Refuelling: theatre, alert or reliability tanker'],
      ['LOGISTICS', 'Air Transport / airlift: airland delivery, air logistic support'],
      ['AIRDROP', 'Airdrop: personnel or materiel to a drop zone'],
      ['AIRBORNE', 'Airborne operation: air assault, paradrop or airland to seize an objective'],
      ['CSAR', 'Combat Search and Rescue: joint personnel recovery in hostile territory'],
      ['SAR', 'Search and Rescue'],
      ['MEDEVAC', 'Aeromedical Evacuation (AE) / CASEVAC'],
      ['SOF', 'Special Operations Forces support'],
      ['FERRY', 'Non-combat repositioning'],
    ],
  },
] as const

/** What a flight is for: the MSNTYPE line. bfdb takes these or nothing. */
export const ROLES = MISSION_GROUPS.flatMap(g => g.tasks.map(t => t[0]))
export type Role = (typeof MISSION_GROUPS)[number]['tasks'][number][0]

/** The category a task is listed under, or undefined. */
export function groupOf(role: string | undefined): string | undefined {
  return MISSION_GROUPS.find(g => g.tasks.some(t => t[0] === role))?.name
}

/** A task's full name. */
export function roleName(role: string): string {
  for (const g of MISSION_GROUPS) for (const t of g.tasks) if (t[0] === role) return t[1]
  return role
}

/** The kind of CAP, for a CAP, DCA or OCA flight (MiGFlug's "Combat Air
 *  Patrol Explained": BARCAP, TARCAP, HAVCAP, MiGCAP, RESCAP, FORCAP). */
export const CAP_MODIFIERS = [
  ['BARCAP', 'Barrier CAP: a screen between the base or carrier group and the expected attack'],
  ['TARCAP', 'Target CAP: over the strike target, protecting the aircraft working there'],
  ['HAVCAP', 'High-Value Asset CAP: protecting AWACS and tankers'],
  ['MIGCAP', 'MiGCAP: assigned to engage enemy fighters threatening a strike package'],
  ['RESCAP', 'Rescue CAP: cover for downed aircrew and the rescue forces'],
  ['FORCAP', 'Force CAP: escorting and covering a strike group'],
] as const
export const CAP_ROLES = ['CAP', 'DCA', 'OCA']
/** Whether a flight with these tasks may carry a CAP modifier. */
export const takesCapModifier = (role?: string, role2?: string) =>
  CAP_ROLES.includes(role ?? '') || CAP_ROLES.includes(role2 ?? '')

/** The flight's mission type as the ATO prints it: "BARCAP", "CAS+SCAR",
 *  falling back to the task's kind, or ''. */
export function missionType(s: { role?: string; role2?: string; modifier?: string; link?: { kind: string } | null }): string {
  return missionPair(s).filter(Boolean).join('+')
}

/** The primary and secondary mission type, as USMTF's AMSNDAT carries them. */
export function missionPair(s: { role?: string; role2?: string; modifier?: string; link?: { kind: string } | null }): [string, string] {
  const main = s.modifier && CAP_ROLES.includes(s.role ?? '') ? s.modifier : s.role || s.link?.kind?.toUpperCase() || ''
  const second = s.modifier && CAP_ROLES.includes(s.role2 ?? '') && !CAP_ROLES.includes(s.role ?? '') ? s.modifier : s.role2 ?? ''
  return [main, second]
}

/**
 * The ATO's number, APP-11 style: the year, the day's sequence (one ATO a
 * day, so the day of the year), then the originator: "26-351 AOC-BLUE".
 */
export function atoNumber(side: string, now: Date = new Date()): { serial: string; originator: string } {
  const start = Date.UTC(now.getUTCFullYear(), 0, 1)
  const day = Math.floor((now.getTime() - start) / 86_400_000) + 1
  return {
    serial: `${String(now.getUTCFullYear() % 100).padStart(2, '0')}-${String(day).padStart(3, '0')}`,
    originator: `AOC-${side.toUpperCase().replace(/[^A-Z0-9]/g, '')}`,
  }
}

/** Paid once to each pilot of a package flight who gets to the target with
 *  another flight of the package up beside them (bfdb `coop_due`). */
export const COOP_BONUS_POINTS = 50
export const COOP_NEAR_NM = 20
export const COOP_SUPPORT_NM = 40

/** The Tasking item a flight was planned against, copied in when it is made. */
export interface TaskLink {
  /** The situation report's task id: "cas-Al Safira Military Base". */
  task_id: string
  kind: string
  objective: string
  title: string
  lat: number
  lon: number
}

/** What these helpers need of a situation-report task. */
export interface TaskLike {
  id: string
  kind: string
  title: string
  objective?: string | null
  lat: number
  lon: number
  roles: string[]
}

/** What these helpers need of a stored sortie. */
/** One pilot's progress through a flight's window (bfdb's `MemberLog`). */
export interface MemberLog {
  checked_in?: string | null
  airborne?: string | null
  on_target?: string | null
}

/** How a pilot's mission ended: landed, killed, lost, no_landing, no_show. */
export interface CrewResult {
  ucid: string
  name: string
  outcome: string
  aircraft?: string
}

/** The mission report bfdb files once a flight's window has closed. */
export interface MissionReport {
  at: string
  on_target?: string | null
  on_time?: boolean | null
  captured_by?: string | null
  air_kills: number
  ground_kills: number
  crew: CrewResult[]
  /** Judged against the mission type: success, partial or failed. */
  verdict?: string
  why?: string
  /** What the package's BDA flight saw of the target (bfdb `bda_for`). */
  bda?: Bda | null
  /** Recon photos of the target taken after the strike: the imagery. */
  photos?: BdaPhoto[]
}

export interface BdaPhoto {
  /** The capture id: the image is `/api/intel/images/<id>`. */
  id: string
  by: string
  at: string
  range_m: number
}

/** The target as the engine had it at one moment. */
export interface TargetState {
  at: string
  owner: string
  /** Defences, percent. */
  health: number
  /** Logistics, percent. */
  logi: number
  supply: number
}

/** Battle damage assessment: a BDA flight's look at the package's target,
 *  against how it stood when the strike got there. */
export interface Bda {
  by: string
  before?: TargetState | null
  after: TargetState
}

/** "defences 80% → 35%, logistics 90% → 60%" (or just the after picture). */
export function bdaText(b: Bda, arrow = ' → '): string {
  const one = (k: 'health' | 'logi', name: string) =>
    b.before ? `${name} ${b.before[k]}%${arrow}${b.after[k]}%` : `${name} ${b.after[k]}%`
  const owner = b.before && b.before.owner !== b.after.owner ? `, now held by ${b.after.owner}` : ''
  return `${one('health', 'defences')}, ${one('logi', 'logistics')}${owner}`
}

export interface FlightLike {
  id: string
  by_name: string
  side?: string
  /** One of the HQ's AI air ops, flying in the same frag. Read only. */
  ai?: boolean
  /** The AI op's state: active, succeeded, failed, cancelled. */
  ai_status?: string
  /** Nobody claimed it by its window, so the Cell asked the HQ's AI to fly
   *  it: what the HQ said. */
  handed_to_ai?: { at: string; ok: boolean; message: string } | null
  /** Per pilot (ucid): checked in, airborne, over the target. */
  log?: Record<string, MemberLog>
  report?: MissionReport | null
  /** Seats still open for anyone on the side to claim. */
  seats?: number
  /** The generated ATO period this flight was drafted for, if the Air
   *  Tasking Cell drafted it. */
  cycle?: string | null
  position?: number | null
  sortie: {
    callsign: string
    number: number
    task: string
    start: string
    end: string
    notes: string
    role?: string
    role2?: string
    modifier?: string
    open?: boolean
    link?: TaskLink | null
    members: { ucid?: string; name: string; position: number }[]
  }
}

const hhmm = (iso: string) => {
  const d = new Date(iso)
  return `${String(d.getUTCHours()).padStart(2, '0')}${String(d.getUTCMinutes()).padStart(2, '0')}Z`
}

/** Where a flight is in its mission, in a few words, for a badge. */
export interface FlightStatus {
  text: string
  tone: 'dim' | 'live' | 'good' | 'bad'
  /** The longer version, for a tooltip. */
  title: string
}

const OUTCOME: Record<string, string> = {
  landed: 'RTB', killed: 'SHOT DOWN', lost: 'LOST', no_landing: 'NO LANDING', no_show: 'NO SHOW',
}

/** A crew outcome in teleprinter words. */
export const outcomeWord = (o: string) => OUTCOME[o] ?? o.toUpperCase()

const VERDICT_TONE: Record<string, FlightStatus['tone']> = { success: 'good', partial: 'live', failed: 'bad' }

export function flightStatus(f: FlightLike, now: Date = new Date()): FlightStatus | null {
  const s = f.sortie
  const r = f.report
  if (f.ai) {
    const st = f.ai_status ?? 'active'
    if (st === 'succeeded') return { text: 'AI · SUCCESS', tone: 'good', title: 'The HQ reports this AI mission a success' }
    if (st === 'failed') return { text: 'AI · FAILED', tone: 'bad', title: 'The HQ reports this AI mission failed' }
    if (st !== 'active') return { text: `AI · ${st.toUpperCase()}`, tone: 'dim', title: `The HQ ${st} this AI mission` }
    const t = +now
    if (t < +new Date(s.start)) return { text: 'AI · PLANNED', tone: 'dim', title: 'An AI flight the HQ has tasked' }
    return { text: 'AI · AIRBORNE', tone: 'live', title: 'An AI flight the HQ has up now' }
  }
  if (r?.verdict) {
    const home = r.crew.filter(c => c.outcome === 'landed').length
    return {
      text: `${r.verdict.toUpperCase()} · ${home}/${r.crew.length} RTB`,
      tone: VERDICT_TONE[r.verdict] ?? 'dim',
      title: reportLines(f).join('\n'),
    }
  }
  if (r) {
    const home = r.crew.filter(c => c.outcome === 'landed').length
    const down = r.crew.filter(c => c.outcome === 'killed' || c.outcome === 'lost').length
    const shown = r.crew.filter(c => c.outcome !== 'no_show').length
    const parts = [
      r.on_target ? (r.on_time ? 'ON TGT' : 'LATE') : shown ? 'NO TGT' : 'NOT FLOWN',
      shown ? `${home}/${r.crew.length} RTB` : '',
    ].filter(Boolean)
    return {
      text: parts.join(' · '),
      tone: !shown || down > 0 ? 'bad' : r.on_target ? 'good' : 'dim',
      title: reportLines(f).join('\n'),
    }
  }
  const log = Object.values(f.log ?? {})
  const n = s.members.length
  if (!n) return null
  const over = log.filter(l => l.on_target).length
  const up = log.filter(l => l.airborne).length
  const ready = log.filter(l => l.checked_in).length
  if (over) return { text: `${over}/${n} ON TGT`, tone: 'good', title: `${over} of ${n} over the target` }
  if (up) return { text: `${up}/${n} AIRBORNE`, tone: 'live', title: `${up} of ${n} airborne` }
  if (ready) return { text: `${ready}/${n} CHECKED IN`, tone: 'live', title: `${ready} of ${n} checked in on the dashboard` }
  if (+new Date(s.end) < +now) return { text: 'AWAITING REPORT', tone: 'dim', title: 'The window has closed; the mission report follows' }
  return null
}

/** The mission report as plain lines, for a tooltip or the editor. */
export function reportLines(f: FlightLike): string[] {
  const r = f.report
  if (!r) return []
  const s = f.sortie
  const out: string[] = []
  if (r.verdict) out.push(`${r.verdict.toUpperCase()}${r.why ? `: ${r.why}` : ''}`)
  if (f.handed_to_ai) out.push(handoffText(f.handed_to_ai))
  out.push(r.on_target ? `Over the target ${hhmm(r.on_target)}${r.on_time ? ', inside the window' : ', outside the window'}` : s.link?.objective ? 'Nobody reached the target' : 'No target to reach')
  if (r.captured_by) out.push(`${s.link?.objective || 'The target'} captured by ${r.captured_by}`)
  if (r.air_kills || r.ground_kills) out.push(`Kills: ${r.air_kills} air, ${r.ground_kills} ground`)
  const photos = r.photos ?? []
  if (r.bda) out.push(`BDA by ${r.bda.by} at ${hhmm(r.bda.after.at)}: ${bdaText(r.bda)}`)
  else if (s.link && (r.verdict || r.on_target) && !photos.length) out.push('No BDA flown: damage unconfirmed')
  if (photos.length) out.push(`Recon imagery: ${photos.length} photo${photos.length > 1 ? 's' : ''} of the target, by ${[...new Set(photos.map(p => p.by))].join(', ')}`)
  for (const c of r.crew) {
    const m = s.members.find(x => x.ucid === c.ucid)
    out.push(`${m ? `${s.callsign} ${s.number}-${m.position} ` : ''}${c.name}: ${outcomeWord(c.outcome)}${c.aircraft ? ` (${c.aircraft})` : ''}`)
  }
  return out
}

/** "Handed to the HQ's AI at 1830Z: HQ copies…" */
export function handoffText(h: { at: string; ok: boolean; message: string }): string {
  return `${h.ok ? 'Handed to the HQ\'s AI' : 'The HQ\'s AI could not take it'} at ${hhmm(h.at)}${h.message ? `: ${h.message}` : ''}`
}

export function taskLink(t: TaskLike): TaskLink {
  return {
    task_id: t.id,
    kind: t.kind,
    objective: t.objective ?? '',
    title: t.title,
    lat: t.lat,
    lon: t.lon,
  }
}

/** The mission types to offer for a task: what it asks for, then the
 *  support a package over it usually wants. */
export function rolesFor(t: Pick<TaskLike, 'kind' | 'roles'>): Role[] {
  const asked = t.roles
    .map(r => r.trim().toUpperCase())
    .filter((r): r is Role => (ROLES as readonly string[]).includes(r))
  const own = (ROLES as readonly string[]).includes(t.kind.toUpperCase()) ? [t.kind.toUpperCase() as Role] : []
  const support: Role[] =
    t.kind === 'intercept' ? ['CAP'] : t.kind === 'logistics' || t.kind === 'csar' ? ['ESCORT', 'CAP'] : ['ESCORT', 'SEAD', 'CAP']
  const out: Role[] = []
  for (const r of [...asked, ...own, ...support]) if (!out.includes(r)) out.push(r)
  return out
}

/** "CAS Al Safira Military Base", cut to the 40 characters the task line holds. */
export function taskLine(role: string, t: Pick<TaskLike, 'title' | 'objective'>): string {
  const where = t.objective || t.title.replace(/^[A-Z]+\s+/, '')
  return `${role} ${where}`.slice(0, 40)
}

/** The flights planned against `taskId`. */
export function packageOf<F extends FlightLike>(taskId: string, flights: F[]): F[] {
  return flights.filter(f => f.sortie.link?.task_id === taskId)
}

/** Open seats under a task that is still on the Tasking list: one row each
 *  in the list, under the task they hang off. A task that has dropped off
 *  takes its open seats with it. */
export function openSeatsUnder<F extends FlightLike>(taskId: string, flights: F[], now = new Date()): F[] {
  return packageOf(taskId, flights).filter(f => (f.seats ?? 0) > 0 && new Date(f.sortie.end) > now)
}

/** Who drafts the generated ATO (bfdb `ato_gen::BY_NAME`). */
export const CELL_NAME = 'Air Tasking Cell'

/** Package letters by task id: A, B, ... in the order the packages first
 *  fly. Only tasks with two flights or more make a package. */
export function packageLetters(flights: FlightLike[]): Map<string, string> {
  const sorted = [...flights].sort(
    (a, b) => +new Date(a.sortie.start) - +new Date(b.sortie.start) || a.sortie.number - b.sortie.number,
  )
  const pkg = new Map<string, string>()
  for (const f of sorted) {
    const t = f.sortie.link?.task_id
    if (t && !pkg.has(t) && packageOf(t, sorted).length > 1) pkg.set(t, String.fromCharCode(65 + (pkg.size % 26)))
  }
  return pkg
}

// ── Teleprinter ────────────────────────────────────────────────────────────

/** One printed line; a flight's lines carry its id so the view can open it. */
export interface TtyLine {
  text: string
  id?: string
  /** A heading line, printed heavier. */
  head?: boolean
}

const MON = ['JAN', 'FEB', 'MAR', 'APR', 'MAY', 'JUN', 'JUL', 'AUG', 'SEP', 'OCT', 'NOV', 'DEC']
const p2 = (n: number) => String(n).padStart(2, '0')

/** "151330ZDEC": day, hour and minute in Zulu, then the month. */
export function dtg(iso: string | Date): string {
  const d = typeof iso === 'string' ? new Date(iso) : iso
  return `${p2(d.getUTCDate())}${p2(d.getUTCHours())}${p2(d.getUTCMinutes())}Z${MON[d.getUTCMonth()]}`
}

/** "3604N03715E": degrees and minutes, as a TGTLOC. */
export function latLonDm(lat: number, lon: number): string {
  const dm = (v: number, w: number) => {
    const a = Math.abs(v)
    let deg = Math.floor(a)
    let min = Math.round((a - deg) * 60)
    if (min === 60) {
      deg += 1
      min = 0
    }
    return `${String(deg).padStart(w, '0')}${p2(min)}`
  }
  return `${dm(lat, 2)}${lat < 0 ? 'S' : 'N'}${dm(lon, 3)}${lon < 0 ? 'W' : 'E'}`
}

/** Upper case, and nothing a teleprinter can't print. */
const tty = (s: string) =>
  s
    .toUpperCase()
    .replace(/[^\x20-\x7E]/g, '')
    .replace(/\//g, '-')
    .trim()

/** Wrap `text` at `width`, indenting the follow-on lines. */
function wrap(text: string, width: number, indent: string): string[] {
  const out: string[] = []
  const lead = /^\s*/.exec(text)![0]
  let line = ''
  for (const word of text.split(/\s+/).filter(Boolean)) {
    if (line && line.length + 1 + word.length > width) {
      out.push(line)
      line = indent + word
    } else {
      line = line ? `${line} ${word}` : lead + word
    }
  }
  if (line) out.push(line)
  return out
}

/**
 * The side's flights as an ATO message off the teleprinter: a header, the
 * period it covers, then each flight's mission block. Flights on the same
 * task share a package letter and name each other.
 */
export function teletype(
  flights: FlightLike[],
  opts: { side: string; serial?: number; now?: Date; width?: number; oper?: string },
): TtyLine[] {
  const now = opts.now ?? new Date()
  const width = opts.width ?? 64
  const sorted = [...flights].sort(
    (a, b) => +new Date(a.sortie.start) - +new Date(b.sortie.start) || a.sortie.number - b.sortie.number,
  )
  const pkg = packageLetters(sorted)
  const num = atoNumber(opts.side, now)
  const serial = opts.serial != null ? String(opts.serial).padStart(4, '0') : num.serial
  const out: TtyLine[] = [
    { text: `ZCZC ATO ${serial}` },
    { text: 'SECRET', head: true },
    { text: `FM AIR TASKING CELL ${tty(opts.side)}` },
    { text: `TO ALL FLYING UNITS ${tty(opts.side)}` },
  ]
  // the USMTF header: OPER, MSGID (format, originator, serial, month),
  // AKNLDG, TIMEFRAM
  if (opts.oper) out.push({ text: `OPER/${tty(opts.oper)}//` })
  out.push({ text: `MSGID/ATO/${num.originator}/ATO ${serial}/${MON[now.getUTCMonth()]}//` })
  out.push({ text: 'AKNLDG/NO//' })
  if (sorted.length) {
    const to = sorted.reduce((m, f) => (f.sortie.end > m ? f.sortie.end : m), sorted[0].sortie.end)
    const y = (iso: string) => `${dtg(iso)}${new Date(iso).getUTCFullYear()}`
    const tf = `TIMEFRAM/FROM:${y(sorted[0].sortie.start)}/TO:${y(to)}/`
    const asof = `ASOF:${y(now.toISOString())}//`
    if (tf.length + asof.length <= width) out.push({ text: tf + asof })
    else out.push({ text: tf }, { text: `         ${asof}` })
  }
  out.push({ text: '=' })
  if (!sorted.length) {
    out.push({ text: 'NIL TASKING. NO FLIGHTS ORDERED.' })
  }
  sorted.forEach((f, i) => {
    const s = f.sortie
    const id = f.id
    const flight = tty(`${s.callsign} ${s.number}`)
    const [primary, secondary] = missionPair(s)
    const letter = s.link ? pkg.get(s.link.task_id) : undefined
    // the package's first flight leads it: mission commander
    const mc = s.link && letter && packageOf(s.link.task_id, sorted)[0]?.id === f.id
    const amsn = [String(i + 1).padStart(4, '0'), '-', letter ?? '-', mc ? 'MC' : '-', tty(primary || 'MSN'), secondary ? tty(secondary) : '-']
    out.push({ text: `${String(i + 1).padStart(2, '0')}. AMSNDAT/${amsn.join('/')}//`, id, head: true })
    const n = f.ai ? 2 : s.members.length + (s.open ? (f.seats ?? 0) : 0)
    out.push({ text: `    MSNACFT/${Math.max(1, n)}/${flight}//`, id })
    if (s.task) out.push({ text: `    TASK/${tty(s.task)}//`, id })
    if (s.link) {
      out.push({ text: `    TGT/${tty(s.link.objective || s.link.title)}/${latLonDm(s.link.lat, s.link.lon)}//`, id })
    }
    out.push({ text: `    TOT/${dtg(s.start)}/${dtg(s.end)}//`, id })
    const seats = [1, 2, 3, 4]
      .map(p => {
        const m = s.members.find(x => x.position === p)
        if (m) return `${s.number}-${p} ${tty(m.name)}`
        return s.open && p <= s.members.length + (f.seats ?? 0) ? `${s.number}-${p} OPEN` : null
      })
      .filter(Boolean)
      .join(' ')
    if (f.ai) out.push({ text: `    AIRCREW/AI - ${tty(f.ai_status ?? 'active')}//`, id })
    else if (seats) for (const l of wrap(`    AIRCREW/${seats}//`, width, '            ')) out.push({ text: l, id })
    if (letter && s.link) {
      const others = packageOf(s.link.task_id, sorted)
        .filter(o => o.id !== f.id)
        .map(o => `${tty(`${o.sortie.callsign} ${o.sortie.number}`)} ${tty(missionType(o.sortie))}`.trim())
      if (others.length) for (const l of wrap(`    PKGWITH/${others.join(', ')}//`, width, '            ')) out.push({ text: l, id })
    }
    if (f.seats) out.push({ text: `    SEATS/${f.seats} OPEN - CLAIM ON THE DASHBOARD//`, id })
    if (s.notes) for (const l of wrap(`    RMKS/${tty(s.notes)}//`, width, '         ')) out.push({ text: l, id })
    out.push({ text: `    ORIG/${tty(f.by_name)}//`, id })
    if (f.handed_to_ai) {
      out.push({ text: `    AITASK/${f.handed_to_ai.ok ? 'FLOWN BY HQ AI' : 'AI DECLINED'}/${dtg(f.handed_to_ai.at)}//`, id })
    }
    const r = f.report
    if (r) {
      const tgt = r.on_target ? `TOT ${dtg(r.on_target)}${r.on_time ? '' : ' LATE'}` : 'TGT NOT REACHED'
      const bits = r.verdict ? [`RESULT ${tty(r.verdict)}`, tgt] : [tgt]
      if (r.captured_by) bits.push(`TGT CAPTURED ${tty(r.captured_by)}`)
      bits.push(`KILLS AIR ${r.air_kills} GND ${r.ground_kills}`)
      if (r.bda) {
        const b = r.bda
        const pair = (k: 'health' | 'logi') => (b.before ? `${b.before[k]}-${b.after[k]}` : `${b.after[k]}`)
        bits.push(`BDA ${tty(b.by)} DEF ${pair('health')} LOG ${pair('logi')}`)
      }
      if (r.photos?.length) bits.push(`IMAGERY ${r.photos.length}`)
      const crew = r.crew.map(c => {
        const m = s.members.find(x => x.ucid === c.ucid)
        return `${m ? `${s.number}-${m.position}` : tty(c.name)} ${outcomeWord(c.outcome)}`
      })
      if (crew.length) bits.push(crew.join(' '))
      for (const l of wrap(`    MISREP/${bits.join('/')}//`, width, '           ')) out.push({ text: l, id, head: true })
    }
  })
  out.push({ text: '=' })
  out.push({ text: 'NNNN' })
  return out
}
