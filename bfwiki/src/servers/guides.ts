// Each server's field guide, put together from the same briefing and story
// the public site shows (shared/servers/), so the two cannot disagree. The
// guide is the reference cut: everything on one page, plus the wiki pages that
// explain the rules it mentions.

import { SERVERS, type ServerProfile } from '@shared/servers/profiles'
import type { Orders } from '@shared/servers/types'
import * as syria from '@shared/servers/syria'
import * as gulf from '@shared/servers/gulf'
import * as redstorm from '@shared/servers/redstorm'
import { STORY, WILL_COSTS } from '@shared/servers/redstormStory'
import * as germany91 from '@shared/servers/germany91'
import { GERMANY91_STORY } from '@shared/servers/germany91Story'
import * as range from '@shared/servers/range'

export interface GuideSide {
  tone: 'b' | 'r'
  name: string
  members?: string[]
  note: string
  flag?: string
}

export interface GuideEvent {
  side: 'Blue' | 'Red'
  title: string
  when: string
  /** `{by}` is the pilots credited. */
  text: string
  effects?: string[]
}

export interface GuideTable {
  title: string
  head?: string[]
  /** `chip` colours the first cell with a range sector kind. */
  rows: { chip?: string; cells: string[] }[]
}

export interface Guide {
  profile: ServerProfile
  kicker: string
  sides?: GuideSide[]
  flash?: string
  situation: { lead?: string; body: string }[]
  glance?: { k: string; blue?: string; red?: string; both?: string }[]
  orders?: Orders[]
  ending?: { text: string[]; costs: [string, string][] }
  story?: { title: string; intro: string; events: GuideEvent[]; note?: string }
  /** The server's picture under the masthead; `blue`/`red` caption its two halves. */
  picture?: { src: string; alt: string; blue?: string; red?: string }
  /** Aircraft pictures at the end of the rules. */
  planes?: { src: string; name: string; role: string; side: 'b' | 'r' }[]
  /** Said plainly where a server has no story. */
  noStory?: string
  rules?: { title: string; body: string }[]
  tables?: GuideTable[]
  /** Wiki pages that explain the rules this server runs on. */
  related: { slug: string; label: string }[]
}

const bySlug = (slug: string) => SERVERS.find(s => s.slug === slug)!
/** "Every Western module" to "every Western module": names keep their capitals. */
const lowerFirst = (s: string) => s.charAt(0).toLowerCase() + s.slice(1)

const GUIDES: Guide[] = [
  {
    profile: bySlug('syria'),
    kicker: 'Field guide · Modern day · Syria and the Levant',
    sides: [
      { tone: 'b', name: syria.SIDES.blue.name, members: syria.SIDES.blue.members, note: `From ${syria.SIDES.blue.ground}`, flag: syria.SIDES.blue.flag },
      { tone: 'r', name: syria.SIDES.red.name, members: syria.SIDES.red.members, note: `From ${syria.SIDES.red.ground}`, flag: syria.SIDES.red.flag },
    ],
    flash: syria.FLASH,
    situation: syria.SITUATION,
    glance: syria.GLANCE,
    orders: syria.ORDERS,
    // Syria's war_will uses the Red Storm values (Syria/tools/add_story.py).
    ending: { text: syria.ENDING, costs: WILL_COSTS },
    story: {
      title: 'Turning points',
      intro: 'Fourteen moments the war can turn on. None runs on a clock: each fires once, when players or the AI make its condition true, and is announced to both sides with the names of the pilots who did it.',
      events: syria.TURNING_POINTS,
    },
    rules: [
      ...syria.FRONTS.map(f => ({ title: f.name, body: f.body })),
      { title: 'Hidden air defence', body: `${syria.SAMS.blue.count} NATO sites (${syria.SAMS.blue.types}) and ${syria.SAMS.red.count} RSII sites (${syria.SAMS.red.types}). ${syria.SAMS.note}` },
    ],
    tables: [
      { title: 'Objectives at the start of a round', head: ['Kind', 'NATO', 'RSII'], rows: syria.OOB.map(([k, b, r]) => ({ cells: [k, String(b), String(r)] })) },
    ],
    related: [
      { slug: 'advanced/modern-war', label: 'Modern war and the air defence network' },
      { slug: 'gameplay/objectives', label: 'Objectives' },
      { slug: 'gameplay/war-economy', label: 'The war economy' },
      { slug: 'gameplay/gci', label: 'Live GCI' },
      { slug: 'reference/aircraft-roster', label: 'Aircraft roster' },
    ],
  },
  {
    profile: bySlug('gulf'),
    kicker: 'Field guide · Modern day · The Persian Gulf',
    sides: [
      { tone: 'b', name: gulf.SIDES.blue.name, members: gulf.SIDES.blue.members, note: `From ${gulf.SIDES.blue.ground}`, flag: gulf.SIDES.blue.flag },
      { tone: 'r', name: gulf.SIDES.red.name, members: gulf.SIDES.red.members, note: `From ${gulf.SIDES.red.ground}`, flag: gulf.SIDES.red.flag },
    ],
    flash: gulf.FLASH,
    situation: gulf.SITUATION,
    glance: gulf.GLANCE,
    orders: gulf.ORDERS,
    ending: { text: gulf.ENDING, costs: WILL_COSTS },
    story: {
      title: 'Turning points',
      intro: 'Thirteen moments the war can turn on. None runs on a clock: each fires once, when players or the AI make its condition true, and is announced to both sides with the names of the pilots who did it.',
      events: gulf.TURNING_POINTS,
    },
    rules: [
      {
        title: 'The blockade of the Strait',
        body:
          'Up to four merchant ships at a time sail a 155 km lane through the Strait. RSII coastal batteries and ' +
          'fast boats attack them. A ship that gets through pays NATO’s treasury 500, and 50 points to every NATO ' +
          'pilot who flew within 40 km of it for ten minutes. A ship that is sunk pays the RSII’s treasury 500, ' +
          'and 50 points to the RSII pilot who sank it. Sinking a ship of your own side costs 500 points.',
      },
      {
        title: 'Opening the Strait',
        body:
          'Four batteries reach the lane: Larak, Qeshm, Kuhestak and Mogham. The boats sail from Larak, Suza, ' +
          'Salakh, Seerik and Tunb Island. Destroy the batteries and take the five bases, and the Strait is ' +
          'announced open: ships sail twice as often. A rebuilt battery or a retaken base closes it again.',
      },
      ...gulf.FRONTS.map(f => ({ title: f.name, body: f.body })),
      { title: 'Hidden air defence', body: `${gulf.SAMS.blue.count} NATO sites (${gulf.SAMS.blue.types}) and ${gulf.SAMS.red.count} RSII sites (${gulf.SAMS.red.types}). ${gulf.SAMS.note}` },
    ],
    tables: [
      { title: 'Objectives at the start of a round', head: ['Kind', 'NATO', 'RSII'], rows: gulf.OOB.map(([k, b, r]) => ({ cells: [k, String(b), String(r)] })) },
    ],
    related: [
      { slug: 'gameplay/objectives', label: 'Objectives' },
      { slug: 'gameplay/war-economy', label: 'The war economy' },
      { slug: 'advanced/modern-war', label: 'Modern war and the air defence network' },
      { slug: 'gameplay/round-rules', label: 'Round rules and how a round ends' },
      { slug: 'gameplay/carrier-ops', label: 'Carrier operations' },
    ],
  },
  {
    profile: bySlug('southern-flank'),
    kicker: 'Field guide · Red Storm Rising · 15 June 1985',
    sides: [
      { tone: 'b', name: 'NATO', note: 'Operation GOLDEN FLEECE: western Georgia and Abkhazia, from Kutaisi' },
      { tone: 'r', name: 'Soviet Union', note: 'The Transcaucasus Front: eastern Georgia and the north, from Tbilisi' },
    ],
    situation: redstorm.SITUATION,
    glance: redstorm.GLANCE,
    orders: redstorm.ORDERS,
    ending: { text: redstorm.ENDING, costs: WILL_COSTS },
    story: {
      title: 'Story events',
      intro: 'Eighteen moments the war can turn on. None runs on a clock: each fires once, when players or the AI make its condition true, and is announced to both sides with the names of the pilots who did it.',
      events: STORY,
    },
    rules: redstorm.FLYING,
    tables: [
      {
        title: 'Aircraft',
        head: ['Side', 'Flyable'],
        rows: [
          { cells: [`NATO (${redstorm.AIRCRAFT.blue.note.toLowerCase()})`, redstorm.AIRCRAFT.blue.list.join(', ')] },
          { cells: ['Both sides', redstorm.AIRCRAFT.both.join(', ')] },
          { cells: [`Soviet (${redstorm.AIRCRAFT.red.note.toLowerCase()})`, redstorm.AIRCRAFT.red.list.join(', ')] },
        ],
      },
    ],
    related: [
      { slug: 'advanced/campaign-events', label: 'How story events work' },
      { slug: 'gameplay/round-rules', label: 'Round rules and how a round ends' },
      { slug: 'gameplay/points-and-lives', label: 'Points and lives' },
      { slug: 'gameplay/carrier-ops', label: 'Carrier operations' },
      { slug: 'gameplay/comms-plan', label: 'The comms plan' },
      { slug: 'advanced/theatre-hq', label: 'The theatre HQ' },
    ],
  },
  {
    profile: bySlug('germany-91'),
    kicker: "Field guide · Germany '91 · The Central Front, 14 September 1991",
    sides: [
      { tone: 'b', name: 'NATO', note: 'Central Army Group: everything west of the inner-German border, from Heidelberg' },
      { tone: 'r', name: 'Warsaw Pact', note: 'The Western Group of Forces: everything east of it, from Wünsdorf' },
    ],
    flash: germany91.FLASH,
    picture: { ...germany91.FACEOFF, blue: `NATO · ${germany91.FACEOFF.blue}`, red: `Pact · ${germany91.FACEOFF.red}` },
    planes: germany91.PLANES,
    situation: germany91.SITUATION,
    glance: germany91.GLANCE,
    orders: germany91.ORDERS,
    // Levant's will rules, which use the Red Storm values.
    ending: { text: germany91.ENDING, costs: WILL_COSTS },
    story: {
      title: 'Story events',
      intro: 'Nineteen moments the war can turn on. None runs on a clock: each fires once, when players or the AI make its condition true, and is announced to both sides with the names of the pilots who did it.',
      events: GERMANY91_STORY,
    },
    rules: [
      ...germany91.FLYING,
      ...germany91.FRONTS.map(f => ({ title: `Front ${f.code}: ${f.name}`, body: f.body })),
    ],
    tables: [
      { title: 'Objectives at the start of a round (proposed)', head: ['Kind', 'NATO', 'Pact'], rows: germany91.OOB.map(([k, b, r]) => ({ cells: [k, String(b), String(r)] })) },
      {
        title: 'Aircraft',
        head: ['Side', 'Flyable'],
        rows: [
          { cells: [`NATO (${lowerFirst(germany91.AIRCRAFT.blue.note)})`, germany91.AIRCRAFT.blue.list.join(', ')] },
          { cells: ['Both sides', germany91.AIRCRAFT.both.join(', ')] },
          { cells: [`Pact (${lowerFirst(germany91.AIRCRAFT.red.note)})`, germany91.AIRCRAFT.red.list.join(', ')] },
        ],
      },
    ],
    related: [
      { slug: 'advanced/campaign-events', label: 'How story events work' },
      { slug: 'gameplay/round-rules', label: 'Round rules and how a round ends' },
      { slug: 'gameplay/war-economy', label: 'The war economy' },
      { slug: 'gameplay/objectives', label: 'Objectives' },
      { slug: 'gameplay/carrier-ops', label: 'Carrier operations' },
      { slug: 'reference/aircraft-roster', label: 'Aircraft roster' },
    ],
  },
  {
    profile: bySlug('range'),
    kicker: 'Field guide · Mariana Islands Range Complex',
    situation: [{ body: range.INTRO }, { lead: 'The complex.', body: range.COMPLEX }, { lead: 'The markings.', body: range.MARKINGS }],
    noStory:
      'None, by design. The range is a practice server: no campaign, no sides to win and no story events. What it keeps is your record: every bomb, pass and landing, graded, on the range site.',
    rules: [
      { title: 'Fly it like the real thing', body: range.RULES.join(' ') },
      { title: 'Missile trainer', body: range.TRAINER },
    ],
    tables: [
      { title: 'Map colour key', head: ['Colour', 'Used for'], rows: range.LEGEND.map(l => ({ chip: l.kind, cells: [l.colour, l.use] })) },
      ...range.SECTORS.map(g => ({ title: `Sectors: ${g.group}`, rows: g.rows.map(r => ({ chip: r.kind, cells: [r.id, r.what] })) })),
      {
        title: 'Tankers',
        head: ['Track', 'Type', 'TACAN', 'Freq', 'Alt', 'Speed'],
        rows: range.TANKERS.map(t => ({ chip: 'tanker', cells: [t.track, t.note ? `${t.type} (${t.note})` : t.type, t.tacan, t.freq, t.alt, t.speed] })),
      },
      { title: 'Deck spawns', head: ['Ship', 'Aircraft', 'Role', 'Callsign'], rows: range.DECKS.map(d => ({ chip: 'carrier', cells: [d.ship, d.aircraft, d.role, d.callsign] })) },
    ],
    related: [
      { slug: 'gameplay/carrier-ops', label: 'Carrier operations' },
      { slug: 'reference/aircraft-roster', label: 'Aircraft roster' },
    ],
  },
]

export const guideBySlug = (slug: string | undefined) => GUIDES.find(g => g.profile.slug === slug)
export { SERVERS }
