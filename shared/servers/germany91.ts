// Germany '91: the Central Front under Gulf War rules. The briefing, split
// into pieces the site and the wiki lay out. The design (map, OOB, rules,
// story) is miz/Scenarios/Germany 91/GERMANY91.md; the story events are in
// germany91Story.ts, generated from germany91.story.json. The objective
// count is the design's proposal until the mission is built.

import type { Orders } from './types'

/** The one line under the masthead. */
export const FLASH =
  'FLASH · 14 SEP 1991 · 0400Z · WARSAW PACT FORCES HAVE CROSSED THE INNER-GERMAN BORDER ON A BROAD FRONT'

export const SITUATION: { lead?: string; body: string }[] = [
  {
    body:
      'September 1991. In this history the East German regime outlived 1989 and the Wall still stands. In ' +
      'August the hardliners’ coup in Moscow succeeded. Six weeks later the new leadership moves west, while ' +
      'NATO’s best squadrons are still coming home from the Gulf.',
  },
  {
    lead: 'They bring the Gulf home.',
    body:
      'The crews back from Desert Storm know how this is done: blind the air defence first, then burn the fuel, ' +
      'then hunt the armour. The Pact answers with the plan it has drilled for forty years: armoured thrusts ' +
      'through the Fulda Gap and across the North German Plain before the reinforcements arrive.',
  },
  {
    lead: 'The border is the front.',
    body:
      'Everything west of the inner-German border is NATO’s, everything east of it the Pact’s. Four ' +
      'corridors carry the war: the North German Plain to Hamburg, the Helmstedt road from Magdeburg to ' +
      'Hannover, the Fulda Gap to Frankfurt, and the Hof corridor in the south.',
  },
  {
    lead: 'Fuel decides it.',
    body:
      'The Pact’s armies run on two refineries, Leuna and Schwedt, and on the Baltic port of Rostock. NATO’s ' +
      'reserves sit at Rhein-Main and in the hubs at Hamburg, Kassel and Mannheim. Burn one side’s fuel and its ' +
      'tanks stop where they stand.',
  },
  {
    lead: 'West Berlin',
    body: 'sits 150 km behind the Pact’s lines. Whether it holds is a question for the build.',
  },
]

/** The campaign at a glance, NATO first. */
export const GLANCE: { k: string; blue?: string; red?: string; both?: string }[] = [
  { k: 'Date', both: '14 September 1991, 06:00' },
  {
    k: 'Headquarters',
    blue: 'CENTAG, Heidelberg',
    red: 'Western Group of Forces, Wünsdorf',
  },
  {
    k: 'Fleets',
    blue: 'A carrier group in the North Sea off Nordholz; the naval base at Kiel',
    red: 'The Baltic Fleet off Rostock',
  },
  { k: 'Weapons', both: 'Every aircraft flies, with the weapons in service in February 1991' },
  { k: 'Persistence', both: 'Territory, stocks, aircraft and ground forces carry over between sessions' },
  { k: 'Manning', both: 'Both sides always open; when one is short of pilots, its AI fills the gap' },
]

/** The proposed objectives by kind: NATO, Pact. */
export const OOB: [string, number, number][] = [
  ['Airbases', 26, 26],
  ['FOBs', 7, 7],
  ['Logistics hubs', 3, 3],
  ['Factories', 3, 3],
  ['Command centres', 1, 1],
]

/** The four corridors and the rear, north to south. */
export const FRONTS: { code: string; name: string; status: 'hot' | 'warm' | 'cold'; body: string }[] = [
  {
    code: 'N',
    name: 'North German Plain',
    status: 'hot',
    body:
      'Open country from Schwerin and Parchim to Lüneburg Heath and Hamburg. Tank country, and the shortest ' +
      'road to the North Sea ports.',
  },
  {
    code: 'C',
    name: 'Helmstedt corridor',
    status: 'hot',
    body:
      'The autobahn from Magdeburg to Hannover, past Wolfsburg. The Pact’s main hub faces NATO’s industry ' +
      'across one road.',
  },
  {
    code: 'F',
    name: 'Fulda Gap',
    status: 'hot',
    body:
      'From Erfurt through the hills to Fulda, Fritzlar and on to Frankfurt. The way NATO always expected the ' +
      'Pact to come.',
  },
  {
    code: 'S',
    name: 'Hof corridor',
    status: 'warm',
    body: 'Leipzig and Merseburg against Schweinfurt and Giebelstadt. Quieter, until someone needs a flank.',
  },
  {
    code: 'R',
    name: 'The rear',
    status: 'cold',
    body:
      'Ramstein, Spangdahlem and Bitburg in the west; Wittstock, Templin and the Berlin ring in the east. The ' +
      'bases that feed the front, and the targets for deep strikes.',
  },
]

export const ORDERS: Orders[] = [
  {
    side: 'Blue',
    from: 'NATO · Central Army Group',
    mission: 'Hold the border, then take the war to them.',
    tasks: [
      {
        lead: 'Blind the air defence.',
        body:
          'The Pact’s SAM belt runs the length of the border, with S-300s round Berlin. Kill the radars first: ' +
          'ten in two hours and the F-117s at Ramstein are cleared to fly. Wünsdorf, the Pact’s headquarters, ' +
          'is the prize.',
      },
      {
        lead: 'Burn the fuel.',
        body:
          'Leuna, Schwedt and the port of Rostock feed every Pact tank. Hit the supply columns on the roads ' +
          'west. Once both refineries burn, the Pact’s armies start to stall.',
      },
      {
        lead: 'Hold the gaps.',
        body:
          'Fulda, Lüneburg, Hamburg and Hannover must not fall. CENTAG at Heidelberg is your headquarters, ' +
          'Wolfsburg and Salzgitter your industry.',
      },
      {
        lead: 'Then go east:',
        body: 'Magdeburg first, then Altes Lager and the road to Berlin.',
      },
    ],
    closing: [
      'You have the Gulf’s weapons and the crews who used them: Paveways, HARMs, Mavericks and the F-117. ' +
        'They have the numbers and the ground.',
      'E-3A on station, KC-135 and KC-10 tankers, B-52H and Tornado strikes from the rear.',
    ],
  },
  {
    side: 'Red',
    from: 'Warsaw Pact · Western Group of Forces',
    mission: 'Reach the Rhine before NATO’s reinforcements do.',
    tasks: [
      {
        lead: 'Break through.',
        body:
          'Through the Fulda Gap to Fritzlar and Frankfurt, and across the North German Plain to Lüneburg and ' +
          'Hamburg. Take Fulda and Long Range Aviation’s Backfires join the war.',
      },
      {
        lead: 'Keep the fuel coming.',
        body:
          'Cover Leuna, Schwedt and Rostock, and keep the columns moving west. Without them the offensive ' +
          'stops at the border.',
      },
      {
        lead: 'Blind NATO.',
        body:
          'CENTAG’s headquarters at Heidelberg, the fuel at Rhein-Main and the factories at Wolfsburg are ' +
          'within reach of your strike regiments.',
      },
      {
        lead: 'Hold the Berlin ring.',
        body: 'Wünsdorf is your headquarters; Magdeburg, Leipzig and East Berlin your hubs.',
      },
    ],
    closing: [
      'You have the numbers: MiG-29 and Su-27 regiments, MiG-23s and MiG-25s, Su-24 and Su-25 strike ' +
        'regiments, and an air defence from SA-8 at the front to S-300 round Berlin.',
      'A-50 on station, Il-78 tankers, Tu-22M3s once the Gap is open.',
    ],
  },
]

/** How the war is fought out: Levant's will rules, with will never ending a round. */
export const ENDING: string[] = [
  'Each side has a will to fight. Losses, lost ground and empty fuel tanks wear it down; enemy losses and ' +
    'quiet hours restore it. Low will costs a side, but never ends the war on its own: no side asks for terms.',
  'Holding 95% of the map wins outright.',
  'The story’s events move the war: burning refineries, fallen cities and broken air defences change ' +
    'production, stocks, orders and which strikes each side can call.',
]

export const FLYING: { title: string; body: string }[] = [
  {
    title: 'Every aircraft, 1991 weapons',
    body:
      'Every flyable module is open on both sides. Only the weapons are held to 1991: whatever was not in ' +
      'service by Desert Storm is blocked at the ramp. That means no AMRAAM, AIM-9X or R-77, no JDAM, JSOW or ' +
      'SLAM-ER, no APKWS, no Vikhr, no later Mavericks. LITENING, Sniper and ATFLIR pods are not in the ' +
      'warehouses either. The ARMORY page on the dashboard lists what each aircraft keeps.',
  },
  {
    title: 'What happens if you carry one',
    body:
      'Take off with a banned weapon and you have five minutes to land; fire one and you lose the aircraft.',
  },
  {
    title: 'Stand-ins',
    body:
      'Where DCS has only a later version of a 1991 weapon, it stands in: the AGM-88C for the HARM, the ' +
      'AGM-114K for the Hellfire, the Kh-58U for the Kh-58.',
  },
  {
    title: 'Dynamic spawn only',
    body: 'No fixed slots: spawn any aircraft your side has in stock at a field you hold.',
  },
]

export const AIRCRAFT = {
  blue: {
    note: 'Every Western module',
    list: [
      'F-14 (carrier)', 'F/A-18C', 'F-15C', 'F-15E', 'F-16C', 'F-4E', 'F-5E', 'A-10A', 'A-10C', 'AV-8B',
      'UH-1H', 'OH-58D', 'AH-64D', 'CH-47F',
    ],
  },
  red: {
    note: 'Every Soviet and Chinese module',
    list: [
      'MiG-29 (all versions)', 'Su-27', 'J-11A', 'Su-33', 'Su-25', 'Su-25T', 'MiG-21bis', 'MiG-19P',
      'MiG-15bis', 'L-39', 'JF-17', 'Mi-24P', 'Mi-8', 'Ka-50',
    ],
  },
  both: ['AJS 37', 'Mirage F1', 'Mirage 2000C', 'C-101', 'MB-339', 'Gazelle', 'C-130J'],
}

/**
 * The look's pictures: the dashboard's aircraft art in the Iron Curtain's
 * cold, floodlit treatment, made by scripts/germany91_art.py into each
 * app's public/media/germany91 (site, wiki and dashboard).
 */
const PICS = '/media/germany91'

/** The hero picture: the two fighters closing on the border post. */
export const FACEOFF = {
  src: `${PICS}/faceoff.jpg`,
  alt: 'An F-15C and a MiG-29 closing head-on, a black-and-yellow border post between them',
  blue: 'F-15C Eagle',
  red: 'MiG-29 Fulcrum',
}

/** The aircraft cards, NATO first, then the Pact. */
export const PLANES: { src: string; name: string; role: string; side: 'b' | 'r' }[] = [
  { src: `${PICS}/f-15c.jpg`, name: 'F-15C', role: 'Air superiority', side: 'b' },
  { src: `${PICS}/f-16c.jpg`, name: 'F-16C', role: 'SEAD and strike', side: 'b' },
  { src: `${PICS}/a-10a.jpg`, name: 'A-10A', role: 'Tank hunting', side: 'b' },
  { src: `${PICS}/ah-64d.jpg`, name: 'AH-64D', role: 'Attack helicopter', side: 'b' },
  { src: `${PICS}/mig-29a.jpg`, name: 'MiG-29A', role: 'Frontal fighter', side: 'r' },
  { src: `${PICS}/su-27.jpg`, name: 'Su-27', role: 'Air superiority', side: 'r' },
  { src: `${PICS}/su-25t.jpg`, name: 'Su-25T', role: 'Close support', side: 'r' },
  { src: `${PICS}/mi-24p.jpg`, name: 'Mi-24P', role: 'Assault helicopter', side: 'r' },
]
