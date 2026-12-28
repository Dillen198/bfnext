// Gulf Ablaze, the modern Persian Gulf campaign that takes over Levant
// Ablaze's server. The story is original to this site: no real people, and
// every place, front and number in it is the campaign's own
// (miz/Scenarios/Gulf Ablaze/GULF_ABLAZE.md, and the briefing in the mission).
// The turning points are the campaign config's story events (gulfStory.ts,
// generated from gulf_ablaze.story.json by scripts/story_ts.py).

import type { Orders } from './types'

export const OPERATION = 'The Strait is shut'

/** Who fights, and from where. */
export const SIDES = {
  blue: {
    name: 'NATO',
    long: 'The Alliance and its partners',
    members: ['The Alliance', 'Emirates bases', 'Omani bases'],
    ground: 'the Emirates and Oman',
    flag: '/media/flag-nato.png',
  },
  red: {
    name: 'RSII',
    long: 'Russia, Syria, Iran and Iraq',
    members: ['Russia', 'Syria', 'Iran', 'Iraq'],
    ground: 'the Iranian shore and the islands',
    flag: '/media/flag-rsii.png',
  },
}

/** The opening signal, as the page's terminal types it. */
export const FLASH =
  'FLASH. Strait of Hormuz closed to shipping. Merchant vessels under attack by coastal missiles and fast ' +
  'boats. All bases Al Dhafra, Al Minhad, Khasab, Fujairah: generate sorties.'

export const SITUATION: { lead?: string; body: string }[] = [
  {
    lead: 'The Strait is shut.',
    body:
      'Stopped in the Levant, the RSII, the coalition of Russia, Syria, Iran and Iraq, has closed the Strait of ' +
      'Hormuz. Coastal missile batteries and packs of fast boats go for every merchant ship that tries it. NATO ' +
      'has come to open it.',
  },
  {
    lead: 'It is coast against coast.',
    body:
      'The RSII holds the Iranian shore and every island in the Strait but Sir Abu Nuayr. NATO holds the ' +
      'Emirates and Oman. Nobody has a foot on the other side yet. The islands are the front line, and they ' +
      'change hands by helicopter, C-130 and paratroops, under fighters and SEAD.',
  },
  {
    lead: 'The ships keep coming.',
    body:
      'Tankers and freighters sail between the Gulf of Oman and the Gulf, up to four at a time. Every one that ' +
      'gets through pays NATO, and pays the pilots who stayed with it. Every one sunk pays the RSII. Destroy ' +
      'the four batteries that reach the lane, take the five bases the boats sail from, and the Strait is open.',
  },
  {
    lead: 'The shield is hidden.',
    body:
      'Seventy-four sites are hidden across the map: SAM batteries, coastal missiles and early warning radars. ' +
      'None shows until somebody finds it. Each is networked through its side’s nearest command centre. Destroy ' +
      'that, and its batteries lose the picture and fight alone.',
  },
  {
    lead: 'The two sides are not alike.',
    body:
      'The RSII’s shield is forward, on islands that live on what ships, helicopters and cargo aircraft bring. ' +
      'NATO’s bases are joined by road and packed close behind Dubai and Abu Dhabi, except Khasab, alone at the ' +
      'tip of Musandam.',
  },
]

export const GLANCE: { k: string; blue?: string; red?: string; both?: string }[] = [
  { k: 'Era', both: 'Modern day, current-generation aircraft and weapons' },
  { k: 'Coalitions', blue: 'NATO, from the Emirates and Oman', red: 'RSII: Russia, Syria, Iran and Iraq' },
  { k: 'Headquarters', blue: 'Al Awir HQ, Zayed Military City HQ', red: 'Isin HQ, Evaz HQ' },
  { k: 'Naval bases', blue: 'Jebel Ali, Fujairah', red: 'Bandar Abbas, Jask' },
  { k: 'The blockade', both: 'Merchant ships run the Strait: escort them, or sink them' },
  { k: 'Air defence', both: '74 hidden sites, networked through the command centres' },
  { k: 'Persistence', both: 'Territory, stocks and aircraft carry over between sessions' },
]

export const ORDERS: Orders[] = [
  {
    side: 'Blue',
    from: 'NATO',
    mission: 'Open the Strait of Hormuz.',
    tasks: [
      {
        lead: 'Bring the ships through.',
        body:
          'Fly with the merchants and stop the fast boats before they get alongside. Find the Silkworm batteries ' +
          'on Larak, on Qeshm, at Kuhestak and at Mogham, and destroy them.',
      },
      {
        lead: 'Take the islands:',
        body: 'Abu Musa, then the Tunbs and Sirri. They cover the way to Bandar Lengeh, on the mainland.',
      },
      { lead: 'Or go straight across,', body: 'from Khasab and Salib to Qeshm.' },
      { lead: 'Blind the network:', body: 'Isin HQ above Bandar Abbas, and Evaz HQ in the west.' },
      {
        lead: 'Starve the coast:',
        body:
          'Sarkhun Gas Plant, Rajaei Port, Gachin, Bandar Khamir, and Bandar Abbas Naval Base, which supplies the ' +
          'islands by sea.',
      },
    ],
    closing: [
      'Hold Khasab. It stands alone at the tip of Musandam and is the RSII’s first target.',
      'The carrier group is in the Gulf of Oman, out of the Strait.',
    ],
  },
  {
    side: 'Red',
    from: 'RSII · Gulf Command',
    mission: 'Keep the Strait shut.',
    tasks: [
      {
        lead: 'Sink what sails.',
        body:
          'The batteries and the boats do it on their own. You can too, and a sunk merchant pays. Keep NATO’s ' +
          'hunters off the batteries on Larak, on Qeshm, at Kuhestak and at Mogham.',
      },
      { lead: 'Hold the islands.', body: 'Abu Musa and the Tunbs fall first if nobody flies over them.' },
      {
        lead: 'Take Khasab.',
        body: 'It is cut off from the rest of NATO’s ground. With it gone, Musandam is yours, and Ras Al Khaimah is next.',
      },
      { lead: 'Or strike at Sir Abu Nuayr,', body: 'and the Emirates’ coast behind it.' },
      { lead: 'Keep the network alive:', body: 'Isin HQ and Evaz HQ. Lose them and every battery fights alone.' },
    ],
    closing: [
      'You fight under your own SAMs, close to your own bases.',
      'NATO has to come over the water to reach you.',
    ],
  },
]

export { GULF_STORY as TURNING_POINTS } from './gulfStory'

/** How the war ends: GULF_CFG's auto_reset, max_round_days and war_will (threshold 0). */
export const ENDING: string[] = [
  'Holding 95% of the map wins the round. A round that reaches 28 days ends there.',
  'Each side also has a will to fight, starting at 70 of 100. Losses, lost ground and empty fuel tanks wear it ' +
    'down; enemy losses and quiet hours restore it. It is part of the story and never ends a round by itself.',
]

/** Objectives by kind, Blue then Red. */
export const OOB: [string, number, number][] = [
  ['Airbases', 14, 15],
  ['FOBs', 18, 17],
  ['Factories', 5, 5],
  ['Logistics hubs', 4, 4],
  ['Command centres', 2, 2],
  ['Naval bases', 2, 2],
]

export const SAMS = {
  blue: { count: 28, types: 'Patriot, Hawk, Pantsir, NASAMS, early warning radars' },
  red: { count: 46, types: 'SA-2, SA-3, SA-5, SA-6, SA-10, SA-11, SA-15, Hawk, Silkworm, early warning radars' },
  note:
    'Hidden until someone finds them, and none reaches an enemy airfield at the start. Every big base has its ' +
    'own battery on top: SA-11 for the RSII, Hawk for NATO. The small islands have guns and short-range SAMs only.',
}

export const FRONTS: { code: string; name: string; status: 'hot' | 'warm' | 'cold'; body: string }[] = [
  {
    code: 'S',
    name: 'The Strait: Musandam against Qeshm and Bandar Abbas',
    status: 'hot',
    body:
      'Salib to Suza is 54 km of water, with the shipping lane down the middle of it. Khasab stands alone on one ' +
      'side, the RSII’s main port and command centre on the other.',
  },
  {
    code: 'I',
    name: 'The islands: Dubai and Sharjah against Abu Musa and the Tunbs',
    status: 'hot',
    body:
      'Abu Musa is 63 km from Umm Al Quwain, and the Tunbs 42 km further on. Behind them is Bandar Lengeh, the ' +
      'way ashore. Coming the other way, Sir Abu Nuayr is 83 km from Sirri.',
  },
  {
    code: 'O',
    name: 'The Gulf of Oman: Fujairah and Sohar against Jask',
    status: 'warm',
    body:
      '160 km of open sea, where the merchants form up and NATO’s carrier group sails. Seerik and Minab guard the ' +
      'eastern mouth of the Strait.',
  },
  {
    code: 'W',
    name: 'The west and the rear',
    status: 'cold',
    body:
      'Kish, Lavan, Shiraz and Kerman on one side; Al Dhafra, Al Ain and Liwa on the other. Depth: long-range ' +
      'batteries, supply hubs, and the factories that keep both coasts fighting.',
  },
]
