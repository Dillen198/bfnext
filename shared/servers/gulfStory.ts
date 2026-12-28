// Generated from miz/Scenarios/Gulf Ablaze/gulf_ablaze.story.json by scripts/story_ts.py. Regenerate rather than
// edit. {by} stands for the pilots the engine credits.

import type { StoryEvent } from './types'

export const GULF_STORY: StoryEvent[] = [
  {
    "side": "Red",
    "title": "The gate opens",
    "when": "NATO captures Abu Musa Island",
    "text": "{by} have taken Abu Musa. NATO has its first island, and the Tunbs are 42 km away.",
    "effects": [
      "RSII will −2",
      "100 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "The Tunbs fall",
    "when": "NATO captures Tunb Island AFB",
    "text": "{by} have taken Greater Tunb. One of the RSII's boat bases is gone, and Bandar Lengeh is next.",
    "effects": [
      "RSII will −2",
      "100 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "Ashore on Qeshm",
    "when": "NATO captures Qeshm Island",
    "text": "NATO troops with {by} hold Qeshm's airfield. The guns of Bandar Abbas are across the channel.",
    "effects": [
      "RSII will −4",
      "150 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "The landing",
    "when": "NATO captures Bandar Lengeh",
    "text": "Bandar Lengeh is in NATO hands behind {by}. For the first time the war is on the Iranian mainland.",
    "effects": [
      "RSII will −5",
      "200 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "Bandar Abbas closed",
    "when": "Bandar Abbas Naval Base destroyed while RSII holds it",
    "text": "The naval base at Bandar Abbas is out of the war after {by} struck it. The islands' supply ships have nowhere to load.",
    "effects": [
      "RSII will −3",
      "RSII production: fuel −15%",
      "150 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "The shield goes blind",
    "when": "Isin HQ destroyed while RSII holds it",
    "text": "{by} have knocked out Isin HQ. The batteries round the Strait lose their picture and fight on their own.",
    "effects": [
      "RSII will −3",
      "NATO sees the defences round Isin HQ",
      "200 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "Sarkhun burns",
    "when": "Sarkhun Gas Plant destroyed while RSII holds it",
    "text": "{by} have put the Sarkhun gas plant out of action. The RSII's jets on the coast will feel it.",
    "effects": [
      "RSII production: fuel −20%",
      "100 points to the pilots credited"
    ]
  },
  {
    "side": "Blue",
    "title": "Musandam lost",
    "when": "RSII captures Khasab",
    "text": "The RSII has crossed the Strait. {by} have taken Khasab, and both shores of Hormuz are theirs.",
    "effects": [
      "NATO will −4",
      "150 points to the pilots credited"
    ]
  },
  {
    "side": "Blue",
    "title": "The Emirates breached",
    "when": "RSII captures Ras Al Khaimah Intl",
    "text": "RSII troops with {by} are in Ras Al Khaimah. The road to Dubai is open.",
    "effects": [
      "NATO will −5",
      "200 points to the pilots credited"
    ]
  },
  {
    "side": "Blue",
    "title": "Jebel Ali hit",
    "when": "Jebel Ali Port destroyed while NATO holds it",
    "text": "The port of Jebel Ali is out of action after a strike by {by}. NATO's convoys in the Gulf stop.",
    "effects": [
      "NATO will −3",
      "NATO production: fuel −15%",
      "150 points to the pilots credited"
    ]
  },
  {
    "side": "Blue",
    "title": "Magic goes quiet",
    "when": "Al Awir HQ destroyed while NATO holds it",
    "text": "{by} have knocked out Al Awir HQ. NATO's batteries round Dubai lose their picture and fight alone.",
    "effects": [
      "NATO will −3",
      "RSII sees the defences round Al Awir HQ",
      "200 points to the pilots credited"
    ]
  },
  {
    "side": "Red",
    "title": "Convoys on the bottom",
    "when": "5 RSII supply routes cut in an hour",
    "text": "{by} and others have stopped five of the RSII's supply runs in an hour. Its forward bases are on what they have.",
    "effects": [
      "RSII will −2",
      "100 points to the pilots credited"
    ]
  },
  {
    "side": "Blue",
    "title": "NATO's supply cut",
    "when": "5 NATO supply routes cut in an hour",
    "text": "{by} and others have stopped five of NATO's supply runs in an hour. Its forward bases are on what they have.",
    "effects": [
      "NATO will −2",
      "100 points to the pilots credited"
    ]
  }
]
