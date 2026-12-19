// Readable names for DCS units and weapons.
//
// bfdb records what DCS scripts see: unit type names (`S-200_Launcher`,
// `Kub 2P25 ln`) and weapon type names (`SA5V28`, `P_33E`). Players know
// them as `SA-5 S-200 "Gammon" LN` and `R-33 (AA-9 Amos)`. These turn the one
// into the other for display; filters, search and links keep the raw name.
//
// Units: DCS's own display names, harvested from the server's DCS install
// (mods included) into unitNames.json by bfweb/scripts/gen-unit-names.py.
// Weapons: DCS has no such table the server can read, so WEAPONS below is
// written by hand. It covers every weapon seen in a kill on both servers as
// of December 2026 and the common ones that have not been yet; anything else
// gets a tidied version of its type name (tidyWeapon).

import UNIT_NAMES from './unitNames.json'

const UNITS: Record<string, string> = UNIT_NAMES

/** A unit type's readable name; the type itself when DCS has none better. */
export function unitName(type: string | null | undefined): string {
  if (!type) return ''
  return UNITS[type] ?? type
}

/** NATO missile names, gun calibres and the rest, keyed by DCS weapon type. */
export const WEAPONS: Record<string, string> = {
  // ── Air-to-air ────────────────────────────────────────────────────────────
  AIM_7: 'AIM-7M Sparrow',
  AIM_7M: 'AIM-7M Sparrow',
  'AIM-7E': 'AIM-7E Sparrow',
  'AIM-7E-2': 'AIM-7E-2 Sparrow',
  'AIM-7F': 'AIM-7F Sparrow',
  'AIM-7MH': 'AIM-7MH Sparrow',
  'AIM-7P': 'AIM-7P Sparrow',
  AIM_9: 'AIM-9M Sidewinder',
  'AIM-9J': 'AIM-9J Sidewinder',
  'AIM-9L': 'AIM-9L Sidewinder',
  'AIM-9P': 'AIM-9P Sidewinder',
  'AIM-9P5': 'AIM-9P5 Sidewinder',
  AIM_9L: 'AIM-9L Sidewinder',
  AIM_9P: 'AIM-9P Sidewinder',
  AIM_9X: 'AIM-9X Sidewinder',
  AIM_120: 'AIM-120B AMRAAM',
  AIM_120C: 'AIM-120C AMRAAM',
  AIM_54A_Mk47: 'AIM-54A Phoenix',
  AIM_54A_Mk60: 'AIM-54A Phoenix',
  AIM_54C_Mk47: 'AIM-54C Phoenix',
  AIM_54C_Mk60: 'AIM-54C Phoenix',
  P_24R: 'R-24R (AA-7 Apex)',
  P_24T: 'R-24T (AA-7 Apex)',
  P_27P: 'R-27R (AA-10 Alamo)',
  P_27PE: 'R-27ER (AA-10 Alamo)',
  P_27T: 'R-27T (AA-10 Alamo)',
  P_27TE: 'R-27ET (AA-10 Alamo)',
  P_33E: 'R-33 (AA-9 Amos)',
  P_37: 'R-37 (AA-13 Axehead)',
  P_40R: 'R-40R (AA-6 Acrid)',
  P_40T: 'R-40T (AA-6 Acrid)',
  P_60: 'R-60 (AA-8 Aphid)',
  P_60M: 'R-60M (AA-8 Aphid)',
  P_73: 'R-73 (AA-11 Archer)',
  P_77: 'R-77 (AA-12 Adder)',
  R_3R: 'R-3R (AA-2 Atoll)',
  R_3S: 'R-3S (AA-2 Atoll)',
  R_13M: 'R-13M (AA-2 Atoll)',
  R_13M1: 'R-13M1 (AA-2 Atoll)',
  R_550: 'R.550 Magic',
  R_550_M1: 'R.550 Magic',
  MMagicII: 'R.550 Magic II',
  Matra_S530D: 'Super 530D',
  Matra_Super_530D: 'Super 530D',
  MICA_R: 'MICA-EM',
  MICA_T: 'MICA-IR',
  'PL-5EII': 'PL-5EII',
  'PL-8A': 'PL-8A',
  'PL-8B': 'PL-8B',
  'PL-12': 'PL-12',
  'SD-10': 'SD-10',
  Super_530D: 'Super 530D',
  // ── Air-to-ground: missiles ───────────────────────────────────────────────
  AGM_45A: 'AGM-45 Shrike',
  AGM_62: 'AGM-62 Walleye II',
  AGM_65A: 'AGM-65A Maverick',
  AGM_65B: 'AGM-65B Maverick',
  AGM_65D: 'AGM-65D Maverick',
  AGM_65E: 'AGM-65E Maverick',
  AGM_65F: 'AGM-65F Maverick',
  AGM_65G: 'AGM-65G Maverick',
  AGM_65H: 'AGM-65H Maverick',
  AGM_65K: 'AGM-65K Maverick',
  AGM_84A: 'AGM-84A Harpoon',
  AGM_84D: 'AGM-84D Harpoon',
  AGM_84E: 'AGM-84E SLAM',
  AGM_84H: 'AGM-84H SLAM-ER',
  AGM_84S: 'AGM-84S Harpoon',
  AGM_88: 'AGM-88 HARM',
  AGM_88C: 'AGM-88C HARM',
  AGM_114: 'AGM-114 Hellfire',
  AGM_114K: 'AGM-114K Hellfire',
  AGM_114L: 'AGM-114L Hellfire',
  AGM_122: 'AGM-122 Sidearm',
  AGM_154: 'AGM-154C JSOW',
  AGM_154A: 'AGM-154A JSOW',
  AGM_154B: 'AGM-154B JSOW',
  AGM_154C: 'AGM-154C JSOW',
  'AKD-10': 'AKD-10',
  ALARM: 'ALARM',
  Ataka_9M120: '9M120 Ataka',
  Ataka_9M120F: '9M120F Ataka',
  'C-802AK': 'C-802AK',
  'CM-802AKG': 'CM-802AKG',
  KONKURS: '9M113 Konkurs',
  'LD-10': 'LD-10',
  Vikhr: '9K121 Vikhr',
  Vikhr_M: '9K121 Vikhr-M',
  X_22: 'Kh-22 (AS-4 Kitchen)',
  X_25ML: 'Kh-25ML (AS-10 Karen)',
  X_25MP: 'Kh-25MP (AS-12 Kegler)',
  X_25MR: 'Kh-25MR (AS-10 Karen)',
  X_28: 'Kh-28 (AS-9 Kyle)',
  X_29L: 'Kh-29L (AS-14 Kedge)',
  X_29T: 'Kh-29T (AS-14 Kedge)',
  X_29TE: 'Kh-29TE (AS-14 Kedge)',
  X_31A: 'Kh-31A (AS-17 Krypton)',
  X_31P: 'Kh-31P (AS-17 Krypton)',
  X_35: 'Kh-35 (AS-20 Kayak)',
  X_58: 'Kh-58 (AS-11 Kilter)',
  X_59M: 'Kh-59M (AS-18 Kazoo)',
  X_65: 'Kh-65',
  // ── Air-to-ground: bombs and dispensers ───────────────────────────────────
  BDU_33: 'BDU-33 practice bomb',
  BDU_50LD: 'BDU-50LD practice bomb',
  BLU_107: 'BLU-107 Durandal',
  BetAB_500: 'BetAB-500 penetrator',
  BetAB_500ShP: 'BetAB-500ShP penetrator',
  CBU_87: 'CBU-87',
  CBU_97: 'CBU-97',
  CBU_99: 'CBU-99',
  CBU_103: 'CBU-103',
  CBU_105: 'CBU-105',
  FAB_100: 'FAB-100 bomb',
  FAB_250: 'FAB-250 bomb',
  FAB_500: 'FAB-500 bomb',
  FAB_1500: 'FAB-1500 bomb',
  GBU_10: 'GBU-10 Paveway II',
  GBU_12: 'GBU-12 Paveway II',
  GBU_16: 'GBU-16 Paveway II',
  GBU_24: 'GBU-24 Paveway III',
  GBU_27: 'GBU-27 Paveway III',
  GBU_28: 'GBU-28 Paveway III',
  GBU_31: 'GBU-31 JDAM',
  GBU_31_V_3B: 'GBU-31(V)3/B JDAM',
  GBU_32_V_2B: 'GBU-32 JDAM',
  GBU_38: 'GBU-38 JDAM',
  GBU_39: 'GBU-39 SDB',
  GBU_54_V_1B: 'GBU-54 Laser JDAM',
  KAB_500: 'KAB-500 guided bomb',
  KAB_500Kr: 'KAB-500Kr guided bomb',
  KAB_500L: 'KAB-500L guided bomb',
  KAB_1500Kr: 'KAB-1500Kr guided bomb',
  KAB_1500L: 'KAB-1500L guided bomb',
  'LS-6-500': 'LS-6-500 glide bomb',
  'LS-6-250': 'LS-6-250 glide bomb',
  Mk_20: 'Mk-20 Rockeye',
  Mk_81: 'Mk-81 bomb',
  Mk_82: 'Mk-82 bomb',
  Mk_82AIR: 'Mk-82 AIR bomb',
  Mk_82Y: 'Mk-82 Snakeye',
  Mk_82SnakeEye: 'Mk-82 Snakeye',
  Mk_83: 'Mk-83 bomb',
  Mk_84: 'Mk-84 bomb',
  ODAB_500PM: 'ODAB-500PM fuel-air bomb',
  RBK_250: 'RBK-250 cluster bomb',
  RBK_500AO: 'RBK-500 cluster bomb',
  RBK_500U: 'RBK-500U cluster bomb',
  SAB_100: 'SAB-100 flare bomb',
  'M77 submunitions': 'M77 submunitions',
  // ── Rockets ───────────────────────────────────────────────────────────────
  C_5: 'S-5 rocket',
  C_8: 'S-8KOM rocket',
  C_8CM: 'S-8 smoke rocket',
  C_8OFP2: 'S-8OFP2 rocket',
  C_13: 'S-13 rocket',
  C_24: 'S-24 rocket',
  C_25: 'S-25 rocket',
  HYDRA_70_M151: 'Hydra 70 M151',
  HYDRA_70_M229: 'Hydra 70 M229',
  HYDRA_70_M257: 'Hydra 70 illumination',
  HYDRA_70_M274: 'Hydra 70 practice',
  HYDRA_70_MK1: 'Hydra 70 Mk1',
  HYDRA_70_MK5: 'Hydra 70 Mk5 HEAT',
  HYDRA_70_WTU1B: 'Hydra 70 practice',
  'APKWS_M151': 'APKWS M151',
  'Zuni_127': 'Zuni 5" rocket',
  'SNEB_TYPE253_F1B': 'SNEB rocket',
  // ── Surface-to-air: missiles ──────────────────────────────────────────────
  FIM_92: 'FIM-92 Stinger',
  FIM_92C: 'FIM-92C Stinger',
  HAWK_RAKETA: 'MIM-23 Hawk',
  'HHQ-9': 'HQ-9',
  'HQ-7': 'HQ-7',
  Igla_1E: 'Igla-1 (SA-16)',
  Igla_S: 'Igla-S (SA-24)',
  MIM_104: 'MIM-104 Patriot',
  MIM_72G: 'MIM-72G Chaparral',
  'NASAMS_AIM_120C': 'NASAMS AIM-120C',
  RAPIER: 'Rapier',
  ROLAND_R: 'Roland',
  SA2V755: 'SA-2 V-755',
  SA2V759: 'SA-2 V-759',
  SA3M9M: 'SA-6 3M9M',
  SA48N6: 'SA-10 48N6',
  SA57E6: 'SA-22 57E6',
  SA5B27: 'SA-3 5V27',
  SA5B55: 'SA-10 5V55',
  SA5V28: 'SA-5 5V28',
  SA9M31: 'SA-9 9M31',
  SA9M311: 'SA-19 9M311',
  SA9M317: 'SA-17 9M317',
  SA9M33: 'SA-8 9M33',
  SA9M330: 'SA-15 9M330',
  SA9M333: 'SA-13 9M333',
  SA9M338K: 'SA-15 9M338K',
  SA9M38M1: 'SA-11 9M38M1',
  SA9M82: 'SA-23 9M82',
  SA9M83: 'SA-12 9M83',
  SA_IRIS_T_SL: 'IRIS-T SLM',
  SM_1: 'SM-1 Standard',
  SM_2: 'SM-2 Standard',
  SM_2ER: 'SM-2ER Standard',
  SM_6: 'SM-6 Standard',
  'Sea_Sparrow': 'RIM-7 Sea Sparrow',
  // ── Surface-to-surface ────────────────────────────────────────────────────
  '9M723_HE': 'Iskander 9M723 HE',
  '9N722': 'Iskander 9N722 cluster',
  M31: 'M31 GMLRS rocket',
  P_500: 'P-500 Bazalt (SS-N-12)',
  P_700: 'P-700 Granit (SS-N-19)',
  REFLEX: '9M119 Refleks',
  SVIR: '9M119 Svir',
  'Scud_B': 'Scud-B',
  TOW: 'BGM-71 TOW',
  TOW2: 'BGM-71 TOW-2',
  'BGM_109B': 'BGM-109 Tomahawk',
  // ── Guns, by calibre ──────────────────────────────────────────────────────
  '5_56x45': '5.56 mm rifle',
  '5_56x45_NOtr': '5.56 mm rifle',
  '7_62x39': '7.62 mm rifle',
  '7_62x51': '7.62 mm MG',
  '7_62x51tr': '7.62 mm MG (tracer)',
  '7_62x54': '7.62 mm PK MG',
  '7_62x54_NOTRACER': '7.62 mm PK MG',
  M2_12_7: '.50 cal M2',
  M2_12_7_T: '.50 cal M2 (tracer)',
  KPVT_14_5: '14.5 mm KPVT',
  KPVT_14_5_T: '14.5 mm KPVT (tracer)',
  Utes_12_7x108: '12.7 mm Utes',
  Utes_12_7x108_T: '12.7 mm Utes (tracer)',
  M197_20: '20 mm M197',
  M246_20_HE_gr: '20 mm Vulcan HE',
  M61_20_AP: '20 mm M61 AP',
  M61_20_AP_gr: '20 mm M61 AP',
  M61_20_HE: '20 mm M61 HE',
  M61_20_HE_gr: '20 mm M61 HE',
  M61_20_PGU28: '20 mm M61 PGU-28',
  GSH23_23_AP: '23 mm GSh-23 AP',
  GSH23_23_HE_T: '23 mm GSh-23 HE',
  '2A7_23_AP': '23 mm ZSU AP',
  '2A7_23_HE': '23 mm ZSU HE',
  M242_25_AP_M791: '25 mm Bushmaster AP',
  M242_25_HE_M792: '25 mm Bushmaster HE',
  '2A38_30_AP': '30 mm 2A38 AP',
  '2A38_30_HE': '30 mm 2A38 HE',
  '2A42_30_AP': '30 mm 2A42 AP',
  '2A42_30_HE': '30 mm 2A42 HE',
  GAU_8_30_AP: '30 mm GAU-8 AP',
  GAU_8_30_HE: '30 mm GAU-8 HE',
  GSH_30_1: '30 mm GSh-30-1',
  M230_30: '30 mm M230',
  KDA_35_HE: '35 mm Oerlikon HE',
  PG_16V: '73 mm 2A28',
  AK100_100: '100 mm AK-100',
  '53-UBR-281U': '100 mm AP (UBR-281)',
  '53-UOR-281U': '100 mm HE (UOR-281)',
  DM12_L55_120mm_HEAT_MP_T: '120 mm DM12 HEAT',
  DM53_120_AP: '120 mm DM53 APFSDS',
  M256_120_AP: '120 mm M829 APFSDS',
  M256_120_HE: '120 mm M830 HEAT',
  M339_120mm_HEAT_MP_T: '120 mm M339 HEAT',
  '2A46M_125_AP': '125 mm APFSDS',
  '2A46M_125_HE': '125 mm HE',
  '3BM59_125_AP': '125 mm 3BM59 APFSDS',
  ZTZ_125_AP: '125 mm ZTZ APFSDS',
  ZTZ_125_HE: '125 mm ZTZ HE',
  M185_155: '155 mm howitzer',
}

/**
 * A weapon type with no entry, made presentable: Soviet `P_`/`X_`/`C_`
 * prefixes read as R-/Kh-/S-, `AGM_88` as AGM-88, and drop tanks
 * (`FuelTank_370`, `PTB_800_MIG21`, warehouse stock) as fuel tanks.
 */
export function tidyWeapon(code: string): string {
  const tank = /^(?:FuelTank|PTB)_(\d+)/i.exec(code)
  if (tank) return `${tank[1]} L fuel tank`
  return code
    .replace(/^P_(\d)/, 'R-$1')
    .replace(/^X_(\d)/, 'Kh-$1')
    .replace(/^C_(\d)/, 'S-$1')
    .replace(/^([A-Za-z]+)_(\d)/, '$1-$2')
    .replace(/_/g, ' ')
    .trim()
}

/**
 * A weapon's readable name. Collisions and crashes record the aircraft as the
 * weapon, so a unit type reads as that unit.
 */
export function weaponName(code: string | null | undefined): string {
  if (!code) return ''
  return WEAPONS[code] ?? UNITS[code] ?? tidyWeapon(code)
}

/** Both names of a thing, for search: the readable one and DCS's. */
export function searchable(raw: string | null | undefined, shown: string): string {
  return raw && raw !== shown ? `${shown} ${raw}` : shown
}

export type NewsLike = { body?: string[] | null; items: { text: string; vars?: Record<string, string> }[] }

/** bfdb writes the weapon of the day into the news by DCS's code ("the
 *  SA9M311 did more work..."), in its sentences and in the written dispatch.
 *  The same day with that code read as players say it. */
export function readableNewsDay<T extends NewsLike>(day: T): T {
  const swaps: [RegExp, string][] = []
  for (const it of day.items) {
    const code = it.vars?.weapon
    if (!code || weaponName(code) === code) continue
    const esc = code.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
    swaps.push([new RegExp(`(?<![\\w-])${esc}(?![\\w-])`, 'g'), weaponName(code)])
  }
  if (swaps.length === 0) return day
  const fix = (s: string) => swaps.reduce((t, [re, name]) => t.replace(re, name), s)
  return {
    ...day,
    body: day.body?.map(fix),
    items: day.items.map(it => ({ ...it, text: fix(it.text) })),
  } as T
}
