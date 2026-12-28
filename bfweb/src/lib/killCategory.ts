// Kill-feed target categories. bfdb decides them from the engine's unit tags
// (`news::loss_category`); the type-name guess is only for an older bfdb that
// does not send one.

export type TargetLabel =
  | 'AIRCRAFT' | 'HELO' | 'NAVAL' | 'AIR DEF' | 'RADAR' | 'ARTY'
  | 'ARMOR' | 'APC' | 'INF' | 'VEHICLE' | 'STRUCT' | 'GND'

/** bfdb's category names (`news::loss_category`) as this page labels them. */
export const SERVER_LABEL: Record<string, TargetLabel> = {
  AIRCRAFT: 'AIRCRAFT', HELO: 'HELO', NAVAL: 'NAVAL', 'AIR DEF': 'AIR DEF', RADAR: 'RADAR',
  ARTY: 'ARTY', ARMOR: 'ARMOR', APC: 'APC', INFANTRY: 'INF', LOGISTICS: 'VEHICLE', GROUND: 'GND',
}

/**
 * Guess a category from the DCS type name, for a bfdb too old to send one.
 * Air defence is tried before helicopters on purpose: "SA-11 Buk LN 9A310M1"
 * starts with "sa-", which the helicopter patterns used to claim, so a Buk
 * read as a HELO kill. And no bare "hawk": that is the MIM-23 SAM far more
 * often than the trainer.
 */
export function guessTargetLabel(targetType: string | null): TargetLabel {
  const t = (targetType ?? '').toLowerCase()
  if (!t) return 'GND'
  if (/\bmi-\d|\buh-\d|\bah-\d|\bch-\d|\bka-\d|\boh-?58|sa-?342|gazelle|huey|apache|blackhawk|chinook|hind\b|havoc|hokum|seahawk|lynx|helicopter|rotary/.test(t))
    return 'HELO'
  if (/\bsa-\d|s-300|s-400|patriot|\bhawk (ln|tr|sr|pcp|cwar)|mim-23|roland|gepard|tunguska|shilka|\bzsu|\bzu-23|flak|\baaa\b|vulcan|linebacker|avenger|chaparral|strela|\btor\b|\bbuk\b|\bkub\b|\bosa\b|iris-t|nasams|rapier|\bhq-\d|manpad|stinger|igla|air.def/.test(t))
    return 'AIR DEF'
  if (/\bf-\d|\bfa-?18|\bf\/a-|\bjf-17|\bmig-\d|\bsu-\d|\ba-10|\bav-?8|\bc-1[37]|\bkc-|\be-[23]|\bb-(1|52)|\btu-\d|\bil-\d|\ban-\d|\byak-\d|\bl-39|\bmb-339|\bc-101|\bm-2000|\bj-11|ajs37|eurofighter|typhoon|tornado|rafale|gripen|mirage|hornet|viper|eagle|flanker|fulcrum|frogfoot|fencer|foxbat|foxhound|warthog|harrier|phantom|hercules|globemaster|awacs|bomber|fighter/.test(t))
    return 'AIRCRAFT'
  if (/ship|boat|frigate|destroyer|cruiser|carrier|corvette|naval|\blha|\bcvn|\bddg|\bffg|slava|kuznetsov|perry/.test(t))
    return 'NAVAL'
  if (/radar|\bewr\b|55g6|1l13|p-19|dog ear/.test(t)) return 'RADAR'
  if (/\b2s\d|m109|paladin|pzh|as-90|caesar|howitzer|mlrs|m270|himars|bm-2[17]|bm-30|smerch|uragan|grad|mortar|firtina|dana/.test(t))
    return 'ARTY'
  if (/\bt-\d{2,3}|\bm1a|m60|leopard|challenger|abrams|merkava|leclerc|\bmbt\b|tank/.test(t)) return 'ARMOR'
  if (/\bbmp|\bbtr|\bbmd|mtlb|bradley|marder|warrior|cv90|stryker|\blav-|m113|\bvab\b|\bapc\b|\bifv\b/.test(t)) return 'APC'
  if (/infantry|soldier|troop|paratrooper|sniper/.test(t)) return 'INF'
  if (/truck|supply|ural|kamaz|\bzil|hemtt|fmtv|m939|logistic|cargo|tigr|humvee|hmmwv|land rover|fuel/.test(t))
    return 'VEHICLE'
  if (/building|structure|depot|hangar|bunker|farp|warehouse|ammo|command post/.test(t)) return 'STRUCT'
  return 'GND'
}
