// The Southern Flank's theatre, for its charts: the server tile's
// (TileArt.tsx) and the page's situation map. The coast, ridges, rivers and
// supply routes are traced roughly by hand, as (latitude, longitude): close
// enough to know the coast by its shape, not survey data. The objectives are
// the campaign's own, with the positions its server publishes
// (/api/objectives), as briefed: NATO holding western Georgia from Batumi to
// Kutaisi and up the coast to Gagra. Live owners replace these when the
// server is up.

export type LatLon = [number, number]

export type ObjKind = 'airbase' | 'command' | 'logistics' | 'factory' | 'naval' | 'fob' | 'farp' | 'fleet'
export type Owner = 'Blue' | 'Red' | 'Neutral'

export interface TheatreObjective {
  name: string
  kind: ObjKind
  owner: Owner
  at: LatLon
}

/** The server's kind names ("Logistics Hub") as the map's. */
export function objKind(kind: string): ObjKind {
  const k = kind.toLowerCase()
  if (k.startsWith('air')) return 'airbase'
  if (k.startsWith('command')) return 'command'
  if (k.startsWith('logistics')) return 'logistics'
  if (k.startsWith('factory')) return 'factory'
  if (k.startsWith('naval')) return 'naval'
  if (k.startsWith('farp')) return 'farp'
  if (k.startsWith('carrier')) return 'fleet'
  return 'fob'
}

export const KIND_NAME: Record<ObjKind, string> = {
  airbase: 'Airbase', command: 'Command centre', logistics: 'Logistics hub', factory: 'Factory',
  naval: 'Naval base', fob: 'FOB', farp: 'FARP', fleet: 'Fleet',
}

const o = (name: string, kind: ObjKind, owner: Owner, lat: number, lon: number): TheatreObjective =>
  ({ name, kind, owner, at: [lat, lon] })

export const OBJECTIVES: TheatreObjective[] = [
  o('Batumi', 'airbase', 'Blue', 41.61, 41.6),
  o('Batumi port', 'logistics', 'Blue', 41.65, 41.659),
  o('Batumi oil terminal', 'factory', 'Blue', 41.843, 41.802),
  o('Kobuleti', 'airbase', 'Blue', 41.93, 41.863),
  o('Poti', 'naval', 'Blue', 42.158, 41.678),
  o('Ozurgeti', 'fob', 'Blue', 41.937, 42.014),
  o('Senaki-Kolkhi', 'airbase', 'Blue', 42.241, 42.048),
  o('Samtredia', 'logistics', 'Blue', 42.175, 42.336),
  o('Lanchhuti', 'fob', 'Blue', 42.108, 42.026),
  o('Martvili', 'fob', 'Blue', 42.401, 42.376),
  o('Zugdidi', 'fob', 'Blue', 42.534, 41.851),
  o('Enguri dam', 'factory', 'Blue', 42.703, 42.043),
  o('Kutaisi', 'airbase', 'Blue', 42.178, 42.481),
  o('Kutaisi city', 'command', 'Blue', 42.267, 42.697),
  o('Tkibuli', 'fob', 'Blue', 42.359, 43.005),
  o('Zestafoni', 'logistics', 'Blue', 42.111, 43.038),
  o('Chiatura', 'factory', 'Blue', 42.294, 43.271),
  o('Sachhere', 'fob', 'Blue', 42.341, 43.42),
  o('Ambrolauri', 'fob', 'Blue', 42.526, 43.159),
  o('Ochamchire', 'fob', 'Blue', 42.729, 41.484),
  o('Sukhumi-Babushara', 'airbase', 'Blue', 42.861, 41.125),
  o('Gudauta', 'airbase', 'Blue', 43.114, 40.57),
  o('Gagra', 'fob', 'Blue', 43.212, 40.285),
  o('Sukhumi', 'logistics', 'Blue', 43.011, 40.999),
  o('Gali', 'fob', 'Blue', 42.625, 41.728),
  o('Oni', 'fob', 'Blue', 42.584, 43.436),
  o('Mestia', 'fob', 'Blue', 43.05, 42.73),
  o('Abasha', 'fob', 'Blue', 42.22, 42.192),
  o('Surami tunnel', 'logistics', 'Red', 41.986, 43.604),
  o('Gori', 'logistics', 'Red', 41.984, 44.11),
  o('Tskhinvali', 'fob', 'Red', 42.229, 43.982),
  o('Kazbegi', 'fob', 'Red', 42.626, 44.617),
  o('Tbilisi', 'command', 'Red', 41.736, 44.826),
  o('Tbilisi-Lochini', 'airbase', 'Red', 41.667, 44.956),
  o('Vaziani', 'airbase', 'Red', 41.629, 45.027),
  o('Sochi-Adler', 'airbase', 'Red', 43.445, 39.941),
  o('Tuapse refinery', 'factory', 'Red', 44.103, 39.087),
  o('Novorossiysk', 'naval', 'Red', 44.668, 37.778),
  o('Krasnodar refinery', 'factory', 'Red', 45.052, 39.086),
  o('Krymsk', 'airbase', 'Red', 44.968, 37.995),
  o('Anapa-Vityazevo', 'airbase', 'Red', 45.005, 37.348),
  o('Gelendzhik', 'airbase', 'Red', 44.573, 38.011),
  o('Krasnodar-Center', 'airbase', 'Red', 45.087, 38.94),
  o('Krasnodar-Pashkovsky', 'airbase', 'Red', 45.038, 39.188),
  o('Maykop-Khanskaya', 'airbase', 'Red', 44.681, 40.035),
  o('Mozdok', 'airbase', 'Red', 43.792, 44.606),
  o('Mineralnye Vody', 'airbase', 'Red', 44.228, 43.081),
  o('Nalchik', 'airbase', 'Red', 43.514, 43.636),
  o('Krasnodar', 'logistics', 'Red', 45.054, 39.0),
  o('Sochi', 'logistics', 'Red', 43.605, 39.721),
  o('Pyatigorsk', 'logistics', 'Red', 44.053, 43.048),
  o('Alagir', 'fob', 'Red', 43.075, 44.244),
  o('Baksan', 'fob', 'Red', 43.698, 43.548),
  o('Cherkessk', 'fob', 'Red', 44.188, 42.025),
  o('Belorechensk', 'fob', 'Red', 44.782, 39.893),
  o('Beslan', 'airbase', 'Red', 43.206, 44.606),
  o('Ordzhonikidze', 'logistics', 'Red', 43.03, 44.68),
  // The fleets move, so the server gives them no position: drawn on station.
  o('CVBG', 'fleet', 'Blue', 41.78, 40.95),
  o('Tarawa ARG', 'fleet', 'Blue', 42.38, 41.05),
  o('Black Sea Fleet', 'fleet', 'Red', 43.95, 38.2),
]

/**
 * The Black Sea, from the Taman peninsula round to the Turkish coast. Its
 * ends run off the map to the west; it is closed there.
 */
export const BLACK_SEA: LatLon[] = [
  [45.1, 36.5], [45.1, 36.9], [45.05, 37.05], [44.97, 37.22], [44.89, 37.31], [44.8, 37.38], [44.72, 37.47],
  [44.66, 37.62], [44.62, 37.8], [44.62, 37.92], [44.56, 37.99], [44.53, 38.08], [44.47, 38.22], [44.39, 38.45],
  [44.32, 38.7], [44.2, 38.9], [44.09, 39.07], [43.92, 39.33], [43.76, 39.52], [43.58, 39.72], [43.43, 39.93],
  [43.33, 40.13], [43.25, 40.24], [43.19, 40.27], [43.16, 40.33], [43.1, 40.6], [43.08, 40.82], [43.02, 40.97],
  [42.86, 41.1], [42.72, 41.45], [42.55, 41.53], [42.39, 41.56], [42.25, 41.62], [42.15, 41.65], [42.0, 41.73],
  [41.83, 41.77], [41.65, 41.63], [41.6, 41.58], [41.52, 41.53], [41.4, 41.4], [41.3, 41.2], [41.17, 40.9],
  [41.05, 40.55], [41.02, 40.25], [41.0, 39.75], [41.04, 39.35], [41.05, 39.0], [40.94, 38.45], [40.98, 38.0],
  [41.02, 37.6], [41.13, 37.3], [41.22, 37.0], [41.25, 36.5],
]

/** A corner of the Sea of Azov, beyond the Taman peninsula. */
export const AZOV: LatLon[] = [[45.8, 36.5], [45.42, 36.5], [45.36, 36.9], [45.3, 37.15], [45.3, 37.4], [45.42, 37.65], [45.8, 38.0]]

/** The Greater Caucasus' main crest, and the Likhi range across Georgia (the Surami pass). */
export const RIDGES: LatLon[][] = [
  [[44.75, 37.95], [44.55, 38.45], [44.3, 39.2], [44.05, 39.75], [43.9, 40.1], [43.7, 40.6], [43.5, 41.1], [43.35, 41.7],
    [43.25, 42.2], [43.15, 42.7], [42.95, 43.3], [42.8, 43.9], [42.72, 44.4], [42.6, 44.9], [42.4, 45.4]],
  [[42.42, 43.5], [42.18, 43.56], [41.92, 43.47]],
]

export const PEAKS: { name: string; at: LatLon; m: number }[] = [
  { name: 'Elbrus', at: [43.35, 42.44], m: 5642 },
  { name: 'Kazbek', at: [42.7, 44.52], m: 5047 },
]

export const RIVERS: { name: string; pts: LatLon[] }[] = [
  { name: 'Rioni', pts: [[42.55, 43.25], [42.5, 43.05], [42.4, 42.85], [42.27, 42.7], [42.18, 42.55], [42.15, 42.3], [42.18, 42.05], [42.15, 41.66]] },
  { name: 'Enguri', pts: [[43.05, 42.75], [42.95, 42.4], [42.78, 42.05], [42.6, 41.85], [42.39, 41.57]] },
  { name: 'Kura', pts: [[41.84, 43.4], [41.93, 43.7], [41.98, 44.1], [41.88, 44.6], [41.7, 44.8], [41.55, 45.05], [41.4, 45.4]] },
  { name: 'Kuban', pts: [[44.22, 42.05], [44.63, 41.94], [44.99, 41.12], [45.44, 40.57], [45.21, 39.69], [45.03, 38.98], [45.1, 38.3], [45.25, 37.6], [45.3, 37.4]] },
  { name: 'Terek', pts: [[42.66, 44.64], [43.03, 44.67], [43.3, 44.4], [43.6, 44.1], [43.74, 44.6], [43.65, 45.4]] },
]

/** The Front's supply lines, which NATO's orders are to cut. */
export const ROUTES: { name: string; rail?: boolean; pts: LatLon[] }[] = [
  {
    name: 'Coastal railway and the Surami tunnel',
    rail: true,
    pts: [[44.1, 39.1], [43.9, 39.37], [43.6, 39.76], [43.45, 39.97], [43.3, 40.26], [43.12, 40.63], [43.02, 41.03],
      [42.74, 41.49], [42.51, 41.87], [42.27, 42.06], [42.16, 42.34], [42.2, 42.7], [42.11, 43.04], [41.99, 43.6],
      [41.98, 44.11], [41.84, 44.72], [41.72, 44.8]],
  },
  { name: 'Roki road', pts: [[42.23, 43.97], [42.53, 44.12], [43.04, 44.22]] },
  { name: 'Georgian Military Road', pts: [[41.74, 44.8], [41.85, 44.72], [42.1, 44.7], [42.45, 44.56], [42.66, 44.64], [43.03, 44.68]] },
]

/** The page's map: the whole theatre, Anapa to Vaziani. */
export const THEATRE = { west: 37.0, east: 45.3, north: 45.35, south: 41.05 }
/** Projected units per degree of latitude. */
export const SCALE = 100
const COS = Math.cos((43 * Math.PI) / 180)

/** (lat, lon) to map units, north up, with x from THEATRE.west and y from THEATRE.north. */
export function project([lat, lon]: LatLon): [number, number] {
  return [+((lon - THEATRE.west) * COS * SCALE).toFixed(1), +((THEATRE.north - lat) * SCALE).toFixed(1)]
}

/** The theatre's full extent in map units. */
export const THEATRE_SIZE = project([THEATRE.south, THEATRE.east])

export function linePath(pts: LatLon[]): string {
  return `M${pts.map(p => project(p).join(' ')).join(' L')}`
}

/** The sea, closed off the map's west edge. */
export function seaPath(pts: LatLon[]): string {
  return `${linePath(pts)} Z`
}

/** About how far an objective's hold reaches, in map units, for the shaded territory. */
export function holdRadius(kind: ObjKind): number {
  if (kind === 'command') return 26
  if (kind === 'airbase' || kind === 'logistics') return 21
  if (kind === 'naval' || kind === 'factory') return 17
  return 14
}
