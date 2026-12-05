// The southern Marianas, for the range's charts: the server tile's
// (TileArt.tsx) and the range page's hero. Traced roughly by hand from the
// chart, as (longitude, latitude): close enough to know each island by its
// shape, not survey data.

export type LonLat = [number, number]

export interface Island {
  name: string
  pts: LonLat[]
  /** Where its name goes, if it gets one. */
  label?: LonLat
  /** 'end' sets the name to the left of `label`. */
  anchor?: 'end'
  /** The tile draws Guam, Rota and the northern three as separate insets. */
  group: 'guam' | 'rota' | 'north'
}

export const MARIANAS: Island[] = [
  {
    name: 'Guam',
    group: 'guam',
    label: [144.99, 13.4],
    pts: [
      [144.86, 13.65], [144.92, 13.64], [144.95, 13.59], [144.93, 13.54], [144.87, 13.49], [144.81, 13.45],
      [144.79, 13.4], [144.77, 13.34], [144.76, 13.28], [144.72, 13.24], [144.68, 13.25], [144.66, 13.3],
      [144.66, 13.37], [144.65, 13.42], [144.62, 13.44], [144.67, 13.45], [144.71, 13.47], [144.76, 13.49],
      [144.8, 13.53], [144.82, 13.59], [144.84, 13.63],
    ],
  },
  {
    name: 'Rota',
    group: 'rota',
    label: [145.33, 14.14],
    pts: [[145.12, 14.14], [145.16, 14.13], [145.22, 14.14], [145.29, 14.17], [145.27, 14.19], [145.2, 14.18], [145.15, 14.18], [145.12, 14.16]],
  },
  { name: 'Aguijan', group: 'north', pts: [[145.53, 14.85], [145.57, 14.85], [145.56, 14.865], [145.53, 14.86]] },
  {
    name: 'Tinian',
    group: 'north',
    label: [145.55, 14.99],
    anchor: 'end',
    pts: [[145.63, 15.1], [145.66, 15.07], [145.67, 15.02], [145.65, 14.96], [145.62, 14.93], [145.59, 14.94], [145.58, 14.99], [145.59, 15.05], [145.61, 15.09]],
  },
  {
    name: 'Saipan',
    group: 'north',
    label: [145.87, 15.2],
    pts: [[145.82, 15.28], [145.83, 15.24], [145.8, 15.17], [145.77, 15.12], [145.73, 15.1], [145.71, 15.13], [145.71, 15.17], [145.74, 15.21], [145.78, 15.26]],
  },
]

/**
 * Farallon de Medinilla, R-7201's target island: about 4 km by 600 m, lying
 * along 029, wider at the north end. Off the tile's sheet, so not in MARIANAS.
 */
export const FDM_ISLAND: LonLat[] = [
  [146.069, 16.0327], [146.067, 16.0236], [146.0625, 16.0157], [146.0573, 16.0082],
  [146.0509, 16.0013], [146.0537, 16.0101], [146.0576, 16.0183], [146.0621, 16.0262],
]

/** Andersen AFB, on Guam's northern plateau. */
export const ANDERSEN: LonLat = [144.93, 13.58]
/** Tinian's target arrays (TN-1, TN-2). */
export const TINIAN_RANGE: LonLat = [145.62, 15.0]

/** An SVG path for an island, through a projection from (lon, lat) to chart units. */
export function islandPath(pts: LonLat[], at: (lon: number, lat: number) => [number, number]): string {
  return `M${pts.map(([lon, lat]) => at(lon, lat).join(' ')).join(' L')} Z`
}
