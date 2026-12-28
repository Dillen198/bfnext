// The shape of rangeChart.ts, which bfsite/scripts/gen-range-chart.py writes
// from the range mission's layout. Points are (lon, lat).

/** The page's colour classes (k-<kind> in bfsite's range.css). */
export type ChartKind =
  | 'ag' | 'cas' | 'threat' | 'gunnery' | 'helo' | 'aa' | 'bvr' | 'duel' | 'tanker'
  | 'carrier' | 'ship' | 'hot' | 'ew' | 'low'

export type ChartGroup = 'Air-to-air' | 'Refuelling' | 'Air-to-ground' | 'Threat' | 'Guam' | 'At sea'

export interface ChartSector {
  id: string
  name: string
  kind: string
  group: string
  /** Real special use airspace: drawn as a thin outline, as on F10. */
  airspace: boolean
  dashed: boolean
  geom: string
  pts: number[][]
  purpose: string
  /** Frequencies, for the tankers and the carrier. */
  tag?: string
}

export interface RangeChartData {
  fdm: number[]
  fields: Record<string, number[]>
  sectors: ChartSector[]
}
