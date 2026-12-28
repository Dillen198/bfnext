import './germanyMap.css'

// Germany '91's situation map: both Germanies with the inner-German border
// as the front, drawn as the fortified strip it was (the raked strip, the
// fence, the striped posts), each side's ground washed in its colour, the
// cities and stocks each side fights for, and the Pact's four thrusts
// against NATO's hold lines. Schematic: the lines are traced by hand from
// real coordinates, good to a few kilometres. The page draws the whole
// front; the server tile (TileArt.tsx) a strip across the middle of it.
// Colours and faces come from the --gm-* variables of whoever draws it
// (germany91.css on the page, tiles.css on the tile); germanyMap.css has
// the Iron Curtain's as fallbacks.

type LonLat = [number, number]

/** Lon/lat to map units: 100 to a degree of latitude, north up (62.2 to a degree of longitude at 51.5°N). */
const P = ([lon, lat]: LonLat): [number, number] => [+((lon - 6) * 62.2).toFixed(1), +((55 - lat) * 100).toFixed(1)]
const line = (pts: LonLat[]) => pts.map((p, i) => `${i ? 'L' : 'M'}${P(p).join(' ')}`).join(' ')
const shape = (pts: LonLat[]) => `${line(pts)} Z`

/** The inner-German border, from the Baltic at Priwall to the Czech frontier above Hof. */
const IGB: LonLat[] = [
  [10.9, 53.96], [10.75, 53.75], [10.95, 53.55], [10.6, 53.37], [11.0, 53.25], [11.55, 53.05], [11.2, 52.9],
  [10.85, 52.85], [10.75, 52.6], [11.0, 52.4], [11.0, 52.22], [10.7, 52.0], [10.55, 51.75], [10.4, 51.6],
  [10.2, 51.45], [10.0, 51.3], [9.95, 51.05], [10.05, 50.85], [9.95, 50.6], [10.25, 50.4], [10.75, 50.3],
  [11.25, 50.45], [11.6, 50.4], [12.1, 50.3],
]

/** The western frontier, the French border on the Rhine north to the Dollart. */
const WEST: LonLat[] = [
  [8.2, 48.98], [7.6, 49.05], [7.0, 49.15], [6.4, 49.5], [6.1, 50.1], [6.4, 50.3], [6.1, 50.75], [6.0, 51.0],
  [6.2, 51.5], [6.0, 51.85], [6.9, 52.2], [6.7, 52.45], [7.0, 52.6], [7.2, 53.0], [7.05, 53.25],
]
/** The North Sea coast, the Dollart to the Danish border. */
const NORTH_SEA: LonLat[] = [
  [7.05, 53.25], [7.2, 53.6], [7.9, 53.72], [8.1, 53.5], [8.55, 53.55], [8.7, 53.87], [9.0, 53.88], [8.9, 54.1],
  [8.85, 54.3], [9.0, 54.5], [8.6, 54.9],
]
/** The Danish border. */
const DENMARK: LonLat[] = [[8.6, 54.9], [9.45, 54.82]]
/** The Baltic coast, Flensburg to Priwall, then Priwall to the Oder mouth. */
const BALTIC_W: LonLat[] = [[9.45, 54.82], [9.9, 54.6], [10.15, 54.35], [10.8, 54.3], [11.1, 54.45], [10.9, 54.0], [10.9, 53.96]]
const BALTIC_E: LonLat[] = [
  [10.9, 53.96], [11.45, 53.95], [12.1, 54.18], [12.5, 54.4], [13.1, 54.3], [13.4, 54.65], [13.7, 54.3], [14.0, 54.05], [14.25, 53.92],
]
/** The Oder and Neisse. */
const ODER: LonLat[] = [[14.25, 53.92], [14.4, 53.3], [14.15, 52.85], [14.6, 52.6], [14.7, 52.1], [14.75, 51.5], [15.0, 51.0]]
/** Czechoslovakia: the GDR's frontier, then the Federal Republic's. */
const CSSR_E: LonLat[] = [[15.0, 51.0], [14.3, 50.88], [13.5, 50.6], [12.9, 50.4], [12.1, 50.3]]
const CSSR_W: LonLat[] = [[12.1, 50.3], [12.5, 49.9], [12.4, 49.6], [13.0, 49.3], [13.8, 48.8]]
/** Below the map's edge, to close the two Germanies. */
const SOUTH: LonLat[] = [[13.8, 48.4], [8.2, 48.4]]

const rev = <T,>(a: T[]) => [...a].reverse()
/** Each side's ground on 14 September: everything west of the border NATO's, everything east the Pact's. */
const FRG = [...WEST, ...NORTH_SEA, ...DENMARK, ...BALTIC_W, ...IGB, ...CSSR_W, ...SOUTH]
const GDR = [...BALTIC_E, ...ODER, ...CSSR_E, ...rev(IGB)]

/** The seas, closed off the map's edge. */
const SEAS: LonLat[][] = [
  [[5.5, 53.45], [6.5, 53.45], ...NORTH_SEA, [8.45, 55.6], [5.5, 55.6]],
  [...BALTIC_W, ...BALTIC_E, [15.0, 54.05], [15.6, 54.18], [15.6, 55.6], [9.75, 55.6], [9.7, 55.0]],
]
/** Lolland and Falster, Denmark's islands off Rostock. */
const ISLANDS: LonLat[][] = [
  [[11.05, 54.85], [11.2, 54.72], [11.55, 54.65], [11.9, 54.57], [12.1, 54.72], [12.0, 54.95], [11.6, 54.86], [11.25, 54.95]],
]

const RIVERS: { name: string; pts: LonLat[]; at: LonLat; rot?: number }[] = [
  {
    name: 'Elbe',
    pts: [[8.85, 53.9], [9.5, 53.62], [10.0, 53.53], [10.6, 53.37], [11.0, 53.18], [11.6, 53.0], [11.9, 52.85], [11.7, 52.55],
      [11.65, 52.13], [11.95, 51.95], [12.25, 51.85], [12.65, 51.87], [13.15, 51.6], [13.7, 51.05], [14.25, 50.85]],
    at: [12.75, 51.78], rot: 30,
  },
  {
    name: 'Rhine',
    pts: [[6.1, 51.85], [6.75, 51.45], [6.95, 50.94], [7.1, 50.73], [7.6, 50.36], [7.9, 50.0], [8.27, 50.0], [8.45, 49.49], [8.4, 49.0], [7.95, 48.6]],
    at: [7.2, 50.6], rot: -55,
  },
]

type Side = 'nato' | 'pact'
type Kind = 'city' | 'hub' | 'fuel' | 'hq' | 'air' | 'factory' | 'naval' | 'fleet'

export interface GermanyPlace {
  name: string
  at: LonLat
  side: Side
  kind: Kind
  /** What it is, for the page's readout. */
  note: string
  /** Label offset from the symbol, and whether it is set to the left. */
  dx?: number
  dy?: number
  anchor?: 'start' | 'middle' | 'end'
  /** Shown in the tile's strip too. */
  mini?: boolean
  /** Left off on a phone. */
  minor?: boolean
}

export const GERMANY_PLACES: GermanyPlace[] = [
  { name: 'Hamburg', at: [10.0, 53.55], side: 'nato', kind: 'hub', note: 'Logistics hub at the end of the North German Plain', dx: -10, dy: -7, anchor: 'end' },
  { name: 'Kiel', at: [10.14, 54.32], side: 'nato', kind: 'naval', note: 'Naval base', dx: -10, dy: 4, anchor: 'end', minor: true },
  { name: 'Hannover', at: [9.73, 52.37], side: 'nato', kind: 'city', note: 'Where the Helmstedt road ends. It must not fall', dx: -9, dy: 4, anchor: 'end', mini: true },
  { name: 'Wolfsburg', at: [10.78, 52.42], side: 'nato', kind: 'factory', note: 'NATO’s factories, across one road from Magdeburg', dx: -10, dy: -8, anchor: 'end', mini: true, minor: true },
  { name: 'Kassel', at: [9.48, 51.31], side: 'nato', kind: 'hub', note: 'Logistics hub behind the Fulda Gap', dx: -10, dy: 4, anchor: 'end', mini: true },
  { name: 'Fulda', at: [9.68, 50.55], side: 'nato', kind: 'city', note: 'The Fulda Gap. Take it and the Pact’s Backfires join the war', dx: -9, dy: 12, anchor: 'end', mini: true },
  { name: 'Frankfurt', at: [8.68, 50.11], side: 'nato', kind: 'fuel', note: 'NATO’s fuel at Rhein-Main', dx: -10, dy: 4, anchor: 'end' },
  { name: 'Mannheim', at: [8.43, 49.52], side: 'nato', kind: 'hub', note: 'Logistics hub on the Rhine', dx: 0, dy: -10, anchor: 'middle', minor: true },
  { name: 'Heidelberg', at: [8.67, 49.4], side: 'nato', kind: 'hq', note: 'CENTAG’s headquarters', dx: 11, dy: 4 },
  { name: 'Ramstein', at: [7.6, 49.44], side: 'nato', kind: 'air', note: 'Airbase, and the stealth wing’s home', dx: 0, dy: 18, anchor: 'middle' },
  { name: 'CVBG', at: [7.75, 54.2], side: 'nato', kind: 'fleet', note: 'A carrier group in the North Sea off Nordholz', dx: 0, dy: 20, anchor: 'middle', minor: true },
  { name: 'Rostock', at: [12.1, 54.09], side: 'pact', kind: 'fuel', note: 'The Pact’s fuel: the Baltic port', dx: 9, dy: 12 },
  { name: 'Baltic Fleet', at: [11.75, 54.42], side: 'pact', kind: 'fleet', note: 'The Baltic Fleet, off Rostock', dx: -11, dy: 4, anchor: 'end', minor: true },
  { name: 'Schwerin', at: [11.4, 53.63], side: 'pact', kind: 'city', note: 'Where the North German Plain begins', dx: 9, dy: -6 },
  { name: 'Schwedt', at: [14.28, 53.06], side: 'pact', kind: 'fuel', note: 'The Pact’s fuel: a refinery', dx: -10, dy: 4, anchor: 'end' },
  { name: 'Magdeburg', at: [11.63, 52.13], side: 'pact', kind: 'hub', note: 'The Pact’s main hub, on the Helmstedt road', dx: 4, dy: 20, mini: true },
  { name: 'Wünsdorf', at: [13.47, 52.17], side: 'pact', kind: 'hq', note: 'The Western Group of Forces’ headquarters', dx: 11, dy: 13, mini: true },
  { name: 'Leipzig', at: [12.37, 51.34], side: 'pact', kind: 'hub', note: 'Logistics hub', dx: 10, dy: 4, mini: true },
  { name: 'Leuna', at: [12.0, 51.32], side: 'pact', kind: 'fuel', note: 'The Pact’s fuel: a refinery', dx: -9, dy: -7, anchor: 'end', mini: true },
  { name: 'Erfurt', at: [11.03, 50.98], side: 'pact', kind: 'city', note: 'The road west to the Fulda Gap', dx: 2, dy: -10, anchor: 'middle', mini: true },
]

/** West Berlin: an island 150 km behind the Pact's lines. */
const BERLIN: LonLat = [13.3, 52.5]
export const BERLIN_NOTE = 'An island 150 km behind the Pact’s lines. Whether it holds is a question for the build'

/** The four corridors, as the Pact's thrusts west: code, tail, bend, head (fronts in germany91.ts). */
const THRUSTS: [string, LonLat, LonLat, LonLat][] = [
  ['N', [11.85, 53.45], [11.0, 53.22], [10.25, 53.42]],
  ['C', [12.05, 52.22], [10.95, 52.1], [10.05, 52.3]],
  ['F', [11.3, 50.85], [10.4, 50.75], [9.85, 50.6]],
  ['S', [12.0, 50.2], [11.1, 50.06], [10.45, 50.08]],
]

const norm = ([x, y]: [number, number]): [number, number] => {
  const l = Math.hypot(x, y) || 1
  return [x / l, y / l]
}
const pt = ([x, y]: [number, number]) => `${x.toFixed(1)} ${y.toFixed(1)}`

/** A thrust: the shaft, its head, and NATO's hold line across its path. */
function thrust(a: LonLat, b: LonLat, c: LonLat, head: number) {
  const [ax, ay] = P(a)
  const [bx, by] = P(b)
  const [cx, cy] = P(c)
  const [dx, dy] = norm([cx - bx, cy - by])
  const turn = (deg: number): [number, number] => {
    const r = (deg * Math.PI) / 180
    return [cx + (dx * Math.cos(r) - dy * Math.sin(r)) * head, cy + (dx * Math.sin(r) + dy * Math.cos(r)) * head]
  }
  // The hold line: across the thrust, just past its head, bowed towards the enemy.
  const [px, py] = [-dy, dx]
  const m: [number, number] = [cx + dx * 7, cy + dy * 7]
  const half = head * 1.55
  const hold = `M${pt([m[0] + px * half, m[1] + py * half])} Q${pt([m[0] - dx * 7, m[1] - dy * 7])} ${pt([m[0] - px * half, m[1] - py * half])}`
  return {
    shaft: `M${ax} ${ay} Q${bx} ${by} ${cx} ${cy}`,
    head: `M${pt(turn(155))} L${pt([cx + dx * 3, cy + dy * 3])} L${pt(turn(-155))} Z`,
    hold,
    /** The hold line's teeth sit on the side the enemy comes from. */
    toothShift: [-dx * 2.6, -dy * 2.6] as [number, number],
    tail: [ax, ay] as [number, number],
  }
}

function Mark({ kind, x, y, s }: { kind: Kind; x: number; y: number; s: number }) {
  switch (kind) {
    case 'air': // a runway
      return <path className="gm-mark" d={`M${x - s} ${y + s * 0.5} L${x + s} ${y - s * 0.5}`} />
    case 'hq': // a flag
      return <path className="gm-mark fill" d={`M${x - s * 0.5} ${y + s} L${x - s * 0.5} ${y - s} L${x + s} ${y - s * 0.5} L${x - s * 0.5} ${y}`} />
    case 'hub': // supply
      return <path className="gm-mark" d={`M${x - s} ${y} L${x + s} ${y}`} />
    case 'fuel': // a drop of POL
      return <path className="gm-mark fill" d={`M${x} ${y - s} Q${x + s * 0.9} ${y + s * 0.1} ${x} ${y + s * 0.75} Q${x - s * 0.9} ${y + s * 0.1} ${x} ${y - s} Z`} />
    case 'factory': // a chimney
      return <path className="gm-mark" d={`M${x - s * 0.8} ${y + s * 0.6} L${x - s * 0.8} ${y - s * 0.2} L${x} ${y + s * 0.2} L${x} ${y - s * 0.2} L${x + s * 0.6} ${y + s * 0.2} L${x + s * 0.6} ${y - s} M${x - s * 0.9} ${y + s * 0.6} L${x + s * 0.9} ${y + s * 0.6}`} />
    case 'naval': // an anchor
    case 'fleet':
      return <path className="gm-mark" d={`M${x} ${y - s} L${x} ${y + s * 0.8} M${x - s * 0.5} ${y - s * 0.5} L${x + s * 0.5} ${y - s * 0.5} M${x - s} ${y + s * 0.2} Q${x} ${y + s * 1.3} ${x + s} ${y + s * 0.2}`} />
    default: // a town: a dot
      return <circle className="gm-mark fill" cx={x} cy={y} r={s * 0.35} />
  }
}

/** An objective in the staff overlay's convention: NATO a rectangle, the Pact a diamond, the kind as a mark inside. */
function PlaceSymbol({ p, scale }: { p: GermanyPlace; scale: number }) {
  const [x, y] = P(p.at)
  const s = (p.kind === 'hq' || p.kind === 'fleet' ? 6.4 : p.kind === 'city' ? 3.9 : 5) * scale
  return (
    <g className={`gm-sym ${p.side}`}>
      {p.side === 'nato'
        ? <rect x={x - s * 1.3} y={y - s} width={s * 2.6} height={s * 2} />
        : <path d={`M${x} ${y - s * 1.35} L${x + s * 1.35} ${y} L${x} ${y + s * 1.35} L${x - s * 1.35} ${y} Z`} />}
      <Mark kind={p.kind} x={x} y={y} s={s * 0.62} />
    </g>
  )
}

/** The page's whole front, and the tile's strip across the middle. */
const BOX = { page: '20 0 540 592', mini: '150 228 420 200' } as const

export function GermanyMap({
  mini = false,
  className,
  pick,
  onPick,
}: {
  mini?: boolean
  className?: string
  /** The place the page is reading out. */
  pick?: string
  /** Makes the places pointable, for the page's readout. */
  onPick?: (name: string) => void
}) {
  const [bx, by] = P(BERLIN)
  const places = GERMANY_PLACES.filter(p => !mini || p.mini)
  const scale = mini ? 1.05 : 1
  const pickable = (name: string, label: string) =>
    onPick
      ? {
          tabIndex: 0,
          role: 'button',
          'aria-label': label,
          onMouseEnter: () => onPick(name),
          onFocus: () => onPick(name),
          onClick: () => onPick(name),
        }
      : {}

  return (
    <svg
      className={`gm${mini ? ' gm-mini' : ''}${className ? ` ${className}` : ''}`}
      viewBox={mini ? BOX.mini : BOX.page}
      preserveAspectRatio={mini ? 'xMidYMid slice' : 'xMidYMid meet'}
      role={mini ? undefined : 'img'}
      aria-hidden={mini ? true : undefined}
      aria-label={mini ? undefined : 'Situation map of the two Germanies on 14 September 1991: NATO holds everything west of the inner-German border, the Pact everything east of it, with West Berlin an island behind the Pact’s lines. Four Pact thrusts head west: across the North German Plain to Hamburg, down the Helmstedt road to Hannover, through the Fulda Gap, and through the Hof corridor.'}
    >
      {/* Neighbours, then the two Germanies washed in their colours, then the seas over them. */}
      <rect className="gm-abroad" x={-100} y={-100} width={800} height={800} />
      <path className="gm-land" d={shape(FRG)} />
      <path className="gm-land" d={shape(GDR)} />
      <path className="gm-hold nato" d={shape(FRG)} />
      <path className="gm-hold pact" d={shape(GDR)} />
      {SEAS.map((s, i) => <path key={i} className="gm-sea" d={shape(s)} />)}
      {ISLANDS.map((s, i) => <path key={i} className="gm-abroad gm-island" d={shape(s)} />)}
      <path className="gm-coast" d={line([...NORTH_SEA])} />
      <path className="gm-coast" d={line([...BALTIC_W, ...BALTIC_E])} />
      {ISLANDS.map((s, i) => <path key={i} className="gm-coast" d={shape(s)} />)}

      {/* The graticule: every degree. */}
      {!mini && (
        <g className="gm-grid" aria-hidden="true">
          {[7, 8, 9, 10, 11, 12, 13, 14].map(lon => {
            const [x] = P([lon, 0])
            return (
              <g key={`x${lon}`}>
                <line x1={x} y1={0} x2={x} y2={600} />
                <text x={x + 3} y={9}>{lon}°E</text>
              </g>
            )
          })}
          {[50, 51, 52, 53, 54].map(lat => {
            const [, y] = P([0, lat])
            return (
              <g key={`y${lat}`}>
                <line x1={0} y1={y} x2={600} y2={y} />
                <text x={23} y={y - 3}>{lat}°N</text>
              </g>
            )
          })}
        </g>
      )}

      {RIVERS.map(r => <path key={r.name} className="gm-river" d={line(r.pts)} />)}
      <g className="gm-frontier">
        {[WEST, DENMARK, ODER, CSSR_E, CSSR_W].map((pts, i) => <path key={i} d={line(pts)} />)}
      </g>

      {!mini && (
        <g className="gm-place" aria-hidden="true">
          <text className="sea" x={P([6.75, 54.5])[0]} y={P([6.75, 54.5])[1]}>North Sea</text>
          <text className="sea" x={P([12.55, 54.82])[0]} y={P([12.55, 54.82])[1]}>Baltic</text>
          <text className="land" x={P([8.45, 51.85])[0]} y={P([8.45, 51.85])[1]} textAnchor="middle">Federal Republic</text>
          <text className="land" x={P([13.8, 51.5])[0]} y={P([13.8, 51.5])[1]} textAnchor="middle">G.D.R.</text>
          <text className="small" x={P([6.55, 52.8])[0]} y={P([6.55, 52.8])[1]} transform={`rotate(-90 ${P([6.55, 52.8]).join(' ')})`} textAnchor="middle">Netherlands</text>
          <text className="small" x={P([6.75, 49.15])[0]} y={P([6.75, 49.15])[1]} textAnchor="middle">France</text>
          <text className="small" x={P([14.78, 52.35])[0]} y={P([14.78, 52.35])[1]} transform={`rotate(90 ${P([14.78, 52.35]).join(' ')})`} textAnchor="middle">Poland</text>
          <text className="small" x={P([13.45, 49.98])[0]} y={P([13.45, 49.98])[1]} textAnchor="middle">Czechoslovakia</text>
          {RIVERS.map(r => {
            const [x, y] = P(r.at)
            return <text key={r.name} className="river" x={x} y={y} transform={r.rot ? `rotate(${r.rot} ${x} ${y})` : undefined}>{r.name}</text>
          })}
        </g>
      )}

      {/* The border, the front line on the first morning: the raked strip, the lit fence, the striped posts. */}
      <path className="gm-igb-strip" d={line(IGB)} />
      <path className="gm-igb-fence" d={line(IGB)} />
      <path className="gm-igb-posts" d={line(IGB)} />

      {/* West Berlin. */}
      <g className="gm-berlin" {...pickable('West Berlin', `West Berlin: ${BERLIN_NOTE}`)}>
        <circle className={pick === 'West Berlin' ? 'on' : undefined} cx={bx} cy={by} r={mini ? 8 : 9.5} />
        {!mini && <text className="gm-lbl nato" x={bx - 13} y={by - 9} textAnchor="end">W. Berlin</text>}
      </g>

      {/* The Pact's thrusts in red, NATO's hold lines across them in blue. */}
      <g className="gm-arrows" aria-hidden="true">
        {THRUSTS.map(([code, a, b, c]) => {
          const t = thrust(a, b, c, mini ? 11 : 12)
          return (
            <g key={code}>
              <g className="gm-hold-line">
                <path d={t.hold} />
                <path className="teeth" d={t.hold} transform={`translate(${t.toothShift.map(v => v.toFixed(1)).join(' ')})`} />
              </g>
              <g className="gm-thrust">
                <path d={t.shaft} />
                <path className="head" d={t.head} />
              </g>
              {!mini && (
                <g className="gm-code">
                  <circle cx={t.tail[0] + 13} cy={t.tail[1]} r={8.5} />
                  <text x={t.tail[0] + 13} y={t.tail[1] + 3.8} textAnchor="middle">{code}</text>
                </g>
              )}
            </g>
          )
        })}
      </g>

      {places.map(p => (
        <g
          key={p.name}
          className={`gm-obj${p.name === pick ? ' on' : ''}${onPick ? ' live' : ''}`}
          {...pickable(p.name, `${p.name}: ${p.side === 'nato' ? 'NATO' : 'Pact'}. ${p.note}`)}
        >
          <PlaceSymbol p={p} scale={scale} />
        </g>
      ))}

      <g className="gm-lbls" aria-hidden="true">
        {places.map(p => {
          const [x, y] = P(p.at)
          return (
            <text
              key={p.name}
              className={`gm-lbl ${p.side}${p.minor ? ' minor' : ''}`}
              x={x + (p.dx ?? 9)}
              y={y + (p.dy ?? 4)}
              textAnchor={p.anchor}
            >
              {p.name}
            </text>
          )
        })}
      </g>

      {!mini && (
        <g className="gm-cartouche" aria-hidden="true">
          <rect x={444} y={528} width={110} height={58} />
          <text className="t" x={452} y={543}>Situation</text>
          <text x={452} y={555}>As at 140400Z SEP 91</text>
          {/* 100 km */}
          <path className="scale" d={`M452 573 l0 -4 l0 4 l${(100 / 111.1) * 100} 0 l0 -4`} />
          <text x={452 + 45} y={581} textAnchor="middle">100 km</text>
        </g>
      )}
      {!mini && <rect className="gm-frame" x={20.5} y={0.5} width={539} height={591} />}
    </svg>
  )
}
