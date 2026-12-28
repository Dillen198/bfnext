import type { ServerProfile } from './profiles'
import { ANDERSEN, MARIANAS, TINIAN_RANGE, islandPath } from './marianas'
import { OBJECTIVES, THEATRE_SIZE, project } from './caucasus'
import { ObjSymbol, TheatreBase } from './CaucasusMap'
import { GermanyMap } from './GermanyMap'

// A server tile's picture: a small piece of its server's page, for the
// site's tiles and the wiki's. Styles are in tiles.css beside this. The
// theme gives the tile its colours and type; the picture goes by the
// server, so a theme two servers share can still show each its own.

/** The tile's picture: a small piece of its server's page. */
export function TileArt({ p }: { p: ServerProfile }) {
  if (p.slug === 'germany-91') {
    return (
      <div className="tile-art" aria-hidden="true">
        <GermanyMap mini className="ta-map" />
        <span className="ta-sign"><b>Halt! Grenzgebiet</b>Stop · Border zone</span>
        <span className="ta-posts" />
      </div>
    )
  }
  if (p.theme === 'desert') {
    return (
      <div className="tile-art" aria-hidden="true">
        <span className="ta-tape">{p.slug === 'gulf' ? 'The Strait is shut' : 'Operation Bronze Helm'}</span>
      </div>
    )
  }
  if (p.theme === 'staff') {
    return (
      <div className="tile-art" aria-hidden="true">
        <svg className="ta-map" viewBox="160 212 448 166" preserveAspectRatio="xMidYMid slice">
          <rect className="ta-map-land" x={0} y={0} width={THEATRE_SIZE[0]} height={THEATRE_SIZE[1]} />
          <TheatreBase objectives={OBJECTIVES} rivers={false} />
          {OBJECTIVES.filter(o => o.kind !== 'fob').map(o => <ObjSymbol key={o.name} o={o} scale={0.85} />)}
          {TILE_LABELS.map(([name, dx, dy, end]) => {
            const ob = OBJECTIVES.find(x => x.name === name)
            if (!ob) return null
            const [x, y] = project(ob.at)
            return <text key={name} className="ta-map-lbl" x={x + dx} y={y + dy} textAnchor={end ? 'end' : undefined}>{name}</text>
          })}
          <text className="ta-map-sea" x={196} y={318}>Black Sea</text>
        </svg>
        <span className="ta-stamp">Secret</span>
        <span className="ta-file">File RSR / SF-85</span>
      </div>
    )
  }
  const [gx, gy] = INSET.guam(...ANDERSEN)
  const [tx, ty] = INSET.north(...TINIAN_RANGE)
  return (
    <svg className="tile-art" viewBox="0 0 300 132" aria-hidden="true" preserveAspectRatio="xMidYMid slice">
      {/* The chart's grid. */}
      <g className="ta-grid">
        {[30, 78, 126, 174, 222, 270].map(x => <line key={x} x1={x} y1={0} x2={x} y2={132} />)}
        {[18, 66, 114].map(y => <line key={y} x1={0} y1={y} x2={300} y2={y} />)}
      </g>

      {/* W-517, the warning area south-west of Guam, dashed like special use airspace. */}
      <path className="ta-sua" d="M-4 104 L44 104 L58 140 L-4 140 Z" />
      <text className="ta-sua-lbl" x={6} y={116}>W-517</text>

      {/* The islands, with a shallow-water tint round each. */}
      {ISLANDS.map(i => <path key={`r-${i.name}`} className="ta-reef" d={i.d} />)}
      {ISLANDS.map(i => <path key={i.name} className="ta-land" d={i.d} />)}
      {ISLANDS.map(i => i.label && (
        <text key={`l-${i.name}`} className="ta-lbl" x={i.label[0]} y={i.label[1]} textAnchor={i.anchor}>{i.name}</text>
      ))}

      {/* Andersen AFB, and the ring round Tinian's target arrays. */}
      <g className="ta-air">
        <circle cx={gx} cy={gy} r={3} />
        <line x1={gx - 2.4} y1={gy + 1.4} x2={gx + 2.4} y2={gy - 1.4} />
      </g>
      <circle className="ta-ring" cx={tx} cy={ty} r={15} />
    </svg>
  )
}

/**
 * An inset, the way a chart fits a long island chain onto one sheet: each
 * group drawn to scale and north up, at about 127 to the degree, and the
 * open sea between the groups shortened. `anchor` (lon, lat) lands at `at`.
 */
function inset(anchor: [number, number], at: [number, number]) {
  return (lon: number, lat: number): [number, number] => [
    +(at[0] + (lon - anchor[0]) * 123).toFixed(1),
    +(at[1] - (lat - anchor[1]) * 127).toFixed(1),
  ]
}
const INSET = {
  guam: inset([144.78, 13.44], [100, 90]),
  rota: inset([145.2, 14.16], [166, 70]),
  /** Tinian, Saipan and Aguijan, close enough to keep their own spacing. */
  north: inset([145.625, 15.015], [218, 44]),
}

const ISLANDS = MARIANAS.map(i => ({
  name: i.name,
  d: islandPath(i.pts, INSET[i.group]),
  label: i.label && INSET[i.group](...i.label),
  anchor: i.anchor,
}))

/** The Southern Flank tile's names: (objective, dx, dy, set to the left). */
const TILE_LABELS: [string, number, number, boolean][] = [
  ['Poti', -9, 3, true],
  ['Kutaisi', 0, 14, false],
  ['Gori', 0, -9, false],
  ['Tbilisi', -9, -6, true],
]
