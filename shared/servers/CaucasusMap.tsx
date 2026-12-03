import { AZOV, BLACK_SEA, PEAKS, RIDGES, RIVERS, ROUTES, holdRadius, linePath, project, seaPath } from './caucasus'
import type { ObjKind, Owner, TheatreObjective } from './caucasus'
import './caucasusMap.css'

// The Southern Flank's map, in pieces: the server tile draws a corner of it
// (TileArt.tsx) and the page the whole theatre with live owners. Everything
// is in the map units of caucasus.ts `project`; colours come from the --cm-*
// variables of whoever draws it (tiles.css, themes.css).

const SIDE: Record<Owner, string> = { Blue: 'b', Red: 'r', Neutral: 'n' }

/** The ground: each side's hold as a soft wash, then the sea over it, the ridges, rivers and supply lines. */
export function TheatreBase({ objectives, routes = true, rivers = true }: { objectives: TheatreObjective[]; routes?: boolean; rivers?: boolean }) {
  const land = objectives.filter(o => o.kind !== 'fleet')
  return (
    <g className="cm-base">
      {(['Blue', 'Red', 'Neutral'] as const).map(side => (
        <g key={side} className={`cm-hold ${SIDE[side]}`}>
          {land.filter(o => o.owner === side).map(o => {
            const [x, y] = project(o.at)
            return <circle key={o.name} cx={x} cy={y} r={holdRadius(o.kind)} />
          })}
        </g>
      ))}
      <path className="cm-sea" d={seaPath(BLACK_SEA)} />
      <path className="cm-sea" d={seaPath(AZOV)} />
      <path className="cm-coast" d={linePath(BLACK_SEA)} />
      {rivers && RIVERS.map(r => <path key={r.name} className="cm-river" d={linePath(r.pts)} />)}
      {RIDGES.map((r, i) => (
        <g key={i}>
          <path className="cm-ridge-hatch" d={linePath(r)} />
          <path className="cm-ridge" d={linePath(r)} />
        </g>
      ))}
      {PEAKS.map(p => {
        const [x, y] = project(p.at)
        return <path key={p.name} className="cm-peak" d={`M${x - 4} ${y + 3} L${x} ${y - 4} L${x + 4} ${y + 3} Z`} />
      })}
      {routes && ROUTES.map(r => (
        <g key={r.name} className={r.rail ? 'cm-rail' : 'cm-road'}>
          <path d={linePath(r.pts)} />
          {r.rail && <path className="cm-rail-ties" d={linePath(r.pts)} />}
        </g>
      ))}
    </g>
  )
}

/** Size of an objective's symbol, in map units. */
function symbolSize(kind: ObjKind): number {
  if (kind === 'command' || kind === 'fleet') return 7
  if (kind === 'airbase' || kind === 'naval') return 5.6
  if (kind === 'logistics' || kind === 'factory') return 4.8
  return 3.8
}

/**
 * An objective in the staff overlay's convention: friendly (NATO) a
 * rectangle, hostile (Soviet) a diamond, neutral a square; the kind as a mark
 * inside it.
 */
export function ObjSymbol({ o, scale = 1 }: { o: TheatreObjective; scale?: number }) {
  const [x, y] = project(o.at)
  const s = symbolSize(o.kind) * scale
  const shape = o.owner === 'Blue'
    ? <rect x={x - s * 1.3} y={y - s} width={s * 2.6} height={s * 2} />
    : o.owner === 'Red'
      ? <path d={`M${x} ${y - s * 1.35} L${x + s * 1.35} ${y} L${x} ${y + s * 1.35} L${x - s * 1.35} ${y} Z`} />
      : <rect x={x - s} y={y - s} width={s * 2} height={s * 2} />
  return (
    <g className={`cm-sym ${SIDE[o.owner]} k-${o.kind}`}>
      {shape}
      <KindMark kind={o.kind} x={x} y={y} s={s * 0.62} />
    </g>
  )
}

function KindMark({ kind, x, y, s }: { kind: ObjKind; x: number; y: number; s: number }) {
  switch (kind) {
    case 'airbase': // a runway
      return <path className="cm-mark" d={`M${x - s} ${y + s * 0.5} L${x + s} ${y - s * 0.5}`} />
    case 'command': // a flag
      return <path className="cm-mark fill" d={`M${x - s * 0.5} ${y + s} L${x - s * 0.5} ${y - s} L${x + s} ${y - s * 0.5} L${x - s * 0.5} ${y}`} />
    case 'logistics': // supply
      return <path className="cm-mark" d={`M${x - s} ${y} L${x + s} ${y}`} />
    case 'factory': // a chimney
      return <path className="cm-mark" d={`M${x - s * 0.8} ${y + s * 0.6} L${x - s * 0.8} ${y - s * 0.2} L${x} ${y + s * 0.2} L${x} ${y - s * 0.2} L${x + s * 0.6} ${y + s * 0.2} L${x + s * 0.6} ${y - s} M${x - s * 0.9} ${y + s * 0.6} L${x + s * 0.9} ${y + s * 0.6}`} />
    case 'naval': // an anchor
    case 'fleet':
      return <path className="cm-mark" d={`M${x} ${y - s} L${x} ${y + s * 0.8} M${x - s * 0.5} ${y - s * 0.5} L${x + s * 0.5} ${y - s * 0.5} M${x - s} ${y + s * 0.2} Q${x} ${y + s * 1.3} ${x + s} ${y + s * 0.2}`} />
    case 'farp':
      return <path className="cm-mark" d={`M${x - s * 0.7} ${y - s * 0.7} L${x - s * 0.7} ${y + s * 0.7} M${x + s * 0.7} ${y - s * 0.7} L${x + s * 0.7} ${y + s * 0.7} M${x - s * 0.7} ${y} L${x + s * 0.7} ${y}`} />
    default: // a FOB: a dot
      return <circle className="cm-mark fill" cx={x} cy={y} r={s * 0.35} />
  }
}
