import { useCallback, useEffect, useRef, useState } from 'react'
import type { Objective } from '../api'
import { KIND_NAME, OBJECTIVES, THEATRE_SIZE, objKind, project } from '@shared/servers/caucasus'
import type { TheatreObjective } from '@shared/servers/caucasus'
import { ObjSymbol, TheatreBase } from '@shared/servers/CaucasusMap'

// The Southern Flank's situation map: the theatre from Anapa to Vaziani at
// its true shape, every objective where the server has it, and who holds it
// now. Without the server it shows the position as briefed.

type MapObjective = TheatreObjective & Pick<Objective, 'health' | 'supply' | 'fuel' | 'threatened'>

const [W, H] = THEATRE_SIZE

/** dx, dy, how it is set, and whether a phone leaves it out. */
type Place = [number, number, 'start' | 'middle' | 'end', 'minor'?]

/**
 * The map's two views: the front across Georgia and the North Caucasus, and
 * the whole theatre back to the Kuban. Each names the places it has room
 * for.
 */
const VIEWS = {
  front: {
    label: 'The front',
    box: [190, 134, 417, 296] as const,
    symbol: 0.8,
    labels: {
      Batumi: [-10, 3, 'end'], Kobuleti: [-10, 3, 'end', 'minor'], Poti: [-10, 3, 'end'], Kutaisi: [0, 14, 'middle'],
      Zestafoni: [0, 14, 'middle', 'minor'], 'Surami tunnel': [0, 14, 'middle'], Gori: [8, 3, 'start'], Tskhinvali: [8, 3, 'start', 'minor'],
      Tbilisi: [-9, 4, 'end'], Kazbegi: [8, 3, 'start'], Ordzhonikidze: [-8, 13, 'end', 'minor'], Mozdok: [-9, 3, 'end', 'minor'],
      Nalchik: [8, 3, 'start', 'minor'], Mestia: [8, 3, 'start', 'minor'], Zugdidi: [8, 3, 'start', 'minor'], Ochamchire: [-9, 3, 'end', 'minor'],
      Sukhumi: [-9, 5, 'end'], Gudauta: [-9, 6, 'end', 'minor'], Gagra: [-8, -4, 'end', 'minor'], Sochi: [8, 3, 'start'],
      CVBG: [-11, 3, 'end'], 'Tarawa ARG': [-11, 3, 'end'],
    } as Record<string, Place>,
  },
  theatre: {
    label: 'The theatre',
    box: [0, 0, THEATRE_SIZE[0], THEATRE_SIZE[1]] as const,
    symbol: 1,
    labels: {
      Batumi: [-10, 4, 'end'], Poti: [-10, 4, 'end'], Kutaisi: [0, 17, 'middle'], Tbilisi: [-10, 14, 'end'],
      Sukhumi: [-10, 4, 'end'], Sochi: [-10, 4, 'end'], 'Tuapse refinery': [10, 4, 'start'], Novorossiysk: [-8, 19, 'middle'],
      Krasnodar: [0, -11, 'middle'], 'Maykop-Khanskaya': [10, 4, 'start'], 'Mineralnye Vody': [10, 4, 'start'],
      Nalchik: [10, 4, 'start'], Mozdok: [-10, 4, 'end'], Ordzhonikidze: [0, 17, 'middle'],
      CVBG: [-12, 4, 'end'], 'Tarawa ARG': [-12, 4, 'end'], 'Black Sea Fleet': [0, 20, 'middle'],
    } as Record<string, Place>,
  },
}
type View = keyof typeof VIEWS

/** The viewBox, and a way to ease it to another. */
function useViewBox(initial: readonly number[]): [number[], (to: readonly number[]) => void] {
  const [box, setBox] = useState<number[]>(() => [...initial])
  const current = useRef<number[]>([...initial])
  const raf = useRef(0)
  useEffect(() => () => cancelAnimationFrame(raf.current), [])
  const flyTo = useCallback((to: readonly number[]) => {
    cancelAnimationFrame(raf.current)
    const set = (b: number[]) => {
      current.current = b
      setBox(b)
    }
    const from = current.current
    if (window.matchMedia('(prefers-reduced-motion: reduce)').matches) {
      set([...to])
      return
    }
    const t0 = performance.now()
    const step = (t: number) => {
      const k = Math.min(1, (t - t0) / 480)
      const e = 1 - Math.pow(1 - k, 3)
      set(from.map((v, i) => v + (to[i] - v) * e))
      if (k < 1) raf.current = requestAnimationFrame(step)
    }
    raf.current = requestAnimationFrame(step)
  }, [])
  return [box, flyTo]
}

const SIDE = { Blue: 'NATO', Red: 'Soviet', Neutral: 'Neutral' } as const

/** The briefed position, with the server's owners (and anything it has that the briefing doesn't) when it is up. */
function merge(live: Objective[] | undefined): MapObjective[] {
  if (!live) return OBJECTIVES
  const byName = new Map(live.filter(o => o.name).map(o => [o.name!, o]))
  const out: MapObjective[] = OBJECTIVES.map(s => {
    const l = byName.get(s.name)
    if (!l) return s
    byName.delete(s.name)
    const placed = l.lat && l.lon ? { at: [l.lat, l.lon] as [number, number] } : {}
    return { ...s, ...placed, owner: l.owner, health: l.health, supply: l.supply, fuel: l.fuel, threatened: l.threatened }
  })
  for (const l of byName.values()) {
    if (!l.lat || !l.lon || !l.name) continue
    out.push({ name: l.name, kind: objKind(l.kind ?? ''), owner: l.owner, at: [l.lat, l.lon], health: l.health, supply: l.supply, fuel: l.fuel, threatened: l.threatened })
  }
  return out
}

function readout(o: MapObjective): string {
  const bits = [KIND_NAME[o.kind], `held by ${SIDE[o.owner]}`]
  if (o.supply != null && o.kind !== 'fleet') bits.push(`supply ${o.supply}%`)
  if (o.fuel != null && o.kind !== 'fleet') bits.push(`fuel ${o.fuel}%`)
  if (o.threatened) bits.push('under threat')
  return bits.join(' · ')
}

export default function SituationMap({ live, loading }: { live?: Objective[]; loading?: boolean }) {
  const objectives = merge(live)
  const [pick, setPick] = useState<string>()
  const [view, setView] = useState<View>('front')
  const v = VIEWS[view]
  const [box, flyTo] = useViewBox(VIEWS.front.box)
  const picked = objectives.find(o => o.name === pick)
  const held = (side: 'Blue' | 'Red') => objectives.filter(o => o.owner === side && o.kind !== 'fleet').length

  return (
    <figure className="rs-map">
      <div className="rs-map-views" role="group" aria-label="Map view">
        {(Object.keys(VIEWS) as View[]).map(k => (
          <button
            key={k}
            type="button"
            aria-pressed={view === k}
            onClick={() => {
              setView(k)
              flyTo(VIEWS[k].box)
            }}
          >
            {VIEWS[k].label}
          </button>
        ))}
      </div>
      <svg className={view} viewBox={box.join(' ')} role="img" aria-label={`Situation map of the Caucasus: NATO holds ${held('Blue')} objectives in western Georgia and along the coast to Gagra, the Soviet Union ${held('Red')}, from Tbilisi to the North Caucasus and the Kuban.`}>
        <rect className="rs-map-land" x={0} y={0} width={W} height={H} />
        <TheatreBase objectives={objectives} />

        <g className="rs-map-place" aria-hidden="true">
          <text x={214} y={334} className="sea">Black Sea</text>
          <text x={12} y={14} className="sea small">Sea of Azov</text>
          <text x={340} y={212} transform="rotate(-21 340 212)">Greater Caucasus</text>
          <text x={395} y={418}>Turkey</text>
        </g>

        {objectives.filter(o => o.threatened).map(o => {
          const [x, y] = project(o.at)
          return <circle key={`t-${o.name}`} className="rs-map-threat" cx={x} cy={y} r={14} />
        })}

        {objectives.map(o => (
          <g
            key={o.name}
            className={`rs-map-obj${o.name === pick ? ' on' : ''}`}
            tabIndex={0}
            role="button"
            aria-label={`${o.name}: ${readout(o)}`}
            onMouseEnter={() => setPick(o.name)}
            onFocus={() => setPick(o.name)}
            onClick={() => setPick(o.name)}
          >
            <ObjSymbol o={o} scale={v.symbol} />
          </g>
        ))}

        <g className="rs-map-lbl" aria-hidden="true">
          {objectives.map(o => {
            const place = v.labels[o.name]
            if (!place) return null
            const [x, y] = project(o.at)
            return <text key={o.name} className={place[3]} x={x + place[0]} y={y + place[1]} textAnchor={place[2]}>{o.name}</text>
          })}
        </g>

        {/* 100 km */}
        <g className="rs-map-scale" aria-hidden="true">
          <path d={`M${W - 112} ${H - 16} l0 -4 l0 4 l${(100 / 111.1) * 100} 0 l0 -4`} />
          <text x={W - 112 + 45} y={H - 22} textAnchor="middle">100 km</text>
        </g>
        <rect className="rs-map-frame" x={0.5} y={0.5} width={W - 1} height={H - 1} />
      </svg>

      <figcaption>
        <div className="rs-map-read" aria-live="polite">
          {picked ? (
            <><b>{picked.name}</b> <span>{readout(picked)}</span></>
          ) : (
            <span>
              {live ? 'Live from the server' : loading ? 'Fetching the live position' : 'As briefed: the server is not reporting'} · <span className="nato">NATO {held('Blue')}</span>{' '}
              · <span className="ussr">Soviet {held('Red')}</span> · point at an objective
            </span>
          )}
        </div>
        <ul className="rs-map-key">
          <li><svg viewBox="0 0 20 14" aria-hidden="true"><rect className="k-b" x={2} y={2} width={16} height={10} /></svg>NATO</li>
          <li><svg viewBox="0 0 20 14" aria-hidden="true"><path className="k-r" d="M10 1 L16 7 L10 13 L4 7 Z" /></svg>Soviet</li>
          <li><svg viewBox="0 0 26 14" aria-hidden="true"><path className="k-rail" d="M1 7 H25" /><path className="k-ties" d="M1 7 H25" /></svg>Railway</li>
          <li><svg viewBox="0 0 26 14" aria-hidden="true"><path className="k-road" d="M1 7 H25" /></svg>Supply road</li>
          <li><svg viewBox="0 0 26 14" aria-hidden="true"><path className="k-ridge" d="M1 7 H25" /></svg>Main ridge</li>
        </ul>
      </figcaption>
    </figure>
  )
}
