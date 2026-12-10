// The TACMAP's picture on the cartridge map, drawn with the tacmap's own
// layers and markers (pages/groundwar/): bases with their kind, threat and
// supply, territory, our formations and the enemy our ground forces have
// seen, our assets, our air-defence and radar cover, our supply lines.
//
// Everything with a marker is a pick, like the intel: click it to see its
// coordinates and send it into the cartridge. A click on bare ground stays
// the cartridge's (DtcMap ignores clicks that land on a `.gw-mk` marker),
// and the shaded areas and rings never take clicks at all.
import { useCallback, useEffect, useMemo, useRef, useState } from 'react'
import { Marker, useMap } from 'react-map-gl/maplibre'
import type { GroundObjective, MapObjective } from '../../api'
import { Coverage, SupplyNetwork, Territory } from '../../pages/groundwar/overlays'
import { AssetLines, AssetMarker } from '../../pages/groundwar/command'
import { EnemyMarker, FormationMarker, ObjectiveMarker } from '../../pages/groundwar/markers'
import { visibleNames } from '../../pages/groundwar/declutter'
import { PENCIL, type Side } from '../../pages/groundwar/theme'
import type { PressEvent } from '@shared/web/a11y'
import { assetPick, enemyPick, formationPick, objectivePick, type Intel, type LayerKey, type Pick } from './picks'
import '../../pages/groundwar/groundwar.css'

/** Below this zoom an asset's tag folds away unless it is picked (the tacmap's rule). */
const FAR_ZOOM = 8.5

/** A briefing objective in the tacmap's shape. Only our own bases carry
 *  their threat and supply, as on the tacmap. */
function baseOf(o: MapObjective, id: number, side: string): GroundObjective {
  const ours = o.owner === side
  return {
    id, name: o.name, pos: [o.lat, o.lon], owner: o.owner,
    // "Logistics Hub", "Carrier Group", "FARP" -> the tacmap's icon keys.
    kind: o.kind.toLowerCase().split(/\s+/)[0],
    health: o.health, threatened: ours ? o.threatened : null, can_raise: null, being_captured: false,
    supply: ours && o.supply != null ? o.supply : null, garrison: null,
  }
}

export default function TacmapLayers({ intel, side, on, picked, onPick }: {
  intel: Intel
  side: string
  on: Record<LayerKey, boolean>
  /** Keys of the picks selected, drawn selected. */
  picked: Set<string>
  onPick: (p: Pick) => void
}) {
  const { current: mapRef } = useMap()
  const s: Side = side === 'Red' ? 'Red' : 'Blue'
  const objs = useMemo(() => (intel.report?.map ?? []).filter(o => o.lat || o.lon), [intel.report])
  const bases = useMemo(() => objs.map((o, i) => baseOf(o, i, side)), [objs, side])
  const basePicks = useMemo(() => objs.map(o => objectivePick(o, side)), [objs, side])
  const ground = intel.ground ?? null
  const cp = intel.command ?? null
  const assets = useMemo(() => cp?.assets ?? [], [cp])

  // The markers are memoised on their handlers: keep those stable and look
  // the thing up when it is clicked.
  const live = useRef({ basePicks, ground, assets, onPick })
  useEffect(() => { live.current = { basePicks, ground, assets, onPick } })
  const pickBase = useCallback((_e: PressEvent, id: number) => {
    const p = live.current.basePicks[id]
    if (p) live.current.onPick(p)
  }, [])
  const pickFormation = useCallback((_e: PressEvent, id: number) => {
    const f = live.current.ground?.formations.find(x => x.id === id)
    if (f) live.current.onPick(formationPick(f))
  }, [])
  const pickEnemy = useCallback((_e: PressEvent, id: number) => {
    const e = live.current.ground?.enemy.find(x => x.id === id)
    if (e) live.current.onPick(enemyPick(e))
  }, [])
  const pickAsset = useCallback((_e: PressEvent, id: number) => {
    const a = live.current.assets.find(x => x.id === id)
    if (a) live.current.onPick(assetPick(a))
  }, [])

  const selBase = bases.find((_, i) => picked.has(basePicks[i].key))?.id ?? null
  const selAsset = assets.find(a => picked.has(assetPick(a).key)) ?? null

  // Base names that would print over each other wait for more zoom (the
  // tacmap's declutter), redone whenever the view settles.
  const [names, setNames] = useState<Set<number> | null>(null)
  useEffect(() => {
    const m = mapRef?.getMap()
    if (!m) return
    const settle = () => {
      const el = m.getContainer()
      const w = el.clientWidth
      const h = el.clientHeight
      setNames(visibleNames(bases, o => {
        const p = m.project([o.pos[1], o.pos[0]])
        return p.x < -60 || p.y < -60 || p.x > w + 60 || p.y > h + 60 ? null : { x: p.x, y: p.y }
      }, side, selBase))
      el.classList.toggle('gw-far', m.getZoom() < FAR_ZOOM)
    }
    m.on('moveend', settle)
    const t = window.setTimeout(settle, 0)
    return () => { m.off('moveend', settle); window.clearTimeout(t) }
  }, [mapRef, bases, side, selBase])

  return (
    <>
      {/* Under everything, and always there (shown or hidden) so they stay under. */}
      <Territory objectives={bases} visible={on.territory} />
      <Coverage defences={cp?.defences ?? []} tac={intel.tac} side={s} visible={on.cover} />
      <SupplyNetwork lines={cp?.supply ?? []} visible={on.supply} />
      <AssetLines assets={on.assets ? assets : []} sel={on.assets ? selAsset : null} side={s} />

      {on.objective && bases.map(o => (
        <ObjectiveMarker key={`o${o.id}`} o={o} side={s} selected={o.id === selBase}
          showName={!names || names.has(o.id)} onPick={pickBase} />
      ))}
      {on.ground && ground?.formations.map(f => (
        <FormationMarker key={`f${f.id}`} f={f} side={s} selected={picked.has(formationPick(f).key)} near={false} group={null}
          onPick={pickFormation} />
      ))}
      {on.ground && ground?.enemy.map(e => (
        <EnemyMarker key={`e${e.id}`} e={e} side={s} near={false} onPick={pickEnemy} />
      ))}
      {/* The enemy marker has no selected look of its own. */}
      {on.ground && ground?.enemy.filter(e => picked.has(enemyPick(e).key)).map(e => (
        <Marker key={`es${e.id}`} latitude={e.pos[0]} longitude={e.pos[1]}>
          <div style={{ width: 34, height: 34, borderRadius: '50%', border: `1.5px dashed ${PENCIL}`, pointerEvents: 'none' }} />
        </Marker>
      ))}
      {on.assets && assets.map(a => (
        <AssetMarker key={`a${a.id}`} a={a} side={s} selected={a.id === selAsset?.id} near={false} onPick={pickAsset} />
      ))}
    </>
  )
}
