// Where the pointer is on the cartridge map, in the forms a pilot types into
// the jet (deg-min, MGRS), with bearing and range from the bullseye and from
// the route's last waypoint: placing a point by the numbers instead of by eye.
// It lives inside the map and follows the pointer itself, so the map around
// it does not redraw on every mouse move.
import { useEffect, useState } from 'react'
import { useMap } from 'react-map-gl/maplibre'
import { ddm } from '../dcsdtc'
import { braText, mgrsText } from './picks'

type LL = { lat: number; lon: number }

export default function CursorReadout({ bullseye, lastWp }: {
  bullseye: LL | null
  /** The route's last waypoint: where the next leg would start from. */
  lastWp: (LL & { n: number }) | null
}) {
  const { current: mapRef } = useMap()
  const [at, setAt] = useState<LL | null>(null)
  useEffect(() => {
    const m = mapRef?.getMap()
    if (!m) return
    const move = (e: { lngLat: { lat: number; lng: number } }) => setAt({ lat: e.lngLat.lat, lon: e.lngLat.lng })
    const out = () => setAt(null)
    m.on('mousemove', move)
    m.on('mouseout', out)
    return () => { m.off('mousemove', move); m.off('mouseout', out) }
  }, [mapRef])
  if (!at) return null
  const grid = mgrsText(at.lat, at.lon)
  return (
    <div aria-live="off" style={{
      position: 'absolute', right: 8, bottom: 8, zIndex: 3, padding: '4px 8px', borderRadius: 4, pointerEvents: 'none',
      background: 'var(--bg-card)', border: '1px solid var(--border)', fontSize: '0.62rem', lineHeight: 1.45,
      fontFamily: 'var(--font-mono)', color: 'var(--text)', whiteSpace: 'nowrap',
    }}>
      <div>{ddm(at.lat, true, 3)} {ddm(at.lon, false, 3)}</div>
      {grid && <div style={{ color: 'var(--text-dim)' }}>{grid}</div>}
      {bullseye && <div><span style={{ color: 'var(--text-dim)' }}>BULL </span>{braText(bullseye, at)}</div>}
      {lastWp && <div><span style={{ color: 'var(--text-dim)' }}>FROM {lastWp.n} </span>{braText(lastWp, at)}</div>}
    </div>
  )
}
