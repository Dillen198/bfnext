// Ground elevation under a point, for the steerpoints and cartridge points
// placed on the map: the jets want the ground there, and a point left at
// 0 ft puts a JDAM or a TGP cue under the hills.
//
// The heights are real-world ones from the open elevation tiles the replay's
// 3D terrain uses: Mapterhorn (Copernicus GLO-30), the AWS Terrarium set
// behind it. DCS's maps follow the real ground closely, not to the foot.

const Z = 12 // ~20 m a pixel at 45°N on a 512 px tile: finer than GLO-30 itself
const MAPTERHORN = (z: number, x: number, y: number) => `https://tiles.mapterhorn.com/${z}/${x}/${y}.webp`
const TERRARIUM = (z: number, x: number, y: number) => `https://s3.amazonaws.com/elevation-tiles-prod/terrarium/${z}/${x}/${y}.png`

export const M_TO_FT = 3.28084

/** A Terrarium pixel's height, metres. The sea floor is not DCS's sea,
 *  which is flat at 0. */
export function terrarium(r: number, g: number, b: number): number {
  return Math.max(0, r * 256 + g + b / 256 - 32768)
}

/** The tile a point falls in at zoom z, and where in it (0..1). */
export function tileAt(lat: number, lon: number, z: number) {
  const n = 2 ** z
  const tx = ((lon + 180) / 360) * n
  const r = (lat * Math.PI) / 180
  const ty = ((1 - Math.log(Math.tan(r) + 1 / Math.cos(r)) / Math.PI) / 2) * n
  const x = Math.min(n - 1, Math.max(0, Math.floor(tx)))
  const y = Math.min(n - 1, Math.max(0, Math.floor(ty)))
  return { x, y, fx: tx - x, fy: ty - y }
}

/** Bilinear height at (fx, fy) in an n x n grid of metres, between pixel
 *  centres. */
export function sample(h: ArrayLike<number>, n: number, fx: number, fy: number): number {
  const px = fx * n - 0.5, py = fy * n - 0.5
  const x0 = Math.max(0, Math.min(n - 2, Math.floor(px))), y0 = Math.max(0, Math.min(n - 2, Math.floor(py)))
  const ax = Math.min(1, Math.max(0, px - x0)), ay = Math.min(1, Math.max(0, py - y0))
  const a = h[y0 * n + x0], b = h[y0 * n + x0 + 1], c = h[(y0 + 1) * n + x0], d = h[(y0 + 1) * n + x0 + 1]
  return (a * (1 - ax) + b * ax) * (1 - ay) + (c * (1 - ax) + d * ax) * ay
}

interface Grid { n: number; h: Float32Array }

function loadImage(url: string): Promise<HTMLImageElement> {
  return new Promise((res, rej) => {
    const img = new Image()
    img.crossOrigin = 'anonymous'
    img.onload = () => res(img)
    img.onerror = () => rej(new Error(`tile ${url}`))
    img.src = url
  })
}

async function loadGrid(x: number, y: number): Promise<Grid> {
  let img: HTMLImageElement
  try { img = await loadImage(MAPTERHORN(Z, x, y)) } catch { img = await loadImage(TERRARIUM(Z, x, y)) }
  const n = img.naturalWidth || 256
  const cv = document.createElement('canvas')
  cv.width = cv.height = n
  const ctx = cv.getContext('2d', { willReadFrequently: true })!
  ctx.drawImage(img, 0, 0)
  const d = ctx.getImageData(0, 0, n, n).data
  const h = new Float32Array(n * n)
  for (let i = 0; i < h.length; i++) h[i] = terrarium(d[i * 4], d[i * 4 + 1], d[i * 4 + 2])
  return { n, h }
}

// One fetch per tile; a failed one is forgotten so the next point retries.
const tiles = new Map<string, Promise<Grid>>()
function grid(x: number, y: number): Promise<Grid> {
  const k = `${x}/${y}`
  let p = tiles.get(k)
  if (!p) {
    p = loadGrid(x, y)
    p.catch(() => tiles.delete(k))
    tiles.set(k, p)
  }
  return p
}

/** The ground at a point, metres MSL; null when the tiles can't be had. */
export async function groundM(lat: number, lon: number): Promise<number | null> {
  if (typeof document === 'undefined') return null
  const t = tileAt(lat, lon, Z)
  try {
    const g = await grid(t.x, t.y)
    return sample(g.h, g.n, t.fx, t.fy)
  } catch {
    return null
  }
}

export function groundsM(pts: { lat: number; lon: number }[]): Promise<(number | null)[]> {
  return Promise.all(pts.map(p => groundM(p.lat, p.lon)))
}
