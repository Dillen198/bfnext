/**
 * Playing the campaign ATC: one past transmission at a time (`ClipPlayer`)
 * and the live feed (`LiveFeed`), both through a radio-sounding chain. The
 * same as the range site's ATC page (bfrange-web/src/pages/AtcPage.tsx).
 */
import { parseAudioFrame } from './atc'

/** Band-limit to a radio's 300-3400 Hz with a touch of drive: how it sounds in the cockpit. */
function radioChain(ctx: AudioContext, volume: number) {
  const hp = ctx.createBiquadFilter()
  hp.type = 'highpass'
  hp.frequency.value = 300
  const lp = ctx.createBiquadFilter()
  lp.type = 'lowpass'
  lp.frequency.value = 3400
  const drive = ctx.createWaveShaper()
  const curve = new Float32Array(1024)
  for (let i = 0; i < curve.length; i++) {
    const x = (i / (curve.length - 1)) * 2 - 1
    curve[i] = Math.tanh(1.6 * x) / Math.tanh(1.6)
  }
  drive.curve = curve
  const gain = ctx.createGain()
  gain.gain.value = volume
  hp.connect(lp).connect(drive).connect(gain).connect(ctx.destination)
  return { input: hp as AudioNode, gain }
}

/** A burst of static, fading out: the squelch tail at the end of a transmission. */
function squelch(ctx: AudioContext, to: AudioNode, at: number, seconds = 0.12) {
  const n = Math.floor(ctx.sampleRate * seconds)
  const buf = ctx.createBuffer(1, n, ctx.sampleRate)
  const d = buf.getChannelData(0)
  for (let i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * 0.12 * (1 - i / n)
  const src = ctx.createBufferSource()
  src.buffer = buf
  src.connect(to)
  src.start(at)
}

/** Replays one past transmission at a time (the play button on each line). */
export class ClipPlayer {
  private ctx: AudioContext | null = null
  private input: AudioNode | null = null
  private gain: GainNode | null = null
  private current: AudioBufferSourceNode | null = null
  private volume = 0.8
  private onPlaying: (id: number | null) => void
  private url: (id: number) => string

  constructor(url: (id: number) => string, onPlaying: (id: number | null) => void) {
    this.url = url
    this.onPlaying = onPlaying
  }

  private ensure(): AudioContext {
    if (!this.ctx) {
      this.ctx = new AudioContext()
      const c = radioChain(this.ctx, this.volume)
      this.input = c.input
      this.gain = c.gain
    }
    void this.ctx.resume()
    return this.ctx
  }

  setVolume(v: number) {
    this.volume = v
    if (this.gain) this.gain.gain.value = v
  }

  setUrl(url: (id: number) => string) {
    this.url = url
  }

  stop() {
    this.current?.stop()
    this.current = null
    this.onPlaying(null)
  }

  close() {
    this.stop()
    void this.ctx?.close()
    this.ctx = null
  }

  async play(id: number) {
    this.stop()
    const ctx = this.ensure()
    try {
      const r = await fetch(this.url(id), { credentials: 'include' })
      if (!r.ok) throw new Error(String(r.status))
      const buf = await ctx.decodeAudioData(await r.arrayBuffer())
      const src = ctx.createBufferSource()
      src.buffer = buf
      src.connect(this.input!)
      src.onended = () => {
        if (this.current === src) {
          squelch(ctx, this.input!, ctx.currentTime)
          this.current = null
          this.onPlaying(null)
        }
      }
      this.current = src
      this.onPlaying(id)
      src.start()
    } catch {
      this.onPlaying(null) // aged out on the server, or not playable
    }
  }
}

/** Who is talking on which frequency right now. */
export type OnAir = Record<string, { who: string; text: string }>

/**
 * The live feed: the frequencies tuned as they are spoken. Audio arrives over
 * a WebSocket in 100 ms chunks and is scheduled back to back per frequency,
 * with a little buffer against network jitter; between transmissions there
 * is only silence.
 */
export class LiveFeed {
  private ctx: AudioContext
  private input: AudioNode
  private gain: GainNode
  private ws: WebSocket | null = null
  private next = new Map<string, number>()
  private onAir: OnAir = {}
  private url = ''
  private skip: (station: string) => boolean = () => false
  private live = false
  private retry: ReturnType<typeof setTimeout> | undefined
  private onChange: (a: OnAir, connected: boolean) => void

  constructor(volume: number, onChange: (a: OnAir, connected: boolean) => void) {
    this.onChange = onChange
    this.ctx = new AudioContext()
    const c = radioChain(this.ctx, volume)
    this.input = c.input
    this.gain = c.gain
  }

  setVolume(v: number) {
    this.gain.gain.value = v
  }

  /** Call inside the click that starts listening: browsers only allow audio after one. */
  unlock() {
    void this.ctx.resume()
  }

  /** Listen at `url`, reconnecting only when it changes. `skip` filters on this side. */
  start(url: string, skip: (station: string) => boolean) {
    this.skip = skip
    const again = !this.live || url !== this.url || !this.ws
    this.url = url
    this.live = true
    if (again) this.connect()
  }

  stop() {
    this.live = false
    clearTimeout(this.retry)
    this.ws?.close()
    this.ws = null
    this.onAir = {}
    this.onChange({}, false)
  }

  close() {
    this.stop()
    void this.ctx.close()
  }

  private connect() {
    this.ws?.close()
    const ws = new WebSocket(this.url)
    ws.binaryType = 'arraybuffer'
    this.ws = ws
    ws.onopen = () => this.onChange(this.onAir, true)
    ws.onclose = () => {
      if (this.ws !== ws) return
      this.onAir = {}
      this.onChange({}, false)
      if (this.live) this.retry = setTimeout(() => this.connect(), 3000)
    }
    ws.onmessage = e => (typeof e.data === 'string' ? this.control(e.data) : this.audio(e.data as ArrayBuffer))
  }

  private control(json: string) {
    let m: { on?: string; off?: string; who?: string; text?: string }
    try {
      m = JSON.parse(json)
    } catch {
      return
    }
    if (m.on && !this.skip(m.on)) {
      this.onAir = { ...this.onAir, [m.on]: { who: m.who ?? '', text: m.text ?? '' } }
      this.onChange(this.onAir, true)
    } else if (m.off) {
      const at = Math.max(this.next.get(m.off) ?? 0, this.ctx.currentTime)
      if (this.onAir[m.off]) squelch(this.ctx, this.input, at)
      // the indicator goes out when the audio does, not when the last chunk arrives
      const station = m.off
      setTimeout(() => {
        if (!this.onAir[station]) return
        const rest = { ...this.onAir }
        delete rest[station]
        this.onAir = rest
        this.onChange(this.onAir, true)
      }, Math.max(0, (at - this.ctx.currentTime) * 1000))
    }
  }

  private audio(buf: ArrayBuffer) {
    const f = parseAudioFrame(buf)
    if (!f || !f.samples.length || this.skip(f.station)) return
    const a = this.ctx.createBuffer(1, f.samples.length, 8000)
    const d = a.getChannelData(0)
    for (let i = 0; i < f.samples.length; i++) d[i] = f.samples[i] / 32768
    const now = this.ctx.currentTime
    let at = this.next.get(f.station) ?? 0
    // fallen behind (or a new transmission): start a little ahead, to ride out jitter
    if (at < now + 0.05) at = now + 0.35
    const src = this.ctx.createBufferSource()
    src.buffer = a
    src.connect(this.input)
    src.start(at)
    this.next.set(f.station, at + a.duration)
  }
}
