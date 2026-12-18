// Config editor › Frequencies: download this server's frequency database as
// a workbook, upload it edited, see every change, then save both files.

import { useMemo, useRef, useState, type CSSProperties } from 'react'
import { useQuery, useQueryClient } from '@tanstack/react-query'
import { Alert, Comms, Download, Upload } from '@icons'
import { api } from '../api'
import CheckDraw from '@shared/web/CheckDraw'
import { useToast } from '@shared/web/toastContext'
import { applyRows, band, check, mhzText, readRows, type Applied, type FreqRow, type Json } from './model'

const card: CSSProperties = { padding: '0.8rem 0.9rem', marginBottom: '0.8rem' }
const dim: CSSProperties = { fontSize: '0.64rem', color: 'var(--text-dim)', lineHeight: 1.55 }
const btn: CSSProperties = {
  display: 'inline-flex', alignItems: 'center', gap: 6, fontSize: '0.68rem', padding: '0.45rem 0.9rem',
  borderRadius: 3, cursor: 'pointer', fontWeight: 600, letterSpacing: '0.04em',
}
const th: CSSProperties = { textAlign: 'left', padding: '4px 6px', color: 'var(--text-dim)', fontWeight: 600, borderBottom: '1px solid var(--border)' }
const td: CSSProperties = { padding: '4px 6px', borderBottom: '1px solid var(--border)', verticalAlign: 'top' }

const loadExcel = () => import('exceljs').then(m => (m as unknown as { default: typeof import('exceljs') }).default ?? m)

interface Props {
  cfg: Json
  /** The editor has unsaved edits: saving here would throw them away. */
  blocked: boolean
}

interface Upload {
  file: string
  rows: FreqRow[]
  warnings: string[]
  servers: string[]
}

export default function FrequencyPanel({ cfg, blocked }: Props) {
  const qc = useQueryClient()
  const toast = useToast()
  const { data: info, error } = useQuery({ queryKey: ['admin', 'freqs'], queryFn: api.admin.freqs, retry: false })
  const [busy, setBusy] = useState<string | null>(null)
  const [msg, setMsg] = useState<{ ok: boolean; text: string } | null>(null)
  const [upload, setUpload] = useState<Upload | null>(null)
  const [server, setServer] = useState('')
  const file = useRef<HTMLInputElement>(null)

  const rows = useMemo(() => (info ? readRows(info.server, cfg, info) : []), [info, cfg])
  const problems = useMemo(() => check(rows), [rows])
  const counts = useMemo(() => {
    const live = rows.filter(r => r.mhz !== null && r.sheet !== 'fixed')
    return {
      total: live.length,
      comms: rows.filter(r => r.sheet === 'comms').length,
      support: rows.filter(r => r.sheet === 'support' && r.mhz !== null).length,
      gci: rows.filter(r => r.sheet === 'gci' && r.mhz !== null).length,
      atc: rows.filter(r => r.sheet === 'atc' && r.mhz !== null).length,
    }
  }, [rows])

  const applied: Applied | null = useMemo(() => {
    if (!upload || !info || !server) return null
    return applyRows(server, upload.rows, cfg, info.gci, info)
  }, [upload, info, server, cfg])
  const uploadProblems = useMemo(
    () => (upload && server ? check(upload.rows.filter(r => r.server === server)).filter(p => p.bad) : []),
    [upload, server],
  )

  const download = async () => {
    if (!info) return
    setBusy('Building the workbook…'); setMsg(null)
    try {
      const Excel = await loadExcel()
      const { buildWorkbook } = await import('./workbook')
      const wb = await buildWorkbook(rows, { title: info.server, generated: new Date() }, Excel)
      const buf = await wb.xlsx.writeBuffer()
      const url = URL.createObjectURL(new Blob([buf], { type: 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet' }))
      const a = document.createElement('a')
      a.href = url
      a.download = `frequencies-${info.server}-${new Date().toISOString().slice(0, 10)}.xlsx`
      a.click()
      setTimeout(() => URL.revokeObjectURL(url), 5000)
    } catch (e) {
      setMsg({ ok: false, text: `Could not build the workbook: ${e instanceof Error ? e.message : String(e)}` })
    } finally {
      setBusy(null)
    }
  }

  const read = async (f: File) => {
    setBusy('Reading the workbook…'); setMsg(null)
    try {
      const Excel = await loadExcel()
      const { readWorkbook } = await import('./workbook')
      const got = await readWorkbook(await f.arrayBuffer(), Excel)
      const servers = [...new Set(got.rows.map(r => r.server))]
      setUpload({ file: f.name, rows: got.rows, warnings: got.warnings, servers })
      setServer(info && servers.includes(info.server) ? info.server : servers.length === 1 ? servers[0] : '')
    } catch (e) {
      setMsg({ ok: false, text: `That is not a frequency workbook: ${e instanceof Error ? e.message : String(e)}` })
    } finally {
      setBusy(null)
    }
  }

  const save = async () => {
    if (!applied || blocked) return
    setBusy('Saving…'); setMsg(null)
    try {
      const done: string[] = []
      if (applied.cfgChanges.length && applied.cfg) {
        await api.admin.cfgSave(applied.cfg)
        done.push(`engine CFG (${applied.cfgChanges.length} change${applied.cfgChanges.length === 1 ? '' : 's'})`)
      }
      if (applied.gciChanges.length && applied.gci) {
        await api.admin.freqsGciSave(applied.gci)
        done.push(`gci.json (${applied.gciChanges.length})`)
      }
      toast(done.length ? `Frequencies saved: ${done.join(' and ')}.` : 'Nothing to save: the sheet matches the server.')
      setMsg({
        ok: true,
        text: done.length
          ? `Saved ${done.join(' and ')}, each with a backup. Restart the mission${applied.gciChanges.length ? ' and bfdb' : ''} to put them on the air.`
          : 'Nothing to save: the sheet matches the server.',
      })
      setUpload(null)
      await qc.invalidateQueries({ queryKey: ['admin', 'cfg'] })
      await qc.invalidateQueries({ queryKey: ['admin', 'freqs'] })
    } catch (e) {
      setMsg({ ok: false, text: `Save failed: ${e instanceof Error ? e.message : String(e)}` })
      toast(`Frequency save failed: ${e instanceof Error ? e.message : String(e)}`, 'error')
    } finally {
      setBusy(null)
    }
  }

  const changes = applied ? [...applied.cfgChanges.map(c => ({ ...c, file: 'engine CFG' })), ...applied.gciChanges.map(c => ({ ...c, file: 'gci.json' }))] : []

  return (
    <div>
      <div className="vs-card" style={card}>
        <div className="flex items-center gap-2" style={{ marginBottom: 6 }}>
          <Comms size={14} style={{ color: 'var(--accent)' }} />
          <span style={{ fontSize: '0.8rem', fontWeight: 600, color: 'var(--text)' }}>Frequency database</span>
          {info && <span style={{ ...dim, marginLeft: 'auto' }}>{info.server}</span>}
        </div>
        <div style={dim}>
          Every radio this server uses in one workbook: the comms card, intra-flight channels, AWACS, tankers and
          drones with their TACANs, GCI, the campaign ATC plan, navaid pools and what is fixed in code. Download it,
          fix or remove what you don't need, upload it, check the changes, save. The engine reads its config when the
          mission starts and bfdb reads gci.json when it starts, so restart them afterwards.
        </div>
        {error && <div style={{ ...dim, color: '#ef4444', marginTop: 6 }}>{error instanceof Error ? error.message : String(error)}</div>}
        {info?.gci_error && <div style={{ ...dim, color: '#f59e0b', marginTop: 6 }}>GCI/ATC: {info.gci_error}. Those rows are left out.</div>}
        {info && (
          <div className="flex items-center gap-2" style={{ marginTop: 10, flexWrap: 'wrap' }}>
            <button type="button" style={{ ...btn, background: 'var(--accent)', color: '#000', border: 'none' }} disabled={!!busy} onClick={download}>
              <Download size={13} /> Download sheet
            </button>
            <input ref={file} type="file" accept=".xlsx" style={{ display: 'none' }}
              onChange={e => { const f = e.target.files?.[0]; e.target.value = ''; if (f) void read(f) }} />
            <button type="button" style={{ ...btn, background: 'none', color: 'var(--text)', border: '1px solid var(--border)' }} disabled={!!busy} onClick={() => file.current?.click()}>
              <Upload size={13} /> Upload edited sheet
            </button>
            {busy && <span style={dim}>{busy}</span>}
          </div>
        )}
        {msg && (
          <div className="flex items-center gap-2" style={{ marginTop: 8, fontSize: '0.68rem', color: msg.ok ? 'var(--accent)' : '#ef4444' }}>
            {msg.ok ? <CheckDraw size={14} /> : <Alert size={13} />} {msg.text}
          </div>
        )}
      </div>

      {info && !upload && (
        <div className="vs-card" style={card}>
          <div style={{ fontSize: '0.7rem', fontWeight: 600, color: 'var(--text)', marginBottom: 6 }}>
            {counts.total} frequencies · {counts.comms} comms card lines · {counts.support} AI radios · {counts.gci} GCI · {counts.atc} ATC
          </div>
          {problems.length === 0 ? (
            <div style={{ ...dim, color: 'var(--accent)' }}>No clashes or out-of-band frequencies.</div>
          ) : (
            <>
              <div style={{ ...dim, marginBottom: 4 }}>What the checks found now:</div>
              <ul style={{ margin: 0, paddingLeft: 16, ...dim }}>
                {[...new Set(problems.map(p => `${p.row.station}: ${p.text}`))].slice(0, 30).map(t => (
                  <li key={t} style={{ color: problems.find(p => `${p.row.station}: ${p.text}` === t)?.bad ? '#ef4444' : 'var(--text-muted)' }}>{t}</li>
                ))}
              </ul>
            </>
          )}
        </div>
      )}

      {upload && (
        <div className="vs-card" style={card}>
          <div className="flex items-center gap-2" style={{ marginBottom: 6, flexWrap: 'wrap' }}>
            <span style={{ fontSize: '0.75rem', fontWeight: 600, color: 'var(--text)' }}>{upload.file}</span>
            <span style={dim}>{upload.rows.length} rows</span>
            {upload.servers.length > 1 || (info && !upload.servers.includes(info.server)) ? (
              <label style={{ ...dim, marginLeft: 'auto' }}>
                Rows of{' '}
                <select value={server} onChange={e => setServer(e.target.value)}
                  style={{ background: 'var(--bg-input)', color: 'var(--text)', border: '1px solid var(--border)', fontSize: '0.66rem' }}>
                  <option value="">pick a server</option>
                  {upload.servers.map(s => <option key={s} value={s}>{s}</option>)}
                </select>{' '}
                go to {info?.server}
              </label>
            ) : null}
          </div>
          {upload.warnings.map(w => <div key={w} style={{ ...dim, color: '#f59e0b' }}>{w}</div>)}
          {applied?.errors.map(w => <div key={w} style={{ ...dim, color: '#ef4444' }}>{w}</div>)}
          {uploadProblems.length > 0 && (
            <div style={{ marginTop: 6 }}>
              <div style={{ ...dim, color: '#ef4444' }}>Problems in the sheet (it can still be saved):</div>
              <ul style={{ margin: 0, paddingLeft: 16, ...dim }}>
                {[...new Set(uploadProblems.map(p => `${p.row.station}: ${p.text}`))].slice(0, 20).map(t => <li key={t}>{t}</li>)}
              </ul>
            </div>
          )}
          {!server ? (
            <div style={{ ...dim, marginTop: 6 }}>Pick which server's rows to apply.</div>
          ) : changes.length === 0 ? (
            <div style={{ ...dim, marginTop: 6 }}>No changes: the sheet matches this server.</div>
          ) : (
            <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.64rem', marginTop: 8 }}>
              <thead><tr><th style={th}>File</th><th style={th}>What</th><th style={th}>Before</th><th style={th}>After</th></tr></thead>
              <tbody>
                {changes.map((c, i) => (
                  <tr key={i}>
                    <td style={{ ...td, color: 'var(--text-dim)' }}>{c.file}</td>
                    <td style={{ ...td, color: 'var(--text)' }}>{c.where}</td>
                    <td style={{ ...td, color: c.before ? 'var(--text-muted)' : 'var(--text-dim)', fontFamily: 'var(--font-mono)' }}>{c.before || '—'}</td>
                    <td style={{ ...td, color: c.after ? 'var(--accent)' : '#ef4444', fontFamily: 'var(--font-mono)' }}>{c.after || 'removed'}</td>
                  </tr>
                ))}
              </tbody>
            </table>
          )}
          <div className="flex items-center gap-2" style={{ marginTop: 10 }}>
            <button type="button" disabled={!!busy || blocked || !changes.length}
              style={{ ...btn, background: 'var(--accent)', color: '#000', border: 'none', opacity: !changes.length || blocked ? 0.5 : 1 }}
              onClick={save}>
              Save {changes.length} change{changes.length === 1 ? '' : 's'}
            </button>
            <button type="button" style={{ ...btn, background: 'none', color: 'var(--text-muted)', border: '1px solid var(--border)' }} onClick={() => setUpload(null)}>
              Cancel
            </button>
            {blocked && <span style={{ ...dim, color: '#f59e0b' }}>Save or drop your other config edits first.</span>}
          </div>
        </div>
      )}

      {info && !upload && (
        <div className="vs-card" style={card}>
          <div style={{ fontSize: '0.7rem', fontWeight: 600, color: 'var(--text)', marginBottom: 6 }}>Comms card</div>
          <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.64rem' }}>
            <thead><tr><th style={th}>Side</th><th style={th}>Ch</th><th style={th}>Station</th><th style={th}>MHz</th><th style={th}>Band</th></tr></thead>
            <tbody>
              {rows.filter(r => r.sheet === 'comms').map(r => (
                <tr key={r.key}>
                  <td style={{ ...td, color: r.side === 'Blue' ? '#60a5fa' : '#f87171' }}>{r.side}</td>
                  <td style={td}>{r.preset ?? ''}</td>
                  <td style={{ ...td, color: 'var(--text)' }}>{r.station}</td>
                  <td style={{ ...td, fontFamily: 'var(--font-mono)' }}>{mhzText(r.mhz)} {r.modulation}</td>
                  <td style={{ ...td, color: band(r.mhz) === 'OUT OF BAND' ? '#ef4444' : 'var(--text-dim)' }}>{band(r.mhz)}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      )}
    </div>
  )
}
