import { useState } from 'react'
import { useQuery } from '@tanstack/react-query'
import FieldsTab from '@shared/briefing/FieldsTab'
import { api, type SituationReport } from '../api'
import { useAuth } from '../context/AuthContext'
import { stockName } from '../lib/format'

type Side = 'Blue' | 'Red'

/**
 * Your side's airfields, FARPs and carriers under the order of battle: what
 * to watch for at each, and what its warehouse holds (the Briefing's old
 * FIELDS tab). The picture is coalition-locked by bfdb, so this shows only
 * to a pilot whose side it knows, or to an admin, who picks one.
 */
export default function OobFields() {
  const { user } = useAuth()
  const own: Side | null = user?.side === 'Red' ? 'Red' : user?.side === 'Blue' ? 'Blue' : null
  const admin = !!user?.is_admin && !own
  const [adminSide, setAdminSide] = useState<Side>('Blue')
  const side: Side = own ?? adminSide
  const sit = useQuery<SituationReport>({
    queryKey: ['situation', side],
    queryFn: () => api.situation(admin ? side : undefined),
    refetchInterval: 45_000,
    enabled: !!own || admin,
  })
  const [field, setField] = useState<string | null>(null)
  const stock = useQuery({
    queryKey: ['warehouse', field],
    queryFn: () => api.warehouse(field!),
    enabled: !!field && (!!own || admin),
    refetchInterval: 60_000,
  })
  if (!own && !admin) return null
  return (
    <section aria-label="Your fields" style={{ display: 'flex', flexDirection: 'column', gap: 8 }}>
      <div style={{ display: 'flex', alignItems: 'center', gap: 10, flexWrap: 'wrap' }}>
        <span className="oob-label" style={{ fontSize: '0.72rem', fontWeight: 700, letterSpacing: '0.1em' }}>
          FIELDS · {side.toUpperCase()}
        </span>
        <span className="oob-label" style={{ flex: 1 }}>
          your airfields, FARPs and carriers: what to watch for, and what each warehouse holds
        </span>
        {admin && (
          <div style={{ display: 'flex', border: '1px solid var(--border)', borderRadius: 4, overflow: 'hidden' }}>
            {(['Blue', 'Red'] as Side[]).map(s => (
              <button key={s} type="button" aria-pressed={side === s} onClick={() => { setAdminSide(s); setField(null) }}
                style={{
                  padding: '4px 12px', fontSize: '0.68rem', fontWeight: 700, letterSpacing: '0.06em',
                  border: 'none', cursor: 'pointer',
                  background: side === s ? (s === 'Blue' ? '#1d4ed8' : '#b91c1c') : 'var(--bg-elevated)',
                  color: side === s ? '#fff' : 'var(--text-dim)',
                }}>{s.toUpperCase()}</button>
            ))}
          </div>
        )}
      </div>
      {sit.error && (
        <div className="oob-label" style={{ color: '#e06060' }}>{(sit.error as Error).message}</div>
      )}
      <FieldsTab
        report={sit.data}
        selected={field}
        onSelect={setField}
        warehouse={{ data: stock.data, loading: stock.isLoading, error: stock.error ? (stock.error as Error).message : null }}
        nameOf={stockName}
      />
    </section>
  )
}
