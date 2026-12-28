// The price list: what the treasury pays for everything a side can order on
// this server, and why. Orders (each with its quote), every vehicle type and
// the class it is priced as, the class table, a formation builder that sends
// its pick to the command map, and -- for admins -- the price editor, which
// applies at once and saves to the config (POST /api/admin/prices).
//
// The numbers are the engine's (`CommandPicture.prices` and each order's
// `breakdown`); the page only adds the income terms and the editor's preview.
import { useMemo, useState, type ReactElement, type ReactNode } from 'react'
import { Link } from 'react-router-dom'
import { useQuery, useQueryClient } from '@tanstack/react-query'
import { Search, Supply } from '@icons'
import PageHeader from '../components/PageHeader'
import { api, type CommandPicture, type OrderOption, type PriceSheet, type PricesCfg, type VehiclePrice } from '../api'
import { useAuth } from '../context/AuthContext'
import { useInstance } from '../context/InstanceContext'
import { createCommandMock } from './commandMock'
import { QuoteCard } from './groundwar/QuoteCard'
import { isFormationKey } from './groundwar/buyFormation'
import {
  CLASS_LABEL, DEFAULT_PRICES, checkPrices, fmtMinutes, fmtPoints, fmtShare, incomeMinutes, orderTotal,
  previewClass, previewScale, previewVehicle, treasuryShare,
} from '../lib/price'
import './prices.css'

type Tab = 'orders' | 'vehicles' | 'classes' | 'builder' | 'edit'
type Sort = 'price-desc' | 'price-asc' | 'name' | 'category'

const CATEGORY_ORDER = ['Air', 'Fires', 'Ground', 'Artillery', 'Naval', 'Logistics', 'Intel', 'Formations']
const fmtScale = (f: number): string => (Number.isInteger(f) ? String(f) : f.toFixed(2))

export default function PriceListPage(): ReactElement {
  const { user } = useAuth()
  const { selected: instance } = useInstance()
  const mockMode = import.meta.env.DEV && new URLSearchParams(location.search).has('mock')
  const mock = useMemo(() => (mockMode ? createCommandMock() : null), [mockMode])
  const adminPick = !!user?.is_admin && !user?.side
  const [viewSide, setViewSide] = useState<'Blue' | 'Red'>('Blue')
  const side = adminPick ? viewSide : undefined
  const q = useQuery<CommandPicture>({
    queryKey: ['command', instance, side ?? '', mock ? 'mock' : ''],
    queryFn: () => (mock ? Promise.resolve(mock.picture()) : api.command.picture(side)),
    refetchInterval: 15000,
    retry: false,
  })
  const [tab, setTab] = useState<Tab>('orders')
  const cp = q.data
  const sheet = cp?.prices ?? null
  const isAdmin = !!user?.is_admin || mockMode

  const tabs: { key: Tab; label: string; hidden?: boolean }[] = [
    { key: 'orders', label: 'Orders' },
    { key: 'vehicles', label: 'Vehicles' },
    { key: 'classes', label: 'Classes' },
    { key: 'builder', label: 'Formation builder', hidden: !cp?.buy_formation },
    { key: 'edit', label: 'Edit prices', hidden: !isAdmin || !sheet },
  ]

  const right = adminPick ? (
    <div className="pr-sidepick" role="group" aria-label="Which side">
      {(['Blue', 'Red'] as const).map((s) => (
        <button key={s} type="button" aria-pressed={viewSide === s} onClick={() => setViewSide(s)}>{s.toUpperCase()}</button>
      ))}
    </div>
  ) : undefined

  return (
    <div className="pr-page">
      <PageHeader art="flanker" title="PRICE LIST" icon={Supply} right={right}
        sub="What the treasury pays for every order on this server, and how each price is worked out" />
      {q.isLoading && <p className="pr-note">Loading the price list…</p>}
      {q.isError && <p className="pr-note pr-bad">The price list isn't available: {(q.error as Error).message}</p>}
      {cp && (
        <>
          <Summary cp={cp} sheet={sheet} />
          {!sheet && <p className="pr-note">This server's engine predates itemised prices: orders show their total only.</p>}
          <div className="pr-tabs" role="tablist">
            {tabs.filter((t) => !t.hidden).map((t) => (
              <button key={t.key} type="button" role="tab" aria-selected={tab === t.key} className="vs-tab" onClick={() => setTab(t.key)}>
                {t.label}
              </button>
            ))}
          </div>
          {tab === 'orders' && <OrdersTab cp={cp} sheet={sheet} />}
          {tab === 'vehicles' && sheet && <VehiclesTab sheet={sheet} treasury={cp.treasury} />}
          {tab === 'vehicles' && !sheet && <p className="pr-note">No vehicle prices from this engine.</p>}
          {tab === 'classes' && sheet && <ClassesTab sheet={sheet} />}
          {tab === 'classes' && !sheet && <p className="pr-note">No class table from this engine.</p>}
          {tab === 'builder' && <BuilderTab cp={cp} sheet={sheet} />}
          {tab === 'edit' && sheet && <EditTab sheet={sheet} mock={!!mock} />}
        </>
      )}
    </div>
  )
}

// ── Summary ──────────────────────────────────────────────────────────────

function Summary({ cp, sheet }: { cp: CommandPicture; sheet: PriceSheet | null }): ReactElement {
  const orders = cp.orders ?? []
  const affordable = orders.filter((o) => orderTotal(o, isFormationKey(o.key) ? cp.buy_formation?.min_count ?? 1 : 1) <= cp.treasury).length
  const inc = sheet?.income_per_hour ?? null
  const why = !sheet ? '' : sheet.scale === 1
    ? 'prices as configured'
    : sheet.scale > sheet.cost_scale + 1e-9 && sheet.settings.follow_income
      ? `this server's income is ${fmtScale(sheet.scale)}× the ${sheet.settings.reference_income_per_hour.toLocaleString()} an hour the prices are set for`
      : `the HQ's cost scale`
  return (
    <div className="pr-summary">
      <Stat label={`${cp.side} treasury`} value={cp.treasury.toLocaleString()}
        sub={inc ? `${fmtMinutes(incomeMinutes(cp.treasury, inc)!)} of income banked` : undefined} />
      <Stat label="Income" value={inc ? `${fmtPoints(inc)} / h` : '—'}
        sub={inc ? `${fmtPoints(inc / 12)} every 5 minutes, before underdog pay` : 'no regular deposit'} />
      <Stat label="Price scale" value={sheet ? `×${fmtScale(sheet.scale)}` : '—'} sub={why} />
      <Stat label="Affordable now" value={`${affordable} of ${orders.length}`} sub="orders the treasury can pay for" />
      {sheet && (
        <details className="pr-how">
          <summary>How prices are worked out</summary>
          <ul>
            <li><b>Ground units</b> are priced vehicle by vehicle: {sheet.settings.baseline.toLocaleString()} × the multiple for its class
              (an MBT is ×{sheet.settings.classes.armor ?? 3}), or an exact price set for that type. See <i>Vehicles</i> and <i>Classes</i>.</li>
            <li>A deployment by road adds a <b>deployment fee</b> ({sheet.deploy_fee.toLocaleString()}); a bought formation adds a
              <b> formation fee</b> ({sheet.formation_fee.toLocaleString()}) once per order, however many copies.</li>
            <li><b>Air, naval and fire-support</b> orders cost what the Theatre HQ pays for the same operation, so the AI and the
              commanders pay alike. A paratroop drop is its troops plus the helicopter lift.</li>
            <li>Every price is multiplied by the <b>price scale</b> (×{fmtScale(sheet.scale)}): the HQ's cost scale, and never less than
              this server's income over {sheet.settings.reference_income_per_hour.toLocaleString()} an hour, so a richer server doesn't make
              everything cheap.</li>
          </ul>
        </details>
      )}
    </div>
  )
}

function Stat({ label, value, sub }: { label: string; value: string; sub?: string }): ReactElement {
  return (
    <div className="stat-card pr-stat">
      <span className="stat-card-label">{label}</span>
      <span className="pr-stat-value">{value}</span>
      {sub && <span className="pr-stat-sub">{sub}</span>}
    </div>
  )
}

// ── Shared toolbar ───────────────────────────────────────────────────────

function Toolbar({ search, setSearch, chips, chip, setChip, sort, setSort, affordable, setAffordable, extra }: {
  search: string
  setSearch: (s: string) => void
  chips: string[]
  chip: string
  setChip: (c: string) => void
  sort: Sort
  setSort: (s: Sort) => void
  affordable?: boolean
  setAffordable?: (b: boolean) => void
  extra?: ReactNode
}): ReactElement {
  return (
    <div className="pr-toolbar">
      <label className="pr-search">
        <Search size={13} />
        <input type="search" value={search} onChange={(e) => setSearch(e.target.value)} placeholder="Search" aria-label="Search" />
      </label>
      <div className="pr-chips" role="group" aria-label="Filter">
        {['All', ...chips].map((c) => (
          <button key={c} type="button" aria-pressed={chip === c} onClick={() => setChip(c)}>{c}</button>
        ))}
      </div>
      {extra}
      <label className="pr-sort">
        Sort
        <select value={sort} onChange={(e) => setSort(e.target.value as Sort)}>
          <option value="price-desc">Price, highest first</option>
          <option value="price-asc">Price, lowest first</option>
          <option value="name">Name</option>
          <option value="category">Category</option>
        </select>
      </label>
      {setAffordable && (
        <label className="pr-check">
          <input type="checkbox" checked={!!affordable} onChange={(e) => setAffordable(e.target.checked)} />
          Affordable only
        </label>
      )}
    </div>
  )
}

/** Price, its income terms and its share of the treasury, as table cells. */
function MoneyCells({ cost, inc, treasury }: { cost: number; inc: number | null; treasury: number }): ReactElement {
  const mins = incomeMinutes(cost, inc)
  const share = treasuryShare(cost, treasury)
  return (
    <>
      <td className="pr-num pr-price">{cost.toLocaleString()}</td>
      <td className="pr-num pr-dim pr-opt">{mins == null ? '—' : fmtMinutes(mins)}</td>
      <td className={`pr-num pr-opt ${share > 1 ? 'pr-bad' : 'pr-dim'}`}>
        <span className="pr-bar" style={{ ['--w' as string]: `${Math.min(100, share * 100)}%` }} />
        {fmtShare(share)}
      </td>
    </>
  )
}

const MONEY_HEAD = (
  <>
    <th className="pr-num">Price</th>
    <th className="pr-num pr-opt" title="How long the regular treasury income takes to pay for it">≈ Income</th>
    <th className="pr-num pr-opt" title="Share of the treasury now">Treasury</th>
  </>
)

// ── Orders ───────────────────────────────────────────────────────────────

function OrdersTab({ cp, sheet }: { cp: CommandPicture; sheet: PriceSheet | null }): ReactElement {
  const [search, setSearch] = useState('')
  const [chip, setChip] = useState('All')
  const [sort, setSort] = useState<Sort>('price-desc')
  const [affordable, setAffordable] = useState(false)
  const [open, setOpen] = useState<string | null>(null)
  const orders = useMemo(() => cp.orders ?? [], [cp.orders])
  const inc = sheet?.income_per_hour ?? null
  const minCopies = cp.buy_formation?.min_count ?? 1
  // a formation is listed at its smallest order
  const copiesOf = (o: OrderOption) => (isFormationKey(o.key) ? minCopies : 1)
  const chips = useMemo(() => rankCats([...new Set(orders.map((o) => o.category || 'Other'))]), [orders])
  const rows = useMemo(() => {
    const copies = (o: OrderOption) => (isFormationKey(o.key) ? minCopies : 1)
    const s = search.trim().toLowerCase()
    const out = orders.filter((o) =>
      (chip === 'All' || (o.category || 'Other') === chip)
      && (!s || o.label.toLowerCase().includes(s) || o.detail.toLowerCase().includes(s)
        || (o.breakdown ?? []).some((l) => l.label.toLowerCase().includes(s)))
      && (!affordable || orderTotal(o, copies(o)) <= cp.treasury))
    return sortBy(out, sort, (o) => orderTotal(o, copies(o)), (o) => o.label, (o) => o.category)
  }, [orders, search, chip, sort, affordable, cp.treasury, minCopies])
  return (
    <section className="vs-card pr-panel">
      <Toolbar search={search} setSearch={setSearch} chips={chips} chip={chip} setChip={setChip}
        sort={sort} setSort={setSort} affordable={affordable} setAffordable={setAffordable} />
      <table className="pr-table">
        <thead>
          <tr><th>Order</th><th className="pr-opt">Category</th>{MONEY_HEAD}<th className="pr-opt">Now</th></tr>
        </thead>
        <tbody>
          {rows.map((o) => {
            const copies = copiesOf(o)
            const cost = orderTotal(o, copies)
            const isOpen = open === o.key
            return [
              <tr key={o.key} className={`pr-row${isOpen ? ' open' : ''}`} onClick={() => setOpen(isOpen ? null : o.key)}
                aria-expanded={isOpen} tabIndex={0} onKeyDown={(e) => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); setOpen(isOpen ? null : o.key) } }}>
                <td>
                  <span className="pr-name">{o.label}</span>
                  {copies > 1 && <span className="pr-tag">from {copies}</span>}
                  <span className="pr-detail">{o.detail}</span>
                </td>
                <td className="pr-opt pr-dim">{o.category}</td>
                <MoneyCells cost={cost} inc={inc} treasury={cp.treasury} />
                <td className={`pr-opt ${o.why_not ? 'pr-bad' : 'pr-ok'}`}>{o.why_not ? 'unavailable' : 'can order'}</td>
              </tr>,
              isOpen && (
                <tr key={`${o.key}-q`} className="pr-quote-row">
                  <td colSpan={6}>
                    <div className="pr-quote">
                      <QuoteCard lines={o.breakdown ?? [{ label: o.label, basis: '', count: 1, each: o.cost, per_order: true }]}
                        copies={copies} title={copies > 1 ? `${copies} × ${o.label}` : o.label} treasury={cp.treasury} incomePerHour={inc} />
                      <div className="pr-quote-side">
                        {o.why_not && <p className="pr-bad">Not now: {o.why_not}.</p>}
                        <Link className="vs-btn" to={orderLink(o, copies)}>Order it on the command map</Link>
                      </div>
                    </div>
                  </td>
                </tr>
              ),
            ]
          })}
          {rows.length === 0 && <tr><td colSpan={6} className="pr-empty">Nothing matches.</td></tr>}
        </tbody>
      </table>
    </section>
  )
}

const orderLink = (o: OrderOption, copies: number): string =>
  isFormationKey(o.key) ? `/command?buy=${encodeURIComponent(o.key)}&n=${copies}` : '/command'

// ── Vehicles ─────────────────────────────────────────────────────────────

function VehiclesTab({ sheet, treasury }: { sheet: PriceSheet; treasury: number }): ReactElement {
  const [search, setSearch] = useState('')
  const [chip, setChip] = useState('All')
  const [sort, setSort] = useState<Sort>('price-desc')
  const inc = sheet.income_per_hour
  const classOf = (v: VehiclePrice) => (v.fixed ? 'fixed price' : v.class)
  const chips = useMemo(() => [...new Set(sheet.vehicles.map(classOf))].sort(), [sheet.vehicles])
  const rows = useMemo(() => {
    const s = search.trim().toLowerCase()
    const out = sheet.vehicles.filter((v) =>
      (chip === 'All' || classOf(v) === chip)
      && (!s || v.typ.toLowerCase().includes(s) || v.used_in.some((u) => u.toLowerCase().includes(s))))
    return sortBy(out, sort, (v) => v.each, (v) => v.typ, classOf)
  }, [sheet.vehicles, search, chip, sort])
  return (
    <section className="vs-card pr-panel">
      <Toolbar search={search} setSearch={setSearch} chips={chips} chip={chip} setChip={setChip} sort={sort} setSort={setSort} />
      <table className="pr-table">
        <thead><tr><th>Vehicle</th><th>Priced as</th>{MONEY_HEAD}<th className="pr-opt">Comes in</th></tr></thead>
        <tbody>
          {rows.map((v) => (
            <tr key={v.typ}>
              <td className="pr-name">{v.typ}</td>
              <td><span className={`pr-class${v.fixed ? ' fixed' : ''}`}>{v.fixed ? 'fixed' : v.class}</span></td>
              <MoneyCells cost={v.each} inc={inc} treasury={treasury} />
              <td className="pr-opt pr-dim pr-used" title={v.used_in.join('\n')}>{v.used_in.join(', ')}</td>
            </tr>
          ))}
          {rows.length === 0 && <tr><td colSpan={6} className="pr-empty">Nothing matches.</td></tr>}
        </tbody>
      </table>
    </section>
  )
}

// ── Classes ──────────────────────────────────────────────────────────────

function ClassesTab({ sheet }: { sheet: PriceSheet }): ReactElement {
  const inc = sheet.income_per_hour
  const max = Math.max(1, ...sheet.classes.map((c) => c.each))
  return (
    <section className="vs-card pr-panel">
      <p className="pr-lede">
        A vehicle costs <b>{sheet.baseline_each.toLocaleString()}</b> (the baseline, {sheet.settings.baseline} × the price scale
        {' '}{fmtScale(sheet.scale)}) times the multiple of its class. The class comes from what the engine knows the unit is:
        a SAM's range, a gun, armour, an anti-tank missile, and the most specific wins.
      </p>
      <table className="pr-table">
        <thead><tr><th>Class</th><th className="pr-num">Multiple</th><th className="pr-num">Per vehicle</th><th className="pr-num pr-opt">≈ Income</th><th className="pr-opt">Types here</th></tr></thead>
        <tbody>
          {sheet.classes.map((c) => {
            const here = sheet.vehicles.filter((v) => !v.fixed && v.class_key === c.key)
            const mins = incomeMinutes(c.each, inc)
            return (
              <tr key={c.key}>
                <td className="pr-name">{c.label}</td>
                <td className="pr-num">×{c.multiple}</td>
                <td className="pr-num pr-price">
                  <span className="pr-bar" style={{ ['--w' as string]: `${(c.each / max) * 100}%` }} />
                  {c.each.toLocaleString()}
                </td>
                <td className="pr-num pr-dim pr-opt">{mins == null ? '—' : fmtMinutes(mins)}</td>
                <td className="pr-opt pr-dim pr-used">{here.length ? here.map((v) => v.typ).join(', ') : '—'}</td>
              </tr>
            )
          })}
        </tbody>
      </table>
    </section>
  )
}

// ── Formation builder ────────────────────────────────────────────────────

function BuilderTab({ cp, sheet }: { cp: CommandPicture; sheet: PriceSheet | null }): ReactElement {
  const limits = cp.buy_formation
  const opts = (cp.orders ?? []).filter((o) => isFormationKey(o.key))
  const [key, setKey] = useState(opts[0]?.key ?? '')
  const [count, setCount] = useState(6)
  if (!limits || opts.length === 0) return <p className="pr-note">This side can't buy formations on this server.</p>
  const opt = opts.find((o) => o.key === key) ?? opts[0]
  const n = Math.min(limits.max_count, Math.max(limits.min_count, count))
  const total = orderTotal(opt, n)
  const full = limits.in_field >= limits.max_in_field
  const inc = sheet?.income_per_hour ?? null
  // what the most this side could afford of it is
  const perCopy = orderTotal(opt, 2) - orderTotal(opt, 1)
  const fixed = orderTotal(opt, 1) - perCopy
  const most = perCopy > 0 ? Math.floor((cp.treasury - fixed) / perCopy) : limits.max_count
  return (
    <section className="vs-card pr-panel pr-builder">
      <div className="pr-builder-pick">
        <label>
          Unit
          <select value={opt.key} onChange={(e) => setKey(e.target.value)}>
            {opts.map((o) => <option key={o.key} value={o.key}>{o.label} · {o.cost.toLocaleString()} a copy</option>)}
          </select>
        </label>
        <label>
          How many: <b>{n}</b>
          <input type="range" min={limits.min_count} max={limits.max_count} value={n} onChange={(e) => setCount(Number(e.target.value))} />
          <span className="pr-dim">{limits.min_count} to {limits.max_count} a formation</span>
        </label>
        <ul className="pr-facts">
          <li>Each copy: <b>{perCopy.toLocaleString()}</b>; the formation fee is paid once.</li>
          <li>The treasury could pay for <b>{Math.max(0, Math.min(most, limits.max_count))}</b> {most > limits.max_count ? '(the most an order may buy)' : 'now'}.</li>
          <li>Formations in the field: <b>{limits.in_field} of {limits.max_in_field}</b>{full ? ' — full, none can be bought until one stands down' : ''}.</li>
          <li>Built at our nearest safe base within {Math.round(limits.range_m / 1000)} km of the route's first point.</li>
        </ul>
        {opt.why_not && <p className="pr-bad">Not now: {opt.why_not}.</p>}
        <Link className={`vs-btn${full || total > cp.treasury ? ' disabled' : ''}`} to={orderLink(opt, n)}>
          Route {n} × {opt.label} on the command map
        </Link>
      </div>
      <QuoteCard lines={opt.breakdown ?? [{ label: opt.label, basis: '', count: 1, each: opt.cost, per_order: false }]}
        copies={n} title={`${n} × ${opt.label}`} treasury={cp.treasury} incomePerHour={inc} />
    </section>
  )
}

// ── Admins: the price editor ─────────────────────────────────────────────

function EditTab({ sheet, mock }: { sheet: PriceSheet; mock: boolean }): ReactElement {
  const qc = useQueryClient()
  const [draft, setDraft] = useState<PricesCfg>(() => structuredClone(sheet.settings))
  const [newTyp, setNewTyp] = useState('')
  const [busy, setBusy] = useState(false)
  const [msg, setMsg] = useState<{ ok: boolean; text: string } | null>(null)
  const set = <K extends keyof PricesCfg>(k: K, v: PricesCfg[K]) => setDraft((d) => ({ ...d, [k]: v }))
  const scale = previewScale(sheet, draft)
  const problem = checkPrices(draft)
  const dirty = JSON.stringify(draft) !== JSON.stringify(sheet.settings)
  const changed = sheet.vehicles.filter((v) => previewVehicle(v, draft, scale) !== v.each)
  const tank = previewClass('armor', draft, scale)
  const sixTanks = 6 * tank + Math.round(draft.formation_fee * scale)
  const inc = sheet.income_per_hour
  const classKeys = Object.keys(DEFAULT_PRICES.classes)

  const save = async () => {
    if (problem) return
    if (!confirm(`Save the new prices? ${changed.length} vehicle price${changed.length === 1 ? '' : 's'} change. They apply in the running mission at once and are written to the engine config, so a restart keeps them.`)) return
    setBusy(true)
    setMsg(null)
    try {
      if (mock) {
        setMsg({ ok: true, text: 'Mock mode: nothing was sent.' })
      } else {
        const r = await api.admin.pricesSave(draft)
        const parts = [
          r.live ? 'in force now' : `not applied to the running mission (${r.live_error})`,
          r.saved ? 'saved to the config' : `not saved to the config (${r.saved_error})`,
        ]
        setMsg({ ok: r.live && r.saved, text: `Prices ${parts.join('; ')}.` })
        await qc.invalidateQueries({ queryKey: ['command'] })
      }
    } catch (e) {
      setMsg({ ok: false, text: (e as Error).message })
    } finally {
      setBusy(false)
    }
  }

  const num = (v: string) => (v.trim() === '' ? NaN : Number(v))

  return (
    <section className="vs-card pr-panel pr-edit">
      <div className="pr-edit-preview" aria-live="polite">
        <div><span>Price scale</span><b>×{fmtScale(scale)}</b>{scale !== sheet.scale && <i>now ×{fmtScale(sheet.scale)}</i>}</div>
        <div><span>One MBT</span><b>{tank.toLocaleString()}</b>{inc ? <i>{fmtMinutes(incomeMinutes(tank, inc)!)} of income</i> : null}</div>
        <div><span>Six-tank formation</span><b>{sixTanks.toLocaleString()}</b>{inc ? <i>{fmtMinutes(incomeMinutes(sixTanks, inc)!)} of income</i> : null}</div>
        <div><span>Vehicle prices changing</span><b>{changed.length}</b><i>of {sheet.vehicles.length}</i></div>
      </div>

      <fieldset className="pr-fields">
        <legend>General</legend>
        <label className="pr-check"><input type="checkbox" checked={draft.enabled} onChange={(e) => set('enabled', e.target.checked)} />
          Itemised prices (off: every deployable costs its old flat price)</label>
        <label className="pr-check"><input type="checkbox" checked={draft.follow_income} onChange={(e) => set('follow_income', e.target.checked)} />
          Prices follow the income</label>
        <NumField label="Reference income an hour" hint="the income the prices are set for" value={draft.reference_income_per_hour}
          onChange={(v) => set('reference_income_per_hour', num(v))} disabled={!draft.follow_income} />
        <NumField label="Baseline" hint="a class multiple of 1, before the scale" value={draft.baseline} onChange={(v) => set('baseline', num(v))} />
        <NumField label="Deployment fee" hint="per road deployment" value={draft.deploy_fee} onChange={(v) => set('deploy_fee', num(v))} />
        <NumField label="Formation fee" hint="once per bought formation" value={draft.formation_fee} onChange={(v) => set('formation_fee', num(v))} />
        <NumField label="Action factor" hint="for actions no HQ operation matches" step={0.1} value={draft.action_factor} onChange={(v) => set('action_factor', num(v))} />
      </fieldset>

      <fieldset className="pr-fields">
        <legend>Class multiples</legend>
        <table className="pr-table pr-compact">
          <thead><tr><th>Class</th><th className="pr-num">Multiple</th><th className="pr-num">Per vehicle</th></tr></thead>
          <tbody>
            {classKeys.map((k) => {
              const now = sheet.classes.find((c) => c.key === k)?.each
              const next = previewClass(k, draft, scale)
              return (
                <tr key={k}>
                  <td>{CLASS_LABEL[k] ?? k}</td>
                  <td className="pr-num">
                    <input type="number" min={0} max={1000} step={0.1} value={draft.classes[k] ?? 0} aria-label={`${CLASS_LABEL[k] ?? k} multiple`}
                      onChange={(e) => set('classes', { ...draft.classes, [k]: num(e.target.value) })} />
                  </td>
                  <td className="pr-num">
                    {now != null && now !== next && <s className="pr-dim">{now.toLocaleString()}</s>} {next.toLocaleString()}
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </fieldset>

      <fieldset className="pr-fields">
        <legend>Exact unit prices</legend>
        <p className="pr-dim">A type listed here costs this, times the price scale, whatever its class.</p>
        <table className="pr-table pr-compact">
          <thead><tr><th>DCS type</th><th className="pr-num">Price</th><th className="pr-num">After scale</th><th /></tr></thead>
          <tbody>
            {Object.entries(draft.units).map(([typ, v]) => (
              <tr key={typ}>
                <td className="pr-name">{typ}</td>
                <td className="pr-num">
                  <input type="number" min={0} step={1} value={v} aria-label={`${typ} price`}
                    onChange={(e) => set('units', { ...draft.units, [typ]: num(e.target.value) })} />
                </td>
                <td className="pr-num">{Number.isFinite(v) ? Math.round(v * scale).toLocaleString() : '—'}</td>
                <td>
                  <button type="button" className="pr-link" onClick={() => {
                    const u = { ...draft.units }
                    delete u[typ]
                    set('units', u)
                  }}>Remove</button>
                </td>
              </tr>
            ))}
            <tr>
              <td>
                <input list="pr-types" value={newTyp} onChange={(e) => setNewTyp(e.target.value)} placeholder="Add a type…" aria-label="DCS type to price" />
                <datalist id="pr-types">
                  {sheet.vehicles.filter((v) => !(v.typ in draft.units)).map((v) => <option key={v.typ} value={v.typ}>{v.class}</option>)}
                </datalist>
              </td>
              <td colSpan={3}>
                <button type="button" className="vs-btn vs-btn-outline" disabled={!newTyp.trim() || newTyp.trim() in draft.units} onClick={() => {
                  const typ = newTyp.trim()
                  const v = sheet.vehicles.find((x) => x.typ === typ)
                  // start from what it costs now, before the scale
                  const start = v ? Math.round(v.each / Math.max(scale, 1e-9)) : draft.baseline
                  set('units', { ...draft.units, [typ]: start })
                  setNewTyp('')
                }}>Add</button>
              </td>
            </tr>
          </tbody>
        </table>
      </fieldset>

      <div className="pr-edit-actions">
        {problem && <p className="pr-bad">{problem}</p>}
        {msg && <p className={msg.ok ? 'pr-ok' : 'pr-bad'}>{msg.text}</p>}
        <button type="button" className="vs-btn vs-btn-outline" disabled={!dirty || busy} onClick={() => { setDraft(structuredClone(sheet.settings)); setMsg(null) }}>Undo changes</button>
        <button type="button" className="vs-btn vs-btn-outline" disabled={busy} onClick={() => setDraft({ ...structuredClone(DEFAULT_PRICES), units: draft.units })}>Engine defaults</button>
        <button type="button" className="vs-btn" disabled={!dirty || !!problem || busy} onClick={() => void save()}>
          {busy ? 'Saving…' : 'Save and apply'}
        </button>
      </div>
    </section>
  )
}

function NumField({ label, hint, value, onChange, step = 1, disabled }: {
  label: string
  hint: string
  value: number
  onChange: (v: string) => void
  step?: number
  disabled?: boolean
}): ReactElement {
  return (
    <label className="pr-num-field">
      <span>{label}<i>{hint}</i></span>
      <input type="number" min={0} step={step} value={Number.isFinite(value) ? value : ''} disabled={disabled} onChange={(e) => onChange(e.target.value)} />
    </label>
  )
}

// ── Helpers ──────────────────────────────────────────────────────────────

function rankCats(cats: string[]): string[] {
  const rank = (k: string) => {
    const i = CATEGORY_ORDER.indexOf(k)
    return i < 0 ? CATEGORY_ORDER.length : i
  }
  return cats.sort((a, b) => rank(a) - rank(b) || a.localeCompare(b))
}

function sortBy<T>(xs: T[], sort: Sort, price: (x: T) => number, name: (x: T) => string, cat: (x: T) => string): T[] {
  const out = [...xs]
  switch (sort) {
    case 'price-desc': return out.sort((a, b) => price(b) - price(a) || name(a).localeCompare(name(b)))
    case 'price-asc': return out.sort((a, b) => price(a) - price(b) || name(a).localeCompare(name(b)))
    case 'name': return out.sort((a, b) => name(a).localeCompare(name(b)))
    case 'category': return out.sort((a, b) => cat(a).localeCompare(cat(b)) || price(b) - price(a))
  }
}
