import { useMemo } from 'react'
import { useQuery } from '@tanstack/react-query'
import { api, roundNo, type ServerInstance } from '../api'
import { useInstance } from '../context/InstanceContext'
import { appliesTo, fmtUtc, maintenanceVisible, type NoticeLevel as Level } from '@shared/web/status'
import { lasted, ROUND_NEWS_MS, useReadState as useSharedReadState } from '@shared/web/notifications'
import { STATUS_PAGE, useStatusFile } from './statusFile'
import { CHANGELOG_URL, RELEASE_NEWS_MS, latestRelease, releaseSummary } from '@shared/web/changelog'

// ─────────────────────────────────────────────────────────────────────────────
// What the notification bell lists. Three sources:
//   * status.json: every hand-written notice, and maintenance windows from a
//     week out until they end -- the ones for the selected server, or for all.
//   * bfdb: each server's last won round, for a week after it ends.
//   * the players' changelog (a wiki page, @shared/web/changelog): the newest
//     release, for two weeks. Writing the changelog is what posts it.
// Read state is per viewer and per browser (localStorage). It only drives the
// unread count; nothing here is lost if storage is unavailable.
// ─────────────────────────────────────────────────────────────────────────────

export type NotificationKind = 'round' | 'update' | Level

export interface AppNotification {
  /** Stable across polls, so read state survives a refetch. */
  id: string
  kind: NotificationKind
  title: string
  message?: string
  /** When it happened (ms), for ordering and "3h ago". */
  time: number
  /** CSS colour of its marker. */
  color: string
  /** The server it is about, when it is about one. */
  instance?: string
  link?: { href: string; label: string; external?: boolean }
}

const READ_KEY = 'vs-notifications-read'

const LEVEL_COLOR: Record<Level, string> = {
  outage: 'var(--red)',
  maintenance: 'var(--yellow)',
  degraded: 'var(--yellow)',
  info: 'var(--accent)',
}

/** A server's last won round, while it is news. */
function roundNotification(inst: ServerInstance, now: number, multi: boolean): AppNotification | null {
  const r = inst.last_round
  if (!r?.end || (r.winner !== 'Blue' && r.winner !== 'Red')) return null
  const end = Date.parse(r.end)
  if (Number.isNaN(end) || now - end > ROUND_NEWS_MS) return null
  const blue = r.winner === 'Blue'
  const side = (blue ? inst.blue_label : inst.red_label) || r.winner_name || r.winner
  return {
    id: `round:${inst.id}:${r.id}`,
    kind: 'round',
    title: `Round ${roundNo(r)} over: ${side} won`,
    message: `${multi ? `${inst.label}. ` : ''}The round lasted ${lasted(r.start, r.end)} and ended ${fmtUtc(r.end)}.`,
    time: end,
    color: blue ? 'var(--blue)' : 'var(--red)',
    instance: inst.id,
    link: { href: `/rounds?round=${r.id}`, label: 'Full rundown' },
  }
}

export function useNotifications(): AppNotification[] {
  const { current, multi } = useInstance()
  const file = useStatusFile()
  // Its own minute poll: the shared instance list is cached for five
  // minutes, and a round result that turns up late is no news.
  const inst = useQuery({
    queryKey: ['instances', 'notifications'],
    queryFn: api.instances,
    refetchInterval: 60_000,
    staleTime: 30_000,
  })
  // The changelog changes a few times a week at most.
  const log = useQuery({
    queryKey: ['changelog'],
    queryFn: api.changelog,
    refetchInterval: 15 * 60_000,
    staleTime: 10 * 60_000,
    retry: false,
  })
  const fileAt = file.dataUpdatedAt
  const instAt = inst.dataUpdatedAt

  return useMemo(() => {
    const now = Math.max(fileAt, instAt) || 0
    const id = current?.id
    const out: AppNotification[] = []
    for (const n of file.data?.notices ?? []) {
      if (!appliesTo(n.servers, id)) continue
      const eta = fmtUtc(n.eta)
      out.push({
        id: `notice:${n.id}`,
        kind: n.level,
        title: n.title,
        message: [n.message, eta && `${n.level === 'maintenance' ? 'Until' : 'Expected back'} ${eta}.`].filter(Boolean).join(' ') || undefined,
        time: Date.parse(n.since ?? '') || fileAt,
        color: LEVEL_COLOR[n.level] ?? LEVEL_COLOR.info,
        link: { href: STATUS_PAGE, label: 'Status', external: true },
      })
    }
    for (const m of file.data?.maintenance ?? []) {
      if (!maintenanceVisible(m, now) || !appliesTo(m.servers, id)) continue
      const start = Date.parse(m.start)
      const running = start <= now
      out.push({
        id: `maint:${m.start}`,
        kind: 'maintenance',
        title: `${running ? 'Maintenance now' : 'Maintenance planned'}: ${m.title}`,
        message: [m.message, `${fmtUtc(m.start)} to ${fmtUtc(m.end)}.`].filter(Boolean).join(' '),
        time: running ? start : now,
        color: LEVEL_COLOR.maintenance,
        link: { href: STATUS_PAGE, label: 'Status', external: true },
      })
    }
    for (const i of inst.data?.instances ?? []) {
      const r = roundNotification(i, now, multi)
      if (r) out.push(r)
    }
    const release = log.data && latestRelease(log.data.content)
    if (release && (!now || now - release.time < RELEASE_NEWS_MS)) {
      out.push({
        id: `changelog:${release.version}`,
        kind: 'update',
        title: `Update ${release.version} is live`,
        message: releaseSummary(release),
        time: release.time,
        color: 'var(--accent)',
        link: { href: CHANGELOG_URL, label: 'Changelog', external: true },
      })
    }
    return out.sort((a, b) => b.time - a.time)
  }, [file.data, inst.data, log.data, fileAt, instAt, current?.id, multi])
}

/** Which notifications this viewer has seen, and a way to mark them seen. */
export function useReadState(items: AppNotification[]) {
  return useSharedReadState(items, READ_KEY)
}
