import { lazy, Suspense, type ReactNode } from 'react'
import NewsPage from './pages/NewsPage'
import { BrowserRouter, Routes, Route, Navigate } from 'react-router-dom'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { RoundProvider } from './context/RoundContext'
import { InstanceProvider } from './context/InstanceContext'
import { AuthProvider } from './context/AuthContext'
import Layout from './components/Layout'
import Dashboard from './pages/Dashboard'
import LoginPage from './pages/LoginPage'
import { PilotPage } from './pages/PilotPage'
import { useAuth } from './context/AuthContext'

// Route-level code splitting. Dashboard and LoginPage stay eager -- they are
// the two entry points, and deferring them would just add a round trip where
// it hurts most. Everything else pulls its own heavy dependencies (MapLibre,
// Leaflet, milsymbol, jsPDF, recharts) only when someone navigates there.
const Objectives       = lazy(() => import('./pages/Objectives'))
const BriefingPage     = lazy(() => import('./pages/BriefingPage'))
const Leaderboard      = lazy(() => import('./pages/Leaderboard'))
const Pilots           = lazy(() => import('./pages/Pilots'))
const SortieDebriefPage = lazy(() => import('./pages/SortieDebriefPage'))
const KillFeed         = lazy(() => import('./pages/KillFeed'))
const AdminPage        = lazy(() => import('./pages/AdminPage'))
const ConfigEditorPage = lazy(() => import('./pages/ConfigEditorPage'))
const OpsPage          = lazy(() => import('./pages/OpsPage'))
const BotConsolePage   = lazy(() => import('./pages/BotConsolePage'))
const AboutPage        = lazy(() => import('./pages/AboutPage'))
const CockpitPage      = lazy(() => import('./pages/CockpitPage'))
const IntelPage        = lazy(() => import('./pages/IntelPage'))
const IntelTestPage    = lazy(() => import('./pages/IntelTestPage'))
const ScopePage        = lazy(() => import('./scope/ScopePage'))
const TacMapPage       = lazy(() => import('./pages/TacMapPage'))
const SnapshotPage     = lazy(() => import('./pages/SnapshotPage'))
const GroundWarPage    = lazy(() => import('./pages/GroundWarPage'))
const PriceListPage    = lazy(() => import('./pages/PriceListPage'))
const HqPage           = lazy(() => import('./pages/HqPage'))
const AtcPage          = lazy(() => import('./pages/AtcPage'))
const ReplayListPage   = lazy(() => import('./replay/ReplayListPage'))
const RoundsPage       = lazy(() => import('./pages/RoundsPage'))
const SquadronsPage    = lazy(() => import('./pages/SquadronsPage'))
const OobPage          = lazy(() => import('./pages/OobPage'))
const ArmoryPage       = lazy(() => import('./pages/ArmoryPage'))
const ReplayPage       = lazy(() => import('./replay/ReplayPage'))
const LocalReplayPage  = lazy(() => import('./replay/LocalReplayPage'))

/** Shown while a route chunk is in flight. Deliberately quiet -- on a fast
 *  connection the chunk arrives before this is perceptible, and a spinner
 *  that flashes for 80ms reads as jank. */
function RouteFallback() {
  return (
    <div style={{
      display: 'flex', alignItems: 'center', justifyContent: 'center',
      flex: 1, minHeight: 200, color: 'var(--text-dim)',
      fontFamily: 'var(--font-mono)', fontSize: '0.68rem', letterSpacing: '0.14em',
    }}>
      LOADING&#8230;
    </div>
  )
}

const queryClient = new QueryClient({
  defaultOptions: { queries: { staleTime: 10_000, retry: 1 } },
})

/** Login-gated and coalition-locked pages (recon intel, per-side briefing):
 *  you must be signed in and resolvable to a Blue/Red side this campaign
 *  (admins exempt). */
function RequireCoalition({ what, children }: { what: string; children: ReactNode }) {
  const { user, loading } = useAuth()
  // BriefingPage's ?mock flag (dev builds only) renders the page from
  // fixtures and never calls the API, so gating it on a real coalition just
  // made mock mode unreachable. import.meta.env.DEV is false in any
  // production bundle, so this cannot loosen the live gate.
  if (import.meta.env.DEV && new URLSearchParams(location.search).has('mock')) {
    return <>{children}</>
  }
  if (loading) return null
  if (!user) return <Navigate to="/login" replace />
  if (!user.side && !user.is_admin) {
    return (
      <div style={{
        display: 'flex', flexDirection: 'column', gap: 8, alignItems: 'center',
        justifyContent: 'center', height: '100%', padding: 24, textAlign: 'center',
        color: 'var(--text-muted)', fontSize: '0.85rem',
      }}>
        <div style={{ fontFamily: 'var(--font-display)', fontSize: '1.4rem', letterSpacing: '0.12em', color: 'var(--text)' }}>
          NO COALITION
        </div>
        <div style={{ maxWidth: 400, lineHeight: 1.6 }}>
          The {what} is locked to your coalition, and the dashboard can't tell
          which side you're on. Make sure your Discord is linked
          (<code>-linkme</code> in DCS chat), and that you've taken a slot on the
          server this campaign, then reload.
        </div>
      </div>
    )
  }
  return <>{children}</>
}

export default function App() {
  return (
    <QueryClientProvider client={queryClient}>
      <AuthProvider>
        <InstanceProvider>
          <BrowserRouter>
            <RoundProvider>
            <Suspense fallback={<RouteFallback />}>
            <Routes>
              <Route path="/login" element={<LoginPage />} />
              <Route path="/cockpit" element={<CockpitPage />} />
              {/* Chromeless public map for the Discord status embed. */}
              <Route path="/snapshot" element={<SnapshotPage />} />
              {/* A development harness, not a product page: dev builds only. */}
              {import.meta.env.DEV && <Route path="/inteltest" element={<IntelTestPage />} />}
              <Route path="/" element={<Layout />}>
                <Route index element={<Dashboard />} />
                <Route path="map" element={<TacMapPage />} />
                {/* The radar scope (raw contacts, BRAA, bullseye, GCI seat), linked from the TacMap. */}
                <Route path="scope" element={<ScopePage />} />
                <Route path="news" element={<NewsPage />} />
                <Route path="objectives" element={<Objectives />} />
                <Route path="briefing" element={<RequireCoalition what="briefing"><BriefingPage /></RequireCoalition>} />
                <Route path="leaderboard" element={<Leaderboard />} />
                <Route path="pilots" element={<Pilots />} />
                <Route path="pilots/:ucid/sortie/:id" element={<SortieDebriefPage />} />
                <Route path="kills" element={<KillFeed />} />
                <Route path="replay" element={<ReplayListPage />} />
                <Route path="rounds" element={<RoundsPage />} />
                <Route path="squadrons" element={<SquadronsPage />} />
                <Route path="oob" element={<OobPage />} />
                {/* Every weapon and airframe, and what this campaign's era bans. Public. */}
                <Route path="armory" element={<ArmoryPage />} />
                <Route path="replay/file" element={<LocalReplayPage />} />
                <Route path="replay/:rec" element={<ReplayPage />} />
              <Route path="intel" element={<RequireCoalition what="recon intel"><IntelPage /></RequireCoalition>} />
              <Route path="command" element={<RequireCoalition what="command"><GroundWarPage /></RequireCoalition>} />
              <Route path="prices" element={<RequireCoalition what="the price list"><PriceListPage /></RequireCoalition>} />
              <Route path="ground" element={<RequireCoalition what="ground command"><GroundWarPage /></RequireCoalition>} />
              <Route path="hq" element={<RequireCoalition what="the theatre HQ"><HqPage /></RequireCoalition>} />
              <Route path="atc" element={<RequireCoalition what="ATC radio"><AtcPage /></RequireCoalition>} />
              <Route path="admin" element={<AdminPage />} />
              <Route path="admin/config" element={<ConfigEditorPage />} />
              <Route path="admin/ops" element={<OpsPage />} />
              <Route path="admin/bot" element={<BotConsolePage />} />
              <Route path="about" element={<AboutPage />} />
              <Route path="pilot/:ucid" element={<PilotPage />} />
              <Route path="*" element={<Navigate to="/" replace />} />
              </Route>
            </Routes>
            </Suspense>
            </RoundProvider>
          </BrowserRouter>
        </InstanceProvider>
      </AuthProvider>
    </QueryClientProvider>
  )
}
