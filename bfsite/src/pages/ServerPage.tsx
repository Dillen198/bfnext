import { lazy, Suspense, useEffect, type ComponentType, type LazyExoticComponent } from 'react'
import { useParams } from 'react-router-dom'
import { serverBySlug, type ServerProfile } from '../config/servers'
import NotFoundPage from './NotFoundPage'

type PageComponent = LazyExoticComponent<ComponentType<{ profile: ServerProfile }>>

// Each server page brings its own stylesheet and fonts, so it loads only
// when someone opens it. Pages go by slug, not theme: Southern Flank and
// Germany '91 share the staff paper but are different pages.
const PAGES: Record<string, PageComponent> = {
  syria: lazy(() => import('../servers/SyriaPage')),
  gulf: lazy(() => import('../servers/GulfPage')),
  'southern-flank': lazy(() => import('../servers/RedStormPage')),
  'germany-91': lazy(() => import('../servers/Germany91Page')),
  range: lazy(() => import('../servers/RangePage')),
}

export default function ServerPage() {
  const { slug } = useParams()
  const profile = serverBySlug(slug)
  useEffect(() => {
    if (profile) document.title = `${profile.title} — Vector Strike`
  }, [profile])
  if (!profile || !(profile.slug in PAGES)) return <NotFoundPage />
  const Page = PAGES[profile.slug]
  return (
    <Suspense fallback={<div className="server-loading" aria-busy="true" />}>
      <Page profile={profile} />
    </Suspense>
  )
}
