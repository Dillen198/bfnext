import type { ServerProfile } from '../config/servers'
import * as gulf from '@shared/servers/gulf'
import DesertPage from './DesertPage'

export default function GulfPage({ profile }: { profile: ServerProfile }) {
  return (
    <DesertPage
      profile={profile}
      brief={gulf}
      title={['Gulf', 'Ablaze']}
      tape={gulf.OPERATION}
      frontsNote="No land border: water lies between the two sides everywhere, and the islands are the front line."
      storyLead="Thirteen moments the war can turn on."
    />
  )
}
