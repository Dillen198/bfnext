import type { ServerProfile } from '../config/servers'
import * as syria from '@shared/servers/syria'
import DesertPage from './DesertPage'

export default function SyriaPage({ profile }: { profile: ServerProfile }) {
  return (
    <DesertPage
      profile={profile}
      brief={syria}
      title={['Levant', 'Ablaze']}
      tape="Operation Bronze Helm"
      frontsNote="Where the fighting is, measured when the campaign was rebalanced: an objective counts as live within 120 km of an enemy one."
      storyLead="Fourteen moments the war can turn on."
    />
  )
}
