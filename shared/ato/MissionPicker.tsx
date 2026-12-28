// The ATO editor's mission type: a category first (Counter-Air, Counter-Land
// ... Air Mobility), then a task from it, an optional second task (CAS +
// SCAR), and the kind of CAP for a CAP, DCA or OCA flight. Shamansky's ask:
// quick to pick from NATO's six groups instead of one long list.
import { useEffect, useState, type CSSProperties, type ReactNode } from 'react'
import { CAP_MODIFIERS, groupOf, MISSION_GROUPS, roleName, takesCapModifier } from './ato'

export interface MissionValue {
  role?: string
  role2?: string
  modifier?: string
}

interface Props {
  value: MissionValue
  disabled?: boolean
  onChange: (patch: Required<MissionValue>) => void
  inputStyle?: CSSProperties
}

const label: CSSProperties = { fontSize: '0.625rem', textTransform: 'uppercase', letterSpacing: '0.04em', opacity: 0.7 }
const mono: CSSProperties = { fontFamily: 'var(--font-mono, monospace)' }

function Box({ name, children, grow = 1 }: { name: string; children: ReactNode; grow?: number }) {
  return (
    <label style={{ display: 'flex', flexDirection: 'column', gap: 2, flex: grow, minWidth: 0 }}>
      <span style={label}>{name}</span>
      {children}
    </label>
  )
}

export default function MissionPicker({ value, disabled, onChange, inputStyle }: Props) {
  const role = value.role ?? ''
  const role2 = value.role2 ?? ''
  const modifier = value.modifier ?? ''
  const [group, setGroup] = useState<string>(groupOf(role) ?? MISSION_GROUPS[0].name)
  // follow a task set from outside (a draft, "fly with this package")
  useEffect(() => {
    const g = groupOf(role)
    if (g) setGroup(g)
  }, [role])
  const set = (p: Partial<Required<MissionValue>>) => {
    const next = { role, role2, modifier, ...p }
    if (next.role2 === next.role || !next.role) next.role2 = ''
    if (!takesCapModifier(next.role, next.role2)) next.modifier = ''
    onChange(next)
  }
  const tasks = MISSION_GROUPS.find(g => g.name === group)?.tasks ?? []
  const style = { ...inputStyle, ...mono }
  return (
    <div style={{ display: 'flex', gap: 8, flexWrap: 'wrap', alignItems: 'flex-end' }}>
      <Box name="Category" grow={2}>
        <select className="vs-input" style={inputStyle} disabled={disabled} value={group}
          onChange={e => setGroup(e.target.value)}>
          {MISSION_GROUPS.map(g => <option key={g.name} value={g.name}>{g.name}</option>)}
        </select>
      </Box>
      <Box name="Mission">
        <select className="vs-input" style={style} disabled={disabled} value={tasks.some(t => t[0] === role) ? role : ''}
          title={role ? roleName(role) : undefined}
          onChange={e => set({ role: e.target.value })}>
          <option value="">{role && !tasks.some(t => t[0] === role) ? role : '—'}</option>
          {tasks.map(([code, name]) => <option key={code} value={code} title={name}>{code}</option>)}
        </select>
      </Box>
      <Box name="2nd task">
        <select className="vs-input" style={style} disabled={disabled || !role} value={role2}
          title={role2 ? roleName(role2) : 'An ATO line can carry two tasks'}
          onChange={e => set({ role2: e.target.value })}>
          <option value="">—</option>
          {MISSION_GROUPS.map(g => (
            <optgroup key={g.name} label={g.name}>
              {g.tasks.filter(t => t[0] !== role).map(([code, name]) => <option key={code} value={code} title={name}>{code}</option>)}
            </optgroup>
          ))}
        </select>
      </Box>
      {takesCapModifier(role, role2) && (
        <Box name="CAP type">
          <select className="vs-input" style={style} disabled={disabled} value={modifier}
            title={CAP_MODIFIERS.find(m => m[0] === modifier)?.[1]}
            onChange={e => set({ modifier: e.target.value })}>
            <option value="">—</option>
            {CAP_MODIFIERS.map(([code, name]) => <option key={code} value={code} title={name}>{code}</option>)}
          </select>
        </Box>
      )}
      {role && (
        <span style={{ flexBasis: '100%', fontSize: '0.65rem', opacity: 0.7 }}>
          {roleName(role)}{role2 ? ` + ${roleName(role2)}` : ''}
          {modifier ? ` · ${CAP_MODIFIERS.find(m => m[0] === modifier)?.[1]}` : ''}
        </span>
      )}
    </div>
  )
}
