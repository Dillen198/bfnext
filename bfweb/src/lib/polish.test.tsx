// The shared polish components, rendered to markup (no DOM needed).
import { describe, expect, it } from 'vitest'
import { renderToStaticMarkup } from 'react-dom/server'
import Odometer from '@shared/web/Odometer'
import Decode from '@shared/web/Decode'
import Collapse from '@shared/web/Collapse'
import { useToast } from '@shared/web/toastContext'

describe('polish components', () => {
  it('rolls each digit to its place and keeps separators', () => {
    const html = renderToStaticMarkup(<Odometer value={1205} />)
    expect(html).toContain('<span class="vs-sr">1,205</span>')
    // four digit columns, the comma left as a symbol
    expect(html.match(/vs-odo-col/g)).toHaveLength(4)
    expect(html).toContain('translateY(-1em)')
    expect(html).toContain('translateY(-5em)')
    expect(html).toContain('<span class="vs-odo-sym" aria-hidden="true">,</span>')
  })

  it('leaves letters alone in a string value', () => {
    const html = renderToStaticMarkup(<Odometer value="3/4 UP" />)
    expect(html.match(/vs-odo-col/g)).toHaveLength(2)
    expect(html).toContain('>U<')
  })

  it('shows decoding text plainly before it animates (server render, copy-paste)', () => {
    expect(renderToStaticMarkup(<Decode text="VIPER 1 CAP" />)).toBe('VIPER 1 CAP')
  })

  it('marks a collapsing row', () => {
    expect(renderToStaticMarkup(<Collapse gone><i>x</i></Collapse>)).toContain('data-gone="true"')
  })

  it('a toast outside the provider is a no-op', () => {
    let push: ReturnType<typeof useToast> | undefined
    function Probe() { push = useToast(); return null }
    renderToStaticMarkup(<Probe />)
    expect(() => push!('hello')).not.toThrow()
  })
})
