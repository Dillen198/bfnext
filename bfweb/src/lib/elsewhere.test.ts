import { describe, expect, it } from 'vitest'
import { VS_URLS } from '@shared/web/urls'
import { elsewhere, handOffUrl, lookProfile, onAdminPage } from './elsewhere'

describe('elsewhere', () => {
  it('sends Red Storm to its own dashboard and keeps Levant Ablaze here', () => {
    expect(elsewhere('redstorm')).toBe(VS_URLS.redstorm)
    expect(elsewhere('vs1')).toBeUndefined()
    expect(elsewhere('a-test-box')).toBeUndefined()
    expect(elsewhere(undefined)).toBeUndefined()
  })
  it('keeps the admin pages here', () => {
    expect(onAdminPage('/admin')).toBe(true)
    expect(onAdminPage('/admin/config')).toBe(true)
    expect(onAdminPage('/administrator')).toBe(false)
    expect(onAdminPage('/leaderboard')).toBe(false)
  })
  it('lands on the same page there, without the ?instance= that chose it', () => {
    expect(handOffUrl(VS_URLS.redstorm, { pathname: '/leaderboard', search: '?instance=redstorm', hash: '' }))
      .toBe(`${VS_URLS.redstorm}/leaderboard`)
    expect(handOffUrl(VS_URLS.redstorm, { pathname: '/pilots', search: '?ucid=abc&instance=redstorm', hash: '' }))
      .toBe(`${VS_URLS.redstorm}/pilots?ucid=abc`)
  })
})

describe('lookProfile', () => {
  it("dresses each campaign of this dashboard in its own look", () => {
    expect(lookProfile('vs1')?.theme).toBe('desert')
    expect(lookProfile('germany91')?.theme).toBe('curtain')
    expect(lookProfile('germany91')?.title).toBe("Germany '91")
  })
  it('falls back to the modern campaign, and leaves Red Storm plain', () => {
    expect(lookProfile(undefined)?.instanceId).toBe('vs1')
    expect(lookProfile('a-test-box')?.instanceId).toBe('vs1')
    expect(lookProfile('redstorm')).toBeUndefined()
  })
  it('names the campaign by the mission the server runs, in the same look', () => {
    const gulf = lookProfile('vs1', { sortie: 'GULF', label: 'Modern' })
    expect(gulf?.title).toBe('Gulf Ablaze')
    expect(gulf?.theme).toBe('desert')
    expect(gulf?.instanceId).toBe('vs1')
    expect(lookProfile('vs1', { sortie: 'SYRIA' })?.title).toBe('Levant Ablaze')
    expect(lookProfile('vs1', { sortie: null })?.title).toBe('Levant Ablaze')
    // a mission of that name on Red Storm's server does not bring it here
    expect(lookProfile('redstorm', { sortie: 'GULF' })).toBeUndefined()
  })
  it("lets a server's own config dress it, with no profile in code", () => {
    const p = lookProfile('blacksea', { theme: 'Curtain', brand_name: ' Black Sea 1991 ', label: 'Black Sea' })
    expect(p?.theme).toBe('curtain')
    expect(p?.title).toBe('Black Sea 1991')
    expect(p?.instanceId).toBe('blacksea')
    // a theme alone: the server's own name, never the modern campaign's
    expect(lookProfile('blacksea', { theme: 'desert', label: 'Black Sea' })?.title).toBe('Black Sea')
    // the config overrides a known profile; an unknown theme id is ignored
    expect(lookProfile('germany91', { theme: 'desert' })?.theme).toBe('desert')
    expect(lookProfile('germany91', { theme: 'vaporwave' })?.theme).toBe('curtain')
    // a look this dashboard has no stylesheet for (the retired phosphor, Red Storm's staff paper) is not worn
    expect(lookProfile('germany91', { theme: 'phosphor' })?.theme).toBe('curtain')
    expect(lookProfile('blacksea', { theme: 'staff', label: 'Black Sea' })?.theme).toBe('desert')
    expect(lookProfile('blacksea', { theme: 'phosphor', label: 'Black Sea' })?.theme).toBe('desert')
    expect(lookProfile('vs1', { brand_name: 'Levant Ablaze II' })?.title).toBe('Levant Ablaze II')
    // a dashboard elsewhere stays elsewhere, whatever its config says
    expect(lookProfile('redstorm', { theme: 'desert' })).toBeUndefined()
  })
  it('keeps a campaign\'s own masthead picture, and lends it to no other server', () => {
    expect(lookProfile('germany91')?.art).toBe('/media/germany91/faceoff.jpg')
    expect(lookProfile('vs1')?.art).toBeUndefined()
    // a config-only server in the Iron Curtain draws the wall, not Germany's jets
    expect(lookProfile('blacksea', { theme: 'curtain', label: 'Black Sea' })?.art).toBeUndefined()
  })
})
