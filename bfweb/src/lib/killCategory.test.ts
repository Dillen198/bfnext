import { describe, it, expect } from 'vitest'
import { guessTargetLabel } from './killCategory'

describe('guessTargetLabel', () => {
  // The rows reported on Discord, 14 December 2026.
  it('files SAM launchers as air defence, not helicopters', () => {
    expect(guessTargetLabel('SA-11 Buk LN 9A310M1')).toBe('AIR DEF')
    expect(guessTargetLabel('2S6 Tunguska')).toBe('AIR DEF')
    expect(guessTargetLabel('Hawk ln')).toBe('AIR DEF')
  })
  it('files transports and the JF-17 as aircraft', () => {
    expect(guessTargetLabel('JF-17')).toBe('AIRCRAFT')
    expect(guessTargetLabel('C-17A')).toBe('AIRCRAFT')
    expect(guessTargetLabel('FA-18C_hornet')).toBe('AIRCRAFT')
    expect(guessTargetLabel('E-3A')).toBe('AIRCRAFT')
  })
  it('still finds helicopters', () => {
    expect(guessTargetLabel('SA342M')).toBe('HELO')
    expect(guessTargetLabel('Mi-24P')).toBe('HELO')
    expect(guessTargetLabel('AH-64D_BLK_II')).toBe('HELO')
  })
  it('keeps the SA-10 a SAM and the A-10 a jet', () => {
    expect(guessTargetLabel('S-300PS 5P85C ln')).toBe('AIR DEF')
    expect(guessTargetLabel('A-10C_2')).toBe('AIRCRAFT')
  })
  it('sorts ground units', () => {
    expect(guessTargetLabel('T-72B')).toBe('ARMOR')
    expect(guessTargetLabel('BMP-2')).toBe('APC')
    expect(guessTargetLabel('MLRS')).toBe('ARTY')
    expect(guessTargetLabel('Ural-375')).toBe('VEHICLE')
    expect(guessTargetLabel('')).toBe('GND')
  })
})
