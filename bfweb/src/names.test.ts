// Tests for @shared/web/names, which has no test runner of its own.
import { describe, expect, it } from 'vitest'
import { WEAPONS, searchable, tidyWeapon, unitName, weaponName } from '@shared/web/names'
import UNIT_NAMES from '@shared/web/unitNames.json'

// Every weapon type recorded in a kill on either server (the latest 500
// kills of each round, December 2026). Each has a hand-written name; a new
// one turning up only falls back to tidyWeapon, but add it here and to
// WEAPONS when it does.
const SEEN_WEAPONS = ['2A38_30_AP', '2A38_30_HE', '2A42_30_AP', '2A42_30_HE', '2A46M_125_AP', '2A46M_125_HE',
  '2A7_23_AP', '2A7_23_HE', '3BM59_125_AP', '53-UBR-281U', '53-UOR-281U', '5_56x45_NOtr', '7_62x51', '7_62x51tr',
  '7_62x54', '7_62x54_NOTRACER', '9M723_HE', '9N722', 'AGM_114K', 'AGM_65D', 'AGM_65F', 'AGM_65H', 'AGM_65K',
  'AGM_84S', 'AGM_88', 'AIM-7F', 'AIM-7P', 'AIM_120', 'AIM_120C', 'AIM_54A_Mk60', 'AIM_54C_Mk60', 'AIM_7', 'AIM_9',
  'AK100_100', 'AKD-10', 'Ataka_9M120', 'C_8', 'C_8OFP2', 'DM12_L55_120mm_HEAT_MP_T', 'DM53_120_AP', 'FAB_250',
  'FIM_92C', 'GBU_12', 'GBU_27', 'GBU_38', 'GSH23_23_AP', 'GSH23_23_HE_T', 'HAWK_RAKETA', 'HHQ-9', 'HYDRA_70_MK5',
  'Igla_1E', 'KAB_500', 'KDA_35_HE', 'KONKURS', 'KPVT_14_5', 'KPVT_14_5_T', 'LD-10', 'M185_155', 'M197_20',
  'M242_25_AP_M791', 'M242_25_HE_M792', 'M246_20_HE_gr', 'M256_120_AP', 'M256_120_HE', 'M2_12_7', 'M2_12_7_T', 'M31',
  'M339_120mm_HEAT_MP_T', 'M61_20_AP_gr', 'M61_20_HE', 'M61_20_HE_gr', 'M61_20_PGU28', 'M77 submunitions', 'MIM_104',
  'MIM_72G', 'PG_16V', 'PL-12', 'PL-5EII', 'PL-8B', 'P_24R', 'P_27P', 'P_27TE', 'P_33E', 'P_40R', 'P_40T', 'P_500',
  'P_700', 'P_73', 'P_77', 'REFLEX', 'ROLAND_R', 'SA2V755', 'SA3M9M', 'SA57E6', 'SA5B55', 'SA5V28', 'SA9M31',
  'SA9M311', 'SA9M33', 'SA9M330', 'SA9M333', 'SA9M338K', 'SA9M38M1', 'SA_IRIS_T_SL', 'SD-10', 'SM_1', 'SM_2ER',
  'SVIR', 'TOW', 'TOW2', 'Utes_12_7x108', 'Utes_12_7x108_T', 'Vikhr_M', 'X_58', 'ZTZ_125_AP', 'ZTZ_125_HE']

describe('readable names', () => {
  it('names every weapon seen on the servers', () => {
    const missing = SEEN_WEAPONS.filter(w => !(w in WEAPONS))
    expect(missing).toEqual([])
  })

  it('reads the kill feed the way players say it', () => {
    expect(unitName('S-200_Launcher')).toBe('SA-5 S-200 "Gammon" LN')
    expect(unitName('S-300PS 5P85D ln')).toBe('SA-10 S-300 "Grumble" TEL D')
    expect(unitName('Kub 2P25 ln')).toBe('SA-6 Kub "Gainful" TEL')
    expect(unitName('F-16C_50')).toBe('F-16CM bl.50')
    expect(unitName('CHAP_9K720_HE')).toBe('SRBM 9K720 Iskander HE')
    expect(weaponName('SA5V28')).toBe('SA-5 5V28')
    expect(weaponName('P_33E')).toBe('R-33 (AA-9 Amos)')
    expect(weaponName('SA9M38M1')).toBe('SA-11 9M38M1')
  })

  it('leaves what DCS has no better name for alone', () => {
    expect(unitName('MiG-31')).toBe('MiG-31')
    expect(unitName('Some_Future_Mod_Unit')).toBe('Some_Future_Mod_Unit')
    expect(unitName(null)).toBe('')
    expect(weaponName(undefined)).toBe('')
  })

  it('reads a collision as the aircraft', () => {
    expect(weaponName('F-16C_50')).toBe('F-16CM bl.50')
  })

  it('tidies weapons nobody has named yet', () => {
    expect(tidyWeapon('P_99')).toBe('R-99')
    expect(tidyWeapon('X_101')).toBe('Kh-101')
    expect(tidyWeapon('AGM_999')).toBe('AGM-999')
    expect(tidyWeapon('Foo_bar_baz')).toBe('Foo bar baz')
    expect(tidyWeapon('FuelTank_370')).toBe('370 L fuel tank')
    expect(tidyWeapon('PTB_800_MIG21')).toBe('800 L fuel tank')
  })

  it('trims the generated names for a table cell', () => {
    for (const name of Object.values(UNIT_NAMES as Record<string, string>)) {
      expect(name).not.toMatch(/^SAM /)
      expect(name).not.toMatch(/\[[A-Za-z0-9]+\]$/)
      expect(name.trim()).toBe(name)
    }
  })

  it('searches by either name', () => {
    expect(searchable('P_33E', weaponName('P_33E'))).toBe('R-33 (AA-9 Amos) P_33E')
    expect(searchable('MiG-31', unitName('MiG-31'))).toBe('MiG-31')
  })
})
