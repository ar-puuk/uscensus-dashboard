import { describe, expect, it } from 'vitest'
import { lineVar, householdsVar, isLine } from './census'
import { acsFor, acsGeography, censusFor, DEFAULT_RELEASES as R, lastCensus, pepYearFor, targetYears } from './releases'

describe('release rules', () => {
  it('offers every year from the first census to the latest ACS release with block groups', () => {
    expect(targetYears(R)).toEqual(Array.from({ length: 15 }, (_, i) => 2010 + i))
  })
  it('uses the nearest earlier ACS release with block groups', () => {
    expect(acsFor(R, 2017)).toBe(2017)
    expect(acsFor(R, 2030)).toBe(2024)
    expect(acsFor(R, 2012)).toBe(2012)
    expect(acsFor(R, 2009)).toBeNull()
  })
  it('puts 2013–2019 releases on 2010 block groups and later ones on 2020', () => {
    expect(acsGeography(2019)).toBe(2010)
    expect(acsGeography(2020)).toBe(2020)
  })
  it('defaults to the last census before the year, and honours a choice', () => {
    expect(lastCensus(R, 2017)).toBe(2010)
    expect(lastCensus(R, 2020)).toBe(2020)
    expect(censusFor(R, 2017, 'last')).toBe(2010)
    expect(censusFor(R, 2017, 2020)).toBe(2020)
    expect(censusFor(R, 2017, 2000)).toBe(2010)
  })
  it('scales a census forward only, within its own series', () => {
    expect(pepYearFor(R, 2010, 2017)).toBe(2017)
    expect(pepYearFor(R, 2010, 2023)).toBeNull()
    expect(pepYearFor(R, 2020, 2017)).toBeNull()
    expect(pepYearFor(R, 2020, 2020)).toBeNull()
    expect(pepYearFor(R, 2020, 2026)).toBe(2024)
  })
})

describe('Census line codes', () => {
  it('writes ACS, 2020 DHC and 2010 SF1 lines', () => {
    expect(lineVar('acs5', 2020, 'B19001', 1)).toBe('B19001_001E')
    expect(lineVar('dec', 2020, 'H9', 1)).toBe('H9_001N')
    expect(lineVar('dec', 2010, 'H13', 2)).toBe('H013002')
    expect(lineVar('dec', 2010, 'P12A', 1)).toBe('P012A001')
    expect(householdsVar(2010)).toBe('H013001')
  })
  it('recognises table lines of every format', () => {
    expect(['B01001_002E', 'H9_002N', 'P012A001', 'PCT012A001'].every(isLine)).toBe(true)
    expect(['B01001_002M', 'NAME', 'GEO_ID', 'P001001ERR'].some(isLine)).toBe(false)
  })
})
