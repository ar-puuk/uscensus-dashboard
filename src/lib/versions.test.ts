import { describe, expect, it } from 'vitest'
import { CATALOG } from './catalog'
import type { VariableDef } from './types'
import { asVersion, versionFor, versionName, versionsOf, withVersions } from './versions'

const col = (name: string, v: string) => ({ name, label: name, terms: [{ v }] })
const hh = CATALOG.find((d) => d.id === 'hh')!

describe('versions', () => {
  it('reads the catalog forms as versions', () => {
    const vs = versionsOf(hh)
    expect(vs.map(versionName)).toEqual(['2020 census', '2010 census', 'ACS, all years'])
    expect(vs.every((v) => v.columns[0].name === 'HH')).toBe(true)
  })

  it('picks the census in its year, else the ACS release, else the census counts', () => {
    expect(versionFor(hh, 2020, 2020, 2020)?.table).toBe('H9')
    expect(versionFor(hh, 2010, 2010, 2010)?.table).toBe('H13')
    expect(versionFor(hh, 2020, 2024, 2024)?.table).toBe('B25003')
    expect(versionFor(hh, 2020, 2024, null)?.table).toBe('H9')
  })

  const own: VariableDef = {
    id: 'x', label: 'Vehicles', group: '', dataset: 'acs5', table: 'B08201', weight: 'households', custom: true,
    columns: [col('V0', 'B08201_002E'), col('V1', 'B08201_003E')],
    versions: [
      { dataset: 'acs5', from: 2010, to: 2012, table: 'B25044', weight: 'households', columns: [col('A', 'B25044_003E'), col('B', 'B25044_004E')] },
      { dataset: 'dec', census: 2010, table: 'H13', weight: 'households', columns: [col('A', 'H013002'), col('B', 'H013003')] },
    ],
  }

  it('uses a ranged ACS version for its releases and the all-years one elsewhere', () => {
    expect(versionFor(own, 2010, 2011, 2011)?.table).toBe('B25044')
    expect(versionFor(own, 2010, 2017, 2017)?.table).toBe('B08201')
    // A census year with a census version reads the census.
    expect(versionFor(own, 2010, 2010, 2010)?.table).toBe('H13')
    // The 2020 census year has no 2020 version: the ACS release.
    expect(versionFor(own, 2020, 2020, 2020)?.table).toBe('B08201')
  })

  it('reads ACS in a census year when the variable asks for it', () => {
    const acsFirst = { ...own, inCensusYear: 'acs' as const }
    expect(versionFor(acsFirst, 2010, 2010, 2010)?.table).toBe('B25044')
    expect(versionFor(acsFirst, 2010, 2010, null)?.table).toBe('H13')
    expect(versionFor({ ...hh, inCensusYear: 'acs' }, 2020, 2020, 2020)?.table).toBe('B25003')
  })

  it('follows the run setting unless the variable sets its own', () => {
    expect(versionFor(hh, 2020, 2020, 2020, 'acs')?.table).toBe('B25003')
    expect(versionFor({ ...hh, inCensusYear: 'census' }, 2020, 2020, 2020, 'acs')?.table).toBe('H9')
    expect(versionFor(hh, 2020, 2024, 2024, 'census')?.table).toBe('B25003')
  })

  it('writes every version under the variable’s own names', () => {
    const v = versionFor(own, 2010, 2011, 2011)!
    expect(asVersion(own, v).columns.map((c) => c.name)).toEqual(['V0', 'V1'])
    expect(asVersion(own, v).versions).toBeUndefined()
  })

  it('has no version when neither the census nor an ACS release has one', () => {
    const dec: VariableDef = { id: 'd', label: 'D', group: '', dataset: 'dec', census: 2020, table: 'PCT12', weight: 'population', columns: [col('P', 'PCT12_001N')] }
    expect(versionFor(dec, 2010, 2015, 2015)).toBeNull()
    expect(versionFor(dec, 2020, 2024, 2024)?.table).toBe('PCT12')
  })

  it('round-trips through withVersions, folding the catalog forms in', () => {
    const d = withVersions(hh, versionsOf(hh))
    expect(d.byCensus).toBeUndefined()
    expect(d.acsYears).toBeUndefined()
    expect(versionsOf(d).map(versionName)).toEqual(['2020 census', '2010 census', 'ACS, all years'])
    for (const [c, y, a] of [[2020, 2020, 2020], [2010, 2017, 2017], [2010, 2010, 2010]] as const) expect(versionFor(d, c, y, a)?.table).toBe(versionFor(hh, c, y, a)?.table)
  })
})
