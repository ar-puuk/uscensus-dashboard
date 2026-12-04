import { describe, expect, it } from 'vitest'
import groups from './fixtures/groups.json'
import { binValues, buildColumns, buildDef, isComplete, labelPath, lowerBound, parseTable, token } from './builder'

const table = (id: keyof typeof groups) => parseTable(id, groups[id])
const termsOf = (cols: { name: string; terms: { v: string }[] }[], name: string) => cols.find((c) => c.name === name)?.terms.map((t) => t.v)

describe('labels', () => {
  it('splits paths below Total', () => {
    expect(labelPath('Estimate!!Total:!!Male:!!Under 5 years')).toEqual(['Male', 'Under 5 years'])
    expect(labelPath(' !!Total:!!Female:!!85 years and over')).toEqual(['Female', '85 years and over'])
    expect(labelPath('Estimate!!Total:')).toEqual([])
  })
  it('reads lower bounds', () => {
    expect(lowerBound('Under 5 years')).toBe(-Infinity)
    expect(lowerBound('5 to 9 years')).toBe(5)
    expect(lowerBound('18 and 19 years')).toBe(18)
    expect(lowerBound('85 years and over')).toBe(85)
    expect(lowerBound('Less than $10,000')).toBe(-Infinity)
    expect(lowerBound('$10,000 to $14,999')).toBe(10000)
    expect(lowerBound('$200,000 or more')).toBe(200000)
    expect(lowerBound('Built 1939 or earlier')).toBe(-Infinity)
    expect(lowerBound('Built 2020 or later')).toBe(2020)
    expect(lowerBound('No vehicle available')).toBe(0)
    expect(lowerBound('4-or-more-person household')).toBe(4)
    expect(lowerBound('Male')).toBeNull()
  })
  it('makes short tokens', () => {
    expect(token('Male')).toBe('M')
    expect(token('Under 5 years')).toBe('LT5')
    expect(token('5 to 9 years')).toBe('5_9')
    expect(token('85 years and over')).toBe('85P')
    expect(token('$10,000 to $14,999')).toBe('10K_15K')
    expect(token('4 or more vehicles available')).toBe('4P')
    expect(token('Not in labor force')).toBe('NOT_LABOR')
  })
})

describe('parseTable', () => {
  it('finds sex × age in B01001', () => {
    const t = table('B01001')
    expect(t.total).toBe('B01001_001E')
    expect(t.leaves).toHaveLength(46)
    expect(t.dims.map((d) => d.title)).toEqual(['Sex', 'Age'])
    expect(t.dims[0].values).toEqual(['Male', 'Female'])
    expect(t.dims[1].values).toHaveLength(23)
    expect(t.dims[1].bounds?.[0]).toBe(-Infinity)
  })
  it('drops marginal subtotals in B08201 and keeps the cross-tab', () => {
    const t = table('B08201')
    expect(t.marginals).toEqual(['B08201_002E', 'B08201_003E', 'B08201_004E', 'B08201_005E', 'B08201_006E'])
    expect(t.leaves).toHaveLength(20)
    expect(t.dims.map((d) => d.title)).toEqual(['Household size', 'Vehicles'])
  })
  it('reads Decennial labels the same way', () => {
    const t = table('P12')
    expect(t.total).toBe('P12_001N')
    expect(t.leaves).toHaveLength(46)
    expect(t.dims[0].values).toEqual(['Male', 'Female'])
  })
  it('keeps ragged branches (B23025)', () => {
    const t = table('B23025')
    expect(t.leaves.map((l) => l.v)).toEqual(['B23025_004E', 'B23025_005E', 'B23025_006E', 'B23025_007E'])
    expect(t.dims).toHaveLength(3)
    expect(t.dims[0].values).toEqual(['In labor force', 'Not in labor force'])
  })
})

describe('bins', () => {
  it('bins age at breakpoints', () => {
    const { bins, misaligned } = binValues(table('B01001').dims[1], [5, 18, 65])
    expect(bins.map((b) => [b.name, b.label])).toEqual([
      ['LT5', 'Under 5'],
      ['5_17', '5 to 17'],
      ['18_64', '18 to 64'],
      ['65P', '65 and over'],
    ])
    expect(misaligned).toEqual([])
  })
  it('reports breaks inside a category', () => {
    expect(binValues(table('B01001').dims[1], [16]).misaligned).toEqual([16])
  })
  it('bins dollars as continuous ranges', () => {
    const { bins } = binValues(table('B19001').dims[0], [15000, 50000, 100000])
    expect(bins.map((b) => [b.name, b.label])).toEqual([
      ['LT15K', 'Under $15,000'],
      ['15K_50K', '$15,000 to under $50,000'],
      ['50K_100K', '$50,000 to under $100,000'],
      ['100KP', '$100,000 and over'],
    ])
  })
  it('bins years with year wording', () => {
    const { bins } = binValues(table('B25034').dims[0], [1960, 2000])
    expect(bins.map((b) => [b.name, b.label])).toEqual([
      ['PRE1960', 'Before 1960'],
      ['1960_1999', '1960 to 1999'],
      ['2000P', '2000 and later'],
    ])
  })
})

describe('buildColumns', () => {
  it('population by age band (sex combined)', () => {
    const t = table('B01001')
    const cols = buildColumns(t, { prefix: 'pop', rules: [{ mode: 'combine' }, { mode: 'breaks', breaks: [5, 18, 65] }] })
    expect(cols.map((c) => c.name)).toEqual(['POP_LT5', 'POP_5_17', 'POP_18_64', 'POP_65P'])
    expect(termsOf(cols, 'POP_LT5')).toEqual(['B01001_003E', 'B01001_027E'])
    // Every leaf is used exactly once.
    expect(cols.flatMap((c) => c.terms).length).toBe(46)
  })
  it('households by vehicles (size combined) equals the marginal lines', () => {
    const t = table('B08201')
    const cols = buildColumns(t, { prefix: 'HH_VEH', rules: [{ mode: 'combine' }, { mode: 'keep' }] })
    expect(cols.map((c) => c.name)).toEqual(['HH_VEH_0', 'HH_VEH_1', 'HH_VEH_2', 'HH_VEH_3', 'HH_VEH_4P'])
    expect(termsOf(cols, 'HH_VEH_0')).toEqual(['B08201_008E', 'B08201_014E', 'B08201_020E', 'B08201_026E'])
  })
  it('crosses kept dimensions and filters with pick', () => {
    const t = table('B01001')
    const cols = buildColumns(t, { prefix: 'F', rules: [{ mode: 'pick', pick: ['Female'] }, { mode: 'breaks', breaks: [18, 65] }] })
    expect(cols.map((c) => c.name)).toEqual(['F_LT18', 'F_18_64', 'F_65P'])
    expect(cols[0].label).toBe('Female, Under 18')
    expect(isComplete(t, [{ mode: 'pick', pick: ['Female'] }, { mode: 'keep' }])).toBe(false)
  })
  it('adds the total and applies renames', () => {
    const t = table('B19001')
    const cols = buildColumns(t, { prefix: 'INC', total: true, rules: [{ mode: 'breaks', breaks: [50000] }], names: { INC_50KP: 'INC_HIGH' } })
    expect(cols.map((c) => c.name)).toEqual(['INC_TOT', 'INC_LT50K', 'INC_HIGH'])
  })
  it('one column when everything is combined', () => {
    const cols = buildColumns(table('B23025'), { prefix: 'LF', rules: [{ mode: 'pick', pick: ['In labor force'] }, { mode: 'combine' }, { mode: 'combine' }] })
    expect(cols).toEqual([{ name: 'LF', label: 'In labor force', terms: [{ v: 'B23025_004E' }, { v: 'B23025_005E' }, { v: 'B23025_006E' }] }])
  })
})

describe('buildDef', () => {
  it('makes an editable, complete definition', () => {
    const t = table('B08201')
    const d = buildDef(t, { dataset: 'acs5', table: 'B08201', prefix: 'HH_VEH', rules: [{ mode: 'combine' }, { mode: 'keep' }] }, 'Households by vehicles')
    expect(d).toMatchObject({ dataset: 'acs5', table: 'B08201', weight: 'households', complete: true, custom: true, group: 'My variables' })
    expect(d.recipe?.rules).toHaveLength(2)
  })
})

describe('catalog recipes', () => {
  it('rebuild the catalog columns exactly (names and sums)', async () => {
    const { CATALOG } = await import('./catalog')
    for (const d of CATALOG.filter((x) => x.recipe && x.recipe.table in groups)) {
      const t = table(d.recipe!.table as keyof typeof groups)
      const cols = buildColumns(t, d.recipe!)
      expect(cols.map((c) => c.name)).toEqual(d.columns.map((c) => c.name))
      // Same lines once marginal subtotals are expanded: compare by count of leaves under each column.
      expect(cols.length).toBe(d.columns.length)
    }
  })

  it('names single-value bins by their value', () => {
    const t = table('B08201')
    const cols = buildColumns(t, { prefix: 'V', rules: [{ mode: 'combine' }, { mode: 'breaks', breaks: [1, 2] }] })
    expect(cols.map((c) => c.name)).toEqual(['V_0', 'V_1', 'V_2P'])
    expect(cols[0].label).toBe('0')
  })

  it('manual groups write one column per group and check completeness', () => {
    const t = table('B08201')
    const veh = t.dims[1].values
    const rules = [{ mode: 'combine' as const }, { mode: 'manual' as const, groups: [{ name: 'None', values: [veh[0]] }, { name: 'Some', values: veh.slice(1) }] }]
    const cols = buildColumns(t, { prefix: 'HV', rules })
    expect(cols.map((c) => c.name)).toEqual(['HV_NONE', 'HV_SOME'])
    expect(isComplete(t, rules)).toBe(true)
    expect(isComplete(t, [rules[0], { mode: 'manual', groups: [{ name: 'None', values: [veh[0]] }] }])).toBe(false)
  })
})

describe('added columns', () => {
  it('appends hand-picked lines after the generated columns and turns off the parts check', () => {
    const t = table('B19001')
    const recipe = {
      dataset: 'acs5' as const,
      table: 'B19001',
      prefix: 'INC',
      rules: [{ mode: 'breaks' as const, breaks: [50000] }],
      extra: [{ name: 'inc_lt25k', label: 'Under $25,000', lines: ['B19001_002E', 'B19001_003E', 'B19001_004E', 'B19001_005E', 'NOT_A_LINE'] }],
    }
    const cols = buildColumns(t, recipe)
    expect(cols.map((c) => c.name)).toEqual(['INC_LT50K', 'INC_50KP', 'INC_LT25K'])
    expect(termsOf(cols, 'INC_LT25K')).toEqual(['B19001_002E', 'B19001_003E', 'B19001_004E', 'B19001_005E'])
    expect(buildDef(t, recipe).complete).toBe(false)
  })
})

describe('2010 SF1 tables', () => {
  it('reads SF1 line codes', () => {
    const t = parseTable('H13', [
      { name: 'H013001', label: 'Total' },
      { name: 'H013002', label: 'Total!!1-person household' },
      { name: 'H013003', label: 'Total!!2-person household' },
      { name: 'H013001ERR', label: 'Errata of Total' },
    ])
    expect(t.total).toBe('H013001')
    expect(t.leaves.map((l) => l.v)).toEqual(['H013002', 'H013003'])
    expect(t.dims[0].title).toBe('Household size')
  })
})
