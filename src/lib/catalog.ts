import type { OutColumn, Term, VariableDef } from './types'

const t = (...vs: string[]): Term[] => vs.map((v) => (v.startsWith('-') ? { v: v.slice(1), sign: -1 } : { v }))
const range = (table: string, from: number, to: number, suffix: string) => {
  const out: string[] = []
  for (let i = from; i <= to; i++) out.push(`${table}_${String(i).padStart(3, '0')}${suffix}`)
  return out
}
const col = (name: string, label: string, terms: Term[]): OutColumn => ({ name, label, terms })

/** The same columns in the 2010 SF1 codes (Decennial entries are written in 2020 DHC codes). */
const sf1 = (table: string, ...columns: OutColumn[]) => ({ 2010: { table, columns } })

/**
 * The curated starting catalog. Every code here was checked against the Census API metadata
 * (2020 DHC, 2010 SF1 and 2024 ACS 5-year). Users can switch any entry off, open it in the builder, or add their own.
 */
export const CATALOG: VariableDef[] = [
  // Population & housing: Decennial census blocks (2010 or 2020), counted exactly
  {
    id: 'pop', label: 'Total population', group: 'Population & housing', dataset: 'dec', table: 'P1', weight: 'population',
    columns: [col('TOTPOP', 'Total population', t('P1_001N'))],
    byCensus: sf1('P1', col('TOTPOP', 'Total population', t('P001001'))),
    acsYears: { table: 'B01003', weight: 'population', columns: [col('TOTPOP', 'Total population', t('B01003_001E'))] },
  },
  {
    id: 'gq', label: 'Group quarters and household population', group: 'Population & housing', dataset: 'dec', table: 'P18', weight: 'population',
    columns: [col('GQPOP', 'Group quarters population', t('P18_001N')), col('HHPOP', 'Household population', t('P1_001N', '-P18_001N'))],
    byCensus: sf1('P42', col('GQPOP', 'Group quarters population', t('P042001')), col('HHPOP', 'Household population', t('P001001', '-P042001'))),
    // ACS has no group-quarters table by block group: total population less the population in occupied units.
    // Group-quarters population is split by the census's group-quarters population, so it stays where the facilities are.
    acsYears: {
      table: 'B25008',
      weight: 'population',
      columns: [
        { ...col('GQPOP', 'Group quarters population', t('B01003_001E', '-B25008_001E')), weight: 'gq' },
        col('HHPOP', 'Household population', t('B25008_001E')),
      ],
    },
  },
  {
    id: 'hh', label: 'Households', group: 'Population & housing', dataset: 'dec', table: 'H9', weight: 'households',
    columns: [col('HH', 'Households', t('H9_001N'))],
    byCensus: sf1('H13', col('HH', 'Households', t('H013001'))),
    acsYears: { table: 'B25003', weight: 'households', columns: [col('HH', 'Households', t('B25003_001E'))] },
  },
  {
    id: 'du', label: 'Dwelling units', group: 'Population & housing', dataset: 'dec', table: 'H1', weight: 'housing',
    columns: [col('DU', 'Housing units', t('H1_001N'))],
    byCensus: sf1('H1', col('DU', 'Housing units', t('H001001'))),
    acsYears: { table: 'B25001', weight: 'housing', columns: [col('DU', 'Housing units', t('B25001_001E'))] },
  },
  // Household segments
  {
    id: 'hhsize', complete: true, label: 'Households by size', group: 'Household segments', dataset: 'dec', table: 'H9', weight: 'households',
    columns: [
      col('HH_1', '1-person households', t('H9_002N')),
      col('HH_2', '2-person households', t('H9_003N')),
      col('HH_3', '3-person households', t('H9_004N')),
      col('HH_4', '4-or-more-person households', t('H9_005N', 'H9_006N', 'H9_007N', 'H9_008N')),
    ],
    byCensus: sf1(
      'H13',
      col('HH_1', '1-person households', t('H013002')),
      col('HH_2', '2-person households', t('H013003')),
      col('HH_3', '3-person households', t('H013004')),
      col('HH_4', '4-or-more-person households', t('H013005', 'H013006', 'H013007', 'H013008')),
    ),
    // Tenure by household size: owner lines 3–9, renter lines 11–17.
    acsYears: {
      table: 'B25009',
      weight: 'households',
      columns: [
        col('HH_1', '1-person households', t('B25009_003E', 'B25009_011E')),
        col('HH_2', '2-person households', t('B25009_004E', 'B25009_012E')),
        col('HH_3', '3-person households', t('B25009_005E', 'B25009_013E')),
        col('HH_4', '4-or-more-person households', t(...range('B25009', 6, 9, 'E'), ...range('B25009', 14, 17, 'E'))),
      ],
    },
  },
  {
    id: 'inc', complete: true, label: 'Households by income', group: 'Household segments', dataset: 'acs5', table: 'B19001', weight: 'households',
    recipe: { dataset: 'acs5', table: 'B19001', rules: [{ mode: 'breaks', breaks: [15000, 50000] }], prefix: 'INC',
      names: { INC_LT15K: 'INC_14999', INC_15K_50K: 'INC_49999', INC_50KP: 'INC_50000' } },
    columns: [
      col('INC_14999', 'Income under $15,000', t(...range('B19001', 2, 3, 'E'))),
      col('INC_49999', 'Income $15,000 to $49,999', t(...range('B19001', 4, 10, 'E'))),
      col('INC_50000', 'Income $50,000 or more', t(...range('B19001', 11, 17, 'E'))),
    ],
  },
  {
    id: 'veh', complete: true, label: 'Households by vehicles', group: 'Household segments', dataset: 'acs5', table: 'B08201', weight: 'households',
    recipe: { dataset: 'acs5', table: 'B08201', rules: [{ mode: 'combine' }, { mode: 'breaks', breaks: [1, 2, 3] }], prefix: 'HH_V',
      names: { HH_V_0: 'HH_V0', HH_V_1: 'HH_V1', HH_V_2: 'HH_V2', HH_V_3P: 'HH_V3P' } },
    columns: [
      col('HH_V0', 'No vehicle', t('B08201_002E')),
      col('HH_V1', '1 vehicle', t('B08201_003E')),
      col('HH_V2', '2 vehicles', t('B08201_004E')),
      col('HH_V3P', '3 or more vehicles', t('B08201_005E', 'B08201_006E')),
    ],
  },
  {
    id: 'wrk', complete: true, label: 'Households by workers', group: 'Household segments', dataset: 'acs5', table: 'B08202', weight: 'households',
    columns: [
      col('HH_W0', 'No workers', t('B08202_002E')),
      col('HH_W1', '1 worker', t('B08202_003E')),
      col('HH_W2', '2 workers', t('B08202_004E')),
      col('HH_W3P', '3 or more workers', t('B08202_005E')),
    ],
  },
  // Equity (Title VI and EJScreen-method counts; shares come from the zone's summed counts, not averaged rates)
  {
    id: 'minority', shares: true, label: 'Minority population', group: 'Equity', dataset: 'acs5', table: 'B03002', weight: 'population',
    note: 'Everyone except non-Hispanic white alone.',
    columns: [col('POP_RACE', 'Population (race universe)', t('B03002_001E')), col('MINORITY', 'Minority population', t('B03002_001E', '-B03002_003E'))],
  },
  {
    id: 'lowinc', shares: true, label: 'Low-income population', group: 'Equity', dataset: 'acs5', table: 'C17002', weight: 'population',
    note: 'Below twice the federal poverty level.',
    columns: [col('POP_POV', 'Population (poverty universe)', t('C17002_001E')), col('LOWINC', 'Below 200% of poverty', t(...range('C17002', 2, 7, 'E')))],
  },
  {
    id: 'lep', shares: true, label: 'Limited English households', group: 'Equity', dataset: 'acs5', table: 'C16002', weight: 'households',
    columns: [col('HH_LANG', 'Households (language universe)', t('C16002_001E')), col('LEP_HH', 'Limited English speaking households', t('C16002_004E', 'C16002_007E', 'C16002_010E', 'C16002_013E'))],
  },
  {
    id: 'lesshs', shares: true, label: 'Adults without a high school diploma', group: 'Equity', dataset: 'acs5', table: 'B15002', weight: 'population',
    note: 'Population 25 and over, EJScreen method.',
    columns: [col('POP_25P', 'Population 25 and over', t('B15002_001E')), col('LESSHS', 'Less than high school', t(...range('B15002', 3, 10, 'E'), ...range('B15002', 20, 27, 'E')))],
  },
  {
    id: 'unemp', label: 'Unemployment', group: 'Equity', dataset: 'acs5', table: 'B23025', weight: 'population',
    note: 'Civilian labor force, EJScreen method.',
    columns: [col('LABFORCE', 'Civilian labor force', t('B23025_003E')), col('UNEMP', 'Unemployed', t('B23025_005E'))],
    derived: [{ name: 'UNEMP_RT', label: 'Unemployment rate', expr: '{1} / nullif({0}, 0)' }],
  },
  {
    id: 'agegrp', shares: true, label: 'Young children and older adults', group: 'Equity', dataset: 'acs5', table: 'B01001', weight: 'population',
    columns: [
      col('POP_AGE', 'Population (age universe)', t('B01001_001E')),
      col('AGE_LT5', 'Under 5 years', t('B01001_003E', 'B01001_027E')),
      col('AGE_65P', '65 years and over', t(...range('B01001', 20, 25, 'E'), ...range('B01001', 44, 49, 'E'))),
    ],
  },
  {
    id: 'ejdemog', label: 'EJScreen demographic index', group: 'Equity', dataset: 'acs5', table: 'B03002', weight: 'population',
    note: 'Average of the people-of-color and low-income shares, as in EJScreen 2.0–2.2. Recomputed from ACS, not the archived layer.',
    columns: [
      col('EJ_POPRACE', 'Population (race universe)', t('B03002_001E')),
      col('EJ_POC', 'People of color', t('B03002_001E', '-B03002_003E')),
      col('EJ_POPPOV', 'Population (poverty universe)', t('C17002_001E')),
      col('EJ_LOWINC', 'Below 200% of poverty', t(...range('C17002', 2, 7, 'E'))),
    ],
    derived: [{ name: 'EJ_DEMOGIDX', label: 'Demographic index: (people of color share + low-income share) / 2', expr: '({1} / nullif({0}, 0) + {3} / nullif({2}, 0)) / 2' }],
  },
  // Education: NCES school and college points, counted where they are
  {
    id: 'stu', label: 'Public K–12 enrollment', group: 'Education', dataset: 'nces', table: 'EDGE_ADMINDATA_PUBLICSCH', weight: 'area',
    columns: [
      col('STU_PUB', 'Public school students', t('TOTAL')),
      col('STU_ELEM', 'Grades PK–5', t('PK', 'KG', 'G01', 'G02', 'G03', 'G04', 'G05')),
      col('STU_MID', 'Grades 6–8', t('G06', 'G07', 'G08')),
      col('STU_HIGH', 'Grades 9–12', t('G09', 'G10', 'G11', 'G12')),
    ],
  },
  {
    id: 'teach', label: 'Public school teachers (FTE)', group: 'Education', dataset: 'nces', table: 'EDGE_ADMINDATA_PUBLICSCH', weight: 'area',
    columns: [col('TEACHERS', 'Teachers, full-time equivalent', t('FTE'))],
  },
  {
    id: 'privsch', label: 'Private schools', group: 'Education', dataset: 'nces', table: 'EDGE_GEOCODE_PRIVATESCH', weight: 'area',
    note: 'Private School Survey locations (every other year). The public layers carry no private enrollment, so this counts schools.',
    columns: [col('SCH_PRIV', 'Private schools', t('COUNT'))],
  },
  {
    id: 'college', label: 'Colleges and universities', group: 'Education', dataset: 'nces', table: 'EDGE_GEOCODE_POSTSECONDARYSCH', weight: 'area',
    note: 'IPEDS institution locations; counts campuses, not students.',
    columns: [col('COLLEGES', 'Postsecondary institutions', t('COUNT'))],
  },
]

/** Entries that work without a Census key: TIGERweb carries each census's block population and housing units. */
export const KEYLESS: VariableDef[] = [
  {
    id: 'pop_tiger', label: 'Total population', group: 'Population & housing', dataset: 'tiger', table: 'Census Blocks', weight: 'population',
    note: 'From TIGERweb block attributes; no key needed.',
    columns: [col('TOTPOP', 'Total population', t('POP100'))],
  },
  {
    id: 'du_tiger', label: 'Dwelling units', group: 'Population & housing', dataset: 'tiger', table: 'Census Blocks', weight: 'housing',
    note: 'From TIGERweb block attributes; no key needed.',
    columns: [col('DU', 'Housing units', t('HU100'))],
  },
]

export const DEFAULT_ON = ['pop', 'gq', 'hh', 'du', 'hhsize', 'inc', 'veh', 'stu', 'teach']

export const PRESETS: Record<string, string[]> = {
  'Travel demand model': DEFAULT_ON,
  'Land use': ['pop', 'gq', 'hh', 'du', 'hhsize', 'stu', 'privsch', 'college'],
  'Equity screening': ['pop', 'hh', 'minority', 'lowinc', 'lep', 'lesshs', 'unemp', 'agegrp', 'ejdemog', 'veh'],
  Minimal: ['pop', 'hh', 'du'],
}

/** Number of output columns a set of definitions produces. */
export const columnCount = (defs: VariableDef[]) => defs.reduce((n, d) => n + d.columns.length, 0)
