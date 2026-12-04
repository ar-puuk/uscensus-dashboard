/** Where a variable's numbers come from. */
export type Dataset =
  | 'dec' // Decennial census (2010 SF1 or 2020 DHC), block level, Census API (key)
  | 'acs5' // ACS 5-year, block group level, Census API (key)
  | 'tiger' // TIGERweb block attributes of the census used (POP100, HU100), no key
  | 'nces' // NCES school and college points, no key

/**
 * How block-group numbers are split to blocks, by each block's share of the census count. 'gq' (group quarters
 * population) is used internally for the group-quarters column. Block-level and point data are never split.
 */
export type Weight = 'households' | 'population' | 'housing' | 'area' | 'gq'

/** One source line in an output column: a Census variable (e.g. "B19001_002E") or a source field. */
export interface Term {
  v: string
  sign?: 1 | -1
}

export interface OutColumn {
  name: string
  label: string
  terms: Term[]
  /** ACS: weight for this column when it differs from the definition's. */
  weight?: Weight
}

/**
 * A variable definition. Curated catalog entries and user-built variables use the same shape, so every row in the
 * catalog can be opened in the builder and changed.
 */
export interface VariableDef {
  id: string
  label: string
  group: string
  dataset: Dataset
  /** Census table (group) id, e.g. "B19001", or the source layer name for non-Census data. */
  table: string
  weight: Weight
  columns: OutColumn[]
  /** The columns split the whole table (they should add up to its _001 total); enables that check. */
  complete?: boolean
  /** Builder settings this definition was made from, kept so it can be reopened. */
  recipe?: BuilderRecipe
  /** Also write each column as a share of the table total (<name>_SH). Census tables only. */
  shares?: boolean
  /** Also write approximate margins of error (<name>_M). ACS only. */
  moe?: boolean
  /** Columns computed from this definition's own columns after summing, e.g. an index. {0} is the first column. */
  derived?: DerivedColumn[]
  /** Decennial only: the census whose table and line codes `table` and `columns` use (default 2020). */
  census?: number
  /** Decennial only: the same variable in another census's codes, e.g. { 2010: { table: 'H13', columns: [...] } }. */
  byCensus?: Record<number, { table: string; columns: OutColumn[] }>
  /**
   * Decennial only: the same columns from the target year's ACS 5-year block groups, split to blocks by the census's
   * counts. Used in every year that is not the census year itself, when an ACS release with block groups covers it.
   */
  acsYears?: { table: string; weight: Weight; columns: OutColumn[] }
  /**
   * Further versions of the variable, one per source and years: a census's table, or an ACS table for every release
   * or for a range of releases. The definition's own table is the first version; the others write the same output
   * columns, matched by position. The run picks one per target year (see versions.ts).
   */
  versions?: Version[]
  /** Source in a census year for this variable; absent = the run's setting (`RunOptions.censusYear`). */
  inCensusYear?: CensusYearSource
  custom?: boolean
  note?: string
}

/** One version of a variable: the table and lines it is read from for one source and span of years. */
export interface Version {
  dataset: 'acs5' | 'dec'
  /** Census version: the census whose table it is. */
  census?: number
  /** ACS version: the first and last release it is used for; both absent = every release no ranged version covers. */
  from?: number
  to?: number
  table: string
  weight: Weight
  columns: OutColumn[]
  complete?: boolean
  /** Builder settings it was made from; absent for lines set by the catalog. */
  recipe?: BuilderRecipe
}

export interface DerivedColumn {
  name: string
  label: string
  /** SQL over the definition's columns by position: ({1} / nullif({0}, 0)). */
  expr: string
}

export type DimMode = 'combine' | 'keep' | 'breaks' | 'pick' | 'manual'

/** A hand-made group of dimension values, written as one column. */
export interface ManualGroup {
  name: string
  values: string[]
}

export interface DimRule {
  mode: DimMode
  /** For 'breaks': lower bounds that start each new bin (e.g. [5, 18, 65]). */
  breaks?: number[]
  /** For 'pick': the values to keep (others dropped). */
  pick?: string[]
  /** For 'manual': named groups of values. Values in no group are dropped. */
  groups?: ManualGroup[]
}

export interface BuilderRecipe {
  dataset: 'acs5' | 'dec'
  /** Decennial: the census the table was read from. */
  census?: number
  table: string
  /** One rule per dimension, in the table's order. */
  rules: DimRule[]
  /** Column-name prefix, e.g. "POP" → POP_M_LT5. */
  prefix: string
  /** Also write the table total (line _001) as <prefix>_TOT. */
  total?: boolean
  /** Weight used to split block-group values (ACS only). */
  weight?: Weight
  /** User renames, keyed by the generated column name. */
  names?: Record<string, string>
  shares?: boolean
  moe?: boolean
  /** Columns added by hand from chosen table lines, written after the generated ones. */
  extra?: ExtraLines[]
}

export interface ExtraLines {
  name: string
  label: string
  /** Leaf variable codes, e.g. B01001_020E. */
  lines: string[]
}

/** How block-group (ACS) estimates reach zones. */
export type Allocation = 'block' | 'area'

/** What a variable with both census and ACS versions reads in a census year. */
export type CensusYearSource = 'census' | 'acs'

export interface RunOptions {
  allocation: Allocation
  /** Write <name>_M margins of error for every ACS column. */
  moe: boolean
  /** Bucket-round count columns to whole numbers that keep the regional total. */
  integerize: boolean
  /** Scale Decennial counts to the target year with county Population Estimates. */
  pep: boolean
  /**
   * Census whose blocks are used: the block points that place data in zones, the population, household and
   * housing-unit weights that split ACS block groups, and the Decennial counts. 'last' = the last census before
   * the target year.
   */
  census: 'last' | number
  /** In census years, read census counts (default) or ACS estimates; a variable can override it. */
  censusYear: CensusYearSource
}

export interface CountyRef {
  state: string
  county: string
  name: string
  /** Generalized outline, used only to drop counties that barely touch the zones. */
  geometry?: GeoJSON.Geometry
}
