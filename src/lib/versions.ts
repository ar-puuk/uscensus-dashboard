/**
 * Versions of a variable by source and year. A variable can be read from a different table in each census and in
 * each span of ACS releases (tables are added, split and renumbered over time). Every version writes the same output
 * columns, matched by position; the run picks the version for its target year:
 *
 * 1. in a census year, that census's version when there is one, unless ACS is asked for there (by the variable's
 *    `inCensusYear`, else the run's `censusYear` setting);
 * 2. otherwise the ACS version for the year's release: one whose range covers it, else the all-years one;
 * 3. otherwise the version of the census the run uses (its counts, as of the census);
 * 4. otherwise none, and the variable is skipped that year.
 *
 * The catalog's own forms (`byCensus` for the other census's codes, `acsYears` for the ACS version of a census
 * count) are read as versions too.
 */
import type { CensusYearSource, VariableDef, Version } from './types'

/** Output names by position: a version's columns take the variable's names. */
function named(cols: Version['columns'], names: string[]): Version['columns'] {
  return cols.map((c, i) => ({ ...c, name: names[i] ?? c.name }))
}

/** Every version of a variable, its own table first. */
export function versionsOf(d: VariableDef): Version[] {
  if (d.dataset !== 'acs5' && d.dataset !== 'dec') return []
  const names = d.columns.map((c) => c.name)
  const own: Version = {
    dataset: d.dataset,
    ...(d.dataset === 'dec' ? { census: d.census ?? 2020 } : {}),
    table: d.table,
    weight: d.weight,
    columns: d.columns,
    complete: d.complete,
    ...(d.recipe ? { recipe: d.recipe } : {}),
  }
  const out: Version[] = [own]
  for (const [c, alt] of Object.entries(d.byCensus ?? {}))
    out.push({ dataset: 'dec', census: Number(c), table: alt.table, weight: d.weight, columns: named(alt.columns, names), complete: d.complete })
  if (d.acsYears) out.push({ dataset: 'acs5', table: d.acsYears.table, weight: d.acsYears.weight, columns: named(d.acsYears.columns, names), complete: d.complete })
  for (const v of d.versions ?? []) out.push({ ...v, columns: named(v.columns, names) })
  return out
}

/** True when an ACS version covers a release. */
const covers = (v: Version, acs: number) => v.from != null && v.from <= acs && acs <= (v.to ?? Infinity)

/** The version a run for `year` reads, with the census and ACS release it uses; null when there is none. */
export function versionFor(d: VariableDef, census: number, year: number, acs: number | null, censusYear: CensusYearSource = 'census'): Version | null {
  const vs = versionsOf(d)
  const dec = vs.find((v) => v.dataset === 'dec' && v.census === census)
  if (year === census && dec && (d.inCensusYear ?? censusYear) === 'census') return dec
  const a = acs ? (vs.find((v) => v.dataset === 'acs5' && covers(v, acs)) ?? vs.find((v) => v.dataset === 'acs5' && v.from == null)) : undefined
  return a ?? dec ?? null
}

/** A variable as one version: the run reads it like any single-table definition. */
export function asVersion(d: VariableDef, v: Version): VariableDef {
  const { byCensus: _b, acsYears: _a, versions: _v, census: _c, recipe: _r, ...rest } = d
  return {
    ...rest,
    dataset: v.dataset,
    ...(v.dataset === 'dec' ? { census: v.census ?? 2020 } : {}),
    table: v.table,
    weight: v.weight,
    columns: v.columns,
    complete: v.complete,
    ...(v.recipe ? { recipe: v.recipe } : {}),
  }
}

/** A variable made from versions, the first one as its own table; the catalog's forms are folded into `versions`. */
export function withVersions(d: VariableDef, vs: Version[]): VariableDef {
  const [first, ...rest] = vs
  const base = asVersion(d, first)
  const names = first.columns.map((c) => c.name)
  return rest.length ? { ...base, versions: rest.map((v) => ({ ...v, columns: named(v.columns, names) })) } : base
}

/** Short name of a version: "ACS, all years", "ACS 2010–2012", "2020 census". */
export function versionName(v: Pick<Version, 'dataset' | 'census' | 'from' | 'to'>): string {
  if (v.dataset === 'dec') return `${v.census ?? 2020} census`
  if (v.from == null) return 'ACS, all years'
  return v.to == null ? `ACS ${v.from} on` : v.from === v.to ? `ACS ${v.from}` : `ACS ${v.from}–${v.to}`
}

/** Same source and years (a version can be replaced by another with the same key). */
export const versionKey = (v: Pick<Version, 'dataset' | 'census' | 'from' | 'to'>) => (v.dataset === 'dec' ? `dec${v.census ?? 2020}` : `acs${v.from ?? ''}-${v.to ?? ''}`)
