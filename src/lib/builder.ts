/**
 * Variable builder: turns any Census table (group) into output columns.
 *
 * A table's variable labels are paths ("Estimate!!Total:!!Male:!!5 to 9 years"). Each position in the path is a
 * dimension (sex, age, …). The user chooses, per dimension, to combine it (sum it away), keep each value as its own
 * column, bin it at breakpoints (numeric dimensions such as age or income), or pick some values (a filter).
 * The result is an ordinary VariableDef, the same shape as the curated catalog, so every output stays editable.
 */
import { isLine } from './census'
import type { BuilderRecipe, DimRule, OutColumn, VariableDef } from './types'

export interface TableVariable {
  name: string
  label: string
}

/** A leaf of the table: a variable that is not a subtotal of others. */
export interface Leaf {
  v: string
  /** Value at each dimension; '' where this branch of the table stops early. */
  path: string[]
}

export interface Dimension {
  index: number
  /** Distinct values in table order ('' = branch has no value here). */
  values: string[]
  /** Lower bound of each value when every value reads as a number range, else null. */
  bounds: (number | null)[] | null
  /** A short guess at what the dimension is, for display ("Age", "Sex", …). */
  title: string
}

export interface ParsedTable {
  table: string
  concept: string
  total: string | null
  leaves: Leaf[]
  dims: Dimension[]
  /** Subtotal lines that were left out because their parts are also in the table. */
  marginals: string[]
}

const clean = (s: string) => s.replace(/:$/, '').trim()

/** Split a Census label into its path below "Total". */
export function labelPath(label: string): string[] {
  const parts = label.split('!!').map(clean).filter(Boolean)
  const i = parts.findIndex((p) => /^total$/i.test(p))
  const rest = i >= 0 ? parts.slice(i + 1) : parts.filter((p) => !/^(estimate|annotation|margin of error)/i.test(p))
  return rest
}

/**
 * Lower bound of a range-like value, or null when it is not one.
 * "Under 5 years" and "Less than $10,000" → -Infinity; "5 to 9 years" → 5; "$200,000 or more" → 200000;
 * "Built 1939 or earlier" → -Infinity; "No vehicle available" → 0; "1-person household" → 1.
 */
export function lowerBound(value: string): number | null {
  const v = value.toLowerCase()
  if (/^(under|less than|below|fewer than)\b/.test(v) || /\bor (earlier|less|fewer|younger|below)\b/.test(v)) return -Infinity
  if (/^(no|none|zero)\b/.test(v)) return 0
  const m = v.match(/-?\$?\d[\d,]*(\.\d+)?/)
  if (!m) return null
  return Number(m[0].replace(/[$,]/g, ''))
}

function guessTitle(values: string[]): string {
  const s = values.join(' ').toLowerCase()
  if (/\bmale\b|\bfemale\b/.test(s)) return 'Sex'
  if (/\byears?\b/.test(s) && /\bunder\b|\bto\b/.test(s) && !/built|moved/.test(s)) return 'Age'
  if (/\$/.test(s)) return 'Dollars'
  if (/vehicle/.test(s)) return 'Vehicles'
  if (/worker/.test(s)) return 'Workers'
  if (/person household|-person/.test(s)) return 'Household size'
  if (/built/.test(s)) return 'Year built'
  if (/owner|renter/.test(s)) return 'Tenure'
  if (/hispanic|latino|white|black|asian/.test(s)) return 'Race / ethnicity'
  if (/minutes/.test(s)) return 'Travel time'
  return 'Category'
}

/** Read a table's variables into leaves and dimensions. */
export function parseTable(table: string, vars: TableVariable[], concept = ''): ParsedTable {
  const rows = vars
    // ACS and 2020 DHC lines (B19001_002E, H9_002N) or 2010 SF1 lines (H013002).
    .filter((x) => isLine(x.name))
    .sort((a, b) => a.name.localeCompare(b.name))
    .map((x) => ({ v: x.name, path: labelPath(x.label) }))
  const total = rows.find((r) => r.path.length === 0)?.v ?? null
  const items = rows.filter((r) => r.path.length > 0)
  const key = (p: string[]) => p.join('\u0000')
  const prefixes = new Set<string>()
  for (const r of items) for (let k = 1; k < r.path.length; k++) prefixes.add(key(r.path.slice(0, k)))
  let leaves = items.filter((r) => !prefixes.has(key(r.path)))

  // A short leaf whose value reappears as the last step of deeper leaves is a marginal subtotal
  // (B08201 lists vehicles alone, then household size × vehicles). Keep the detailed cross-tab only.
  const maxDepth = Math.max(0, ...leaves.map((l) => l.path.length))
  const deepLast = new Set(leaves.filter((l) => l.path.length === maxDepth).map((l) => l.path[l.path.length - 1]))
  const marginals = leaves.filter((l) => l.path.length < maxDepth && deepLast.has(l.path[l.path.length - 1])).map((l) => l.v)
  leaves = leaves.filter((l) => !marginals.includes(l.v))

  const dims: Dimension[] = []
  for (let i = 0; i < maxDepth; i++) {
    const values: string[] = []
    for (const l of leaves) {
      const val = l.path[i] ?? ''
      if (!values.includes(val)) values.push(val)
    }
    const real = values.filter(Boolean)
    const b = real.map(lowerBound)
    const numeric = real.length > 1 && b.every((x) => x !== null)
    dims.push({
      index: i,
      values,
      bounds: numeric ? values.map((x) => (x ? lowerBound(x) : null)) : null,
      title: guessTitle(real),
    })
  }
  return {
    table,
    concept,
    total,
    leaves: leaves.map((l) => ({ v: l.v, path: Array.from({ length: maxDepth }, (_, i) => l.path[i] ?? '') })),
    dims,
    marginals,
  }
}

// ---------------------------------------------------------------- Naming

const STOP = new Set(['and', 'or', 'the', 'of', 'in', 'with', 'available', 'years', 'year', 'household', 'households', 'alone', 'population'])

/** A short, name-safe token for a category value. */
export function token(value: string): string {
  if (!value) return 'NA'
  const v = value.toLowerCase()
  if (v === 'male') return 'M'
  if (v === 'female') return 'F'
  const lb = lowerBound(value)
  if (lb !== null) {
    const nums = [...value.matchAll(/\$?\d[\d,]*/g)].map((m) => Number(m[0].replace(/[$,]/g, '')))
    if (lb === -Infinity) return 'LT' + compact(nums[0] ?? 0)
    if (/\bor (more|over|later|older)\b|\band over\b|\+/.test(v)) return compact(lb) + 'P'
    if (nums.length >= 2) return `${compact(nums[0])}_${compact(nums[1])}`
    return compact(lb)
  }
  const words = v.replace(/[^a-z0-9 ]+/g, ' ').split(/\s+/).filter((w) => w && !STOP.has(w))
  return (words.slice(0, 2).join('_') || 'X').toUpperCase().slice(0, 16)
}

function compact(n: number): string {
  if (!Number.isFinite(n)) return 'X'
  if (n >= 1000 && n % 1000 === 0) return `${n / 1000}K`
  if (n >= 1000 && (n + 1) % 1000 === 0) return `${(n + 1) / 1000}K`
  return String(n)
}

const safe = (s: string) => s.toUpperCase().replace(/[^A-Z0-9_]+/g, '_').replace(/_+/g, '_').replace(/^_|_$/g, '')

// ---------------------------------------------------------------- Bins

export interface Bin {
  /** Inclusive lower bound (-Infinity for the open bottom bin). */
  lo: number
  /** Exclusive upper bound (Infinity for the open top bin). */
  hi: number
  values: string[]
  name: string
  label: string
}

/** Group a numeric dimension's values into bins starting at each breakpoint. Empty bins are dropped. */
export function binValues(dim: Dimension, breaks: number[]): { bins: Bin[]; misaligned: number[] } {
  if (!dim.bounds) throw new Error('This dimension is not numeric, so it cannot be binned.')
  const cuts = [...new Set(breaks)].filter(Number.isFinite).sort((a, b) => a - b)
  const edges = [-Infinity, ...cuts, Infinity]
  const valued = dim.values.map((v, i) => ({ v, lb: dim.bounds![i] })).filter((x) => x.v && x.lb !== null) as { v: string; lb: number }[]
  const lbs = new Set(valued.map((x) => x.lb))
  // A break that is not some value's lower bound falls inside a category; that category goes to the lower bin.
  const misaligned = cuts.filter((c) => !lbs.has(c))
  const money = dim.values.some((v) => v.includes('$'))
  const finite = valued.map((x) => x.lb).filter(Number.isFinite)
  const years = finite.length > 1 && finite.every((x) => x >= 1800 && x <= 2100)
  const fmt = (n: number) => (money ? '$' : '') + (years ? String(n) : n.toLocaleString('en-US'))
  const bins: Bin[] = []
  for (let i = 0; i < edges.length - 1; i++) {
    const [lo, hi] = [edges[i], edges[i + 1]]
    const values = valued.filter((x) => x.lb >= lo && x.lb < hi).map((x) => x.v)
    if (!values.length) continue
    const realLo = Math.min(...valued.filter((x) => values.includes(x.v)).map((x) => x.lb))
    const isBottom = realLo === -Infinity
    const isTop = hi === Infinity
    const lowNum = isBottom ? null : Math.max(realLo, lo)
    // Counts and years are whole numbers, so "5 to 17"; dollars are continuous, so "$15,000 to under $50,000".
    const whole = years || !(money || hi >= 1000)
    const upper = whole ? hi - 1 : hi
    const ny = (n: number) => (years ? String(n) : compact(n))
    const single = !isBottom && !isTop && whole && lowNum === upper
    const name = isBottom ? (isTop ? 'ALL' : `${years ? 'PRE' : 'LT'}${ny(hi)}`) : isTop ? `${ny(lowNum!)}P` : single ? ny(lowNum!) : `${ny(lowNum!)}_${ny(upper)}`
    const label = isBottom
      ? isTop
        ? 'All'
        : `${years ? 'Before' : 'Under'} ${fmt(hi)}`
      : isTop
        ? `${fmt(lowNum!)} ${years ? 'and later' : 'and over'}`
        : single
          ? fmt(lowNum!)
          : whole
          ? `${fmt(lowNum!)} to ${fmt(upper)}`
          : `${fmt(lowNum!)} to under ${fmt(hi)}`
    bins.push({ lo, hi, values, name, label })
  }
  return { bins, misaligned }
}

// ---------------------------------------------------------------- Columns

interface Slice {
  name: string
  label: string
  values: string[]
}

function slices(dim: Dimension, rule: DimRule): Slice[] | null {
  const real = dim.values
  switch (rule.mode) {
    case 'combine':
      return null
    case 'pick': {
      const keep = real.filter((v) => (rule.pick ?? []).includes(v))
      return [{ name: '', label: keep.join(' + '), values: keep }]
    }
    case 'manual':
      return (rule.groups ?? [])
        .map((g) => ({ name: safe(g.name) || 'GROUP', label: g.name, values: g.values.filter((v) => real.includes(v)) }))
        .filter((g) => g.values.length)
    case 'keep':
      return real.map((v) => ({ name: token(v), label: v || '(none)', values: [v] }))
    case 'breaks':
      return binValues(dim, rule.breaks ?? []).bins.map((b) => ({ name: b.name, label: b.label, values: b.values }))
  }
}

export function defaultRules(t: ParsedTable): DimRule[] {
  return t.dims.map((d) => (d.values.length <= 12 ? { mode: 'keep' } : d.bounds ? { mode: 'breaks', breaks: [] } : { mode: 'keep' }))
}

/** Columns produced by a recipe, in table order. Names are unique and sanitized. */
export function buildColumns(t: ParsedTable, recipe: Pick<BuilderRecipe, 'rules' | 'prefix' | 'total' | 'names' | 'extra'>): OutColumn[] {
  const prefix = safe(recipe.prefix) || t.table
  const per = t.dims.map((d, i) => slices(d, recipe.rules[i] ?? { mode: 'combine' }))
  let combos: { names: string[]; labels: string[]; match: ((l: Leaf) => boolean)[] }[] = [{ names: [], labels: [], match: [] }]
  per.forEach((sl, i) => {
    if (sl === null) return
    combos = combos.flatMap((c) =>
      sl.map((s) => ({
        names: s.name ? [...c.names, s.name] : c.names,
        labels: [...c.labels, s.label],
        match: [...c.match, (l: Leaf) => s.values.includes(l.path[i])],
      })),
    )
  })
  const out: OutColumn[] = []
  const used = new Set<string>()
  if (recipe.total && t.total) {
    const n = recipe.names?.[`${prefix}_TOT`] ?? `${prefix}_TOT`
    out.push({ name: n, label: 'Total', terms: [{ v: t.total }] })
    used.add(n)
  }
  for (const c of combos) {
    const terms = t.leaves.filter((l) => c.match.every((m) => m(l))).map((l) => ({ v: l.v }))
    if (!terms.length) continue
    let base = safe([prefix, ...c.names].join('_'))
    if (!c.names.length) base = prefix
    let name = base
    for (let k = 2; used.has(name); k++) name = `${base}_${k}`
    used.add(name)
    out.push({ name: safe(recipe.names?.[name] ?? name), label: c.labels.filter(Boolean).join(', ') || 'Total', terms })
  }
  const leaves = new Set(t.leaves.map((l) => l.v))
  for (const x of recipe.extra ?? []) {
    const terms = x.lines.filter((v) => leaves.has(v)).map((v) => ({ v }))
    if (!terms.length) continue
    out.push({ name: safe(x.name) || `${prefix}_X${out.length + 1}`, label: x.label || x.name, terms })
  }
  return out
}

/** Does the recipe cover the whole table (nothing filtered away by 'pick')? */
export function isComplete(t: ParsedTable, rules: DimRule[]): boolean {
  return t.dims.every((d, i) => {
    const r = rules[i]
    if (r?.mode === 'manual') {
      const used = (r.groups ?? []).flatMap((g) => g.values)
      return d.values.every((v) => used.filter((u) => u === v).length === 1)
    }
    return !r || r.mode !== 'pick' || d.values.every((v) => (r.pick ?? []).includes(v))
  })
}

/** Make a VariableDef from a recipe. */
export function buildDef(t: ParsedTable, recipe: BuilderRecipe, label?: string): VariableDef {
  const columns = buildColumns(t, recipe)
  return {
    id: `custom_${recipe.dataset === 'dec' ? `dec${recipe.census ?? 2020}` : recipe.dataset}_${t.table}_${safe(recipe.prefix)}`.toLowerCase(),
    label: label || t.concept || t.table,
    group: 'My variables',
    dataset: recipe.dataset,
    ...(recipe.dataset === 'dec' ? { census: recipe.census ?? 2020 } : {}),
    table: t.table,
    // Census tables published only for tracts or counties are split to blocks too: housing tables by households.
    weight: recipe.dataset === 'acs5' ? (recipe.weight ?? 'households') : /^H/.test(t.table) ? 'households' : 'population',
    columns,
    // Hand-added columns overlap the generated ones, so the table-total check no longer applies.
    complete: !recipe.total && !recipe.extra?.length && isComplete(t, recipe.rules),
    shares: recipe.shares || undefined,
    moe: recipe.dataset === 'acs5' && recipe.moe ? true : undefined,
    recipe,
    custom: true,
  }
}

// ---------------------------------------------------------------- Saved definitions

const STORE = 'zds.myVariables'

/** Definitions saved before Decennial data followed the census year said 'dec2020'; they use 2020 codes. */
export function migrateDef(d: VariableDef): VariableDef {
  const old = (x: { dataset: string }) => x.dataset === 'dec2020'
  // A census-year choice first saved as a flag.
  const flag = (d as { acsInCensusYear?: boolean }).acsInCensusYear
  if (flag != null) {
    const { acsInCensusYear: _f, ...rest } = d as VariableDef & { acsInCensusYear?: boolean }
    d = flag ? { ...rest, inCensusYear: 'acs' } : rest
  }
  if (!old(d) && !(d.recipe && old(d.recipe))) return d
  return {
    ...d,
    dataset: old(d) ? 'dec' : d.dataset,
    census: old(d) ? 2020 : d.census,
    recipe: d.recipe && old(d.recipe) ? { ...d.recipe, dataset: 'dec', census: 2020 } : d.recipe,
  }
}

export function loadMine(): VariableDef[] {
  try {
    const raw = JSON.parse(localStorage.getItem(STORE) ?? '[]')
    return Array.isArray(raw) ? raw.map(migrateDef) : []
  } catch {
    return []
  }
}

export function saveMine(defs: VariableDef[]): void {
  localStorage.setItem(STORE, JSON.stringify(defs))
}
