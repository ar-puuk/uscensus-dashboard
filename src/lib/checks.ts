/**
 * Reasonableness checks on the zone table, the ones a model reviewer runs on socioeconomic inputs.
 *
 * What the sources say (read 2026-12-06): the FHWA validation manual gives no numeric criteria for input data, and
 * Florida (FDOT), North Carolina and Tennessee describe checks without limits: compare sums with control totals,
 * map ratios and densities, find outliers "using robust statistical methods", and look for zones with households but
 * no people. Only two documents give numbers: Georgia DOT (more than 7 persons per household needs a reason) and
 * Virginia (regional population per household above 1.75). So the rules here come in three kinds:
 *
 *  - consistency: impossible combinations, the same in every state;
 *  - screen: zones that stand out from the others (robust statistics), plus a state limit where one is published;
 *  - region: study-area rates to compare with local history.
 *
 * Pure functions over plain rows, so they are tested without a browser.
 */

export type Row = Record<string, unknown>

/** Which result column plays which role. Names default to the catalogue's own. */
export interface Roles {
  pop: string
  hhpop: string
  gq: string
  hh: string
  du: string
}
export const DEFAULT_ROLES: Roles = { pop: 'TOTPOP', hhpop: 'HHPOP', gq: 'GQPOP', hh: 'HH', du: 'DU' }

export interface CheckConfig {
  profile: string
  /** Persons per household above which a zone is flagged (Georgia: 7). Null = no fixed limit. */
  maxPph: number | null
  /** Study-area persons per household below which the whole run is flagged (Virginia: 1.75). */
  minRegionalPph: number | null
  /** Zones with fewer households (or units) than this are left out of ratio screens: small counts make noisy ratios. */
  minHh: number
  /** Robust z-score above which a zone is flagged as an outlier. */
  outlierK: number
}

export interface Profile {
  id: string
  name: string
  /** One line: where the numbers come from. */
  source: string
  config: Omit<CheckConfig, 'profile'>
}

export const PROFILES: Profile[] = [
  {
    id: 'general',
    name: 'General (no state limits)',
    source: 'FHWA Travel Model Validation and Reasonableness Checking Manual; FDOT TDM Manual ch. 3. Most states publish no numeric limits, so zones are compared with each other.',
    config: { maxPph: null, minRegionalPph: null, minHh: 10, outlierK: 3.5 },
  },
  {
    id: 'ga',
    name: 'Georgia DOT',
    source: 'GDOT MPO travel demand model socio-economic data development guide: more than 7 persons per household needs an explanation.',
    config: { maxPph: 7, minRegionalPph: null, minHh: 10, outlierK: 3.5 },
  },
  {
    id: 'va',
    name: 'Virginia (VDOT)',
    source: 'VDOT Travel Demand Modeling Policies and Procedures, Figure 4.2: population per household above 1.75 for each jurisdiction.',
    config: { maxPph: null, minRegionalPph: 1.75, minHh: 10, outlierK: 3.5 },
  },
]

export const DEFAULT_CONFIG: CheckConfig = { profile: 'general', ...PROFILES[0].config }

export function configFor(profile: string): CheckConfig {
  const p = PROFILES.find((x) => x.id === profile) ?? PROFILES[0]
  return { profile: p.id, ...p.config }
}

export type Kind = 'consistency' | 'screen'
export type Severity = 'error' | 'warn' | 'info'

export interface Rule {
  id: string
  kind: Kind
  severity: Severity
  label: string
  /** Why a reviewer cares. */
  help: string
}

export interface Finding {
  rule: Rule
  /** `_zid` of each flagged zone. */
  ids: number[]
  /** The worst few, with the value that tripped the rule. */
  examples: { id: number; text: string }[]
}

export interface RegionStat {
  label: string
  value: string
  /** False when a state limit is set and not met. */
  ok: boolean | null
  note?: string
}

export interface CheckReport {
  config: CheckConfig
  zones: number
  findings: Finding[]
  /** Rules that could not run, and why (a missing column, too few zones). */
  skipped: { rule: string; why: string }[]
  /** Result columns the rules wanted and the run lacks, once each. */
  missing: string[]
  region: RegionStat[]
}

const R = (id: string, kind: Kind, severity: Severity, label: string, help: string): Rule => ({ id, kind, severity, label, help })

export const RULES = {
  noData: R('noData', 'consistency', 'warn', 'Zones with no data', 'No population, households or housing units. Georgia and North Carolina both ask for these to be rechecked.'),
  negative: R('negative', 'consistency', 'error', 'Negative counts', 'A count below zero. Differences of ACS estimates (such as group quarters) can go negative in small zones.'),
  hhNoPeople: R('hhNoPeople', 'consistency', 'error', 'Households without people', 'A household is an occupied unit, so households need household population (Georgia 4.2, North Carolina step 6).'),
  peopleNoHh: R('peopleNoHh', 'consistency', 'error', 'People in households without households', 'Household population with zero households.'),
  partsPop: R('partsPop', 'consistency', 'error', 'Population is not household population plus group quarters', 'Virginia checklist, jurisdiction and TAZ level, item 1.'),
  hhOverDu: R('hhOverDu', 'consistency', 'error', 'More households than housing units', 'Occupied units cannot exceed units.'),
  pphBelowOne: R('pphBelowOne', 'consistency', 'error', 'Fewer than 1 person per household', 'Every household has at least one person.'),
  pphMax: R('pphMax', 'screen', 'warn', 'Persons per household above the limit', 'Needs group housing or another explanation (Georgia 4.2). Group quarters population is not counted.'),
  pphOutlier: R('pphOutlier', 'screen', 'warn', 'Unusual household size', 'Persons per household far from the other zones (FDOT: robust outlier screen).'),
  occOutlier: R('occOutlier', 'screen', 'warn', 'Unusual occupancy', 'Households per housing unit far from the other zones: very high vacancy, or units that are mostly seasonal or new.'),
  popDensityOutlier: R('popDensityOutlier', 'screen', 'warn', 'Unusually dense: people per acre', 'Far above the other zones. Often group quarters, a zone drawn too small, or a block assigned to the wrong zone (FHWA: map densities in 4 or 5 classes).'),
  hhDensityOutlier: R('hhDensityOutlier', 'screen', 'warn', 'Unusually dense: households per acre', 'Far above the other zones; likely multifamily or a boundary problem.'),
  gqHeavy: R('gqHeavy', 'screen', 'info', 'Mostly group quarters', 'More than half the population lives in group quarters (dormitories, prisons, nursing homes). Georgia removes these people from the model population and keeps the staff as employment.'),
} satisfies Record<string, Rule>

const num = (v: unknown): number => {
  const n = typeof v === 'bigint' ? Number(v) : typeof v === 'number' ? v : Number(v)
  return Number.isFinite(n) ? n : NaN
}

export function median(xs: number[]): number {
  if (!xs.length) return NaN
  const s = [...xs].sort((a, b) => a - b)
  const m = s.length >> 1
  return s.length % 2 ? s[m] : (s[m - 1] + s[m]) / 2
}

/** Robust z-scores of log(x): (log x - median) / (1.4826 × MAD). Empty when the spread is zero. */
export function robustScores(xs: { id: number; v: number }[]): Map<number, number> {
  const pos = xs.filter((x) => x.v > 0 && Number.isFinite(x.v))
  const logs = pos.map((x) => Math.log(x.v))
  const med = median(logs)
  const mad = median(logs.map((l) => Math.abs(l - med)))
  const out = new Map<number, number>()
  if (!(mad > 0)) return out
  pos.forEach((x, i) => out.set(x.id, (logs[i] - med) / (1.4826 * mad)))
  return out
}

const ACRES_PER_KM2 = 247.105
const MIN_ZONES_FOR_SCREENS = 20

const fmt = (x: number, d = 2) => x.toLocaleString('en-US', { maximumFractionDigits: d })

export function runChecks(rows: Row[], opts: { config?: CheckConfig; roles?: Partial<Roles>; areaKm2?: Map<number, number> } = {}): CheckReport {
  const cfg = opts.config ?? DEFAULT_CONFIG
  const roles: Roles = { ...DEFAULT_ROLES, ...opts.roles }
  const areaKm2 = opts.areaKm2 ?? new Map<number, number>()
  const have = (c: string) => rows.length > 0 && c in rows[0]
  const skipped: CheckReport['skipped'] = []
  const missing = new Set<string>()
  const findings: Finding[] = []
  const need = (rule: Rule, cols: (keyof Roles)[]): boolean => {
    const miss = cols.filter((c) => !have(roles[c]))
    miss.forEach((c) => missing.add(roles[c]))
    if (miss.length) skipped.push({ rule: rule.label, why: `needs ${miss.map((c) => roles[c]).join(', ')}, which this run does not have` })
    return !miss.length
  }
  const add = (rule: Rule, hits: { id: number; text: string; rank: number }[]) => {
    if (!hits.length) return
    hits.sort((a, b) => b.rank - a.rank)
    findings.push({ rule, ids: hits.map((h) => h.id), examples: hits.slice(0, 5).map(({ id, text }) => ({ id, text })) })
  }
  const z = rows.map((r) => ({
    id: num(r._zid),
    pop: num(r[roles.pop]),
    hhpop: num(r[roles.hhpop]),
    gq: num(r[roles.gq]),
    hh: num(r[roles.hh]),
    du: num(r[roles.du]),
  }))
  const ok = (...xs: number[]) => xs.every((x) => Number.isFinite(x))

  // Consistency
  {
    const cols = (['pop', 'hhpop', 'gq', 'hh', 'du'] as const).filter((c) => have(roles[c]))
    if (cols.length) {
      add(RULES.noData, z.filter((r) => cols.every((c) => !(r[c] > 0))).map((r) => ({ id: r.id, text: 'all zero', rank: 0 })))
      add(RULES.negative, z.flatMap((r) => cols.filter((c) => r[c] < -0.5).map((c) => ({ id: r.id, text: `${roles[c]} ${fmt(r[c], 1)}`, rank: -r[c] }))))
    }
  }
  if (need(RULES.hhNoPeople, ['hh', 'hhpop'])) {
    add(RULES.hhNoPeople, z.filter((r) => ok(r.hh, r.hhpop) && r.hh >= 0.5 && r.hhpop < 0.5).map((r) => ({ id: r.id, text: `${fmt(r.hh, 0)} households, ${fmt(r.hhpop, 0)} people`, rank: r.hh })))
    add(RULES.peopleNoHh, z.filter((r) => ok(r.hh, r.hhpop) && r.hhpop >= 0.5 && r.hh < 0.5).map((r) => ({ id: r.id, text: `${fmt(r.hhpop, 0)} people, ${fmt(r.hh, 0)} households`, rank: r.hhpop })))
    add(RULES.pphBelowOne, z.filter((r) => ok(r.hh, r.hhpop) && r.hh >= 0.5 && r.hhpop >= 0.5 && r.hhpop < r.hh - Math.max(0.5, 0.001 * r.hh)).map((r) => ({ id: r.id, text: `${fmt(r.hhpop / r.hh)} persons per household`, rank: r.hh - r.hhpop })))
  }
  if (need(RULES.partsPop, ['pop', 'hhpop', 'gq'])) {
    add(RULES.partsPop, z.filter((r) => ok(r.pop, r.hhpop, r.gq) && Math.abs(r.pop - r.hhpop - r.gq) > Math.max(0.5, 0.001 * r.pop)).map((r) => ({ id: r.id, text: `${fmt(r.pop, 0)} vs ${fmt(r.hhpop + r.gq, 0)}`, rank: Math.abs(r.pop - r.hhpop - r.gq) })))
  }
  if (need(RULES.hhOverDu, ['hh', 'du'])) {
    add(RULES.hhOverDu, z.filter((r) => ok(r.hh, r.du) && r.hh > r.du + Math.max(1, 0.02 * r.du)).map((r) => ({ id: r.id, text: `${fmt(r.hh, 0)} households, ${fmt(r.du, 0)} units`, rank: r.hh - r.du })))
  }

  // Screens
  if (need(RULES.pphMax, ['hh', 'hhpop'])) {
    const big = z.filter((r) => ok(r.hh, r.hhpop) && r.hh >= cfg.minHh)
    if (cfg.maxPph != null) {
      add(RULES.pphMax, big.filter((r) => r.hhpop / r.hh > cfg.maxPph!).map((r) => ({ id: r.id, text: `${fmt(r.hhpop / r.hh)} persons per household`, rank: r.hhpop / r.hh })))
    }
    if (big.length >= MIN_ZONES_FOR_SCREENS) {
      const sc = robustScores(big.map((r) => ({ id: r.id, v: r.hhpop / r.hh })))
      const by = new Map(big.map((r) => [r.id, r]))
      add(RULES.pphOutlier, [...sc].filter(([, s]) => Math.abs(s) > cfg.outlierK).map(([id, s]) => ({ id, text: `${fmt(by.get(id)!.hhpop / by.get(id)!.hh)} persons per household`, rank: Math.abs(s) })))
    } else skipped.push({ rule: RULES.pphOutlier.label, why: `needs at least ${MIN_ZONES_FOR_SCREENS} zones with ${cfg.minHh}+ households (this run has ${big.length})` })
  }
  if (need(RULES.occOutlier, ['hh', 'du'])) {
    const big = z.filter((r) => ok(r.hh, r.du) && r.du >= cfg.minHh && r.hh > 0)
    if (big.length >= MIN_ZONES_FOR_SCREENS) {
      const sc = robustScores(big.map((r) => ({ id: r.id, v: r.hh / r.du })))
      const by = new Map(big.map((r) => [r.id, r]))
      // Occupancy above 1 is already a consistency finding; screen the rest on the low side and the high side alike.
      add(RULES.occOutlier, [...sc].filter(([id, s]) => Math.abs(s) > cfg.outlierK && by.get(id)!.hh <= by.get(id)!.du).map(([id, s]) => ({ id, text: `${fmt((100 * by.get(id)!.hh) / by.get(id)!.du, 0)}% of units occupied`, rank: Math.abs(s) })))
    } else skipped.push({ rule: RULES.occOutlier.label, why: `needs at least ${MIN_ZONES_FOR_SCREENS} zones with ${cfg.minHh}+ housing units (this run has ${big.length})` })
  }
  {
    const withArea = (col: keyof Roles, rule: Rule) => {
      if (!need(rule, [col])) return
      if (!areaKm2.size) return void skipped.push({ rule: rule.label, why: 'needs zone areas' })
      const a = z.filter((r) => ok(r[col]) && r[col] > 0 && (areaKm2.get(r.id) ?? 0) > 0).map((r) => ({ id: r.id, v: r[col] / ((areaKm2.get(r.id) ?? 0) * ACRES_PER_KM2) }))
      if (a.length < MIN_ZONES_FOR_SCREENS) return void skipped.push({ rule: rule.label, why: `needs at least ${MIN_ZONES_FOR_SCREENS} zones with values and areas (this run has ${a.length})` })
      const sc = robustScores(a)
      const val = new Map(a.map((x) => [x.id, x.v]))
      // High side only: sparse zones are normal at the edge of a region.
      add(rule, [...sc].filter(([, s]) => s > cfg.outlierK).map(([id, s]) => ({ id, text: `${fmt(val.get(id)!, 1)} per acre`, rank: s })))
    }
    withArea('pop', RULES.popDensityOutlier)
    withArea('hh', RULES.hhDensityOutlier)
  }
  if (need(RULES.gqHeavy, ['pop', 'gq'])) {
    add(RULES.gqHeavy, z.filter((r) => ok(r.pop, r.gq) && r.pop >= 50 && r.gq / r.pop > 0.5).map((r) => ({ id: r.id, text: `${fmt((100 * r.gq) / r.pop, 0)}% in group quarters`, rank: r.gq / r.pop })))
  }

  // Study-area rates: what FHWA calls the first aggregate check, to set against local history and control totals.
  const region: RegionStat[] = []
  const sum = (c: keyof Roles) => z.reduce((s, r) => s + (Number.isFinite(r[c]) ? r[c] : 0), 0)
  if (have(roles.hh) && have(roles.hhpop) && sum('hh') > 0) {
    const pph = sum('hhpop') / sum('hh')
    region.push({
      label: 'Persons per household',
      value: fmt(pph),
      ok: cfg.minRegionalPph == null ? null : pph > cfg.minRegionalPph,
      note: cfg.minRegionalPph == null ? undefined : `Virginia's checklist asks for more than ${cfg.minRegionalPph}`,
    })
  }
  if (have(roles.hh) && have(roles.du) && sum('du') > 0) region.push({ label: 'Households per housing unit', value: fmt(sum('hh') / sum('du'), 3), ok: null })
  if (have(roles.pop) && have(roles.gq) && sum('pop') > 0) region.push({ label: 'Group quarters share of population', value: `${fmt((100 * sum('gq')) / sum('pop'), 1)}%`, ok: null })

  return { config: cfg, zones: rows.length, findings, skipped, missing: [...missing], region }
}

/** Lines for methods.md. */
export function checksMarkdown(rep: CheckReport): string[] {
  const p = PROFILES.find((x) => x.id === rep.config.profile)
  const c = rep.config
  const lines = [
    '',
    '## Reasonableness checks',
    '',
    `Profile: ${p ? p.name : 'Custom'}. ${p ? p.source : ''}`.trim(),
    `Limits: ${[c.maxPph != null ? `more than ${c.maxPph} persons per household` : '', c.minRegionalPph != null ? `study area at or below ${c.minRegionalPph} persons per household` : '', `ratio screens skip zones with fewer than ${c.minHh} households or units`, `outliers are more than ${c.outlierK} robust standard deviations from the median of log(ratio)`].filter(Boolean).join('; ')}.`,
    '',
  ]
  if (!rep.findings.length) lines.push(`- No zone was flagged (${rep.zones.toLocaleString()} zones checked).`)
  for (const f of rep.findings) lines.push(`- ${f.rule.label}: ${f.ids.length.toLocaleString()} of ${rep.zones.toLocaleString()} zones.`)
  for (const s of rep.skipped) lines.push(`- Not checked: ${s.rule} (${s.why}).`)
  for (const r of rep.region) lines.push(`- Study area: ${r.label} ${r.value}${r.ok === false ? ' (below the limit)' : ''}.`)
  return lines
}
