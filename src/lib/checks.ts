/**
 * Automatic checks on the zone table: only values that cannot be true in any region.
 *
 * Anything that is a matter of judgement (what counts as a large household, a dense zone, an unusual occupancy rate)
 * is left to the user, who writes the test in the "Select by attributes" editor on the Review step.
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

export interface Rule {
  id: string
  label: string
  /** Why it is an error. */
  help: string
}

export interface Finding {
  rule: Rule
  /** `_zid` of each flagged zone. */
  ids: number[]
  /** The worst few, with the values that tripped the rule. */
  examples: { id: number; text: string }[]
}

export interface CheckReport {
  zones: number
  findings: Finding[]
  /** Rules that could not run, and why. */
  skipped: { rule: string; why: string }[]
  /** Result columns the rules wanted and the run lacks, once each. */
  missing: string[]
}

export const RULES = {
  negative: { id: 'negative', label: 'Negative counts', help: 'A count below zero. Differences of ACS estimates (such as group quarters) can go negative in small zones.' },
  hhNoPeople: { id: 'hhNoPeople', label: 'Households but no people', help: 'A household is an occupied unit, so it has residents.' },
  peopleNoHh: { id: 'peopleNoHh', label: 'People in households but no households', help: 'Household population with zero households.' },
  pphBelowOne: { id: 'pphBelowOne', label: 'Fewer than 1 person per household', help: 'Every household has at least one person.' },
  partsPop: { id: 'partsPop', label: 'Population is not household population plus group quarters', help: 'The two parts must add up to the total.' },
  hhOverDu: { id: 'hhOverDu', label: 'More households than housing units', help: 'Occupied units cannot exceed units.' },
} satisfies Record<string, Rule>

const num = (v: unknown): number => {
  const n = typeof v === 'bigint' ? Number(v) : typeof v === 'number' ? v : Number(v)
  return Number.isFinite(n) ? n : NaN
}
const fmt = (x: number, d = 2) => x.toLocaleString('en-US', { maximumFractionDigits: d })

export function runChecks(rows: Row[], opts: { roles?: Partial<Roles> } = {}): CheckReport {
  const roles: Roles = { ...DEFAULT_ROLES, ...opts.roles }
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
  const z = rows.map((r) => ({ id: num(r._zid), pop: num(r[roles.pop]), hhpop: num(r[roles.hhpop]), gq: num(r[roles.gq]), hh: num(r[roles.hh]), du: num(r[roles.du]) }))
  const ok = (...xs: number[]) => xs.every((x) => Number.isFinite(x))

  const cols = (['pop', 'hhpop', 'gq', 'hh', 'du'] as const).filter((c) => have(roles[c]))
  if (cols.length) add(RULES.negative, z.flatMap((r) => cols.filter((c) => r[c] < -0.5).map((c) => ({ id: r.id, text: `${roles[c]} ${fmt(r[c], 1)}`, rank: -r[c] }))))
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
  return { zones: rows.length, findings, skipped, missing: [...missing] }
}

/** Lines for methods.md: the automatic errors, then the user's own selections with their counts. */
export function checksMarkdown(rep: CheckReport, mine: { name: string; sql: string; count: number }[] = []): string[] {
  const lines = ['', '## Zone checks', '']
  if (!rep.findings.length) lines.push(`- No impossible values found (${rep.zones.toLocaleString()} zones).`)
  for (const f of rep.findings) lines.push(`- ${f.rule.label}: ${f.ids.length.toLocaleString()} of ${rep.zones.toLocaleString()} zones.`)
  if (rep.skipped.length) lines.push(`- ${rep.skipped.length} automatic ${rep.skipped.length === 1 ? 'check' : 'checks'} did not run: this run has no ${rep.missing.join(', ')}.`)
  if (mine.length) {
    lines.push('', 'Queries written by the user (the zones a query returns are the ones it selects):', '')
    for (const m of mine) lines.push(`- ${m.name}: \`${m.sql.replace(/\s+/g, ' ').replaceAll('`', "'")}\` returns ${m.count.toLocaleString()} zones.`)
  }
  return lines
}
