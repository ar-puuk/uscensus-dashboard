/**
 * "Select by attributes": the user writes a condition on the result table and the zones that meet it are selected.
 * The condition is a SQL WHERE clause for DuckDB, built by clicking fields, operators and values or typed directly.
 *
 * Fields are the result's columns plus ACRES (zone area), so densities can be written as `TOTPOP / ACRES`.
 */
import { query } from './db'

export interface Operator {
  label: string
  /** Text inserted at the cursor. */
  text: string
  title: string
}

/** The operator buttons, in the order of a typical attribute query dialog. */
export const OPERATORS: Operator[] = [
  { label: '=', text: ' = ', title: 'Equals' },
  { label: '<>', text: ' <> ', title: 'Not equal' },
  { label: '>', text: ' > ', title: 'Greater than' },
  { label: '>=', text: ' >= ', title: 'Greater than or equal' },
  { label: '<', text: ' < ', title: 'Less than' },
  { label: '<=', text: ' <= ', title: 'Less than or equal' },
  { label: 'Like', text: " LIKE '%'", title: 'Text pattern; % matches anything' },
  { label: 'And', text: ' AND ', title: 'Both must be true' },
  { label: 'Or', text: ' OR ', title: 'Either may be true' },
  { label: 'Not', text: 'NOT ', title: 'Reverses a condition' },
  { label: 'Is null', text: ' IS NULL', title: 'The value is missing' },
  { label: '( )', text: '()', title: 'Group conditions' },
  { label: '+', text: ' + ', title: 'Add' },
  { label: '−', text: ' - ', title: 'Subtract' },
  { label: '×', text: ' * ', title: 'Multiply' },
  { label: '÷', text: ' / ', title: 'Divide (use NULLIF(x, 0) for a denominator that can be zero)' },
]

export type Mode = 'select' | 'add' | 'remove' | 'within'
export const MODES: { id: Mode; label: string }[] = [
  { id: 'select', label: 'New selection' },
  { id: 'add', label: 'Add to current selection' },
  { id: 'remove', label: 'Remove from current selection' },
  { id: 'within', label: 'Select from current selection' },
]

/** Combine a new match with the current selection the way the dialog's method list says. */
export function combine(mode: Mode, current: number[], matched: number[]): number[] {
  const cur = new Set(current)
  const hit = new Set(matched)
  switch (mode) {
    case 'select':
      return [...hit]
    case 'add':
      return [...new Set([...cur, ...hit])]
    case 'remove':
      return [...cur].filter((id) => !hit.has(id))
    case 'within':
      return [...cur].filter((id) => hit.has(id))
  }
}

/** Why an expression cannot be run, or null. One statement only, and no comments. */
export function guardExpr(expr: string): string | null {
  const e = expr.trim()
  if (!e) return 'Write a condition first.'
  if (e.includes(';')) return 'Write a condition only (no semicolons).'
  if (/--|\/\*|\*\//.test(e)) return 'Comments are not allowed in a condition.'
  let depth = 0
  let quote = false
  for (const ch of e) {
    if (ch === "'") quote = !quote
    else if (!quote && ch === '(') depth++
    else if (!quote && ch === ')' && --depth < 0) return 'A closing bracket has no opening bracket.'
  }
  if (quote) return 'A quote is not closed.'
  if (depth > 0) return 'A bracket is not closed.'
  return null
}

/** The result with each zone's area (ACRES) and no geometry: what conditions and queries are written against. */
export const ZONE_VIEW = 'zone_fields'

/** The statement the builder writes for a condition. Select zones by returning `_zid`. */
export const builderSql = (cond: string): string => (cond.trim() ? `SELECT *\nFROM ${ZONE_VIEW}\nWHERE ${cond.trim()}` : `SELECT *\nFROM ${ZONE_VIEW}`)

const ACRES_PER_KM2 = 247.105

/** Make the zone areas available as ACRES, and the `zone_fields` view. Call after each run. */
export async function prepareArea(areaKm2: Map<number, number>): Promise<void> {
  await query('CREATE OR REPLACE TEMP TABLE _zarea (_zid INTEGER, acres DOUBLE)')
  const rows = [...areaKm2].map(([id, km2]) => `(${Math.trunc(id)}, ${(km2 * ACRES_PER_KM2).toFixed(6)})`)
  for (let i = 0; i < rows.length; i += 500) await query(`INSERT INTO _zarea VALUES ${rows.slice(i, i + 500).join(',')}`)
  await query(`CREATE OR REPLACE TEMP VIEW ${ZONE_VIEW} AS SELECT r.* EXCLUDE (geom), a.acres AS ACRES FROM result r LEFT JOIN _zarea a USING (_zid)`)
}

export interface Field {
  name: string
  type: 'number' | 'text' | 'other'
}

/** The columns a condition can use. */
export async function fieldList(): Promise<Field[]> {
  const rows = await query(`DESCRIBE SELECT * FROM ${ZONE_VIEW}`)
  return rows.map((r) => {
    const t = String(r.column_type).toUpperCase()
    const type: Field['type'] = /INT|DOUBLE|FLOAT|DECIMAL|REAL/.test(t) ? 'number' : /VARCHAR|TEXT|STRING/.test(t) ? 'text' : 'other'
    return { name: String(r.column_name), type }
  })
}

/** Why a statement cannot be run, or null. One statement only. */
export function guardSql(sql: string): string | null {
  const t = sql.trim().replace(/;\s*$/, '')
  if (!t) return 'Write a query first.'
  let quote = false
  for (const ch of t) {
    if (ch === "'") quote = !quote
    else if (!quote && ch === ';') return 'Run one statement at a time.'
  }
  return null
}

export interface QueryResult {
  rows: Record<string, unknown>[]
  /** `_zid` of every row, when the query returns it: those are the zones it selects. */
  ids: number[] | null
  ms: number
}

/** Run a statement. Geometry and other binary values are left out of the rows. */
export async function runStatement(sql: string): Promise<QueryResult> {
  const bad = guardSql(sql)
  if (bad) throw new Error(bad)
  const t0 = performance.now()
  const rs = await query(sql.trim().replace(/;\s*$/, ''))
  const rows = rs.map((row) => Object.fromEntries(Object.entries(row).filter(([, v]) => !(v instanceof Uint8Array))))
  const ids = rows.length && '_zid' in rows[0] ? rows.map((r) => Number(r._zid)) : rows.length ? null : []
  return { rows, ids, ms: Math.round(performance.now() - t0) }
}

/** Distinct values of a field, most frequent first (the dialog's "Get unique values"). */
export async function uniqueValues(field: string, limit = 200): Promise<{ value: unknown; n: number }[]> {
  const f = `"${field.replaceAll('"', '""')}"`
  const rows = await query(`SELECT ${f} AS v, count(*) AS n FROM ${ZONE_VIEW} GROUP BY 1 ORDER BY 2 DESC, 1 LIMIT ${Math.trunc(limit)}`)
  return rows.map((r) => ({ value: r.v, n: Number(r.n) }))
}

/** A value as it is written in a condition. */
export const literal = (v: unknown): string => (typeof v === 'number' ? String(v) : v == null ? 'NULL' : `'${String(v).replaceAll("'", "''")}'`)

/** Quote a field only when it needs it. */
export const fieldRef = (name: string): string => (/^[A-Za-z_][A-Za-z0-9_]*$/.test(name) ? name : `"${name.replaceAll('"', '""')}"`)

const KEY = 'zds.selections'
import type { Condition, Join } from './conditions'

/** A saved query: the SQL, and the builder rows when it was written there. */
export interface Saved {
  name: string
  sql: string
  builder?: { conds: Condition[]; join: Join }
}

export function loadSelections(): Saved[] {
  try {
    const v = JSON.parse(localStorage.getItem(KEY) ?? '[]')
    if (!Array.isArray(v)) return []
    return v
      .filter((x) => x && typeof x.name === 'string' && (typeof x.sql === 'string' || typeof x.expr === 'string'))
      .map((x) => ({ name: x.name, sql: typeof x.sql === 'string' ? x.sql : builderSql(x.expr), builder: x.builder }))
  } catch {
    return []
  }
}
export function saveSelections(list: Saved[]) {
  try {
    localStorage.setItem(KEY, JSON.stringify(list))
  } catch {
    /* storage may be unavailable */
  }
}
