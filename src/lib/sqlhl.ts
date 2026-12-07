/** A small SQL tokenizer for colouring the query box. It only classifies text; it never changes it. */

export type Kind = 'kw' | 'fn' | 'num' | 'str' | 'field' | 'id' | 'op' | 'com' | 'ws'
export interface Tok {
  kind: Kind
  text: string
}

const KEYWORDS = new Set(
  'SELECT FROM WHERE AND OR NOT IS NULL LIKE ILIKE BETWEEN IN AS ORDER BY GROUP HAVING LIMIT OFFSET DESC ASC DISTINCT EXCLUDE ESCAPE CASE WHEN THEN ELSE END TRUE FALSE JOIN LEFT RIGHT INNER ON USING UNION ALL'.split(' '),
)

/** Split SQL into coloured pieces. `fields` are the column names to mark as fields (compared without case). */
export function tokenize(sql: string, fields: Set<string> = new Set()): Tok[] {
  const out: Tok[] = []
  const re = /(\s+)|(--[^\n]*)|('(?:[^']|'')*'?)|("(?:[^"]|"")*"?)|(\d+(?:\.\d+)?)|([A-Za-z_][A-Za-z0-9_]*)|([\s\S])/g
  let m: RegExpExecArray | null
  while ((m = re.exec(sql))) {
    if (m[1]) out.push({ kind: 'ws', text: m[1] })
    else if (m[2]) out.push({ kind: 'com', text: m[2] })
    else if (m[3]) out.push({ kind: 'str', text: m[3] })
    else if (m[4]) out.push({ kind: fields.has(m[4].slice(1, -1).toUpperCase()) ? 'field' : 'id', text: m[4] })
    else if (m[5]) out.push({ kind: 'num', text: m[5] })
    else if (m[6]) {
      const w = m[6]
      const next = sql.slice(re.lastIndex).match(/^\s*(.)/)?.[1]
      const kind: Kind = KEYWORDS.has(w.toUpperCase()) ? 'kw' : next === '(' ? 'fn' : fields.has(w.toUpperCase()) ? 'field' : 'id'
      out.push({ kind, text: w })
    } else out.push({ kind: 'op', text: m[7] })
  }
  return out
}

const esc = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')

/** The same text as HTML, each piece in a `<span class="t-…">`. Safe to insert: all text is escaped. */
export function highlight(sql: string, fields?: Set<string>): string {
  return tokenize(sql, fields)
    .map((t) => (t.kind === 'ws' ? esc(t.text) : `<span class="t-${t.kind}">${esc(t.text)}</span>`))
    .join('')
}
