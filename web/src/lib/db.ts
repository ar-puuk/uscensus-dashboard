import * as duckdb from '@duckdb/duckdb-wasm'
import wasmUrl from '@duckdb/duckdb-wasm/dist/duckdb-base.wasm?url'
import workerUrl from '@duckdb/duckdb-wasm/dist/duckdb-browser-base.worker.js?url'

let dbPromise: Promise<duckdb.AsyncDuckDB> | null = null
let connPromise: Promise<duckdb.AsyncDuckDBConnection> | null = null

/** Production builds ship the engine gzipped (GitHub Pages does not compress .wasm); dev serves it raw. */
async function wasmSource(): Promise<string> {
  const url = new URL(wasmUrl, document.baseURI).href
  if (import.meta.env.DEV) return url
  const res = await fetch(url + '.gz')
  if (!res.ok) throw new Error(`DuckDB engine: HTTP ${res.status}`)
  let bytes = new Uint8Array(await res.arrayBuffer())
  // Some servers add Content-Encoding: gzip, in which case the browser has already inflated it.
  if (bytes[0] === 0x1f && bytes[1] === 0x8b) {
    const inflated = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'))
    bytes = new Uint8Array(await new Response(inflated).arrayBuffer())
  }
  return URL.createObjectURL(new Blob([bytes], { type: 'application/wasm' }))
}

export function getDb(): Promise<duckdb.AsyncDuckDB> {
  dbPromise ??= (async () => {
    const worker = new Worker(workerUrl)
    const db = new duckdb.AsyncDuckDB(new duckdb.ConsoleLogger(duckdb.LogLevel.WARNING), worker)
    await db.instantiate(await wasmSource())
    return db
  })()
  return dbPromise
}

/** One shared connection with the self-hosted spatial extension loaded. */
export function conn(): Promise<duckdb.AsyncDuckDBConnection> {
  connPromise ??= getDb().then(async (d) => {
    const c = await d.connect()
    const repo = new URL('duckdb-ext', document.baseURI).href
    await c.query(`SET custom_extension_repository='${repo}'`)
    await c.query('LOAD spatial')
    return c
  })
  return connPromise
}

export type Row = Record<string, unknown>

function plain(v: unknown): unknown {
  if (typeof v === 'bigint') return Number(v)
  if (v && typeof v === 'object' && 'toJSON' in v && typeof (v as { toJSON: unknown }).toJSON === 'function') {
    return (v as { toJSON(): unknown }).toJSON()
  }
  return v
}

/** Run SQL and return plain JS rows (BigInt → number). */
export async function query(sql: string): Promise<Row[]> {
  const c = await conn()
  const res = await c.query(sql)
  return res.toArray().map((r) => {
    const o: Row = {}
    for (const f of res.schema.fields) o[f.name] = plain(r[f.name])
    return o
  })
}

/** Run SQL that returns nothing useful. */
export async function exec(sql: string): Promise<void> {
  const c = await conn()
  await c.query(sql)
}

/** Put bytes into DuckDB's virtual file system under `name`. */
export async function putFile(name: string, bytes: Uint8Array): Promise<void> {
  const db = await getDb()
  await db.registerFileBuffer(name, bytes)
}

/** Read a file DuckDB wrote (e.g. by COPY … TO) back out as bytes. */
export async function getFile(name: string): Promise<Uint8Array> {
  const db = await getDb()
  return db.copyFileToBuffer(name)
}

/** Create empty in-memory files that a COPY … TO can write into (DuckDB-WASM needs them registered first). */
export async function prepareOutput(names: string[]): Promise<void> {
  const db = await getDb()
  for (const n of names) {
    await db.dropFile(n).catch(() => {})
    await db.registerEmptyFileBuffer(n)
  }
}

export async function dropFile(name: string): Promise<void> {
  const db = await getDb()
  await db.dropFile(name).catch(() => {})
}

/** Insert JSON rows into a new table (columns inferred). */
export async function tableFromJson(table: string, rows: object[]): Promise<void> {
  const name = `${table}.json`
  await putFile(name, new TextEncoder().encode(JSON.stringify(rows)))
  await exec(`CREATE OR REPLACE TABLE ${table} AS SELECT * FROM read_json_auto('${name}', maximum_object_size=1073741824)`)
  await dropFile(name)
}

/** SQL string literal. */
export const lit = (s: string) => `'${s.replaceAll("'", "''")}'`
/** SQL identifier. */
export const ident = (s: string) => `"${s.replaceAll('"', '""')}"`

/** Start loading the engine in the background. */
export function warmUp(): Promise<unknown> {
  return conn()
}
