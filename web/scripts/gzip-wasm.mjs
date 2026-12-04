// GitHub Pages does not compress .wasm, so ship the DuckDB engine and extensions gzipped and inflate them in the
// browser with DecompressionStream. Runs after `vite build`.
import { readFileSync, writeFileSync, readdirSync, rmSync, statSync } from 'node:fs'
import { gzipSync } from 'node:zlib'
import path from 'node:path'
const dist = path.resolve(import.meta.dirname, '../dist')
function walk(dir) {
  for (const f of readdirSync(dir)) {
    const p = path.join(dir, f)
    if (statSync(p).isDirectory()) walk(p)
    else if (/^duckdb-(eh|base)(-.*)?\.wasm$/.test(f)) {
      writeFileSync(p + '.gz', gzipSync(readFileSync(p), { level: 9 }))
      rmSync(p)
      console.log('gzipped', path.relative(dist, p))
    }
  }
}
walk(dist)
