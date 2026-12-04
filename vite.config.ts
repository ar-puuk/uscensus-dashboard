import { svelte } from '@sveltejs/vite-plugin-svelte'
import { readFileSync } from 'node:fs'
import { defineConfig, type Plugin } from 'vite'

/** DuckDB-WASM's worker scripts end in a sourceMappingURL comment, but the package ships no map for them, so the dev
 *  server logs "Failed to load source map" on every start. Serve them with that comment removed. */
const duckdbWorkerNoMap: Plugin = {
  name: 'duckdb-worker-no-sourcemap',
  apply: 'serve',
  enforce: 'pre',
  load(id) {
    const [file, query = ''] = id.split('?')
    if (!/[\\/]@duckdb[\\/]duckdb-wasm[\\/]dist[\\/][^\\/]*\.worker\.js$/.test(file)) return
    // Only the script itself (cache-busting ?v= / ?t= allowed); `?url` and other special imports stay with Vite.
    if ([...new URLSearchParams(query).keys()].some((k) => k !== 'v' && k !== 't')) return
    return { code: readFileSync(file, 'utf8').replace(/\n\/\/# sourceMappingURL=\S+\s*$/, '\n'), map: null }
  },
}

export default defineConfig({
  // Relative base so the build works under https://<user>.github.io/<repo>/ and locally.
  base: './',
  plugins: [duckdbWorkerNoMap, svelte()],
  build: { outDir: 'dist', chunkSizeWarningLimit: 6000, assetsInlineLimit: 0 },
  optimizeDeps: { exclude: ['@duckdb/duckdb-wasm'] },
  server: { port: 5199, strictPort: true },
  preview: { port: 5198, strictPort: true },
})
