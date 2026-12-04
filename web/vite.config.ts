import { svelte } from '@sveltejs/vite-plugin-svelte'
import { defineConfig } from 'vite'

export default defineConfig({
  // Relative base so the build works under https://<user>.github.io/<repo>/ and locally.
  base: './',
  plugins: [svelte()],
  build: { outDir: 'dist', chunkSizeWarningLimit: 6000, assetsInlineLimit: 0 },
  optimizeDeps: { exclude: ['@duckdb/duckdb-wasm'] },
  server: { port: 5199, strictPort: true },
  preview: { port: 5198, strictPort: true },
})
