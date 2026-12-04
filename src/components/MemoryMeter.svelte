<script lang="ts">
  import { onDestroy, onMount } from 'svelte'
  import { query } from '../lib/db'
  import { app } from '../lib/state.svelte'

  // Three sources, from cheapest to most complete:
  //  - DuckDB's buffer manager (duckdb_memory()): tables, query state. Lives in the engine's worker.
  //  - performance.memory (Chromium only): the page's JS heap, which holds zones, GeoJSON, results.
  //  - performance.measureUserAgentSpecificMemory() (Chromium, cross-origin isolated pages only):
  //    the whole tab, workers and WebAssembly memory included. GitHub Pages can't send the
  //    COOP/COEP headers it needs, so on the published site it is usually not available.
  interface ChromeMemory {
    usedJSHeapSize: number
    jsHeapSizeLimit: number
  }
  type MeasureFn = () => Promise<{ bytes: number }>

  let engine = $state(0)
  let engineLimit = $state(0)
  let page = $state<number | null>(null)
  let pageLimit = $state(0)
  let tab = $state<number | null>(null)
  let open = $state(false)
  let timer: ReturnType<typeof setInterval> | undefined
  let lastTab = 0
  let measuring = false

  const perf = performance as Performance & { memory?: ChromeMemory; measureUserAgentSpecificMemory?: MeasureFn }
  const canMeasureTab = typeof perf.measureUserAgentSpecificMemory === 'function' && globalThis.crossOriginIsolated === true

  const UNITS: Record<string, number> = { B: 1, KB: 1e3, MB: 1e6, GB: 1e9, TB: 1e12, KIB: 1024, MIB: 1024 ** 2, GIB: 1024 ** 3, TIB: 1024 ** 4 }
  const parseSize = (s: string) => {
    const m = s.trim().match(/^([\d.]+)\s*([A-Za-z]*)/)
    return m ? Number(m[1]) * (UNITS[(m[2] || 'B').toUpperCase()] ?? 1) : 0
  }

  async function measureTab() {
    // The browser may wait for a garbage collection before answering, so ask rarely and never twice at once.
    if (!canMeasureTab || measuring || Date.now() - lastTab < 20_000) return
    measuring = true
    lastTab = Date.now()
    try {
      tab = (await perf.measureUserAgentSpecificMemory!()).bytes
    } catch {
      tab = null
    } finally {
      measuring = false
    }
  }

  async function poll() {
    if (document.hidden) return
    if (perf.memory) {
      page = perf.memory.usedJSHeapSize
      pageLimit = perf.memory.jsHeapSizeLimit
    }
    void measureTab()
    if (app.engine !== 'ready') return
    try {
      const [r] = await query(`SELECT sum(memory_usage_bytes)::DOUBLE AS used, current_setting('memory_limit') AS lim FROM duckdb_memory()`)
      engine = Number(r.used ?? 0)
      engineLimit = parseSize(String(r.lim ?? ''))
    } catch {
      /* older engines lack duckdb_memory(); that row just stays empty */
    }
  }

  onMount(() => {
    poll()
    timer = setInterval(poll, 4000)
  })
  onDestroy(() => clearInterval(timer))

  const fmt = (b: number) => (b >= 1e9 ? `${(b / 1e9).toFixed(1)} GB` : `${Math.max(0, Math.round(b / 1e6))} MB`)
  /** Whole tab when the browser can say; else the parts we can see. */
  const total = $derived(tab ?? engine + (page ?? 0))
  const other = $derived(tab != null ? Math.max(0, tab - engine - (page ?? 0)) : null)
  // The bar is scaled to the engine's limit plus the page heap's limit: the two ceilings that can actually be hit.
  const cap = $derived(engineLimit + (page != null ? pageLimit : 0))
  const pctOf = (b: number) => (cap ? Math.min(100, (100 * b) / cap) : 0)
  const engineHi = $derived(engineLimit > 0 && engine / engineLimit > 0.8)
  const pageHi = $derived(page != null && pageLimit > 0 && page / pageLimit > 0.8)
</script>

{#if app.engine === 'ready' || page != null}
  <div class="mem">
    <button class="mh" type="button" aria-expanded={open} onclick={() => (open = !open)} title="Show what this counts">
      <span class="mono">{tab != null ? 'Tab memory' : 'Memory'}</span>
      <span class="mono">{tab == null && page == null ? '' : '≈ '}{fmt(total)}{cap ? ` / ${fmt(cap)}` : ''}</span>
    </button>
    <div class="bar" role="img" aria-label="Engine {fmt(engine)}{page != null ? `, page ${fmt(page)}` : ''}{other != null ? `, other ${fmt(other)}` : ''}">
      <span class="eng" class:hi={engineHi} style:width="{pctOf(engine)}%"></span>
      {#if page != null}<span class="pg" class:hi={pageHi} style:width="{pctOf(page)}%"></span>{/if}
      {#if other != null}<span class="ot" style:width="{pctOf(other)}%"></span>{/if}
    </div>
    {#if open}
      <dl class="bd">
        <dt title="DuckDB's buffers: tables and query state"><i class="sw eng"></i>Engine</dt>
        <dd class="mono">{fmt(engine)}{engineLimit ? ` / ${fmt(engineLimit)}` : ''}</dd>
        {#if page != null}
          <dt title="The page's JavaScript heap: zones, GeoJSON, results"><i class="sw pg"></i>Page heap</dt>
          <dd class="mono">{fmt(page)} / {fmt(pageLimit)}</dd>
        {/if}
        {#if other != null}
          <dt><i class="sw ot"></i>Other</dt>
          <dd class="mono">{fmt(other)}</dd>
        {/if}
      </dl>
      <p class="note">
        {#if tab != null}
          The whole tab, as the browser measures it (every 20 s).
        {:else if page != null}
          Engine buffers plus the page heap. WebAssembly overhead, map tiles and graphics memory aren’t visible to the page, so the tab uses more.
        {:else}
          Engine buffers only; this browser doesn’t report the page’s memory, so the tab uses more.
        {/if}
        Past its limit the engine stops with an out-of-memory error.
      </p>
    {/if}
  </div>
{/if}

<style>
  .mem {
    display: flex;
    flex-direction: column;
    gap: 6px;
    margin-top: 4px;
    font-size: 11px;
    color: var(--muted2);
  }
  .mh {
    display: flex;
    justify-content: space-between;
    padding: 0;
    border: 0;
    background: none;
    color: inherit;
    font: inherit;
    cursor: pointer;
    text-align: left;
  }
  .mh:hover {
    color: var(--text);
  }
  .bar {
    display: flex;
    height: 4px;
    border-radius: 2px;
    background: var(--line2);
    overflow: hidden;
  }
  .bar span {
    display: block;
    height: 100%;
    transition: width 0.4s;
  }
  .eng {
    background: var(--accent);
  }
  .pg {
    background: color-mix(in srgb, var(--accent) 45%, var(--muted2));
  }
  .ot {
    background: var(--muted2);
  }
  .bar span.hi {
    background: var(--warn);
  }
  .bd {
    display: grid;
    grid-template-columns: 1fr auto;
    gap: 4px 8px;
    margin: 2px 0 0;
  }
  .bd dt {
    white-space: nowrap;
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .bd dd {
    margin: 0;
    white-space: nowrap;
    text-align: right;
  }
  .sw {
    width: 8px;
    height: 8px;
    border-radius: 2px;
  }
  .note {
    margin: 0;
    font-size: 11px;
    line-height: 1.45;
    color: var(--faint);
  }
</style>
