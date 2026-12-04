<script lang="ts">
  import { onDestroy, onMount } from 'svelte'
  import { query } from '../lib/db'
  import { app } from '../lib/state.svelte'

  let used = $state(0)
  let limit = $state(0)
  let timer: ReturnType<typeof setInterval> | undefined

  const UNITS: Record<string, number> = { B: 1, KB: 1e3, MB: 1e6, GB: 1e9, TB: 1e12, KIB: 1024, MIB: 1024 ** 2, GIB: 1024 ** 3, TIB: 1024 ** 4 }
  const parseSize = (s: string) => {
    const m = s.trim().match(/^([\d.]+)\s*([A-Za-z]*)/)
    return m ? Number(m[1]) * (UNITS[(m[2] || 'B').toUpperCase()] ?? 1) : 0
  }

  async function poll() {
    if (app.engine !== 'ready' || document.hidden) return
    try {
      const [r] = await query(`SELECT sum(memory_usage_bytes)::DOUBLE AS used, current_setting('memory_limit') AS lim FROM duckdb_memory()`)
      used = Number(r.used ?? 0)
      limit = parseSize(String(r.lim ?? ''))
    } catch {
      /* older engines lack duckdb_memory(); the meter just stays empty */
    }
  }

  onMount(() => {
    poll()
    timer = setInterval(poll, 4000)
  })
  onDestroy(() => clearInterval(timer))

  const fmt = (b: number) => (b >= 1e9 ? `${(b / 1e9).toFixed(1)} GB` : `${Math.round(b / 1e6)} MB`)
  const pct = $derived(limit ? Math.min(100, (100 * used) / limit) : 0)
</script>

{#if app.engine === 'ready'}
  <div class="mem" title="Memory DuckDB is using in this tab, against its limit">
    <div class="mh"><span>Engine memory</span><span class="mono">{fmt(used)}{limit ? ` / ${fmt(limit)}` : ''}</span></div>
    <div class="bar"><span style:width="{pct}%" class:hi={pct > 80}></span></div>
  </div>
{/if}

<style>
  .mem {
    display: flex;
    flex-direction: column;
    gap: 6px;
    padding: 0 10px;
    font-size: 11.5px;
    color: var(--muted2);
  }
  .mh {
    display: flex;
    justify-content: space-between;
  }
  .bar {
    height: 4px;
    border-radius: 2px;
    background: var(--line2);
    overflow: hidden;
  }
  .bar span {
    display: block;
    height: 100%;
    background: var(--accent);
    transition: width 0.4s;
  }
  .bar span.hi {
    background: var(--warn);
  }
</style>
