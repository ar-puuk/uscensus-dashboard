<script lang="ts">
  import { tick } from 'svelte'
  import Icon, { type IconName } from './Icon.svelte'
  import { app, saveFile, STEPS } from '../lib/state.svelte'
  import { PRESETS } from '../lib/catalog'

  let { onmethods }: { onmethods: () => void } = $props()

  let open = $state(false)
  let q = $state('')
  let active = $state(0)
  let input: HTMLInputElement | undefined = $state()

  interface Cmd {
    id: string
    label: string
    group: string
    hint?: string
    icon: IconName
    when?: () => boolean
    run: () => void
  }

  const commands = $derived.by((): Cmd[] => [
    ...STEPS.map((s, i) => ({ id: `go-${s.id}`, label: `Go to ${s.title}`, group: 'Navigate', hint: `${i + 1}`, icon: 'arrow' as const, when: () => app.canGo(s.id), run: () => app.go(s.id) })),
    { id: 'start', label: 'Start page', group: 'Navigate', icon: 'arrowl' as const, run: () => (app.step = 'start') },
    { id: 'builder', label: 'New custom variable', group: 'Variables', icon: 'plus' as const, when: () => !!app.zones, run: () => app.openBuilder(null) },
    ...Object.keys(PRESETS).map((p) => ({ id: `preset-${p}`, label: `Use preset: ${p}`, group: 'Variables', icon: 'sliders' as const, run: () => app.applyPreset(p) })),
    { id: 'run', label: app.result && !app.stale ? 'Run again' : 'Compute columns', group: 'Run', icon: 'play' as const, when: () => !!app.zones && !app.running, run: () => (app.step === 'review' ? app.run() : app.go('review')) },
    { id: 'moe', label: `${app.options.moe ? 'Stop adding' : 'Add'} margins of error`, group: 'Options', icon: 'sliders' as const, run: () => (app.options.moe = !app.options.moe) },
    { id: 'int', label: `${app.options.integerize ? 'Keep fractional counts' : 'Integerize counts'}`, group: 'Options', icon: 'sliders' as const, run: () => (app.options.integerize = !app.options.integerize) },
    { id: 'shp', label: `${app.naming.shpSafe ? 'Allow long names' : 'Shapefile-safe names'}`, group: 'Options', icon: 'sliders' as const, run: () => (app.naming.shpSafe = !app.naming.shpSafe) },
    {
      id: 'alloc',
      label: `Allocation: switch to ${app.options.allocation === 'block' ? 'area-weighted' : 'block-weighted'}`,
      group: 'Options',
      icon: 'layers' as const,
      run: () => (app.options.allocation = app.options.allocation === 'block' ? 'area' : 'block'),
    },
    ...Array.from({ length: app.latestYear - 2013 + 1 }, (_, i) => app.latestYear - i).map((y) => ({
      id: `year-${y}`,
      label: `Target year ${y}`,
      group: 'Year',
      hint: y === app.year ? 'current' : '',
      icon: 'refresh' as const,
      run: () => (app.year = y),
    })),
    { id: 'theme', label: `Switch to ${app.theme === 'dark' ? 'light' : 'dark'} theme`, group: 'View', icon: (app.theme === 'dark' ? 'sun' : 'moon') as IconName, run: () => (app.theme = app.theme === 'dark' ? 'light' : 'dark') },
    ...(['auto', 'dark', 'light', 'streets', 'none'] as const).map((b) => ({ id: `bm-${b}`, label: `Basemap: ${b === 'auto' ? 'match theme' : b}`, group: 'View', icon: 'layers' as const, run: () => (app.basemap = b) })),
    { id: 'methods', label: 'Open methods', group: 'Help', icon: 'book' as const, run: onmethods },
    { id: 'sample', label: 'Load sample zones (Salt Lake County tracts)', group: 'Zones', icon: 'pin' as const, run: () => app.loadSample() },
    {
      id: 'recipe',
      label: 'Save recipe',
      group: 'Zones',
      icon: 'save' as const,
      when: () => app.selected.length > 0,
      run: () => saveFile(app.recipe(), `${app.zones?.fileName.replace(/\.[^.]+$/, '') ?? 'zones'}_recipe.json`, 'application/json'),
    },
  ])

  const results = $derived.by(() => {
    const words = q.trim().toLowerCase().split(/\s+/).filter(Boolean)
    return commands.filter((c) => (!c.when || c.when()) && words.every((w) => `${c.label} ${c.group}`.toLowerCase().includes(w))).slice(0, 40)
  })

  async function show() {
    open = true
    q = ''
    active = 0
    await tick()
    input?.focus()
  }
  function exec(c: Cmd | undefined) {
    if (!c) return
    open = false
    c.run()
  }
  function onkey(e: KeyboardEvent) {
    if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === 'k') {
      e.preventDefault()
      if (open) open = false
      else show()
      return
    }
    if (!open) return
    if (e.key === 'Escape') open = false
    else if (e.key === 'ArrowDown') {
      e.preventDefault()
      active = Math.min(results.length - 1, active + 1)
    } else if (e.key === 'ArrowUp') {
      e.preventDefault()
      active = Math.max(0, active - 1)
    } else if (e.key === 'Enter') {
      e.preventDefault()
      exec(results[active])
    }
  }
  $effect(() => {
    void q
    active = 0
  })
  export { show }
</script>

<svelte:window onkeydown={onkey} />

{#if open}
  <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_static_element_interactions -->
  <div class="scrim" onclick={() => (open = false)}>
    <div class="pal card" role="dialog" aria-modal="true" aria-label="Command palette" tabindex="-1" onclick={(e) => e.stopPropagation()}>
      <label class="qrow">
        <Icon name="search" size={16} />
        <input bind:this={input} bind:value={q} placeholder="Type a command or search…" aria-label="Command" aria-controls="cmd-list" />
        <kbd>Esc</kbd>
      </label>
      <ul id="cmd-list" role="listbox" class="scroll">
        {#each results as c, i (c.id)}
          {#if i === 0 || results[i - 1].group !== c.group}<li class="gh" role="presentation">{c.group}</li>{/if}
          <li role="option" aria-selected={i === active}>
            <button type="button" class:on={i === active} onmouseenter={() => (active = i)} onclick={() => exec(c)}>
              <Icon name={c.icon} size={14} /><span>{c.label}</span>{#if c.hint}<span class="hint mono">{c.hint}</span>{/if}
            </button>
          </li>
        {:else}
          <li class="none">No command matches “{q}”.</li>
        {/each}
      </ul>
    </div>
  </div>
{/if}

<style>
  .scrim {
    position: fixed;
    inset: 0;
    z-index: 60;
    background: rgba(0, 0, 0, 0.35);
    display: flex;
    justify-content: center;
    align-items: flex-start;
    padding-top: 12vh;
  }
  .pal {
    width: min(560px, calc(100% - 32px));
    max-height: 60vh;
    display: flex;
    flex-direction: column;
    background: var(--panel);
    box-shadow: var(--shadow);
    overflow: hidden;
  }
  .qrow {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 12px 14px;
    border-bottom: 1px solid var(--line);
    color: var(--muted2);
  }
  .qrow input {
    flex: 1;
    border: 0;
    outline: 0;
    background: none;
    color: var(--text);
    font: inherit;
    font-size: 15px;
  }
  kbd {
    font-family: var(--mono);
    font-size: 11px;
    padding: 2px 6px;
    border: 1px solid var(--line3);
    border-radius: 5px;
    color: var(--faint);
  }
  ul {
    list-style: none;
    margin: 0;
    padding: 6px;
    overflow: auto;
  }
  .gh {
    padding: 8px 10px 4px;
    font-size: 10.5px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--faint);
  }
  li button {
    width: 100%;
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 8px 10px;
    border: 0;
    border-radius: 8px;
    background: none;
    color: var(--text);
    font-size: 13.5px;
    text-align: left;
  }
  li button.on {
    background: var(--raised);
  }
  li button :global(svg) {
    color: var(--muted2);
  }
  .hint {
    margin-left: auto;
    font-size: 11px;
    color: var(--faint);
  }
  .none {
    padding: 18px;
    text-align: center;
    color: var(--muted2);
    font-size: 13px;
  }
</style>
