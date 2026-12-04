<script lang="ts">
  import Icon from './Icon.svelte'
  import Logo from './Logo.svelte'
  import { app, saveFile } from '../lib/state.svelte'

  let { onmethods, onpalette }: { onmethods: () => void; onpalette: () => void } = $props()
  let editing = $state(false)

  function saveRecipe() {
    const base = app.zones?.fileName.replace(/\.[^.]+$/, '') ?? 'zones'
    saveFile(app.recipe(), `${base}_recipe.json`, 'application/json')
    app.toast('ok', 'Recipe saved. Open it later from the start page to repeat this run.')
  }
</script>

<header>
  <button class="brand" type="button" onclick={() => (app.step = 'start')}>
    <Logo />
    <span>Zone Data Studio</span>
  </button>
  <span class="sep"></span>
  <nav class="crumbs" aria-label="Project">
    <button class="crumb" type="button" onclick={() => (app.step = 'start')}>Projects</button>
    <Icon name="chev" size={12} />
    {#if editing}
      <!-- svelte-ignore a11y_autofocus -->
      <input
        class="input sm proj"
        autofocus
        value={app.projectName}
        aria-label="Project name"
        onblur={(e) => { app.project = e.currentTarget.value; editing = false }}
        onkeydown={(e) => { if (e.key === 'Enter' || e.key === 'Escape') e.currentTarget.blur() }}
      />
    {:else}
      <button class="projbtn" type="button" title="Rename project" onclick={() => (editing = true)}>{app.projectName}<Icon name="edit" size={12} /></button>
    {/if}
  </nav>
  {#if app.zones}<span class="file mono"><Icon name="file" size={13} />{app.zones.fileName}</span>{/if}
  <div class="grow"></div>
  <span class="engine" data-state={app.engine} title={app.engineError}>
    <span class="dot"></span>
    {app.engine === 'ready' ? 'Local engine ready' : app.engine === 'loading' ? 'Starting engine…' : 'Engine failed to start'}
    <span class="mono sub">DuckDB-WASM · spatial</span>
  </span>
  <button class="kbtn" type="button" onclick={onpalette} aria-label="Search steps, variables and commands"><Icon name="search" size={14} />Search<kbd class="mono">Ctrl K</kbd></button>
  <button class="btn ghost sm" type="button" onclick={onmethods}><Icon name="book" size={14} />Methods</button>
  <button
    class="btn icon"
    type="button"
    aria-label={app.theme === 'dark' ? 'Switch to light theme' : 'Switch to dark theme'}
    onclick={() => (app.theme = app.theme === 'dark' ? 'light' : 'dark')}
  >
    <Icon name={app.theme === 'dark' ? 'sun' : 'moon'} size={15} />
  </button>
  <button class="btn sm" type="button" onclick={saveRecipe} disabled={!app.selected.length}>Save recipe</button>
</header>

<style>
  .crumbs {
    display: flex;
    align-items: center;
    gap: 6px;
    min-width: 0;
  }
  .crumbs > :global(svg) {
    color: var(--faint);
  }
  .crumb {
    padding: 4px 2px;
    border: 0;
    background: none;
    color: var(--muted2);
    font-size: 13.5px;
  }
  .crumb:hover {
    color: var(--text);
  }
  .projbtn {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    padding: 4px 6px;
    border: 0;
    border-radius: 7px;
    background: none;
    color: var(--text);
    font-size: 13.5px;
    font-weight: 500;
  }
  .projbtn :global(svg) {
    color: var(--faint);
    opacity: 0;
  }
  .projbtn:hover {
    background: var(--raised);
  }
  .projbtn:hover :global(svg) {
    opacity: 1;
  }
  .proj {
    width: 220px;
  }
  .kbtn {
    display: inline-flex;
    align-items: center;
    gap: 8px;
    height: 32px;
    padding: 0 6px 0 10px;
    border: 1px solid var(--line2);
    border-radius: 8px;
    background: var(--bg);
    color: var(--muted);
    font-size: 13px;
  }
  .kbtn kbd {
    font-size: 10.5px;
    padding: 1px 5px;
    border: 1px solid var(--line3);
    border-radius: 4px;
    color: var(--faint);
  }
  @media (max-width: 900px) {
    .kbtn {
      display: none;
    }
  }
  header {
    min-height: 56px;
    display: flex;
    align-items: center;
    flex-wrap: wrap;
    gap: 12px;
    padding: 10px 16px 10px 20px;
    border-bottom: 1px solid var(--line);
    background: var(--bg);
  }
  .brand {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 0;
    border: 0;
    background: none;
    color: var(--text);
    font-weight: 600;
    font-size: 14px;
    letter-spacing: -0.01em;
  }
  .sep {
    width: 1px;
    height: 20px;
    background: var(--line2);
  }
  .file {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    height: 26px;
    padding: 0 10px;
    border: 1px solid var(--line2);
    border-radius: 6px;
    font-size: 12px;
    color: var(--muted);
    max-width: 280px;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .grow {
    flex: 1;
  }
  .engine {
    display: inline-flex;
    align-items: center;
    gap: 8px;
    height: 28px;
    padding: 0 10px;
    border-radius: 999px;
    background: var(--raised);
    color: var(--muted);
    font-size: 12px;
  }
  .engine .dot {
    width: 7px;
    height: 7px;
    border-radius: 50%;
    background: var(--warn);
    animation: pulse 1.2s infinite;
  }
  .engine[data-state='ready'] {
    background: var(--ok-bg);
    color: var(--ok-text);
  }
  .engine[data-state='ready'] .dot {
    background: var(--ok);
    animation: none;
  }
  .engine[data-state='error'] {
    background: var(--bad-bg);
    color: var(--bad);
  }
  .engine[data-state='error'] .dot {
    background: var(--bad);
    animation: none;
  }
  .sub {
    opacity: 0.75;
  }
  @media (max-width: 900px) {
    .sub {
      display: none;
    }
  }
  @keyframes pulse {
    50% {
      opacity: 0.3;
    }
  }
</style>
