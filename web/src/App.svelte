<script lang="ts">
  import TopBar from './components/TopBar.svelte'
  import Rail from './components/Rail.svelte'
  import Methods from './components/Methods.svelte'
  import Icon from './components/Icon.svelte'
  import CommandPalette from './components/CommandPalette.svelte'
  import Start from './steps/Start.svelte'
  import Zones from './steps/Zones.svelte'
  import Sources from './steps/Sources.svelte'
  import Variables from './steps/Variables.svelte'
  import Builder from './steps/Builder.svelte'
  import Review from './steps/Review.svelte'
  import Export from './steps/Export.svelte'
  import { app } from './lib/state.svelte'

  // Hooks for the end-to-end scripts in e2e/.
  import * as dbm from './lib/db'
  import * as zones from './lib/zones'
  import * as pipeline from './lib/pipeline'
  import * as exporter from './lib/export'
  import * as catalog from './lib/catalog'
  Object.assign(window, { __db: dbm, __zones: zones, __pipeline: pipeline, __export: exporter, __catalog: catalog, __app: app })

  let methods = $state(false)
  let palette: ReturnType<typeof CommandPalette> | undefined = $state()
</script>

<div class="shell">
  <TopBar onmethods={() => (methods = true)} onpalette={() => palette?.show()} />
  <div class="body">
    {#if app.step !== 'start'}<Rail />{/if}
    {#if app.step === 'start'}
      <Start />
    {:else if app.step === 'zones' && app.zones}
      <Zones />
    {:else if app.step === 'sources'}
      <Sources />
    {:else if app.step === 'variables'}
      <Variables />
    {:else if app.step === 'builder'}
      <Builder />
    {:else if app.step === 'review'}
      <Review />
    {:else if app.step === 'export'}
      <Export />
    {/if}
  </div>
</div>

{#if methods}<Methods onclose={() => (methods = false)} />{/if}
<CommandPalette bind:this={palette} onmethods={() => (methods = true)} />

<div class="toasts" aria-live="polite">
  {#each app.toasts as t (t.id)}
    <div class="toast {t.kind}">
      <Icon name={t.kind === 'ok' ? 'check' : t.kind === 'info' ? 'info' : 'alert'} size={15} />
      <span>{t.text}</span>
    </div>
  {/each}
</div>

<style>
  .shell {
    height: 100%;
    display: flex;
    flex-direction: column;
    min-height: 0;
  }
  .body {
    flex: 1;
    display: flex;
    flex-wrap: wrap;
    min-height: 0;
  }
  .body > :global(*) {
    min-height: 0;
  }
  @media (min-width: 961px) {
    .body {
      flex-wrap: nowrap;
      overflow: hidden;
    }
  }
  .toasts {
    position: fixed;
    right: 20px;
    bottom: 20px;
    z-index: 50;
    display: flex;
    flex-direction: column;
    gap: 8px;
    max-width: 420px;
  }
  .toast {
    display: flex;
    gap: 10px;
    align-items: flex-start;
    padding: 12px 14px;
    border: 1px solid var(--line3);
    border-radius: 12px;
    background: var(--panel);
    box-shadow: var(--shadow);
    font-size: 13px;
    line-height: 1.45;
    animation: in 0.2s ease-out;
  }
  .toast.ok :global(svg) {
    color: var(--ok);
  }
  .toast.warn :global(svg) {
    color: var(--warn);
  }
  .toast.bad :global(svg) {
    color: var(--bad);
  }
  @keyframes in {
    from {
      transform: translateY(8px);
      opacity: 0;
    }
  }
</style>
