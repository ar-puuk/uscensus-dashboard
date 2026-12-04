<script lang="ts">
  import Icon from './Icon.svelte'
  import MemoryMeter from './MemoryMeter.svelte'
  import { app, STEPS, fmtNum, type Step } from '../lib/state.svelte'

  const current = $derived<Step>(app.step === 'builder' ? 'variables' : app.step)

  function detail(id: Step): string {
    switch (id) {
      case 'zones':
        return app.zones ? `${fmtNum(app.zones.count)} zones · ${app.zones.crs.code ?? 'custom CRS'}` : ''
      case 'sources':
        return app.zones ? `${app.year} · ${app.keyState === 'ok' ? 'key verified' : app.hasKey ? 'key set' : 'no key'}` : ''
      case 'variables':
        return app.zones ? `${app.columnCount} columns` : ''
      case 'review':
        if (app.running) return 'Computing…'
        if (!app.result) return ''
        if (app.stale) return 'Out of date'
        return app.warnings.length ? `${app.warnings.length} warning${app.warnings.length > 1 ? 's' : ''}` : 'All checks passed'
      default:
        return ''
    }
  }
</script>

<aside>
  <p class="eyebrow">Workflow</p>
  <ol>
    {#each STEPS as s, i}
      {@const isCur = current === s.id}
      {@const done = !isCur && app.stepDone(s.id)}
      {@const d = detail(s.id)}
      <li>
        <button type="button" aria-current={isCur ? 'step' : undefined} class:cur={isCur} disabled={!app.canGo(s.id)} onclick={() => app.go(s.id)}>
          {#if done}
            <span class="badge-n done"><Icon name="check" size={13} /></span>
          {:else}
            <span class="badge-n" class:on={isCur}>{i + 1}</span>
          {/if}
          <span class="txt">
            <span class="t">{s.title}</span>
            <span class="s" class:mono={!!d}>{d || s.sub}</span>
          </span>
        </button>
      </li>
    {/each}
  </ol>
  <div class="grow"></div>
  <MemoryMeter />
  <div class="local">
    <div class="h"><Icon name="lock" size={14} />Runs in your browser</div>
    <p>Zones never leave this device. Census, TIGERweb and NCES data are fetched live and joined here with DuckDB.</p>
  </div>
</aside>

<style>
  aside {
    flex: 0 0 248px;
    display: flex;
    flex-direction: column;
    gap: 14px;
    padding: 18px 12px;
    border-right: 1px solid var(--line);
    background: var(--bg);
  }
  .eyebrow {
    padding: 0 10px;
  }
  ol {
    list-style: none;
    margin: 0;
    padding: 0;
    display: flex;
    flex-direction: column;
    gap: 2px;
  }
  li button {
    width: 100%;
    display: flex;
    gap: 12px;
    align-items: flex-start;
    padding: 10px;
    border: 0;
    border-radius: 10px;
    background: transparent;
    text-align: left;
  }
  li button:hover:not(:disabled) {
    background: var(--active);
  }
  li button.cur {
    background: var(--active);
  }
  li button:disabled {
    opacity: 0.55;
  }
  .badge-n {
    width: 24px;
    height: 24px;
    border-radius: 50%;
    display: grid;
    place-items: center;
    border: 1px solid var(--line4);
    color: var(--muted2);
    font-size: 12px;
    flex: none;
  }
  .badge-n.on {
    border-color: var(--accent);
    background: var(--accent);
    color: var(--on-accent);
    font-weight: 600;
  }
  .badge-n.done {
    border-color: transparent;
    background: var(--ok-bg2);
    color: var(--ok);
  }
  .txt {
    display: flex;
    flex-direction: column;
    gap: 2px;
    min-width: 0;
  }
  .t {
    font-size: 13.5px;
    font-weight: 500;
    color: var(--text);
  }
  .s {
    font-size: 12px;
    color: var(--faint);
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .grow {
    flex: 1;
  }
  .local {
    margin: 0 4px;
    padding: 14px;
    border: 1px solid var(--line);
    border-radius: 12px;
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .local .h {
    display: flex;
    align-items: center;
    gap: 8px;
    font-size: 12.5px;
    font-weight: 500;
  }
  .local p {
    margin: 0;
    font-size: 12px;
    line-height: 1.5;
    color: var(--muted2);
  }
  @media (max-width: 960px) {
    aside {
      flex: 1 1 100%;
      border-right: 0;
      border-bottom: 1px solid var(--line);
      padding: 10px;
    }
    ol {
      flex-direction: row;
      overflow-x: auto;
    }
    li button {
      min-width: 170px;
    }
    .eyebrow,
    .grow,
    .local {
      display: none;
    }
  }
</style>
