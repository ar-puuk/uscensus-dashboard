<script lang="ts">
  import Icon from './Icon.svelte'
  import { BASEMAPS, type Basemap } from './MapView.svelte'

  export type Layer = 'zones' | 'bgs' | 'blocks'
  interface Props {
    layer?: Layer
    onlayer?: (l: Layer) => void
    basemap: Basemap
    onbasemap: (b: Basemap) => void
    busy?: boolean
    showLayers?: boolean
    /** Sit in the parent's flow instead of the map's top-left corner. */
    inline?: boolean
    /** One "Layers" button whose menu holds both the overlay and the basemap, for tight toolbars. */
    compact?: boolean
  }
  let { layer = 'zones', onlayer, basemap, onbasemap, busy = false, showLayers = true, inline = false, compact = false }: Props = $props()
  let open = $state(false)
  const LAYERS: { id: Layer; label: string }[] = [
    { id: 'zones', label: 'Zones' },
    { id: 'bgs', label: 'Block groups' },
    { id: 'blocks', label: 'Blocks' },
  ]
</script>

<svelte:window onclick={() => (open = false)} />

<div class="bar" class:inline>
  {#if compact}
    <div class="bm">
      <button class="btn sm" type="button" aria-haspopup="menu" aria-expanded={open} aria-label="Map layers and basemap" onclick={(e) => { e.stopPropagation(); open = !open }}>
        <Icon name="layers" size={14} />{layer === 'zones' ? 'Layers' : LAYERS.find((l) => l.id === layer)?.label}{#if busy}<span class="spin"></span>{/if}
      </button>
      {#if open}
        <div class="menu card right" role="menu">
          {#if showLayers}
            <span class="mh">Overlay</span>
            {#each LAYERS as l}
              <button type="button" role="menuitemradio" aria-checked={layer === l.id} class:on={layer === l.id} onclick={() => { onlayer?.(l.id); open = false }}>
                {l.id === 'zones' ? 'None' : l.label}{#if layer === l.id}<Icon name="check" size={13} />{/if}
              </button>
            {/each}
          {/if}
          <span class="mh">Basemap</span>
          {#each BASEMAPS as b}
            <button type="button" role="menuitemradio" aria-checked={basemap === b.id} class:on={basemap === b.id} onclick={() => { onbasemap(b.id); open = false }}>
              {b.label}{#if basemap === b.id}<Icon name="check" size={13} />{/if}
            </button>
          {/each}
        </div>
      {/if}
    </div>
  {:else}
  {#if showLayers}
    <div class="seg" role="group" aria-label="Map layer">
      {#each LAYERS as l}
        <button type="button" aria-pressed={layer === l.id} onclick={() => onlayer?.(l.id)}>{l.label}</button>
      {/each}
    </div>
    {#if busy}<span class="spin" aria-label="Loading layer"></span>{/if}
  {/if}
  <div class="bm">
    <button class="btn sm" type="button" aria-haspopup="menu" aria-expanded={open} onclick={(e) => { e.stopPropagation(); open = !open }}>
      <Icon name="layers" size={14} />Basemap: {BASEMAPS.find((b) => b.id === basemap)?.label}
    </button>
    {#if open}
      <div class="menu card" role="menu">
        {#each BASEMAPS as b}
          <button type="button" role="menuitemradio" aria-checked={basemap === b.id} class:on={basemap === b.id} onclick={() => { onbasemap(b.id); open = false }}>
            {b.label}{#if basemap === b.id}<Icon name="check" size={13} />{/if}
          </button>
        {/each}
      </div>
    {/if}
  </div>
  {/if}
</div>

<style>
  .bar {
    position: absolute;
    top: 14px;
    left: 14px;
    z-index: 4;
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .bar.inline {
    position: static;
  }
  .seg {
    background: var(--overlay);
    backdrop-filter: blur(6px);
  }
  .bm {
    position: relative;
  }
  .bm .btn {
    background: var(--overlay);
    backdrop-filter: blur(6px);
  }
  .menu {
    position: absolute;
    top: calc(100% + 6px);
    left: 0;
    min-width: 170px;
    padding: 4px;
    display: flex;
    flex-direction: column;
    box-shadow: var(--shadow);
    background: var(--overlay);
    backdrop-filter: blur(8px);
  }
  .menu.right {
    left: auto;
    right: 0;
  }
  .mh {
    padding: 8px 10px 4px;
    font-size: 10.5px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--faint);
  }
  .menu button {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 7px 10px;
    border: 0;
    border-radius: 7px;
    background: none;
    color: var(--text);
    font-size: 13px;
    text-align: left;
  }
  .menu button:hover,
  .menu button.on {
    background: var(--raised);
  }
  .spin {
    width: 14px;
    height: 14px;
    border: 2px solid var(--accent-soft2);
    border-top-color: var(--accent);
    border-radius: 50%;
    animation: spin 0.8s linear infinite;
  }
  @keyframes spin {
    to {
      transform: rotate(360deg);
    }
  }
</style>
