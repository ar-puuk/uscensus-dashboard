<script lang="ts">
  import Icon from './Icon.svelte'
  let { onzoom, onfit }: { onzoom: (d: number) => void; onfit: () => void } = $props()
</script>

<div class="ctl">
  <button type="button" aria-label="Zoom in" onclick={() => onzoom(1)}><Icon name="plus" size={15} /></button>
  <button type="button" aria-label="Zoom out" onclick={() => onzoom(-1)}><Icon name="minus" size={15} /></button>
  <button type="button" aria-label="Fit to zones" onclick={onfit}><Icon name="fit" size={15} /></button>
</div>

<style>
  .ctl {
    position: absolute;
    top: 16px;
    right: 16px;
    display: flex;
    flex-direction: column;
    border: 1px solid var(--line2);
    border-radius: 10px;
    overflow: hidden;
    background: var(--overlay);
    z-index: 2;
  }
  button {
    width: 36px;
    height: 36px;
    display: grid;
    place-items: center;
    border: 0;
    border-bottom: 1px solid var(--line2);
    background: transparent;
    color: var(--muted);
  }
  button:last-child {
    border-bottom: 0;
  }
  button:hover {
    color: var(--text);
  }
</style>
