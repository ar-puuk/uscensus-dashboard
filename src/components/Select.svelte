<script lang="ts" module>
  export type Option = { value: string | number; label: string; disabled?: boolean }
  /** Move a node to <body> so a menu is never clipped by a scrolling or overflow-hidden parent. */
  function portal(node: HTMLElement) {
    document.body.appendChild(node)
    return { destroy: () => node.remove() }
  }
</script>

<script lang="ts">
  import Icon from './Icon.svelte'
  import { tick } from 'svelte'

  /**
   * The app's one dropdown. Same look in every browser and theme, keyboard operable (arrows, Home/End, type to jump,
   * Enter, Esc), and the list opens above when there is no room below.
   */
  let {
    options,
    value = $bindable(),
    placeholder = 'Select',
    ariaLabel,
    size = 'md',
    variant = 'field',
    mono = false,
    disabled = false,
    title,
    width,
    onchange,
  }: {
    options: Option[]
    value?: string | number
    placeholder?: string
    ariaLabel?: string
    size?: 'sm' | 'md'
    variant?: 'field' | 'pill'
    mono?: boolean
    disabled?: boolean
    title?: string
    /** CSS width; by default the control fills its container. */
    width?: string
    onchange?: (value: string | number) => void
  } = $props()

  const uid = `sel${Math.random().toString(36).slice(2, 8)}`
  let open = $state(false)
  let btn: HTMLButtonElement | undefined = $state()
  let list: HTMLDivElement | undefined = $state()
  let active = $state(0)
  let box = $state({ left: 0, width: 0, top: 0, bottom: 0, up: false, maxH: 280 })
  let typed = ''
  let typedAt = 0

  const current = $derived(options.find((o) => o.value === value))
  const empty = $derived(!current || current.value === '')

  function place() {
    if (!btn) return
    const r = btn.getBoundingClientRect()
    const below = window.innerHeight - r.bottom - 12
    const above = r.top - 12
    const want = Math.min(280, options.length * 30 + 10)
    const up = below < want && above > below
    box = { left: r.left, width: Math.max(r.width, variant === 'pill' ? 96 : 0), top: r.bottom + 4, bottom: window.innerHeight - r.top + 4, up, maxH: Math.max(120, Math.min(280, up ? above : below)) }
  }
  async function show() {
    if (disabled) return
    place()
    active = Math.max(0, options.findIndex((o) => o.value === value))
    open = true
    await tick()
    list?.querySelector('[data-active="true"]')?.scrollIntoView({ block: 'nearest' })
  }
  function hide(refocus = true) {
    open = false
    if (refocus) btn?.focus()
  }
  function choose(i: number) {
    const o = options[i]
    if (!o || o.disabled) return
    value = o.value
    onchange?.(o.value)
    hide()
  }
  function step(d: number) {
    let i = active
    for (let n = 0; n < options.length; n++) {
      i = (i + d + options.length) % options.length
      if (!options[i].disabled) break
    }
    active = i
    list?.querySelector('[data-active="true"]')?.scrollIntoView({ block: 'nearest' })
  }
  function onKey(e: KeyboardEvent) {
    if (disabled) return
    if (!open) {
      if (['ArrowDown', 'ArrowUp', 'Enter', ' '].includes(e.key)) {
        e.preventDefault()
        show()
      }
      return
    }
    if (e.key === 'ArrowDown') (e.preventDefault(), step(1))
    else if (e.key === 'ArrowUp') (e.preventDefault(), step(-1))
    else if (e.key === 'Home') (e.preventDefault(), (active = 0))
    else if (e.key === 'End') (e.preventDefault(), (active = options.length - 1))
    else if (e.key === 'Enter' || e.key === ' ') (e.preventDefault(), choose(active))
    else if (e.key === 'Escape') (e.preventDefault(), e.stopPropagation(), hide())
    else if (e.key === 'Tab') hide(false)
    else if (e.key.length === 1) {
      const now = Date.now()
      typed = now - typedAt > 700 ? e.key.toLowerCase() : typed + e.key.toLowerCase()
      typedAt = now
      const i = options.findIndex((o) => !o.disabled && o.label.toLowerCase().startsWith(typed))
      if (i >= 0) active = i
    }
  }
  function outside(e: PointerEvent) {
    const t = e.target as Node
    if (!open || list?.contains(t) || btn?.contains(t)) return
    hide(false)
  }
  function away(e: Event) {
    if (open && !list?.contains(e.target as Node)) hide(false)
  }
</script>

<svelte:window onpointerdown={outside} onresize={() => open && hide(false)} onscrollcapture={away} />

<button
  bind:this={btn}
  type="button"
  class="sel {size} {variant}"
  class:mono
  class:open
  class:empty
  style:width
  role="combobox"
  aria-haspopup="listbox"
  aria-expanded={open}
  aria-controls={open ? uid : undefined}
  aria-activedescendant={open ? `${uid}-${active}` : undefined}
  aria-label={ariaLabel}
  {title}
  {disabled}
  onclick={() => (open ? hide() : show())}
  onkeydown={onKey}
>
  <span class="v">{current && current.value !== '' ? current.label : (current?.label ?? placeholder)}</span>
  {#if variant === 'field'}<Icon name="chevd" size={14} />{/if}
</button>

{#if open}
  <div
    use:portal
    bind:this={list}
    id={uid}
    class="selmenu {size}"
    class:mono
    role="listbox"
    aria-label={ariaLabel}
    style:left="{box.left}px"
    style:min-width="{box.width}px"
    style:top={box.up ? undefined : `${box.top}px`}
    style:bottom={box.up ? `${box.bottom}px` : undefined}
    style:max-height="{box.maxH}px"
  >
    {#each options as o, i (i)}
      <!-- svelte-ignore a11y_click_events_have_key_events -->
      <div
        id="{uid}-{i}"
        role="option"
        tabindex="-1"
        aria-selected={o.value === value}
        aria-disabled={o.disabled}
        data-active={i === active}
        class="opt"
        class:on={o.value === value}
        class:active={i === active}
        class:dis={o.disabled}
        onpointerenter={() => !o.disabled && (active = i)}
        onpointerdown={(e) => e.preventDefault()}
        onclick={() => choose(i)}
      >
        <span>{o.label}</span>
        {#if o.value === value}<Icon name="check" size={14} />{/if}
      </div>
    {/each}
  </div>
{/if}

<style>
  .sel {
    display: inline-flex;
    align-items: center;
    justify-content: space-between;
    gap: 8px;
    width: 100%;
    min-width: 0;
    height: 38px;
    padding: 0 10px 0 12px;
    border: 1px solid var(--line3);
    border-radius: 9px;
    background: var(--card);
    color: var(--text);
    font: inherit;
    font-size: 13.5px;
    line-height: 1;
    text-align: left;
    cursor: pointer;
  }
  .sel.sm {
    height: 32px;
    font-size: 12.5px;
    border-radius: 8px;
  }
  .sel :global(svg) {
    flex: none;
    color: var(--faint);
    transition: transform 0.14s ease;
  }
  .sel.open :global(svg) {
    transform: rotate(180deg);
  }
  .sel:hover:not(:disabled) {
    border-color: var(--line5);
  }
  .sel:focus-visible,
  .sel.open {
    outline: none;
    border-color: var(--accent);
    box-shadow: 0 0 0 3px color-mix(in srgb, var(--accent) 22%, transparent);
  }
  .sel:disabled {
    opacity: 0.5;
    cursor: default;
  }
  .sel.empty .v {
    color: var(--faint);
  }
  .v {
    flex: 1;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .mono {
    font-family: var(--mono, ui-monospace, monospace);
  }
  .sel.pill {
    width: auto;
    height: 24px;
    padding: 0 10px;
    border: 0;
    border-radius: 6px;
    background: var(--accent-soft2, var(--accent-soft));
    color: var(--accent);
    font-size: 12px;
    font-weight: 600;
  }
  .sel.pill:hover:not(:disabled) {
    filter: brightness(1.12);
  }

  .selmenu {
    position: fixed;
    z-index: 1000;
    overflow-y: auto;
    padding: 4px;
    border: 1px solid var(--line5);
    border-radius: 10px;
    background: var(--raised);
    box-shadow: 0 14px 34px rgba(0, 0, 0, 0.38);
    font-size: 13.5px;
  }
  .selmenu.sm {
    font-size: 12.5px;
  }
  .selmenu.mono {
    font-family: var(--mono, ui-monospace, monospace);
  }
  .opt {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 12px;
    min-height: 30px;
    padding: 0 10px;
    border-radius: 6px;
    color: var(--text);
    white-space: nowrap;
    cursor: pointer;
  }
  .opt.active {
    background: var(--accent-soft2, rgba(127, 127, 127, 0.16));
  }
  .opt.on {
    color: var(--accent);
    font-weight: 600;
  }
  .opt.dis {
    opacity: 0.4;
    cursor: default;
  }
  .opt :global(svg) {
    flex: none;
  }
</style>
