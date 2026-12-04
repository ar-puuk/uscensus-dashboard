<script lang="ts" module>
  export type Basemap = 'auto' | 'dark' | 'light' | 'streets' | 'none'
  export const BASEMAPS: { id: Basemap; label: string }[] = [
    { id: 'auto', label: 'Match theme' },
    { id: 'dark', label: 'Dark' },
    { id: 'light', label: 'Light' },
    { id: 'streets', label: 'Streets' },
    { id: 'none', label: 'None' },
  ]
  export const RAMP = {
    dark: ['#13243a', '#173a5e', '#1d5689', '#2f7bbf', '#6aa9e0', '#bcdcf7'],
    light: ['#e6f0fa', '#bcd7f1', '#8ab9e6', '#4f93d2', '#2367a8', '#0f3f73'],
  }
</script>

<script lang="ts">
  import { Map as MlMap, ScaleControl, setWorkerUrl, type ExpressionSpecification, type GeoJSONSource, type StyleSpecification } from 'maplibre-gl'
  import mapWorkerUrl from 'maplibre-gl/dist/maplibre-gl-worker.mjs?worker&url'
  import { onDestroy, onMount } from 'svelte'
  import Icon from './Icon.svelte'

  interface Props {
    data: GeoJSON.FeatureCollection | null
    theme: 'dark' | 'light'
    /** Value per zone id; null shows plain zone outlines. */
    values?: Map<number, number> | null
    /** Class thresholds (n-1 values for n colors). */
    breaks?: number[]
    selected?: number | null
    onhover?: (id: number | null, point: { x: number; y: number } | null) => void
    onselect?: (id: number | null) => void
    /** Change to refit the map to the zones. */
    fitKey?: unknown
    basemap?: Basemap
    /** Zones to outline in red (overlaps, repaired, zones without blocks). */
    highlight?: number[] | null
    /** Block internal points (property outside: true for blocks in no zone). */
    blocks?: GeoJSON.FeatureCollection | null
    /** Block-group outlines. */
    blockGroups?: GeoJSON.FeatureCollection | null
    /** Show only the blocks outside every zone. */
    outsideOnly?: boolean
  }
  let {
    data,
    theme,
    values = null,
    breaks = [],
    selected = null,
    onhover,
    onselect,
    fitKey,
    basemap = 'auto',
    highlight = null,
    blocks = null,
    blockGroups = null,
    outsideOnly = false,
  }: Props = $props()

  const OFM = 'https://tiles.openfreemap.org/styles/'
  function styleFor(b: Basemap, t: 'dark' | 'light'): string | StyleSpecification {
    const pick = b === 'auto' ? (t === 'dark' ? 'dark' : 'light') : b
    if (pick === 'none')
      return { version: 8, sources: {}, layers: [{ id: 'bg', type: 'background', paint: { 'background-color': t === 'dark' ? '#0d1014' : '#f4f5f7' } }] }
    return OFM + { dark: 'dark', light: 'positron', streets: 'liberty' }[pick]
  }
  const styleKey = $derived(`${basemap}|${basemap === 'auto' || basemap === 'none' ? theme : ''}`)
  let el: HTMLDivElement
  let map: MlMap | null = null
  let ready = $state(false)
  let hovered: number | null = null
  let shownStyle: string | null = null
  let failed = $state(false)

  const colors = $derived(RAMP[theme])
  // Neutral zone outlines and fill, as on the design boards; the data ramp takes over once values are shown.
  const lineColor = $derived(theme === 'dark' ? '#7C8798' : '#7F8A9A')
  // Outlines thicken as you zoom in; the fill thins so streets and places stay readable underneath.
  const LINE_W = ['interpolate', ['linear'], ['zoom'], 8, 0.6, 10, 0.9, 13, 1.4, 16, 2] as unknown as ExpressionSpecification
  const FILL_OPACITY = ['interpolate', ['linear'], ['zoom'], 8, 0.72, 12, 0.55, 15, 0.4] as unknown as ExpressionSpecification
  /** First label layer of the basemap: zones go underneath it so place names stay on top. */
  const labelLayer = () => map?.getStyle().layers.find((l) => l.type === 'symbol')?.id

  function bbox(fc: GeoJSON.FeatureCollection): [number, number, number, number] | null {
    let b: [number, number, number, number] | null = null
    const walk = (c: unknown): void => {
      if (Array.isArray(c) && typeof c[0] === 'number') {
        const [x, y] = c as number[]
        b = b ? [Math.min(b[0], x), Math.min(b[1], y), Math.max(b[2], x), Math.max(b[3], y)] : [x, y, x, y]
      } else if (Array.isArray(c)) c.forEach(walk)
    }
    for (const f of fc.features) if (f.geometry && 'coordinates' in f.geometry) walk(f.geometry.coordinates)
    return b
  }

  function fillColor(): ExpressionSpecification {
    let step: unknown = colors[0]
    if (breaks.length) {
      const st: unknown[] = ['step', ['to-number', ['feature-state', 'v'], 0], colors[0]]
      breaks.forEach((b, i) => st.push(b, colors[Math.min(i + 1, colors.length - 1)]))
      step = st
    }
    const base = theme === 'dark' ? '#1A202A' : '#E4E9F0'
    const hover = theme === 'dark' ? '#3A2A1E' : '#F6DCC6'
    return [
      'case',
      ['==', ['feature-state', 'v'], null],
      ['case', ['boolean', ['feature-state', 'hover'], false], hover, base],
      step,
    ] as unknown as ExpressionSpecification
  }

  function addLayers() {
    if (!map || !data) return
    if (!map.getSource('zones')) map.addSource('zones', { type: 'geojson', data })
    if (!map.getLayer('zones-fill')) {
      const before = labelLayer()
      map.addLayer({ id: 'zones-fill', type: 'fill', source: 'zones', paint: { 'fill-color': fillColor(), 'fill-opacity': values ? 0.88 : FILL_OPACITY } }, before)
      map.addLayer(
        {
          id: 'zones-line',
          type: 'line',
          source: 'zones',
          layout: { 'line-join': 'round' },
          paint: { 'line-color': values ? (theme === 'dark' ? 'rgba(11,13,16,0.55)' : 'rgba(255,255,255,0.8)') : lineColor, 'line-width': values ? 0.5 : LINE_W },
        },
        before,
      )
      map.addLayer({
        id: 'zones-hover',
        type: 'line',
        source: 'zones',
        paint: {
          'line-color': '#FF9A4D',
          'line-width': ['case', ['boolean', ['feature-state', 'sel'], false], 2.5, ['boolean', ['feature-state', 'hover'], false], 2, 0],
        },
      })
    }
    applyValues()
    applySelected(null)
    syncOverlays()
    lastHl = []
    applyHighlight()
  }

  const EMPTY: GeoJSON.FeatureCollection = { type: 'FeatureCollection', features: [] }
  function syncOverlays() {
    if (!map || !map.getLayer('zones-line')) return
    const bgSrc = map.getSource('bgs') as GeoJSONSource | undefined
    if (bgSrc) bgSrc.setData(blockGroups ?? EMPTY)
    else {
      map.addSource('bgs', { type: 'geojson', data: blockGroups ?? EMPTY })
      map.addLayer(
        { id: 'bgs-line', type: 'line', source: 'bgs', paint: { 'line-color': theme === 'dark' ? '#6aa9e0' : '#2367a8', 'line-width': 0.7, 'line-opacity': 0.75, 'line-dasharray': [2, 1.5] } },
        'zones-hover',
      )
    }
    const blSrc = map.getSource('blocks') as GeoJSONSource | undefined
    if (blSrc) blSrc.setData(blocks ?? EMPTY)
    else {
      map.addSource('blocks', { type: 'geojson', data: blocks ?? EMPTY })
      map.addLayer(
        {
          id: 'blocks-pt',
          type: 'circle',
          source: 'blocks',
          paint: {
            'circle-radius': ['interpolate', ['linear'], ['zoom'], 8, ['case', ['get', 'outside'], 2.2, 1], 14, ['case', ['get', 'outside'], 4.5, 3]],
            'circle-color': ['case', ['get', 'outside'], '#ff5f56', theme === 'dark' ? '#a9c7e8' : '#2367a8'],
            'circle-opacity': ['case', ['get', 'outside'], 0.95, 0.6],
          },
        },
        'zones-hover',
      )
    }
    map.setFilter('blocks-pt', outsideOnly ? ['==', ['get', 'outside'], true] : null)
  }

  let lastHl: number[] = []
  function applyHighlight() {
    if (!map || !map.getLayer('zones-fill')) return
    for (const id of lastHl) map.setFeatureState({ source: 'zones', id }, { hl: false })
    lastHl = highlight ?? []
    for (const id of lastHl) map.setFeatureState({ source: 'zones', id }, { hl: true })
    if (!map.getLayer('zones-hl')) {
      map.addLayer({ id: 'zones-hl', type: 'line', source: 'zones', paint: { 'line-color': '#ff5f56', 'line-width': ['case', ['boolean', ['feature-state', 'hl'], false], 2.5, 0] } })
    }
  }

  /** Fit to the highlighted zones. */
  export function fitIds(ids: number[]) {
    if (!map || !data || !ids.length) return
    const set = new Set(ids)
    const b = bbox({ type: 'FeatureCollection', features: data.features.filter((f) => set.has(Number(f.id))) })
    if (b) map.fitBounds(b, { padding: 100, maxZoom: 14, duration: 600 })
  }

  function applyValues() {
    if (!map || !map.getLayer('zones-fill') || !data) return
    for (const f of data.features) {
      const id = Number(f.id)
      map.setFeatureState({ source: 'zones', id }, { v: values ? (values.get(id) ?? 0) : null })
    }
    map.setPaintProperty('zones-fill', 'fill-color', fillColor())
    map.setPaintProperty('zones-fill', 'fill-opacity', values ? 0.88 : FILL_OPACITY)
    map.setPaintProperty('zones-line', 'line-color', values ? (theme === 'dark' ? 'rgba(11,13,16,0.55)' : 'rgba(255,255,255,0.8)') : lineColor)
    map.setPaintProperty('zones-line', 'line-width', values ? 0.5 : LINE_W)
  }

  let lastSel: number | null = null
  function applySelected(prev: number | null) {
    if (!map || !map.getLayer('zones-fill')) return
    if (prev != null) map.setFeatureState({ source: 'zones', id: prev }, { sel: false })
    if (selected != null) map.setFeatureState({ source: 'zones', id: selected }, { sel: true })
    lastSel = selected
  }

  export function fit(animate = true) {
    if (!map || !data) return
    const b = bbox(data)
    if (b) map.fitBounds(b, { padding: 48, duration: animate ? 600 : 0 })
  }
  export function zoomBy(d: number) {
    map?.easeTo({ zoom: map.getZoom() + d, duration: 250 })
  }
  export function flyTo(id: number) {
    if (!map || !data) return
    const f = data.features.find((x) => Number(x.id) === id)
    if (!f) return
    const b = bbox({ type: 'FeatureCollection', features: [f] })
    if (b) map.fitBounds(b, { padding: 120, maxZoom: 14, duration: 600 })
  }

  onMount(() => {
    setWorkerUrl(mapWorkerUrl)
    let m: MlMap
    try {
      m = new MlMap({
        container: el,
        style: styleFor(basemap, theme),
        bounds: data ? (bbox(data) ?? undefined) : [-125, 24, -66, 50],
        fitBoundsOptions: { padding: 48 },
        attributionControl: { compact: false },
        dragRotate: false,
        pitchWithRotate: false,
      })
    } catch {
      failed = true
      return
    }
    map = m
    shownStyle = styleKey
    m.addControl(new ScaleControl({ maxWidth: 110, unit: 'metric' }), 'bottom-left')
    m.touchZoomRotate.disableRotation()
    // Keep the canvas in step with its container (panels open and close around it).
    const ro = new ResizeObserver(() => m.resize())
    ro.observe(el)
    m.once('remove', () => ro.disconnect())
    let first = true
    m.on('style.load', () => {
      addLayers()
      ready = true
      if (first) {
        first = false
        m.resize()
        fit(false)
      }
    })
    m.on('mousemove', 'zones-fill', (e) => {
      const id = e.features?.[0]?.id
      if (id == null) return
      if (hovered !== null && hovered !== id) map!.setFeatureState({ source: 'zones', id: hovered }, { hover: false })
      hovered = Number(id)
      map!.setFeatureState({ source: 'zones', id: hovered }, { hover: true })
      map!.getCanvas().style.cursor = 'pointer'
      onhover?.(hovered, { x: e.point.x, y: e.point.y })
    })
    m.on('mouseleave', 'zones-fill', () => {
      if (hovered !== null) map!.setFeatureState({ source: 'zones', id: hovered }, { hover: false })
      hovered = null
      map!.getCanvas().style.cursor = ''
      onhover?.(null, null)
    })
    m.on('click', (e) => {
      const f = map!.queryRenderedFeatures(e.point, { layers: ['zones-fill'] })[0]
      onselect?.(f?.id != null ? Number(f.id) : null)
    })
  })

  onDestroy(() => map?.remove())

  // Data changed: replace the source.
  $effect(() => {
    const d = data
    if (!map || !ready || !d) return
    const src = map.getSource('zones') as GeoJSONSource | undefined
    if (src) {
      src.setData(d)
      applyValues()
    } else addLayers()
  })

  // Values, classes or theme colors changed.
  $effect(() => {
    void values
    void breaks
    void colors
    if (map && ready) applyValues()
  })

  $effect(() => {
    void selected
    if (map && ready) applySelected(lastSel)
  })

  $effect(() => {
    const k = styleKey
    if (map && k !== shownStyle) {
      shownStyle = k
      ready = false
      map.setStyle(styleFor(basemap, theme))
    }
  })

  $effect(() => {
    void blocks
    void blockGroups
    void outsideOnly
    if (map && ready) syncOverlays()
  })

  $effect(() => {
    void highlight
    if (map && ready) applyHighlight()
  })

  $effect(() => {
    void fitKey
    if (map && ready) fit(false)
  })
</script>

<div class="map" bind:this={el}>
  {#if failed}
    <div class="fail"><Icon name="alert" />The map could not start (WebGL is unavailable in this browser).</div>
  {/if}
</div>

<style>
  .map {
    position: absolute;
    inset: 0;
    background: var(--canvas);
  }
  .map :global(.maplibregl-ctrl-bottom-left) {
    margin: 0 0 40px 6px;
  }
  .map :global(.maplibregl-ctrl-scale) {
    background: var(--overlay);
    color: var(--muted);
    border-color: var(--muted2);
    font-family: var(--mono);
    font-size: 10.5px;
  }
  .fail {
    position: absolute;
    inset: 0;
    display: flex;
    gap: 8px;
    align-items: center;
    justify-content: center;
    color: var(--muted);
  }
</style>
