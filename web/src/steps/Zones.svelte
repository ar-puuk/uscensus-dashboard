<script lang="ts">
  import Icon from '../components/Icon.svelte'
  import MapView from '../components/MapView.svelte'
  import MapControls from '../components/MapControls.svelte'
  import MapLayers, { type Layer } from '../components/MapLayers.svelte'
  import { app, fmtNum } from '../lib/state.svelte'

  let mapRef: ReturnType<typeof MapView> | undefined = $state()
  let hover = $state<{ id: number; x: number; y: number } | null>(null)
  let replaceInput: HTMLInputElement
  let layer = $state<Layer>('zones')
  let layerBusy = $state(false)
  let blocksGj = $state.raw<GeoJSON.FeatureCollection | null>(null)
  let bgsGj = $state.raw<GeoJSON.FeatureCollection | null>(null)
  let layerToken = -1

  async function setLayer(l: Layer) {
    layer = l
    if (layerToken !== app.zonesToken) {
      blocksGj = null
      bgsGj = null
      layerToken = app.zonesToken
    }
    if (l === 'zones' || (l === 'blocks' && blocksGj) || (l === 'bgs' && bgsGj)) return
    layerBusy = true
    try {
      if (l === 'blocks') blocksGj = await app.blocksGeoJson()
      else bgsGj = await app.blockGroupsGeoJson()
    } catch (e) {
      app.toast('bad', `Could not load the ${l === 'blocks' ? 'block' : 'block-group'} layer: ${(e as Error).message}`)
      layer = 'zones'
    } finally {
      layerBusy = false
    }
  }

  function view(ids: number[], label: string) {
    app.highlight = { ids, label }
    mapRef?.fitIds(ids)
  }

  const overlapKm2 = $derived(app.overlaps.reduce((a, o) => a + o.km2, 0))
  const overlapIds = $derived([...new Set(app.overlaps.flatMap((o) => [o.a, o.b]))])
  const stat = $derived(hover ? app.zoneStats.get(hover.id) : undefined)

  const z = $derived(app.zones!)
  const feature = $derived(hover ? app.zonesGj?.features.find((f) => Number(f.id) === hover!.id) : null)
  const idInfo = $derived(z.fields.find((f) => f.name === app.idField))
  const totalKm2 = $derived([...app.zoneArea.values()].reduce((a, b) => a + b, 0))
  const typeLabel = (t: string) => (/INT/.test(t) ? 'integer' : /DOUBLE|FLOAT|DECIMAL/.test(t) ? 'number' : /VARCHAR/.test(t) ? 'text' : t.toLowerCase())
</script>

<div class="wrap">
  <main>
    <MapView
      bind:this={mapRef}
      data={app.zonesGj}
      theme={app.theme}
      fitKey={app.zonesToken}
      basemap={app.basemap}
      highlight={app.highlight?.ids ?? null}
      blocks={layer === 'blocks' ? blocksGj : null}
      blockGroups={layer === 'bgs' ? bgsGj : null}
      onhover={(id, p) => (hover = id != null && p ? { id, ...p } : null)}
    />
    <MapLayers {layer} onlayer={setLayer} busy={layerBusy} basemap={app.basemap} onbasemap={(b) => (app.basemap = b)} />
    <MapControls onzoom={(d) => mapRef?.zoomBy(d)} onfit={() => mapRef?.fit()} />
    {#if app.highlight}
      <div class="hlbar card">
        <span class="dot"></span>{app.highlight.label}
        <button class="btn sm ghost" type="button" onclick={() => (app.highlight = null)}>Clear</button>
      </div>
    {/if}
    {#if layer !== 'zones'}
      <div class="legend card">
        {#if layer === 'blocks'}
          <span><i class="pt in"></i>Block internal point in a zone</span>
          <span><i class="pt out"></i>Outside every zone</span>
        {:else}
          <span><i class="ln"></i>2020 block group</span>
        {/if}
      </div>
    {/if}
    {#if hover && feature}
      <div class="card hovercard" style:left="{hover.x + 16}px" style:top="{hover.y + 16}px">
        <div class="hc-h"><span>Zone {feature.properties?.zone_id}</span><span class="mono">{app.idField}</span></div>
        <dl>
          <dt>Area</dt>
          <dd class="num">{fmtNum(app.zoneArea.get(hover.id), 2)} km²</dd>
          {#if stat}
            <dt>County</dt>
            <dd>{stat.county}</dd>
            <dt>Blocks touched</dt>
            <dd class="num">{fmtNum(stat.blocks)} · {stat.bgs} BG{stat.bgs === 1 ? '' : 's'}</dd>
            <dt>2020 population</dt>
            <dd class="num">{fmtNum(stat.pop)}</dd>
          {:else if app.geo}
            <dt>Blocks touched</dt>
            <dd class="num warnv">none</dd>
          {/if}
          {#each Object.entries(feature.properties ?? {}).filter(([k]) => k !== 'zone_id' && k !== '_zid') as [k, v]}
            <dt>{k}</dt>
            <dd class="num">{v ?? '–'}</dd>
          {/each}
        </dl>
      </div>
    {/if}
    <div class="foot mono">{z.crs.code ?? z.crs.label} · shown in Web Mercator</div>
  </main>

  <aside>
    <div class="body scroll">
      <div class="sec">
        <h2>Zone layer</h2>
        <p class="lead">Read, validated and indexed in {(z.ms / 1000).toFixed(1)} s.</p>
      </div>
      <div class="filecard card">
        <span class="fi"><Icon name="file" size={18} /></span>
        <span class="fm">
          <span class="mono name">{z.fileName}</span>
          <span class="parts mono">{#each z.parts.slice(0, 6) as p}<span>.{p.split('.').pop()}</span>{/each}</span>
        </span>
        <button class="btn sm" type="button" onclick={() => replaceInput.click()} disabled={app.zonesBusy}>{app.zonesBusy ? 'Reading…' : 'Replace'}</button>
        <input bind:this={replaceInput} type="file" multiple hidden onchange={(e) => app.loadZones([...(e.currentTarget.files ?? [])])} />
      </div>
      {#if app.zonesError}<div class="alert bad"><Icon name="alert" />{app.zonesError}</div>{/if}

      <section>
        <h3 class="eyebrow">Checks</h3>
        <ul class="checks">
          <li><span class="ok"><Icon name="check" size={15} /></span><span class="f">Polygons read</span><span class="mono v">{fmtNum(z.count)}</span></li>
          <li>
            <span class={z.crs.label.includes('assumed') ? 'warn' : 'ok'}><Icon name={z.crs.label.includes('assumed') ? 'alert' : 'check'} size={15} /></span>
            <span class="f">Coordinate system<small>{z.crs.label}</small></span>
            <span class="mono v">{z.crs.code ?? 'custom'}</span>
          </li>
          <li>
            <span class={app.idUnique ? 'ok' : 'warn'}><Icon name={app.idUnique ? 'check' : 'alert'} size={15} /></span>
            <span class="f">{app.idUnique ? 'Zone IDs unique' : 'Zone IDs repeat'}{#if !app.idUnique}<small>Pick a field with one value per zone.</small>{/if}</span>
            <span class="mono v">{app.idField}</span>
          </li>
          {#if z.repaired}
            <li>
              <span class="warn"><Icon name="alert" size={15} /></span>
              <span class="f">{z.repaired} invalid {z.repaired === 1 ? 'geometry' : 'geometries'} repaired<small>ST_MakeValid; check the shapes look right</small></span>
              <button class="btn sm ghost" type="button" onclick={() => view(app.repairedIds, `${z.repaired} repaired zones`)}>View</button>
            </li>
          {/if}
          {#if app.overlaps.length}
            <li>
              <span class="warn"><Icon name="alert" size={15} /></span>
              <span class="f">{overlapIds.length} zones overlap<small>{fmtNum(overlapKm2, 3)} km² in {app.overlaps.length} {app.overlaps.length === 1 ? 'pair' : 'pairs'}; a block there counts toward one zone only</small></span>
              <button class="btn sm ghost" type="button" onclick={() => view(overlapIds, `${overlapIds.length} overlapping zones`)}>View</button>
            </li>
          {/if}
          {#if z.empty}
            <li><span class="warn"><Icon name="alert" size={15} /></span><span class="f">{z.empty} empty {z.empty === 1 ? 'geometry' : 'geometries'}<small>These zones will get zeros.</small></span></li>
          {/if}
          {#if z.nonPolygon}
            <li><span class="warn"><Icon name="alert" size={15} /></span><span class="f">{z.nonPolygon} features are not polygons<small>Points and lines cannot hold blocks.</small></span></li>
          {/if}
          <li><span class="ok"><Icon name="check" size={15} /></span><span class="f">Total area</span><span class="mono v">{fmtNum(totalKm2, 0)} km²</span></li>
          <li>
            {#if app.geo}
              <span class="ok"><Icon name="check" size={15} /></span>
              <span class="f">2020 blocks matched<small>{app.geo.counties.map((c) => c.name).join(', ')}</small></span>
              <span class="mono v">{fmtNum(app.geo.blocksInZones)} / {fmtNum(app.geo.blocks)}</span>
            {:else if app.geoError}
              <span class="warn"><Icon name="alert" size={15} /></span>
              <span class="f">Blocks not read yet<small>{app.geoError}</small></span>
              <button class="btn sm ghost" type="button" onclick={() => app.readGeography()}>Retry</button>
            {:else}
              <span class="spin"></span>
              <span class="f">Reading 2020 blocks<small>{app.geoStage || 'Starting'} · runs in the background</small></span>
            {/if}
          </li>
          {#if app.geo && app.zoneStats.size < z.count}
            {@const empty = (app.zonesGj?.features ?? []).map((f) => Number(f.id)).filter((id) => !app.zoneStats.has(id))}
            <li>
              <span class="warn"><Icon name="alert" size={15} /></span>
              <span class="f">{empty.length} zones hold no block point<small>Small zones get zeros for block-based values</small></span>
              <button class="btn sm ghost" type="button" onclick={() => view(empty, `${empty.length} zones without blocks`)}>View</button>
            </li>
          {/if}
        </ul>
      </section>

      <section>
        <h3 class="eyebrow">Fields</h3>
        <label class="fld">
          Zone ID
          <select class="select mono" value={app.idField} onchange={(e) => app.setIdField(e.currentTarget.value)}>
            {#each z.fields as f}
              <option value={f.name}>{f.name} · {typeLabel(f.type)}{f.unique ? ' · unique' : ''}</option>
            {/each}
          </select>
        </label>
        {#if idInfo && !idInfo.unique}
          <div class="alert warn"><Icon name="alert" />{idInfo.name} has repeated values. Zones with the same ID would be hard to tell apart in the output.</div>
        {/if}
        <label class="fld">
          Parent zone (optional, for MAZ → TAZ roll-up)
          <select class="select mono" bind:value={app.parentField}>
            <option value="">None</option>
            {#each z.fields.filter((f) => f.name !== app.idField) as f}
              <option value={f.name}>{f.name} · {typeLabel(f.type)}</option>
            {/each}
          </select>
          {#if app.parentField}<small class="hint">Kept in the output, and the bundle adds a table summed by {app.parentField}.</small>{/if}
        </label>
        {#if z.fields.length > 1}
          <div class="fld">
            Carry these fields into the output
            <div class="keep">
              {#each z.fields.filter((f) => f.name !== app.idField) as f}
                <label class="kf">
                  <input class="check" type="checkbox" value={f.name} bind:group={app.keepFields} />
                  <span class="mono">{f.name}</span>
                  <span class="t">{typeLabel(f.type)}</span>
                </label>
              {/each}
            </div>
          </div>
        {/if}
      </section>
    </div>
    <div class="footer">
      <button class="btn ghost" type="button" onclick={() => (app.step = 'start')}>Back</button>
      <button class="btn primary" type="button" onclick={() => app.go('sources')}>Year & sources<Icon name="arrow" size={15} /></button>
    </div>
  </aside>
</div>

<style>
  .wrap {
    flex: 1;
    display: flex;
    min-width: 0;
    min-height: 0;
  }
  @media (max-width: 960px) {
    .wrap {
      flex-wrap: wrap;
      overflow: auto;
    }
  }
  main {
    flex: 999 1 560px;
    min-width: 0;
    min-height: 480px;
    position: relative;
    overflow: hidden;
  }
  .hovercard {
    position: absolute;
    z-index: 3;
    width: 240px;
    padding: 12px 14px;
    background: var(--overlay);
    border-color: var(--line3);
    box-shadow: var(--shadow);
    pointer-events: none;
    backdrop-filter: blur(6px);
  }
  .hc-h {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    margin-bottom: 8px;
    font-size: 13px;
    font-weight: 600;
  }
  .hc-h .mono {
    font-size: 11px;
    color: var(--faint);
    font-weight: 400;
  }
  dl {
    margin: 0;
    display: grid;
    grid-template-columns: auto 1fr;
    gap: 4px 12px;
    font-size: 12px;
  }
  dt {
    color: var(--muted2);
  }
  dd {
    margin: 0;
    text-align: right;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .hlbar {
    position: absolute;
    top: 14px;
    left: 50%;
    transform: translateX(-50%);
    z-index: 4;
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 4px 4px 4px 12px;
    font-size: 12.5px;
    background: var(--overlay);
    backdrop-filter: blur(6px);
  }
  .hlbar .dot {
    width: 10px;
    height: 10px;
    border: 2px solid #ff5f56;
    border-radius: 3px;
  }
  .legend {
    position: absolute;
    right: 14px;
    bottom: 34px;
    z-index: 3;
    display: flex;
    flex-direction: column;
    gap: 6px;
    padding: 8px 12px;
    font-size: 12px;
    color: var(--muted);
    background: var(--overlay);
  }
  .legend span {
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .pt {
    width: 8px;
    height: 8px;
    border-radius: 50%;
  }
  .pt.in {
    background: #a9c7e8;
  }
  .pt.out {
    background: #ff5f56;
  }
  .ln {
    width: 16px;
    border-top: 1.5px dashed #6aa9e0;
  }
  .warnv {
    color: var(--warn);
  }
  .hint {
    color: var(--faint);
    font-size: 12px;
  }
  .spin {
    width: 14px;
    height: 14px;
    margin-top: 2px;
    flex: none;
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
  .checks li .btn {
    margin-top: -3px;
  }
  .foot {
    position: absolute;
    left: 16px;
    bottom: 14px;
    font-size: 11px;
    color: var(--muted2);
    background: var(--overlay);
    padding: 3px 8px;
    border-radius: 6px;
  }
  aside {
    flex: 1 1 360px;
    max-width: 420px;
    display: flex;
    flex-direction: column;
    border-left: 1px solid var(--line);
    background: var(--panel);
    min-height: 0;
  }
  .body {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 22px;
    padding: 20px 22px;
    min-height: 0;
  }
  .sec {
    display: flex;
    flex-direction: column;
    gap: 4px;
  }
  h2 {
    margin: 0;
    font-size: 15px;
    font-weight: 600;
  }
  .lead {
    margin: 0;
    font-size: 13px;
    color: var(--muted2);
  }
  .filecard {
    display: flex;
    gap: 12px;
    align-items: center;
    padding: 12px;
  }
  .fi {
    width: 38px;
    height: 38px;
    border-radius: 10px;
    display: grid;
    place-items: center;
    background: var(--accent-soft);
    color: var(--accent);
    flex: none;
  }
  .fm {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 4px;
    min-width: 0;
  }
  .name {
    font-size: 13px;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .parts {
    display: flex;
    flex-wrap: wrap;
    gap: 5px;
    font-size: 10.5px;
    color: var(--ok-text);
  }
  .parts span {
    padding: 1px 5px;
    border-radius: 4px;
    background: var(--ok-bg);
  }
  section {
    display: flex;
    flex-direction: column;
    gap: 12px;
  }
  .checks {
    list-style: none;
    margin: 0;
    padding: 0;
    display: flex;
    flex-direction: column;
    gap: 10px;
    font-size: 13px;
  }
  .checks li {
    display: flex;
    gap: 10px;
    align-items: flex-start;
  }
  .ok {
    color: var(--ok);
    margin-top: 1px;
  }
  .warn {
    color: var(--warn);
    margin-top: 1px;
  }
  .f {
    flex: 1;
    display: flex;
    flex-direction: column;
    gap: 2px;
  }
  .f small {
    font-size: 12px;
    color: var(--muted2);
  }
  .v {
    color: var(--muted);
  }
  .fld {
    display: flex;
    flex-direction: column;
    gap: 6px;
    font-size: 12.5px;
    color: var(--muted);
  }
  .keep {
    display: flex;
    flex-direction: column;
    border: 1px solid var(--line);
    border-radius: 10px;
    max-height: 220px;
    overflow: auto;
  }
  .kf {
    display: flex;
    align-items: center;
    gap: 10px;
    padding: 8px 12px;
    border-bottom: 1px solid var(--line);
    color: var(--text);
    font-size: 12.5px;
    cursor: pointer;
  }
  .kf:last-child {
    border-bottom: 0;
  }
  .kf .mono {
    flex: 1;
  }
  .kf .t {
    color: var(--faint);
    font-size: 11.5px;
  }
  .footer {
    display: flex;
    justify-content: space-between;
    gap: 10px;
    padding: 14px 22px;
    border-top: 1px solid var(--line);
  }
</style>
