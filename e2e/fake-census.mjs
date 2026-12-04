// Answers api.census.gov data calls (ACS, Decennial 2020 DHC and 2010 SF1, Population Estimates) with synthetic,
// internally consistent numbers, so the app's real code paths run without a Census key. Metadata calls pass through.
//   const census = await fakeCensus(page); ... census.setBlocks(['49035...', ...]); census.setBgs([...]) (optional)
export async function fakeCensus(page) {
  // Every block group / block gets values derived from its id so they differ; MOE = 30% of the estimate.
  const hash = (s) => [...s].reduce((a, c) => (a * 31 + c.charCodeAt(0)) % 9973, 7)
  let bgs = []
  let blocks = []
  await page.route(/api\.census\.gov\/data\/.*(acs5|dec\/dhc|dec\/sf1|pep\/charv|pep\/population)\?/, async (route) => {
    const u = new URL(route.request().url())
    const vars = u.searchParams.get('get').split(',')
    const forGeo = u.searchParams.get('for') ?? ''
    const ins = u.searchParams.getAll('in')
    const state = ins.find((x) => x.startsWith('state:'))?.slice(6)
    const county = ins.find((x) => x.startsWith('county:'))?.slice(7)
    let body
    if (u.pathname.includes('pep/population')) {
      // Vintage 2019: DATE_CODE 1 is the April 2010 census, 3 + k is July 2010 + k; 10% growth by 2019.
      const counties = [...new Set(blocks.map((b) => b.slice(2, 5)))]
      body = [[...vars, 'state', 'county'], ...counties.flatMap((c) => Array.from({ length: 12 }, (_, i) => i + 1).map((code) =>
        vars.map((v) => (v === 'POP' ? String(code === 1 ? 1000 : 1000 + Math.max(0, code - 3) * 10 + (code >= 3 ? 10 : 0)) : String(code))).concat([state, c])))]
    } else if (u.pathname.includes('pep/charv')) {
      const counties = [...new Set(blocks.map((b) => b.slice(2, 5)))]
      body = [[...vars, 'state', 'county'], ...counties.flatMap((c) => [
        vars.map((v) => (v === 'POP' ? '1000' : v === 'YEAR' ? '2020' : '4')).concat([state, c]),
        vars.map((v) => (v === 'POP' ? '1100' : v === 'YEAR' ? '2024' : '7')).concat([state, c]),
        vars.map((v) => (v === 'POP' ? '600' : v === 'YEAR' ? '2024' : '7')).concat([state, c]), // a breakdown row, ignored
      ])]
    } else if (forGeo.startsWith('block group') || forGeo.startsWith('tract') || forGeo.startsWith('county')) {
      const tract = forGeo.startsWith('tract')
      const cty = forGeo.startsWith('county')
      const want = cty ? forGeo.slice(7) : county
      const mine = cty
        ? [...new Set(bgs.map((g) => g.slice(0, 5)))].filter((g) => g.startsWith(state) && (want === '*' || g.slice(2) === want))
        : tract ? [...new Set(bgs.map((g) => g.slice(0, 11)))].filter((g) => g.startsWith(state + county)) : bgs.filter((g) => g.startsWith(state + county))
      // Lines are made so that _001 is the sum of _002.._0nn for each table; MOE lines are 30% of the estimate.
      body = [[...vars, 'state', 'county', ...(cty ? [] : ['tract']), ...(tract || cty ? [] : ['block group'])], ...mine.map((g) => {
        const h = hash(g)
        return vars.map((v) => {
          const line = Number(v.match(/_(\d{3})[EM]$/)?.[1] ?? 1)
          const est = line === 1 ? 0 : ((h + line * 13) % 40) + 1
          const tableSum = (n) => Array.from({ length: n - 1 }, (_, i) => ((h + (i + 2) * 13) % 40) + 1).reduce((a, b) => a + b, 0)
          const width = { B19001: 17, B08201: 6, B08202: 5, B03002: 21, C17002: 8, C16002: 14, B15002: 35, B23025: 7, B01001: 49 }[v.split('_')[0]] ?? 10
          let e = line === 1 ? tableSum(width) : est
          const leaf = (n) => ((h + n * 13) % 40) + 1
          // Population in occupied units is 90% of total population (the rest is group quarters).
          if (v.startsWith('B01003_') || v.startsWith('B25008_')) e = Math.round(tableSum(10) * (v.startsWith('B25008_') ? 0.9 : 1))
          // Tenure by household size: 001 = owner (002) + renter (010); 002 and 010 sum their sizes.
          if (v.startsWith('B25009_')) {
            const own = [3, 4, 5, 6, 7, 8, 9].reduce((a, n) => a + leaf(n), 0)
            const rent = [11, 12, 13, 14, 15, 16, 17].reduce((a, n) => a + leaf(n), 0)
            e = line === 1 ? own + rent : line === 2 ? own : line === 10 ? rent : leaf(line)
          }
          // B17001 (poverty status) is published by tract only: block-group values are empty, as on the real API.
          if (!tract && !cty && v.startsWith('B17001_')) return null
          // B16001 (language spoken at home, detailed) by county only; PCT12 (census sex by age) by tract and up.
          if (!cty && v.startsWith('B16001_')) return null
          return String(v.endsWith('M') ? Math.round(e * 0.3) : e)
        }).concat(cty ? [g.slice(0, 2), g.slice(2, 5)] : tract ? [g.slice(0, 2), g.slice(2, 5), g.slice(5, 11)] : [g.slice(0, 2), g.slice(2, 5), g.slice(5, 11), g.slice(11)])
      })]
    } else {
      const mine = blocks.filter((b) => b.startsWith(state + county))
      body = [[...vars, 'state', 'county', 'tract', 'block'], ...mine.map((b) => {
        const h = hash(b) % 5
        // H9: 002..008 sizes, 001 = sum; P1/P18/H1 simple.
        return vars.map((v) => {
          if (v.startsWith('PCT12_')) return null
          if (v === 'H9_001N') return String(7 * h)
          if (/^H9_00[2-8]N$/.test(v)) return String(h)
          if (v === 'P1_001N') return String(3 * h)
          if (v === 'P18_001N') return String(h % 2)
          if (v === 'P042001') return String(h % 2)
          if (v === 'H1_001N') return String(8 * h)
          // 2010 SF1: H13 household size, P1, P42 group quarters, H1 housing units.
          if (v === 'H013001') return String(7 * h)
          if (/^H01300[2-8]$/.test(v)) return String(h)
          if (v === 'P001001') return String(3 * h)
          if (v === 'P042001') return String(h % 2)
          if (v === 'H001001') return String(8 * h)
          return String(h)
        }).concat([b.slice(0, 2), b.slice(2, 5), b.slice(5, 11), b.slice(11)])
      })]
    }
    await route.fulfill({ status: 200, contentType: 'application/json', headers: { 'access-control-allow-origin': '*' }, body: JSON.stringify(body) })
  })
  return {
    setBlocks: (ids) => { blocks = ids; bgs = [...new Set(ids.map((b) => b.slice(0, 12)))] },
    // Block groups of another census's geography (ACS 2013–2019 is on 2010 block groups).
    setBgs: (ids) => { bgs = ids },
  }
}
