import json, re, sys, os
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
G = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(G, 'root', 'project')
os.makedirs(ROOT, exist_ok=True)
choro = json.load(open(os.path.join(G, 'choro.json')))
outl = json.load(open(os.path.join(G, 'outline.json')))

ICONS = {
 'check': '<path d="M20 6 9 17l-5-5"/>',
 'chev': '<path d="m9 18 6-6-6-6"/>',
 'chevd': '<path d="m6 9 6 6 6-6"/>',
 'upload': '<path d="M12 15V3"/><path d="m7 8 5-5 5 5"/><path d="M20 15v4a2 2 0 0 1-2 2H6a2 2 0 0 1-2-2v-4"/>',
 'download': '<path d="M12 3v12"/><path d="m7 10 5 5 5-5"/><path d="M20 15v4a2 2 0 0 1-2 2H6a2 2 0 0 1-2-2v-4"/>',
 'layers': '<path d="m12 2 10 5-10 5L2 7z"/><path d="m2 17 10 5 10-5"/><path d="m2 12 10 5 10-5"/>',
 'search': '<circle cx="11" cy="11" r="7"/><path d="m21 21-4.3-4.3"/>',
 'lock': '<rect x="4" y="11" width="16" height="10" rx="2"/><path d="M8 11V7a4 4 0 0 1 8 0v4"/>',
 'sun': '<circle cx="12" cy="12" r="4"/><path d="M12 2v2M12 20v2M4.9 4.9l1.4 1.4M17.7 17.7l1.4 1.4M2 12h2M20 12h2M4.9 19.1l1.4-1.4M17.7 6.3l1.4-1.4"/>',
 'info': '<circle cx="12" cy="12" r="9"/><path d="M12 16v-4M12 8h.01"/>',
 'alert': '<path d="M10.3 3.9 1.8 18a2 2 0 0 0 1.7 3h17a2 2 0 0 0 1.7-3L13.7 3.9a2 2 0 0 0-3.4 0z"/><path d="M12 9v4M12 17h.01"/>',
 'file': '<path d="M14 3H6a2 2 0 0 0-2 2v14a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V9z"/><path d="M14 3v6h6"/>',
 'plus': '<path d="M12 5v14M5 12h14"/>',
 'minus': '<path d="M5 12h14"/>',
 'fit': '<path d="M3 9V5a2 2 0 0 1 2-2h4M15 3h4a2 2 0 0 1 2 2v4M21 15v4a2 2 0 0 1-2 2h-4M9 21H5a2 2 0 0 1-2-2v-4"/>',
 'sliders': '<path d="M4 21v-7M4 10V3M12 21v-9M12 8V3M20 21v-5M20 12V3M1 14h6M9 8h6M17 16h6"/>',
 'table': '<rect x="3" y="4" width="18" height="16" rx="2"/><path d="M3 10h18M9 4v16"/>',
 'book': '<path d="M4 19.5A2.5 2.5 0 0 1 6.5 17H20V3H6.5A2.5 2.5 0 0 0 4 5.5z"/><path d="M4 19.5A2.5 2.5 0 0 0 6.5 22H20v-5"/>',
 'db': '<ellipse cx="12" cy="5" rx="8" ry="3"/><path d="M4 5v14c0 1.7 3.6 3 8 3s8-1.3 8-3V5"/><path d="M4 12c0 1.7 3.6 3 8 3s8-1.3 8-3"/>',
 'x': '<path d="M18 6 6 18M6 6l12 12"/>',
 'copy': '<rect x="9" y="9" width="12" height="12" rx="2"/><path d="M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1"/>',
 'grip': '<circle cx="9" cy="6" r="1"/><circle cx="15" cy="6" r="1"/><circle cx="9" cy="12" r="1"/><circle cx="15" cy="12" r="1"/><circle cx="9" cy="18" r="1"/><circle cx="15" cy="18" r="1"/>',
 'arrow': '<path d="M5 12h14M13 5l7 7-7 7"/>',
 'pin': '<path d="M12 22s7-6.2 7-12a7 7 0 0 0-14 0c0 5.8 7 12 7 12z"/><circle cx="12" cy="10" r="2.5"/>',
 'refresh': '<path d="M21 12a9 9 0 1 1-2.6-6.4L21 8"/><path d="M21 3v5h-5"/>',
 'eye': '<path d="M2 12s3.6-7 10-7 10 7 10 7-3.6 7-10 7S2 12 2 12z"/><circle cx="12" cy="12" r="3"/>',
 'moon': '<path d="M21 12.8A9 9 0 1 1 11.2 3a7 7 0 0 0 9.8 9.8z"/>',
 'key': '<circle cx="7.5" cy="15.5" r="4.5"/><path d="m10.7 12.3 9.8-9.8M17 6l3 3M14.5 8.5l2 2"/>',
 'ext': '<path d="M14 3h7v7"/><path d="M10 14 21 3"/><path d="M19 14v5a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V7a2 2 0 0 1 2-2h5"/>',
 'cmd': '<path d="M9 6a3 3 0 1 0-3 3h12a3 3 0 1 0-3-3v12a3 3 0 1 0 3-3H6a3 3 0 1 0 3 3z"/>',
}
def icon(m):
    name, size = m.group(1), m.group(2) or '16'
    return (f'<svg width="{size}" height="{size}" viewBox="0 0 24 24" fill="none" stroke="currentColor" '
            f'stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true" style="flex: none">{ICONS[name]}</svg>')

LOGO = ('<svg width="22" height="22" viewBox="0 0 22 22" aria-hidden="true" style="flex: none">'
        '<path d="M2 2h8l-1 8H2z" fill="#FF9A4D"/><path d="M12 2h8v6l-9 3z" fill="#FF9A4D" opacity=".55"/>'
        '<path d="M2 12h7l2 8H2z" fill="#FF9A4D" opacity=".35"/><path d="M11.5 12.5 20 10v10h-6.5z" fill="#FF9A4D" opacity=".8"/></svg>')

def header(file_badge=True):
    fb = ('<span style="display: inline-flex; align-items: center; gap: 6px; height: 26px; padding: 0 10px; border: 1px solid #252A33; border-radius: 6px; font-family: \'Geist Mono\', ui-monospace, monospace; font-size: 12px; color: #A3AAB6">%%i:file:13%%taz_2024.zip</span>' if file_badge else '')
    return f'''<header style="min-height: 56px; display: flex; align-items: center; flex-wrap: wrap; gap: 14px; padding: 10px 16px 10px 20px; border-bottom: 1px solid #1E232B; background: #0B0D10">
<a href="Main.dc.html" style="display: flex; align-items: center; gap: 10px; text-decoration: none; color: #ECEEF1">{LOGO}<span style="font-weight: 600; font-size: 14px; letter-spacing: -0.01em">Zone Data Studio</span></a>
<span style="width: 1px; height: 20px; background: #252A33"></span>
<nav aria-label="Breadcrumb" style="display: flex; align-items: center; gap: 8px; font-size: 13px; color: #8B93A0"><span>Projects</span>%%i:chev:14%%<span style="color: #ECEEF1">Regional TAZ update</span></nav>
{fb}
<div style="flex: 1"></div>
<span style="display: inline-flex; align-items: center; gap: 8px; height: 28px; padding: 0 10px; border-radius: 999px; background: #10201A; color: #7FE0B0; font-size: 12px"><span style="width: 7px; height: 7px; border-radius: 50%; background: #5BD49B"></span>Local engine ready<span style="font-family: 'Geist Mono', ui-monospace, monospace; color: #5E9C80">DuckDB-WASM · spatial</span></span>
<button type="button" style="display: inline-flex; align-items: center; gap: 8px; height: 32px; padding: 0 10px; border: 1px solid #252A33; border-radius: 8px; background: transparent; color: #A3AAB6; font: inherit; font-size: 13px; cursor: pointer">%%i:search:14%%Search<kbd style="font-family: 'Geist Mono', ui-monospace, monospace; font-size: 11px; color: #7D8592; border: 1px solid #2B313B; border-radius: 4px; padding: 1px 5px">Ctrl K</kbd></button>
<a href="#methods" style="display: inline-flex; align-items: center; gap: 6px; height: 32px; padding: 0 10px; color: #A3AAB6; font-size: 13px; text-decoration: none">%%i:book:14%%Methods</a>
<button type="button" aria-label="Switch to light theme" style="width: 32px; height: 32px; display: grid; place-items: center; border: 1px solid #252A33; border-radius: 8px; background: transparent; color: #A3AAB6; cursor: pointer">%%i:sun:15%%</button>
<button type="button" style="height: 32px; padding: 0 12px; border: 1px solid #333A45; border-radius: 8px; background: #181C22; color: #ECEEF1; font: inherit; font-size: 13px; font-weight: 500; cursor: pointer">Save recipe</button>
</header>'''

STEPS = [
 ('Zones', 'Upload TAZ / MAZ layer', '520 zones · EPSG:26912', 'Zones.dc.html'),
 ('Year &amp; sources', 'Vintage and allocation', 'ACS 2020–24 · LODES 2024', 'Sources.dc.html'),
 ('Variables', 'Pick from the catalog', f'{__import__("catalog").count()} selected', 'Variables.dc.html'),
 ('Review', 'Map, QA and control totals', '2 warnings', 'Review.dc.html'),
 ('Export', 'Any GIS format', 'GeoPackage', 'Export.dc.html'),
]
def rail(cur):
    items = []
    for i, (t, sub, done_sub, href) in enumerate(STEPS):
        n = i + 1
        if n < cur:
            badge = '<span style="width: 24px; height: 24px; border-radius: 50%; display: grid; place-items: center; background: #13261D; color: #5BD49B">%%i:check:13%%</span>'
            s, tc, bg = done_sub, '#ECEEF1', 'transparent'
        elif n == cur:
            badge = f'<span style="width: 24px; height: 24px; border-radius: 50%; display: grid; place-items: center; background: #FF9A4D; color: #1A0E04; font-size: 12px; font-weight: 600">{n}</span>'
            s, tc, bg = sub, '#ECEEF1', '#161A20'
        else:
            badge = f'<span style="width: 24px; height: 24px; border-radius: 50%; display: grid; place-items: center; border: 1px solid #2E343E; color: #8B93A0; font-size: 12px">{n}</span>'
            s, tc, bg = sub, '#A3AAB6', 'transparent'
        cur_attr = ' aria-current="step"' if n == cur else ''
        items.append(f'<li><a href="{href}"{cur_attr} style="display: flex; gap: 12px; align-items: flex-start; padding: 10px 10px; border-radius: 10px; background: {bg}; text-decoration: none">{badge}<span style="display: flex; flex-direction: column; gap: 2px; min-width: 0"><span style="font-size: 13.5px; font-weight: 500; color: {tc}">{t}</span><span style="font-size: 12px; color: #7D8592; font-family: \'Geist Mono\', ui-monospace, monospace">{s}</span></span></a></li>')
    return f'''<aside style="flex: 0 0 248px; display: flex; flex-direction: column; gap: 20px; padding: 18px 12px; border-right: 1px solid #1E232B; background: #0B0D10">
<div style="padding: 0 10px; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592">Workflow</div>
<ol style="list-style: none; margin: 0; padding: 0; display: flex; flex-direction: column; gap: 2px">{''.join(items)}</ol>
<div style="flex: 1"></div>
<div style="margin: 0 4px; padding: 14px; border: 1px solid #1E232B; border-radius: 12px; display: flex; flex-direction: column; gap: 10px">
<div style="display: flex; align-items: center; gap: 8px; color: #ECEEF1; font-size: 12.5px; font-weight: 500">%%i:lock:14%%Runs in your browser</div>
<p style="margin: 0; font-size: 12px; line-height: 1.5; color: #8B93A0">Zones never leave this device. Census, LEHD and NCES data are fetched live and joined here.</p>
<div style="display: flex; flex-direction: column; gap: 6px">
<div style="display: flex; justify-content: space-between; font-family: 'Geist Mono', ui-monospace, monospace; font-size: 11px; color: #7D8592"><span>Memory</span><span>412 MB / 4 GB</span></div>
<div style="height: 4px; border-radius: 4px; background: #1C2027"><div style="width: 10%; height: 4px; border-radius: 4px; background: #6AA9E0"></div></div>
</div>
</div>
</aside>'''

HELMET = '''<helmet>
<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Geist:wght@400;500;600;700&amp;family=Geist+Mono:wght@400;500&amp;display=swap">
<style>
body{margin:0;background:#0B0D10}
*{box-sizing:border-box}
a{color:#FFB37A}a:hover{color:#FFD0AC}
button:focus-visible,a:focus-visible,input:focus-visible,select:focus-visible{outline:2px solid #FF9A4D;outline-offset:2px}
</style>
</helmet>'''

def matrix():
    years = list(range(2010, 2025))
    R = range
    groups = [
      ('Core', [
        ('ACS 5-year', 'block group', set(years), 2024, True),
        ('Decennial 2020', 'block · DHC', {2020}, 2020, True),
        ('Decennial 2010', 'block · SF1', {2010}, None, False),
        ('Pop. Estimates', 'county control', set(years), 2024, True)]),
      ('Jobs &amp; commute', [
        ('LODES 8', '2020 blocks', set(R(2010, 2025)), 2024, True),
        ('LODES 7', '2010 blocks', set(R(2010, 2020)), None, False),
        ('Business Patterns', 'county · ZIP', set(R(2010, 2024)), 2023, True),
        ('CTPP', 'tract · own key', {2016, 2021}, None, False)]),
      ('Education', [
        ('NCES CCD', 'school', set(R(2010, 2024)), 2023, True),
        ('NCES PSS', 'school', {2011, 2013, 2015, 2017, 2019, 2021, 2023}, 2023, True),
        ('IPEDS', 'campus', set(R(2010, 2024)), 2023, True)]),
      ('Equity', [
        ('CDC SVI method', 'recomputed', set(years), 2024, True),
        ('CEJST 2.0', 'tract · archived', {2022, 2024}, None, False),
        ('EJScreen 2.3', 'block group · archived', set(R(2015, 2025)), None, False),
        ('USDOT ETC', 'tract · archived', {2023}, None, False)]),
    ]
    mono = "font-family: 'Geist Mono', ui-monospace, monospace"
    out = ['<div style="display: grid; grid-template-columns: 34px 136px repeat(15, minmax(0, 1fr)); gap: 4px; align-items: center; min-width: 660px">']
    out.append('<span></span><span></span>')
    for y in years:
        c = '#1A0E04' if y == 2024 else '#7D8592'
        bg = 'background: #FF9A4D; border-radius: 5px; font-weight: 600;' if y == 2024 else ''
        out.append(f'<span style="{mono}; font-size: 10.5px; text-align: center; padding: 3px 0; color: {c}; {bg}">{str(y)[2:]}</span>')
    for gname, rows in groups:
        out.append(f'<span style="grid-column: 1 / -1; padding: 10px 0 2px; font-size: 10.5px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592">{gname}</span>')
        for name, geo, avail, used, on in rows:
            if on:
                sw = f'<button type="button" role="switch" aria-checked="true" aria-label="Use {name}" style="width: 30px; height: 18px; padding: 2px; border: 0; border-radius: 999px; background: #FF9A4D; display: flex; justify-content: flex-end; cursor: pointer"><span style="width: 14px; height: 14px; border-radius: 50%; background: #1A0E04"></span></button>'
            else:
                sw = f'<button type="button" role="switch" aria-checked="false" aria-label="Use {name}" style="width: 30px; height: 18px; padding: 2px; border: 0; border-radius: 999px; background: #2E343E; display: flex; justify-content: flex-start; cursor: pointer"><span style="width: 14px; height: 14px; border-radius: 50%; background: #8B93A0"></span></button>'
            nc = '#ECEEF1' if on else '#8B93A0'
            out.append(sw)
            out.append(f'<span style="display: flex; flex-direction: column; gap: 1px"><span style="font-size: 12.5px; color: {nc}">{name}</span><span style="{mono}; font-size: 10.5px; color: #7D8592">{geo}</span></span>')
            for y in years:
                if on and y == used and y != 2024:
                    st = 'background: #2A1D12; box-shadow: inset 0 0 0 1.5px #FF9A4D'
                elif on and y == used:
                    st = 'background: #FF9A4D'
                elif y in avail:
                    st = 'background: #1D2633' if on else 'background: #151A21'
                else:
                    st = 'background: transparent; box-shadow: inset 0 0 0 1px #1C2027'
                out.append(f'<span style="height: 18px; border-radius: 5px; {st}"></span>')
    out.append('</div>')
    return ''.join(out)

LIGHT = {
 '#0B0D10': '#FFFFFF', '#0D1014': '#F4F5F7', '#0F1216': '#FFFFFF', '#12151A': '#FFFFFF', '#161A20': '#EEF0F3',
 '#181C22': '#EEF0F3', '#1C2027': '#E4E7EC', '#1E232B': '#E4E7EC', '#1A1E25': '#EDEFF2', '#1A1F27': '#DCE0E6',
 '#20252D': '#FFFFFF', '#252A33': '#DDE1E7', '#2B313B': '#D3D8DF', '#2E343E': '#C9CFD8', '#333A45': '#C2C8D1',
 '#3A424F': '#B7BEC9', '#46505F': '#AEB6C2', '#3A4452': '#C2C9D3', '#141922': '#E9EDF2', '#0E1824': '#D6E4F0',
 '#5A4636': '#D9B89A', '#7D8592': '#6B7280', '#8B93A0': '#5F6672', '#A3AAB6': '#4B5260', '#C9CED6': '#2E3440',
 '#ECEEF1': '#111418', '#FFB37A': '#B4530A', '#FFD0AC': '#8A3F06', '#FFC79B': '#9A4A0C', '#C99A72': '#9A5B25',
 '#17120D': '#FFF4EB', '#3A2A1C': '#F2CDAD', '#C4A3E0': '#7B4FB0', '#E8B07A': '#B4682A', '#15110D': '#FFF9F3', '#1E1610': '#FFEBDB', '#1A1510': '#FFF4EB', '#2A1D12': '#FFE6D2', '#1D2633': '#D3E0EF',
 '#151A21': '#ECEFF3', '#10201A': '#E6F6EE', '#7FE0B0': '#167A4A', '#5E9C80': '#3F7A60', '#5BD49B': '#1F9D61',
 '#13261D': '#DDF3E7', '#1B1709': '#FFF7E0', '#E9D7A1': '#6B5300', '#F2C14E': '#9A7000', '#2A2410': '#FFF1C7',
 '#12161C': '#EEF3F9', '#6AA9E0': '#2F72B5', '#0A0C0F': '#F6F7F9', '#A9C7E8': '#7FA6D1', '#8FB3D9': '#5E8CC2',
 '#13243a': '#e6f0fa', '#173a5e': '#bcd7f1', '#1d5689': '#8ab9e6', '#2f7bbf': '#4f93d2', '#6aa9e0': '#2367a8', '#bcdcf7': '#0f3f73',
 'rgba(11, 13, 16, 0.9)': 'rgba(255, 255, 255, 0.94)', 'rgba(11, 13, 16, 0.92)': 'rgba(255, 255, 255, 0.94)',
 'rgba(11, 13, 16, 0.96)': 'rgba(255, 255, 255, 0.97)', 'rgba(15, 18, 23, 0.92)': 'rgba(255, 255, 255, 0.94)',
 'rgba(0, 0, 0, 0.5)': 'rgba(16, 24, 40, 0.14)',
}
def to_light(src):
    keys = sorted(LIGHT, key=len, reverse=True)
    pat = re.compile('|'.join(re.escape(k) for k in keys))
    src = pat.sub(lambda m: LIGHT[m.group(0)], src)
    src = re.sub(r'href="(\w+)\.dc\.html"', r'href="\1-light.dc.html"', src)
    return src

def build(name, title, w, h, cur, file_badge=True):
    src = open(os.path.join(G, 'tpl', name), encoding='utf-8').read()
    if '%%MATRIX%%' in src: src = src.replace('%%MATRIX%%', matrix())
    import catalog
    for k, f in catalog.HOOKS.items():
        if k in src: src = src.replace(k, f())
    src = src.replace('%%HELMET%%', HELMET).replace('%%HEADER%%', header(file_badge)).replace('%%RAIL%%', rail(cur))
    src = src.replace('%%CHORO%%', choro['cells']).replace('%%OUTLINE%%', outl['cells'])
    src = src.replace('%%LAKE%%', choro['lake']).replace('%%HW1%%', choro['hw'][0]).replace('%%HW2%%', choro['hw'][1]).replace('%%BND%%', choro['outline'])
    src = re.sub(r'%%i:(\w+)(?::(\d+))?%%', icon, src)
    head = f'''<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<title>{title}</title>
<script src="./support.js"></script>
</head>
<body>
'''
    tail = f'''
<script type="text/x-dc" data-dc-script data-props='{{"$preview":{{"width":{w},"height":{h}}}}}'>
class Component extends DCLogic {{
renderVals() {{
return {{}};
}}
}}
</script>
</body>
</html>
'''
    assert '%%' not in src, re.findall(r'%%[^%]*%%', src)[:3]
    open(os.path.join(ROOT, name), 'w', encoding='utf-8').write(head + src + tail)
    lsrc = to_light(src).replace('aria-label="Switch to light theme"', 'aria-label="Switch to dark theme"').replace(ICONS['sun'], ICONS['moon'])
    lname = name.replace('.dc.html', '-light.dc.html')
    open(os.path.join(ROOT, lname), 'w', encoding='utf-8').write(head.replace(' – Zone', ' (light) – Zone') + lsrc + tail)
    left = sorted(set(re.findall(r'#[0-9A-Fa-f]{6}', lsrc)) - set(LIGHT.values()) - {'#FF9A4D', '#1A0E04', '#FFFFFF'})
    print('built', name, len(head + src + tail), 'unmapped in light:', left)

if __name__ == '__main__':
    cfg = {
     'Main.dc.html': ('Start – Zone Data Studio', 1, False),
     'Zones.dc.html': ('Zones – Zone Data Studio', 1, True),
     'Sources.dc.html': ('Year and sources – Zone Data Studio', 2, True),
     'Variables.dc.html': ('Variables – Zone Data Studio', 3, True),
     'Review.dc.html': ('Review – Zone Data Studio', 4, True),
     'Export.dc.html': ('Export – Zone Data Studio', 5, True),
     'Builder.dc.html': ('Custom variable – Zone Data Studio', 3, True),
    }
    H = {'Sources.dc.html': 1240}
    for n in (sys.argv[1:] or cfg):
        t, c, fb = cfg[n]
        build(n, t, 1440, H.get(n, 960), c, fb)
