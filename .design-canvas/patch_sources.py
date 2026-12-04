p='tpl/Sources.dc.html'; s=open(p,encoding='utf-8').read()
a=s.index('<aside aria-label="Fetch plan"'); b=s.index('<div style="display: flex; align-items: center; gap: 12px; padding: 14px 22px; border-top')
M="font-family: 'Geist Mono', ui-monospace, monospace"
def req(color,host,name,detail,state):
    st={'wait':('#F2C14E','Needs key'),'ok':('#5BD49B','Ready')}[state]
    return f'''<li style="display: flex; gap: 10px; align-items: center; padding: 11px 12px; border-top: 1px solid #1E232B"><span style="width: 8px; height: 8px; border-radius: 2px; background: {color}; flex: none"></span><span style="flex: 1; display: flex; flex-direction: column; gap: 2px; min-width: 0"><span>{name}</span><span style="{M}; font-size: 11px; color: #7D8592">{host} · {detail}</span></span><span style="display: inline-flex; align-items: center; gap: 6px; font-size: 11.5px; color: #A3AAB6; white-space: nowrap"><span style="width: 6px; height: 6px; border-radius: 50%; background: {st[0]}"></span>{st[1]}</span></li>'''
reqs=''.join([
 req('#6AA9E0','api.census.gov','ACS 5-year 2020–2024','6 tables · block group','wait'),
 req('#A9C7E8','api.census.gov','Decennial 2020 DHC','4 tables · block','wait'),
 req('#A9C7E8','api.census.gov','Population Estimates 2024','county totals','wait'),
 req('#A9C7E8','tigerweb.geo.census.gov','Block internal points','31,904 points','ok'),
 req('#FF9A4D','lehd.ces.census.gov','LODES 8 WAC + RAC 2024','2 files · via relay','ok'),
 req('#5BD49B','nces.ed.gov','CCD, PSS and IPEDS points','ArcGIS REST','ok'),
]).replace('padding: 11px 12px; border-top: 1px solid #1E232B','padding: 11px 12px; border-top: 1px solid #1E232B',1)
reqs=reqs.replace('<li style="display: flex; gap: 10px; align-items: center; padding: 11px 12px; border-top: 1px solid #1E232B">','<li style="display: flex; gap: 10px; align-items: center; padding: 11px 12px">',1)
aside=open('aside_sources.html',encoding='utf-8').read().replace('%%REQS%%',reqs).replace('%%M%%',M)
s=s[:a]+aside+s[b:]
rep=[('<p style="margin: 0; font-size: 12px; color: #8B93A0">ACS 2024 means the 2020–2024 five-year estimates. Decennial 2020 supplies block weights for every year after 2020.</p>',
 '<p style="margin: 0; font-size: 12px; line-height: 1.5; color: #8B93A0">ACS 2024 is the 2020–2024 five-year release. Decennial 2010 and LODES 7 use 2010 blocks; turn them on to build a 2010 base year or to trend against an older zone system. Population Estimates scale households and population to the target year.</p>'),
 ('>Release availability</h2>','>Sources and releases</h2>'),
 ('Block-group estimates are split to 2020 blocks by households or population, then blocks are summed into zones.','Block-group estimates are split to 2020 blocks by household count, and each block joins the zone that holds its internal point.'),
 ('BG → block → zone</span>','BG → block point → zone</span>')]
for o,n in rep:
    assert o in s, o[:40]; s=s.replace(o,n)
open(p,'w',encoding='utf-8').write(s)
p='tpl/Main.dc.html'; s=open(p,encoding='utf-8').read()
o='Only the tables your zones touch are fetched, by byte range, from Parquet.'; assert o in s
s=s.replace(o,'Only the counties your zones touch are requested, live, from the Census API, TIGERweb, LEHD and NCES.')
open(p,'w',encoding='utf-8').write(s)
print('ok')
