M="font-family: 'Geist Mono', ui-monospace, monospace"
def sub(p, pairs):
    s=open(p,encoding='utf-8').read()
    for o,n in pairs:
        assert o in s, (p, o[:60]); s=s.replace(o,n)
    open(p,'w',encoding='utf-8').write(s)

# Variables
sub('tpl/Variables.dc.html', [
 ('<input type="text" value="_24" style=', '<input type="text" value="" placeholder="none" style='),
 ('%%i:eye:14%%HH_V0_24 · J_RET_24 · ENR_HIGH_24', '%%i:eye:14%%TOTPOP · INC_14999 · RETAIL'),
 ('<h3 style="margin: 0 0 8px; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592; font-weight: 500">Options</h3>',
  f'''<h3 style="margin: 0 0 8px; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592; font-weight: 500">Groupings</h3>
<div style="display: flex; align-items: center; gap: 10px; padding: 8px 0; font-size: 13px"><span style="flex: 1; display: flex; flex-direction: column; gap: 4px">Income breaks<span style="display: flex; gap: 4px; {M}; font-size: 11.5px; color: #A3AAB6"><span style="padding: 1px 6px; border-radius: 5px; background: #181C22">&lt; $15k</span><span style="padding: 1px 6px; border-radius: 5px; background: #181C22">$15–50k</span><span style="padding: 1px 6px; border-radius: 5px; background: #181C22">$50k +</span></span></span><button type="button" style="height: 30px; padding: 0 10px; border: 1px solid #2B313B; border-radius: 8px; background: transparent; color: #A3AAB6; font: inherit; font-size: 12px; cursor: pointer">Edit</button></div>
<div style="display: flex; align-items: center; gap: 10px; padding: 8px 0 14px; font-size: 13px"><span style="flex: 1; display: flex; flex-direction: column; gap: 4px">Employment sectors<span style="font-size: 12px; color: #8B93A0">20 NAICS sectors → 10 groups</span></span><button type="button" style="height: 30px; padding: 0 10px; border: 1px solid #2B313B; border-radius: 8px; background: transparent; color: #A3AAB6; font: inherit; font-size: 12px; cursor: pointer">Edit</button></div>
<h3 style="margin: 0 0 8px; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592; font-weight: 500">Options</h3>'''),
])

# Review
sub('tpl/Review.dc.html', [
 ('Households<span style="font-family: \'Geist Mono\', ui-monospace, monospace; font-size: 11.5px; color: #7D8592">HH_24</span>', 'Households<span style="font-family: \'Geist Mono\', ui-monospace, monospace; font-size: 11.5px; color: #7D8592">HH</span>'),
 ('<dt style="color: #8B93A0">Zero-vehicle HH</dt><dd style="margin: 0; text-align: right; font-family: \'Geist Mono\', ui-monospace, monospace">96</dd>', '<dt style="color: #8B93A0">Income under $15k</dt><dd style="margin: 0; text-align: right; font-family: \'Geist Mono\', ui-monospace, monospace">118</dd>'),
 ('<dt style="color: #8B93A0">Jobs</dt>', '<dt style="color: #8B93A0">Total employment</dt>'),
 ('<dt style="color: #8B93A0">High school enrollment</dt>', '<dt style="color: #8B93A0">Public K–12 students</dt>'),
 ('520 rows × 44 columns', '520 rows × 34 columns'),
 ('Distribution · HH_24', 'Distribution · HH'),
])
s=open('tpl/Review.dc.html',encoding='utf-8').read()
import re
cols=['TAZID','TOTPOP','HH','HH_1','INC_14999','TOTAL_EMP','RETAIL','SERVICES','STU_PUB']
a=s.index('<thead><tr style="color: #7D8592"><th style="padding: 8px 16px; text-align: left; font-weight: 500">TAZID'); b=s.index('</table>',a)
rows=[('1041','2,118','806','221','64','344','58','149','0',False),('1042','1,496','602','198','71','1,902','640','702','0',False),('1043','3,402','1,284','352','118','2,117','212','1,066','1,640',True),('1044','389','131','30','9','5,806','97','1,610','0',False)]
th=''.join(f'<th style="padding: 8px {16 if i in (0,len(cols)-1) else 12}px; text-align: {"left" if i==0 else "right"}; font-weight: 500">{c}</th>' for i,c in enumerate(cols))
body=''
for r in rows:
    hl=r[-1]; vals=r[:-1]
    tds=''.join(f'<td style="padding: 7px {16 if i in (0,len(vals)-1) else 12}px{"; text-align: right" if i else ""}{"; color: #FFB37A" if (hl and i==0) else ""}">{v}</td>' for i,v in enumerate(vals))
    body+=f'<tr style="border-top: 1px solid #1A1E25{"; background: #1A1510" if hl else ""}">{tds}</tr>\n'
s=s[:a]+f'<thead><tr style="color: #7D8592">{th}</tr></thead>\n<tbody style="color: #C9CED6">\n{body}</tbody>\n'+s[b:]
# consistency checks section, inserted before Warnings
chk=lambda t,d: f'<li style="display: flex; gap: 10px; align-items: center"><span style="color: #5BD49B">%%i:check:15%%</span><span style="flex: 1">{t}</span><span style="{M}; font-size: 12px; color: #A3AAB6">{d}</span></li>'
sec=f'''<section style="display: flex; flex-direction: column; gap: 10px">
<h3 style="margin: 0; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592; font-weight: 500">Parts add up</h3>
<ul style="list-style: none; margin: 0; padding: 0; display: flex; flex-direction: column; gap: 9px; font-size: 12.5px">
{chk('HH_1 + … + HH_4 = HH','520 / 520')}
{chk('Income groups = ACS households','±0.1%')}
{chk('Sectors = TOTAL_EMP','520 / 520')}
</ul>
</section>
<section style="display: flex; flex-direction: column; gap: 10px">
<h3 style="margin: 0; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592; font-weight: 500">Warnings · 2</h3>'''
o='''<section style="display: flex; flex-direction: column; gap: 10px">
<h3 style="margin: 0; font-size: 11px; letter-spacing: 0.08em; text-transform: uppercase; color: #7D8592; font-weight: 500">Warnings · 2</h3>'''
assert o in s; s=s.replace(o,sec)
s=s.replace('<td style="padding: 8px 0; font-family: Geist, ui-sans-serif, system-ui, sans-serif">Jobs</td>','<td style="padding: 8px 0; font-family: Geist, ui-sans-serif, system-ui, sans-serif">Employment</td>')
open('tpl/Review.dc.html','w',encoding='utf-8').write(s)

# Export
s=open('tpl/Export.dc.html',encoding='utf-8').read()
a=s.index('<table style="width: 100%; border-collapse: collapse; font-family: \'Geist Mono\''); b=s.index('<p style="margin: 0; font-size: 11.5px; color: #7D8592">Full names are kept in the data dictionary.</p>')
s=s[:a]+'<div style="display: flex; gap: 10px; align-items: center; font-size: 12.5px"><span style="color: #5BD49B">%%i:check:15%%</span><span style="flex: 1">All %%NSEL%% names fit in 10 characters</span></div>\n'+s[b:]
s=s.replace('Full names are kept in the data dictionary.','Longer names would be shortened here, with the full name kept in the data dictionary.')
open('tpl/Export.dc.html','w',encoding='utf-8').write(s)
print('ok')
