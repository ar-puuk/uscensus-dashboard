MONO = "font-family: 'Geist Mono', ui-monospace, monospace"
# (label, field(s), source, weight, nfields, checked, note)
GROUPS = [
 ('My variables', '#FFB37A', [
  ('Population by age (4 bands)', 'AGE_0_4, AGE_5_17, AGE_18_64, AGE_65P', 'ACS B01001', 'population', 4, True, 'just added'),
 ]),
 ('Population &amp; housing', '#A9C7E8', [
  ('Total population', 'TOTPOP', 'DEC P1_001N', 'block exact', 1, True, ''),
  ('Group quarters population', 'GQPOP', 'DEC P18_001N', 'block exact', 1, True, ''),
  ('Household population', 'HHPOP', 'TOTPOP − GQPOP', 'block exact', 1, True, ''),
  ('Households', 'HH', 'DEC H9_001N', 'block exact', 1, True, ''),
  ('Dwelling units', 'DU', 'DEC H1_001N', 'block exact', 1, True, ''),
  ('Average household size', 'HH_SIZE', 'HHPOP / HH', 'computed per zone', 1, False, 'ratio'),
 ]),
 ('Household segments', '#6AA9E0', [
  ('Households by size', 'HH_1, HH_2, HH_3, HH_4', 'DEC H9_002N–008N', 'block exact', 4, True, ''),
  ('Households by income', 'INC_14999, INC_49999, INC_50000', 'ACS B19001', 'households', 3, True, 'your breaks'),
  ('Households by vehicles', 'HH_V0 … HH_V3P', 'ACS B08201', 'households', 4, True, ''),
  ('Households by workers', 'HH_W0 … HH_W3P', 'ACS B08202', 'households', 4, False, ''),
  ('Median household income', 'MED_INC', 'ACS B19013', 'households', 1, False, 'not additive'),
 ]),
 ('Employment', '#FF9A4D', [
  ('Total employment', 'TOTAL_EMP', 'LODES WAC C000', 'block exact', 1, True, ''),
  ('Employment by sector', 'AGR_FOR_FI, RETAIL, SERVICES …', 'LODES WAC CNS01–20', 'block exact', 10, True, 'edit grouping'),
  ('Resident workers', 'WRK_RES', 'LODES RAC C000', 'block exact', 1, False, ''),
  ('Jobs by earnings band', 'EMP_E1 … EMP_E3', 'LODES WAC CE01–03', 'block exact', 3, False, ''),
 ]),
 ('Business &amp; commute', '#E8B07A', [
  ('Establishments by sector', 'EST_TOT, EST_RET, EST_SVC …', 'CBP · county', 'LODES jobs by sector', 6, True, 'county → block'),
  ('Workers by commute mode, at home', 'HW_DA, HW_CP, HW_TR, HW_WK …', 'CTPP Part 1 · tract', 'resident workers', 6, False, 'needs CTPP key'),
  ('Workers by commute mode, at work', 'WW_DA, WW_CP, WW_TR, WW_WK …', 'CTPP Part 2 · tract', 'jobs', 6, False, 'needs CTPP key'),
 ]),
 ('Education', '#5BD49B', [
  ('Public K–12 enrollment', 'STU_PUB', 'NCES CCD · EDGE', 'school point', 1, True, ''),
  ('Private K–12 enrollment', 'STU_PVT', 'NCES PSS', 'school point', 1, True, ''),
  ('Teachers (FTE)', 'TEACHERS', 'NCES CCD + PSS', 'school point', 1, True, ''),
  ('College enrollment', 'STU_COLL', 'IPEDS', 'campus point', 1, True, ''),
 ]),
 ('Equity', '#C4A3E0', [
  ('Title VI counts and shares', 'MINORITY, LOWINC, LEP, HH_ZVEH, PCT_*', 'ACS B03002 · C17002 · C16002', 'population', 8, True, ''),
  ('Social vulnerability (CDC method)', 'SVI, SVI_T1 … SVI_T4', 'ACS · recomputed', 'population', 5, True, 'not additive'),
  ('Population in CEJST disadvantaged tracts', 'POP_CEJST', 'CEJST 2.0 · archived', 'population', 1, False, ''),
  ('Population in ETC disadvantaged tracts', 'POP_ETC', 'USDOT ETC · archived', 'population', 1, False, ''),
  ('EJScreen demographic index', 'EJ_DEMOG', 'EJScreen 2.3 · archived', 'population', 1, False, 'not additive'),
 ]),
]

def count():
    return sum(r[4] for g in GROUPS for r in g[2] if r[5])

def catalog():
    out = []
    for gname, color, rows in GROUPS:
        sel = sum(r[4] for r in rows if r[5]); tot = sum(r[4] for r in rows)
        out.append(f'<div style="display: contents"><div style="display: flex; align-items: center; gap: 10px; padding: 14px 16px 8px; border-top: 1px solid #1E232B"><span style="width: 8px; height: 8px; border-radius: 2px; background: {color}"></span><span style="flex: 1; font-size: 12px; font-weight: 600; letter-spacing: 0.04em; text-transform: uppercase; color: #A3AAB6">{gname}</span><span style="{MONO}; font-size: 11px; color: #7D8592">{sel} / {tot}</span></div>')
        for label, field, src, weight, n, chk, note in rows:
            c = ' checked="checked"' if chk else ''
            tc = '#ECEEF1' if chk else '#A3AAB6'
            notehtml = ''
            if note:
                warn = note in ('not additive', 'needs CTPP key')
                act = note in ('your breaks', 'edit grouping', 'county → block', 'just added')
                bg = '#2A2410' if warn else ('#1E1610' if act else '#181C22')
                fc = '#E9D7A1' if warn else ('#FFC79B' if act else '#A3AAB6')
                notehtml = f'<span style="font-size: 11px; padding: 1px 7px; border-radius: 999px; background: {bg}; color: {fc}">{note}</span>'
            out.append(f'''<div style="display: grid; grid-template-columns: 20px minmax(0, 1.6fr) minmax(0, 1.2fr) minmax(0, 1fr) 40px 32px; gap: 12px; align-items: center; padding: 7px 16px">
<input type="checkbox"{c} aria-label="{label}" style="width: 16px; height: 16px; margin: 0; accent-color: #FF9A4D">
<span style="display: flex; flex-direction: column; gap: 2px; min-width: 0"><span style="display: flex; align-items: center; gap: 8px; font-size: 13.5px; color: {tc}">{label}{notehtml}</span><span style="{MONO}; font-size: 11.5px; color: #7D8592; white-space: nowrap; overflow: hidden; text-overflow: ellipsis">{field}</span></span>
<span style="{MONO}; font-size: 11.5px; color: #A3AAB6">{src}</span>
<span style="font-size: 12px; color: #8B93A0">{weight}</span>
<span style="{MONO}; font-size: 12px; color: #7D8592; text-align: right">{n}</span>
<a href="Builder.dc.html" aria-label="Edit {label}" style="width: 32px; height: 32px; display: grid; place-items: center; border-radius: 8px; color: #8B93A0">%%i:sliders:14%%</a>
</div>''')
        out.append('</div>')
    return ''.join(out)

def basket():
    out = []
    for gname, color, rows in GROUPS:
        sel = sum(r[4] for r in rows if r[5])
        tot = sum(r[4] for r in rows)
        pct = round(100 * sel / tot)
        out.append(f'<li style="display: flex; flex-direction: column; gap: 6px"><span style="display: flex; justify-content: space-between; font-size: 12.5px"><span style="color: #C9CED6">{gname}</span><span style="{MONO}; color: #8B93A0">{sel}</span></span><span style="height: 4px; border-radius: 4px; background: #1C2027"><span style="display: block; width: {pct}%; height: 4px; border-radius: 4px; background: {color}"></span></span></li>')
    return ''.join(out)

HOOKS = {'%%CATALOG%%': catalog, '%%BASKET%%': basket, '%%NSEL%%': lambda: str(count())}

# ---- custom variable builder (B01001 Sex by age, combined across sex) ----
AGE = [('003','027','Under 5 years'),('004','028','5 to 9 years'),('005','029','10 to 14 years'),('006','030','15 to 17 years'),
 ('007','031','18 and 19 years'),('008','032','20 years'),('009','033','21 years'),('010','034','22 to 24 years'),('011','035','25 to 29 years'),
 ('012','036','30 to 34 years'),('013','037','35 to 39 years'),('014','038','40 to 44 years'),('015','039','45 to 49 years'),('016','040','50 to 54 years'),
 ('017','041','55 to 59 years'),('018','042','60 and 61 years'),('019','043','62 to 64 years'),('020','044','65 and 66 years'),('021','045','67 to 69 years'),
 ('022','046','70 to 74 years'),('023','047','75 to 79 years'),('024','048','80 to 84 years'),('025','049','85 years and over')]
BINS = [('AGE_0_4', '#6AA9E0', 0, 1), ('AGE_5_17', '#5BD49B', 1, 4), ('AGE_18_64', '#FF9A4D', 4, 17), ('AGE_65P', '#C4A3E0', 17, 23)]
EST = [118,124,131,77,52,27,26,71,121,118,113,104,96,88,82,33,45,36,41,47,33,21,19]

def agelines():
    out = []
    for i, (m, f, lab) in enumerate(AGE):
        name, color = [(b[0], b[1]) for b in BINS if b[2] <= i < b[3]][0]
        first = any(b[2] == i for b in BINS)
        top = '; border-top: 1px dashed #333A45' if first and i else ''
        tag = name if first else ''
        out.append(f'<li style="display: grid; grid-template-columns: 14px 8px minmax(0, 1fr) auto auto; gap: 10px; align-items: center; padding: 6px 12px{top}"><span style="color: #4B5260">%%i:grip:14%%</span><span style="width: 8px; height: 8px; border-radius: 2px; background: {color}"></span><span style="font-size: 12.5px; color: #C9CED6">{lab}</span><span style="{MONO}; font-size: 11px; color: #7D8592">_{m} + _{f}</span><span style="{MONO}; font-size: 11px; color: #8B93A0; min-width: 72px; text-align: right">{tag}</span></li>')
    return ''.join(out)

def agecols():
    out = []
    for name, color, a, b in BINS:
        n = b - a
        first, last = AGE[a][2].split(' years')[0].replace(' and over', '+'), AGE[b-1][2]
        rng = AGE[a][2] if n == 1 else f'{AGE[a][2].replace(" years","")} – {AGE[b-1][2]}'
        terms = f'B01001_{AGE[a][0]} + B01001_{AGE[a][1]}' if n == 1 else f'Σ {n * 2} lines (M + F)'
        out.append(f'''<li style="display: flex; flex-direction: column; gap: 8px; padding: 12px 14px; border: 1px solid #252A33; border-radius: 12px; background: #12151A">
<div style="display: flex; align-items: center; gap: 10px"><span style="width: 10px; height: 10px; border-radius: 3px; background: {color}"></span><input type="text" value="{name}" aria-label="Column name" style="flex: 1; min-width: 0; height: 30px; padding: 0 8px; border: 1px solid #2B313B; border-radius: 7px; background: #0F1216; color: #ECEEF1; {MONO}; font-size: 12.5px"><button type="button" aria-label="Remove {name}" style="width: 28px; height: 28px; display: grid; place-items: center; border: 0; border-radius: 6px; background: transparent; color: #7D8592; cursor: pointer">%%i:x:14%%</button></div>
<div style="display: flex; justify-content: space-between; gap: 8px; font-size: 12px"><span style="color: #A3AAB6">{rng}</span><span style="{MONO}; color: #7D8592">{terms}</span></div>
</li>''')
    return ''.join(out)

HOOKS['%%AGELINES%%'] = agelines
HOOKS['%%AGECOLS%%'] = agecols
