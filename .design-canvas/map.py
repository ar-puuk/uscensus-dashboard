import numpy as np, json, sys
from scipy.spatial import Voronoi
from shapely.geometry import Polygon, Point, LineString
from shapely.ops import unary_union
rng=np.random.default_rng(7)
W,H=900,720
# irregular region boundary
ang=np.linspace(0,2*np.pi,60,endpoint=False)
r=1+0.12*np.sin(3*ang+0.5)+0.07*np.sin(7*ang)+0.05*rng.standard_normal(60)
bnd=Polygon([(W/2+330*rr*np.cos(a)*1.15, H/2+300*rr*np.sin(a)) for a,rr in zip(ang,r)]).buffer(0)
lake=Polygon([(W/2-260+60*np.cos(a)*(1+0.2*np.sin(4*a)), H/2-120+90*np.sin(a)) for a in ang]).buffer(0)
region=bnd.difference(lake)
centers=[(W/2+40,H/2+10,1.0),(W/2+150,H/2+170,0.6),(W/2-120,H/2+190,0.45)]
pts=[]
while len(pts)<520:
    x,y=rng.uniform(0,W),rng.uniform(0,H)
    if not region.contains(Point(x,y)): continue
    d=min(np.hypot(x-cx,y-cy)/ (160*s) for cx,cy,s in centers)
    if rng.uniform()<np.exp(-d*d*0.9)+0.07: pts.append((x,y))
pts=np.array(pts)
far=np.array([[-2000,-2000],[3000,-2000],[-2000,3000],[3000,3000]])
vor=Voronoi(np.vstack([pts,far]))
cells=[]
for i,p in enumerate(pts):
    reg=vor.regions[vor.point_region[i]]
    if -1 in reg or not reg: continue
    poly=Polygon(vor.vertices[reg]).intersection(region)
    if poly.is_empty: continue
    val=sum(s*np.exp(-((p[0]-cx)**2+(p[1]-cy)**2)/(2*(130*s)**2)) for cx,cy,s in centers)+rng.uniform(0,0.15)
    cells.append((poly,val,p))
vals=np.array([c[1] for c in cells]); q=np.quantile(vals,[1/6,2/6,3/6,4/6,5/6])
def path(g):
    gs=[g] if g.geom_type=='Polygon' else list(g.geoms)
    out=''
    for gg in gs:
        if gg.geom_type!='Polygon': continue
        c=list(gg.exterior.coords)
        out+='M'+'L'.join(f'{x:.0f} {y:.0f}' for x,y in c[:-1])+'Z'
    return out
ramp=sys.argv[1].split(',')
mode=sys.argv[2]
parts=[]
sel=None
for k,(poly,val,p) in enumerate(cells):
    b=int(np.searchsorted(q,val))
    if mode=='choro': parts.append(f'<path d="{path(poly)}" fill="{ramp[b]}"/>')
    else: parts.append(f'<path d="{path(poly)}"/>')
# highways
hw=[[(60,150),(300,260),(470,370),(640,520),(860,640)],[(470,40),(480,250),(470,370),(500,560),(560,700)]]
print(json.dumps({'cells':''.join(parts),'lake':path(lake),'outline':path(bnd),'n':len(cells),
 'hw':[ 'M'+'L'.join(f'{x} {y}' for x,y in h) for h in hw]}))
