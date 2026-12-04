import json,sys
full=json.load(open('canvas.full.json',encoding='utf-8')); d=json.load(open('root/project/canvas.json',encoding='utf-8'))
for n in sys.argv[1:]:
    d['boards'][n]=full['boards'][n]
    if n not in d['order']: d['order'].append(n)
json.dump(d,open('root/project/canvas.json','w',encoding='utf-8'),ensure_ascii=False)
print(list(d['boards']))
