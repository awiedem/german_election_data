import re,csv
L=[l.rstrip('\n').replace('\f','') for l in open('B08_nrw_mayors/text/nrw_1999_preliminary_B899.txt',encoding='utf-8')]
cl=lambda x: re.sub('[^a-zäöü]','',x.split(',')[0].lower().replace('ß','ss'))
st=[i for i,l in enumerate(L) if re.search(r'gew\s*.\s*h\s*l\s*t\s*[:;.]?\s*$',l) and i>740]
import difflib
d=[r for r in csv.DictReader(open('tidy/nrw_mayors_1999_2004.csv')) if r['election_year']=='1999']
names={cl(r['ags_name'].split('/')[0]):1 for r in d}
pre={}
def num(l): return [float(x.replace(' ','').replace(',','.')) for x in re.findall(r'(\d ?\d? ?, ?\d)\s*[%\\]',l)]
for q,i in enumerate(st):
    cand=[cl(L[j]) for j in range(i-1,max(i-7,0),-1) if L[j].strip()]
    u=None
    for c in cand:
        m=difflib.get_close_matches(c,names,1,.85)
        if m: u=m[0]; break
    if not u: continue
    body=[l for l in L[i+1:min(i+14,st[q+1]-2 if q+1<len(st) else len(L))] if l.strip()]
    if not body: continue
    w=body[0]; sn=cl(w)
    for l in body[1:]:
        if num(l) and difflib.SequenceMatcher(None,cl(l),sn).ratio()>.7: pre[u]=(re.sub(r'[^A-Za-zÜ0/]','',w.split(',')[-1]),num(l)); break
d=[r for r in csv.DictReader(open('tidy/nrw_mayors_1999_2004.csv')) if r['election_year']=='1999']
P=lambda p:'S' if p.startswith('SPD') else 'C' if p.startswith('CDU') else 'G' if p.startswith('GR') else 'F' if p.startswith('F') else 'W'
ok=miss=0;bad=[]
for r in d:
    k=cl(r['ags_name'].split('/')[0])
    if k not in pre: miss+=1; continue
    mine=[round(float(x)*100,1) for x in (r['elected_share_hauptwahl'],r['elected_share_stichwahl']) if x]
    p,n=pre[k]
    if P(p)==P(r['elected_party']) and len(n)==len(mine) and all(abs(a-b)<=.15 for a,b in zip(n,mine)): ok+=1
    else: bad.append((r['ags'],r['ags_name'],r['elected_party'],mine,p,n))
pb=[r for r in d if cl(r['ags_name'].split('/')[0]) in pre and P(pre[cl(r['ags_name'].split('/')[0])][0])!=P(r['elected_party'])]
print('party differs:',[(r['ags_name'],r['elected_party'],pre[cl(r['ags_name'].split('/')[0])]) for r in pb]);print(len(d),'ok',ok,'not matched',miss,'differ',len(bad)); [print(b) for b in bad]
