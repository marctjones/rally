import sys,statistics as st
from collections import OrderedDict,defaultdict
d=defaultdict(lambda:defaultdict(list));o=OrderedDict()
for l in open(sys.argv[1]):
    if l[0]=='#':continue
    w,n,m,p,u=l.rstrip('\n').split('\t');d[n][w].append((float(m),float(p)));o[n]=u
def f(x):
    if not x: return '%28s'%'-'
    m=[a for a,_ in x];return '%8.3f [%7.3f-%7.3f] p95 %7.3f'%(st.median(m),min(m),max(m),st.median([b for _,b in x]))
for n,u in o.items(): print('%-48s'%n,f(d[n]['ours']),'|',f(d[n]['sharp']),u,len(d[n]['ours']),len(d[n]['sharp']))
