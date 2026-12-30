# TEMPORARY: the stack of each crash report of racket
import json,glob,os,collections
seen=collections.Counter()
for f in sorted(glob.glob(os.path.expanduser('~/Library/Logs/DiagnosticReports/*.ips'))):
    try:
        d=json.loads(open(f).read().split('\n',1)[1])
    except Exception as e: print('AGAIN unread',f,e); continue
    if 'acket' not in d.get('procName',''): continue
    t=next((t for t in d['threads'] if t.get('triggered')),d['threads'][0])
    im=d['usedImages']
    st=[f"{im[x['imageIndex']].get('name','?')}+{x['imageOffset']:x} {x.get('symbol','')}" for x in t['frames'][:28]]
    k='\n   '.join(st)
    seen[k]+=1
    print('REPORT',os.path.basename(f),d.get('exception'),t.get('queue'),t.get('name'))
    if seen[k]==1:
        print('   '+k); print('   regions:',str(d.get('vmRegionInfo'))[:700])
