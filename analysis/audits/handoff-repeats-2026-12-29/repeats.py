import json,sys,re,glob,os,collections as C
JOB=re.compile(r'invoke-\d{13}-\d+-[0-9a-f]{8}')
def price(u): return (u.get('input_tokens',0)*5+u.get('output_tokens',0)*25+u.get('cache_read_input_tokens',0)*.5+u.get('cache_creation_input_tokens',0)*10)/1e6
def text(c):
    if isinstance(c,str): return c
    return '\n'.join(x.get('text','') for x in c if isinstance(x,dict) and x.get('type')=='text')
def tool_results(c):
    if isinstance(c,str): return []
    out=[]
    for x in c:
        if isinstance(x,dict) and x.get('type')=='tool_result':
            cc=x.get('content');out.append((x.get('tool_use_id'),cc if isinstance(cc,str) else json.dumps(cc)))
    return out
since=sys.argv[1]
files=[f for f in glob.glob(os.path.expanduser('~/.claude/projects/*/*.jsonl')) if os.path.getmtime(f)>__import__('time').mktime(__import__('time').strptime(since,'%Y-%m-%d'))]
turns=[]
for f in files:
    sess=os.path.basename(f)[:-6]; cur=None; seen_msg=set(); cmds={}
    whistled=set(); delivered={}  # job -> how
    seen_edges=set(); bodies={}
    for l in open(f,errors='replace'):
        try: d=json.loads(l)
        except: continue
        t=d.get('type'); ts=d.get('timestamp','')
        if t=='assistant':
            m=d['message']; mid=m.get('id')
            for x in m.get('content',[]) or []:
                if isinstance(x,dict) and x.get('type')=='tool_use': cmds[x['id']]=json.dumps(x.get('input',''))
            if cur and mid not in seen_msg and m.get('usage'):
                seen_msg.add(mid); cur['cost']+=price(m['usage']); cur['ctx']=max(cur['ctx'],m['usage'].get('cache_read_input_tokens',0)+m['usage'].get('cache_creation_input_tokens',0))
        elif t=='user':
            c=d['message'].get('content')
            for tid,res in tool_results(c):
                cmd=cmds.get(tid,'')
                if 'whistle' in cmd:
                    for j in JOB.findall(res): whistled.add(j)
            s=text(c)
            if not s or ts<since: continue
            if 'CURRENT TURN' not in s[:200] and '--- resumed:' not in s: continue
            surf=(re.search(r'Surface: (\S*)',s) or [None,''])[1]
            edge=(re.search(r'Edge: (\S+)',s) or [None,''])[1]
            body=s.split('\n---\n',1)[-1]
            kind=surf
            if '--- resumed:' in s: kind='park-resume'+('-deadline' if 'DEADLINE EXPIRED' in s else '')
            cur={'sess':sess,'ts':ts,'kind':kind,'edge':edge,'cost':0.0,'ctx':0,'flags':[]}
            turns.append(cur)
            if edge and edge in seen_edges: cur['flags'].append('same-edge-again')
            seen_edges.add(edge)
            if surf=='auto-bellback':
                j=JOB.search(edge); j=j[0] if j else None
                if j in whistled: cur['flags'].append('bellback-of-whistle')
                if j in delivered: cur['flags'].append('bellback-after-'+delivered[j])
                if j: delivered.setdefault(j,'bellback')
            if kind.startswith('park-resume'):
                tail=s.split('--- resumed:',1)[1]
                js=re.findall(r'• ('+JOB.pattern+')',tail)
                if js and all(j in delivered for j in js): cur['flags'].append('resume-all-deps-already-delivered')
                for j in js: delivered.setdefault(j,'resume')
            if re.search(r'(?i)no reply needed|do not reply|no action needed|nothing to do',body[:600]): cur['flags'].append('says-no-reply-needed')
            key=re.sub(r'invoke-\S+|\d{4}-\d\d-\d\dT\S+|\b[0-9a-f]{7,40}\b','',body)[:2000]
            if len(key)>40 and key in bodies: cur['flags'].append('same-body-again')
            bodies[key]=1
json.dump(turns,open('/tmp/e-uhh/turns.json','w'))
tot=sum(t['cost'] for t in turns)
print('files',len(files),'inbound turns',len(turns),'cost $%.0f'%tot)
k=C.defaultdict(lambda:[0,0.0])
for t in turns: k[t['kind']][0]+=1;k[t['kind']][1]+=t['cost']
for a,(n,c) in sorted(k.items(),key=lambda x:-x[1][1]): print(f'  {a:22} {n:6} ${c:8.0f} {100*c/tot:5.1f}%')
print('flags (overlap allowed):')
f=C.defaultdict(lambda:[0,0.0])
for t in turns:
    for x in t['flags']: f[x][0]+=1;f[x][1]+=t['cost']
for a,(n,c) in sorted(f.items(),key=lambda x:-x[1][1]): print(f'  {a:36} {n:6} ${c:8.0f} {100*c/tot:5.1f}%')
fl=[t for t in turns if t['flags']]; print('any flag',len(fl),'$%.0f'%sum(t['cost'] for t in fl))
