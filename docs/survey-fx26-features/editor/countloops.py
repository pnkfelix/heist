import sys,glob,collections
def parse(s):
    i=0;n=len(s);stack=[[]]
    while i<n:
        c=s[i]
        if c==';':
            while i<n and s[i]!='\n': i+=1
        elif c.isspace(): i+=1
        elif c=='(' or c=='[': stack.append([]); i+=1
        elif c==')' or c==']':
            l=stack.pop(); stack[-1].append(l); i+=1
        elif c=='"':
            j=i+1
            while s[j]!='"':
                if s[j]=='\\': j+=1
                j+=1
            stack[-1].append(s[i:j+1]); i=j+1
        elif c=='#' and i+1<n and s[i+1]=='\\':
            j=i+3
            while j<n and (s[j].isalnum()): j+=1
            stack[-1].append(s[i:j]); i=j
        elif c in "'`,":
            i+=1
        else:
            j=i
            while j<n and not s[j].isspace() and s[j] not in '()[]";': j+=1
            stack[-1].append(s[i:j]); i=j
    return stack[0]
cnt=collections.Counter(); ex=collections.defaultdict(list)
def step(go,l,x):  # x == (go (cdr l))
    return x==[go,['cdr',l]]
def classify(f):
    # (loop go E ((l T init)) R body)
    if len(f)!=6: return 'other'
    _,go,E,vars_,R,body=f
    if not(isinstance(vars_,list) and len(vars_)==1 and isinstance(vars_[0],list) and len(vars_[0])==3): return 'multi-var'
    l=vars_[0][0]
    # normalise if/cond
    arms=None
    if isinstance(body,list) and body and body[0]=='if' and len(body)==4: arms=[(body[1],body[2]),('else',body[3])]
    elif isinstance(body,list) and body and body[0]=='cond': arms=[(a[0],a[1] if len(a)==2 else ['begin']+a[1:]) for a in body[1:] if isinstance(a,list) and a]
    elif isinstance(body,list) and body and body[0]=='unless' and body[1]==['null?',l]:
        if step(go,l,body[-1]): return 'do-each'
        return 'one-var-other'
    if not arms or arms[0][0]!=['null?',l]: 
        if isinstance(body,list) and body and body[0]=='and' : return 'and/or search'
        return 'one-var-other'
    base=arms[0][1]
    if len(arms)==2:
        b=arms[1][1]
        if base=='#u' and isinstance(b,list) and b and b[0]=='begin' and step(go,l,b[-1]): return 'do-each'
        if base=='nil' and isinstance(b,list) and len(b)==3 and b[0]=='cons' and step(go,l,b[2]): return 'map-each'
        if base=='nil' and isinstance(b,list) and len(b)==3 and b[0]=='append' and step(go,l,b[2]): return 'append-map'
        return 'fold/other over list'
    if len(arms)==3:
        a2,b2=arms[1]; b3=arms[2][1]
        if step(go,l,b3) and not str(b2).count("'"+go+"'"): return 'find-first'
        if base=='nil' and step(go,l,b2) and isinstance(b3,list) and b3[0]=='cons' and step(go,l,b3[2]): return 'remove (filter out)'
        if base=='nil' and step(go,l,b3) and isinstance(b2,list) and b2[0]=='cons' and step(go,l,b2[2]): return 'filter (keep)'
        if base=='nil' and isinstance(b3,list) and b3[0]=='cons' and b3[1]==['car',l] and step(go,l,b3[2]): return 'replace/remove-one'
    return 'list-other'
def walk(x,f):
    if isinstance(x,list):
        if x and x[0] in('loop','iterate') and len(x)>=5:
            k=classify(x); cnt[k]+=1; ex[k].append(f)
        for y in x: walk(y,f)
tot=0
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')):
    walk(parse(open(f).read()),f.split('/')[-1])
for k,v in cnt.most_common(): print(v,k, dict(collections.Counter(ex[k])))
print('total',sum(cnt.values()))
