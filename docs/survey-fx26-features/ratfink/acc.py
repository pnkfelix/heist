import sys,glob,re,collections
sys.path.insert(0,sys.argv[2]); from sx import *
A=re.compile(r'^rf-c[ad]+r$')
def root(n):
    # chain of accessors down to an atom
    d=0
    while n[0]=='list' and len(n[1])==2 and n[1][0][0]=='atom' and A.match(n[1][0][1]): n=n[1][1]; d+=1
    return (n[1],d) if n[0]=='atom' and d>0 else None
tot=collections.Counter()
G=0;GC=0;GCH=0;allc=0
SP=0
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')):
    s=open(f).read()
    # groups: innermost enclosing lambda that binds the root var
    groups=collections.defaultdict(list)
    def go(n,env,p):
        global allc,SP
        if n[0]!='list': return
        h=head(n)
        if h in('define-special!','define-rewrite!','define-fx26-form!','define-fx26-rewrite!'): SP+=1
        rt=root(n)
        if rt and not (p is not None and root(p)):
            allc+=1
            key=env.get(rt[0])
            if key is not None: groups[(key,rt[0])].append(n[3]-n[2])
        if h=='lambda' and len(n[1])>1 and n[1][1][0]=='list':
            env=dict(env)
            for prm in n[1][1][1]:
                nm=prm[1] if prm[0]=='atom' else (prm[1][0][1] if prm[1] and prm[1][0][0]=='atom' else None)
                if nm: env[nm]=n[2]
        for c in n[1]: go(c,env,n)
    for n in parse(s): go(n,{},None)
    g=[v for v in groups.values() if len(v)>=3]
    G+=len(g); GC+=sum(len(v) for v in g); GCH+=sum(sum(v) for v in g)
    print(f,'lambdas with >=3 accessor chains on one parameter:',len(g),'chains',sum(len(v) for v in g),'chars',sum(sum(v) for v in g))
print('all chain exprs',allc,'groups',G,'chains in groups',GC,'chars',GCH,'special-form definitions',SP)
