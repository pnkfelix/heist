# Counts, in combo's files, the `loop` forms of exactly the shapes kit's `do-each` and `map-each` replace.
import sys,re,glob
def read(s):
    i=0;n=len(s)
    def skip():
        nonlocal i
        while i<n:
            if s[i].isspace(): i+=1
            elif s[i]==';':
                while i<n and s[i]!='\n': i+=1
            else: break
    def datum():
        nonlocal i
        skip()
        if i>=n: return None
        c=s[i]
        if c=='(':
            i+=1; out=[]
            while True:
                skip()
                if i>=n: return out
                if s[i]==')': i+=1; return out
                out.append(datum())
        if c=='"':
            j=i+1
            while s[j]!='"':
                if s[j]=='\\': j+=1
                j+=1
            t=s[i:j+1]; i=j+1; return t
        if c in "'`,":
            i+=1; return [c,datum()]
        j=i
        if s.startswith('#\\',i): j=i+3
        while j<n and not s[j].isspace() and s[j] not in '()"': j+=1
        t=s[i:j]; i=j; return t
    out=[]
    while True:
        d=datum()
        if d is None: return out
        out.append(d)
tot=dict(loops=0,do_each=0,map_each=0,letrec_loops=0)
per={}
def walk(d,f):
    if not isinstance(d,list): return
    if d and d[0] in ('loop','iterate') and len(d)==6:
        tot['loops']+=1
        _,go,eff,vars_,r,body=d
        if isinstance(vars_,list) and len(vars_)==1 and isinstance(vars_[0],list) and len(vars_[0])==3:
            l=vars_[0][0]
            step=[go,['cdr',l]]
            # do-each: (unless (null? l) ... (go (cdr l)))  or (if (null? l) #u (begin ... (go (cdr l))))  or (when (pair? l) ... step)
            if r=='unit' and isinstance(body,list):
                ok=False
                if body[0]=='unless' and body[1]==['null?',l] and body[-1]==step: rest=body[2:-1]; ok=True
                elif body[0]=='when' and body[1]==['pair?',l] and body[-1]==step: rest=body[2:-1]; ok=True
                elif body[0]=='if' and len(body)==4 and body[1]==['null?',l] and body[2]=='#u' and isinstance(body[3],list) and body[3][0]=='begin' and body[3][-1]==step: rest=body[3][1:-1]; ok=True
                if ok and go not in flat(rest):
                    tot['do_each']+=1; per.setdefault(f,[0,0])[0]+=1
            # map-each: (if (null? l) nil (cons X (go (cdr l))))
            if isinstance(body,list) and body[0]=='if' and len(body)==4 and body[1]==['null?',l] and body[2]=='nil' and isinstance(body[3],list) and body[3][0]=='cons' and len(body[3])==3 and body[3][2]==step and go not in flat(body[3][1]):
                tot['map_each']+=1; per.setdefault(f,[0,0])[1]+=1
    if d and d[0]=='letrec': tot['letrec_loops']+=1
    for x in d: walk(x,f)
def flat(d):
    if isinstance(d,list):
        out=[]
        for x in d: out+=flat(x)
        return out
    return [d]
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')):
    walk(read(open(f).read()),f.split('/')[-1])
print(tot); print(per)
