# Counts combo's loops of the shape "for i from A below N: body" (one int variable, stepped by 1, result unit),
# written with `loop` or with a `letrec` of one procedure.
import sys,glob
exec(open('count_loops.py').read().split("tot=dict")[0])
def flat(d):
    if isinstance(d,list):
        out=[]
        for x in d: out+=flat(x)
        return out
    return [d]
cnt={};saved=0
def check(go,i,body,f):
    step=[go,['+',i,'1']]
    if not isinstance(body,list) or not body: return
    rest=None
    if body[0]=='unless' and isinstance(body[1],list) and len(body[1])==3 and body[1][0] in('>=','=') and body[1][1]==i and body[-1]==step: rest=body[2:-1]
    elif body[0]=='if' and len(body)==4 and isinstance(body[1],list) and len(body[1])==3 and body[1][0] in('>=','=') and body[1][1]==i and body[2]=='#u' and isinstance(body[3],list) and body[3][0]=='begin' and body[3][-1]==step: rest=body[3][1:-1]
    if rest is not None and go not in flat(rest):
        cnt[f]=cnt.get(f,0)+1
def walk(d,f):
    if not isinstance(d,list): return
    if d and d[0] in('loop','iterate') and len(d)==6:
        _,go,eff,vars_,r,body=d
        if r=='unit' and isinstance(vars_,list) and len(vars_)==1 and len(vars_[0])==3 and vars_[0][1]=='int': check(go,vars_[0][0],body,f)
    if d and d[0]=='letrec' and len(d)==3 and isinstance(d[1],list) and len(d[1])==1:
        b=d[1][0]
        if len(b)==3 and isinstance(b[2],list) and b[2][0]=='lambda' and len(b[2])==3 and isinstance(b[2][1],list) and len(b[2][1])==1 and isinstance(b[1],list) and b[1][0]=='subr' and b[1][-1]=='unit':
            check(b[0],b[2][1][0],b[2][2],f)
    for x in d: walk(x,f)
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')): walk(read(open(f).read()),f.split('/')[-1])
print(sum(cnt.values()),cnt)
