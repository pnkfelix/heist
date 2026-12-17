import sys,glob
sys.path.insert(0,sys.argv[2]); from sx import *
B={'rf-cons','rf-list1','rf-list2','rf-list3','L1','L2','L3','L4','rf-list','rf-append2'}
def isq(n): return head(n)=='q' and len(n[1])==3 and n[1][1][1]=="'" and n[1][2][0]=='atom'
def isb(n):
    h=head(n)
    if h=='rf-list': return len(n[1])==2 and head(n[1][1])=='list'
    return h in B
def hasq(n):
    if isq(n): return True
    if isb(n): return any(hasq(c) for c in n[1][1:]) or (head(n)=='rf-list' and any(hasq(c) for c in n[1][1][1][1:]))
    return False
def r(n,s):  # render as quasi template element
    if isq(n): return n[1][2][1]
    if n[0]=='atom' and n[1]=='rf-nil': return '()'
    if n[0]=='atom' and n[1]=='rf-true': return '#t'
    if n[0]=='atom' and n[1]=='rf-false': return '#f'
    if isb(n):
        h=head(n); a=n[1][1:]
        if h=='rf-list': return '('+' '.join(r(c,s) for c in a[0][1][1:])+')'
        if h in('rf-list1','rf-list2','rf-list3','L1','L2','L3','L4'): return '('+' '.join(r(c,s) for c in a)+')'
        if h=='rf-cons':
            d=r(a[1],s)
            if d=='()': return '('+r(a[0],s)+')'
            if d.startswith('('): return '('+r(a[0],s)+' '+d[1:]
            return '('+r(a[0],s)+' . '+d+')'
        if h=='rf-append2':
            d=r(a[1],s)
            x=',@'+s[a[0][2]:a[0][3]]
            if d=='()': return '('+x+')'
            if d.startswith('('): return '('+x+' '+d[1:]
            return '('+x+' . '+d+')'
    if head(n)=='rf-list' : return ',@@'+s[n[1][1][2]:n[1][1][3]]   # list of values spliced: marks
    return ','+s[n[2]:n[3]]
tot=0;old=0;new=0
ex=[]
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')):
    s=open(f).read(); cnt=[0,0,0]
    def v(n,p):
        if isb(n) and not (p is not None and isb(p)) and not (p is not None and head(p)=='list' ) and hasq(n):
            t=s[n[2]:n[3]]; q='(rfq '+r(n,s)+')'
            cnt[0]+=1; cnt[1]+=len(t); cnt[2]+=len(q)
            ex.append((f,s.count('\n',0,n[2])+1,t,q))
    for n in parse(s): walk(n,v)
    if cnt[0]: print(f,cnt)
    tot+=cnt[0];old+=cnt[1];new+=cnt[2]
print('sites',tot,'chars now',old,'as quasi',new,'saved',old-new)
import random; random.seed(1)
for e in random.sample(ex,8): print(e[0],e[1],'\n  ',e[2][:300],'\n  ',e[3][:300])
