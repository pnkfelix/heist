import sys,glob
sys.path.insert(0,sys.argv[2]); from sx import *
tot=0;de=0;me=0
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')):
    s=open(f).read()
    def v(n,p):
        global tot,de,me
        if head(n) in('iterate','loop') and len(n[1])==6 and n[1][3][0]=='list':
            tot+=1
            vars_=n[1][3][1]; body=n[1][5]; go=n[1][1][1]
            if len(vars_)==1 and head(body)=='if' and len(body[1])==4:
                l=vars_[0][1][0][1]
                c,a,b=body[1][1],body[1][2],body[1][3]
                if head(c)=='null?' and c[1][1][1]==l:
                    txt=s[b[2]:b[3]]
                    step='(%s (cdr %s))'%(go,l)
                    if a[0]=='atom' and a[1]=='#u' and head(b)=='begin' and txt.endswith(step+')') and txt.count('('+go+' ')==1: de+=1
                    if a[0]=='atom' and a[1]=='nil' and head(b)=='cons' and txt.endswith(step+')') and txt.count('('+go+' ')==1: me+=1
    for n in parse(s): walk(n,v)
print('iterate/loop forms',tot,'of do-each shape',de,'of map-each shape',me)
