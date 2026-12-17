import sys; sys.path.insert(0,sys.argv[1]); import sx
def txt(t,f): return t[f[1]:f[2]]
for path in sys.argv[2:]:
    t=open(path).read(); maps=0; mapit=0; finds=0; seconds=0; lines=[]
    for top in sx.parse(t):
        for f in sx.walk(top):
            h=sx.head(f)
            if h=='if' and len(f[3])==4:
                c,a,b=f[3][1:]
                if sx.head(c)=='null?' and txt(t,a)=='nil' and sx.head(b)=='cons' and len(b[3])==3:
                    v=txt(t,c[3][1]); r=b[3][2]
                    if r[0]=='list' and len(r[3])==2 and txt(t,r[3][1])=='(cdr %s)'%v:
                        maps+=1; lines.append(t.count('\n',0,f[1])+1)
            if h=='iterate' and len(f[3])==6:
                body=f[3][5]
                if sx.head(body)=='if' and len(body[3])==4 and sx.head(body[3][1])=='null?' and txt(t,body[3][2])=='nil' and sx.head(body[3][3])=='cons' and len(f[3][3][3])==1: mapit+=1
            if h=='cond' and len(f[3])==4:
                s=txt(t,f)
                if '(sum #:none #u)' in s and '(sum #:some' in s and 'string=? (extract (car' in s: finds+=1
    print(path,'map-shaped recursions:',maps,'(of them in a one-variable iterate:',mapit,'); find-by-name conds:',finds, lines if len(lines)<40 else '')
