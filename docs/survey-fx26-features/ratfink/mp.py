import sys,re,glob
tot=0
for f in sorted(glob.glob(sys.argv[1]+'/*.fx')):
    s=open(f).read()
    i=s.find('\n(module-parameters')
    if i<0: print(f,'none'); continue
    i+=1; d=0; j=i
    while True:
        c=s[j]
        if c=='(': d+=1
        elif c==')':
            d-=1
            if d==0: break
        j+=1
    t=s[i:j+1]
    n=len(re.findall(r'\(m-[a-z0-9-]+ \(load-moduleof|\(c-[a-z]+ \(load-moduleof',t))
    tot+=len(t)
    print(f, 'params',n,'lines',t.count('\n')+1,'chars',len(t))
print('total',tot)
