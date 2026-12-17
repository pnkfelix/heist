import re,glob
low=['m-core','m-term','m-value','m-print','m-syntax','m-numbers','m-reader','m-machine']
old=new=0
for f in sorted(glob.glob('ratfink/*.fx')):
    s=open(f).read(); i=s.find('\n(module-parameters')
    if i<0: continue
    i+=1; d=0; j=i
    while True:
        if s[j]=='(': d+=1
        elif s[j]==')':
            d-=1
            if d==0: break
        j+=1
    t=s[i:j+1]; old+=len(t)
    name='m-'+f.split('/')[-1][:-3]
    if name in low: new+=len(t); continue
    u=t
    # drop whole parameter entries for low modules
    for m in low:
        u=re.sub(r'\s*\(%s \(load-moduleof "[^"]*"[^)]*\) #:unqualified\)'%m,'',u)
    # in remaining load-moduleof argument lists, replace the low names by one `low`
    def fix(mo):
        args=[a for a in mo.group(2).split() if a not in low]
        return '(load-moduleof "%s" low%s)'%(mo.group(1),''.join(' '+a for a in args))
    u=re.sub(r'\(load-moduleof "([^"]*)"([^)]*)\)',fix,u)
    u=u.replace('(module-parameters (','(module-parameters ((low (load-moduleof "low.fx") #:qualified)\n                    ',1)
    u+='\n(hide (include low::all))'
    new+=len(u)
    print(f,len(t),'->',len(u))
print('headers',old,'->',new,'; plus low.fx, about',len('(module-parameters ())\n(hide '+''.join('(define %s ((load-module "%s.fx")%s))\n      '%(m,m[2:],' m-core m-term') for m in low)+')\n(define all (module '+' '.join('(include %s)'%m for m in low)+'))'))
