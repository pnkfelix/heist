import sys,collections
sys.path.insert(0,sys.argv[1]); import sx
tot=collections.Counter(); calls=collections.Counter()
for path in sys.argv[2:]:
    t=open(path).read()
    try: forms=sx.parse(t)
    except Exception as e: print('PARSE FAIL',path,e); continue
    prog=path.split('/')[0]
    for top in forms:
        for f in sx.walk(top):
            if sx.head(f)=='string-append':
                calls[prog]+=1
                for c in f[3][1:]:
                    if sx.head(c)=='string-append': tot[prog]+=1
for p in sorted(calls): print(p,'string-append calls',calls[p],'of which an argument of another',tot[p],'chars saved by flattening',tot[p]*16)
print('total nested',sum(tot.values()),'chars',sum(tot.values())*16)
