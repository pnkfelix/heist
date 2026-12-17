import sys; sys.path.insert(0,sys.argv[1]); import sx
tot=0;n=0
for path in sys.argv[2:]:
    t=open(path).read()
    for top in sx.parse(t):
        for f in sx.walk(top):
            if sx.head(f)=='plambda':
                body=f[3][2]
                n+=1; tot+= (body[1]-f[1]) + (f[2]-body[2])
print(n,'plambdas; characters of wrapper (to the body, and the closing paren):',tot)
