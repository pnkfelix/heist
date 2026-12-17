import re,sys,glob
def parse(s):
    # returns list of nodes; node = ('atom',text,start,end) or ('list',children,start,end)
    i=0;n=len(s);stack=[[]];starts=[]
    while i<n:
        c=s[i]
        if c.isspace(): i+=1
        elif c==';':
            while i<n and s[i]!='\n': i+=1
        elif c=='"':
            j=i+1
            while s[j]!='"':
                if s[j]=='\\': j+=1
                j+=1
            stack[-1].append(('atom',s[i:j+1],i,j+1)); i=j+1
        elif c=='(':
            stack.append([]); starts.append(i); i+=1
        elif c==')':
            ch=stack.pop(); st=starts.pop(); stack[-1].append(('list',ch,st,i+1)); i+=1
        elif c=="'" or c=='`' or c==',':
            stack[-1].append(('atom',c,i,i+1)); i+=1
        elif c=='#' and s[i+1]=='\\':
            j=i+3
            while j<n and not s[j].isspace() and s[j] not in '()': j+=1
            stack[-1].append(('atom',s[i:j],i,j)); i=j
        elif c=='|':
            j=s.index('|',i+1); stack[-1].append(('atom',s[i:j+1],i,j+1)); i=j+1
        else:
            j=i
            while j<n and not s[j].isspace() and s[j] not in '()"': j+=1
            stack[-1].append(('atom',s[i:j],i,j)); i=j
    return stack[0]
def head(n):
    if n[0]=='list' and n[1] and n[1][0][0]=='atom': return n[1][0][1]
    return None
def walk(n,f,parent=None):
    f(n,parent)
    if n[0]=='list':
        for c in n[1]: walk(c,f,n)
