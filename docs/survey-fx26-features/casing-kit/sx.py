import sys,re
def parse(text):
    """returns list of top forms; a form is ('list',start,end,[children]) or ('atom',start,end,text)"""
    i=0;n=len(text);stack=[[]];starts=[]
    while i<n:
        c=text[i]
        if c.isspace(): i+=1
        elif c==';':
            while i<n and text[i]!='\n': i+=1
        elif c=='#' and text.startswith('#|',i):
            i=text.index('|#',i)+2
        elif c in '([':
            starts.append(i);stack.append([]);i+=1
        elif c in ')]':
            ch=stack.pop();s=starts.pop();stack[-1].append(('list',s,i+1,ch));i+=1
        elif c=='"':
            j=i+1
            while text[j]!='"':
                j+=2 if text[j]=='\\' else 1
            stack[-1].append(('atom',i,j+1,text[i:j+1]));i=j+1
        elif c=='#' and text.startswith('#\\',i):
            j=i+3
            while j<n and not text[j].isspace() and text[j] not in '()[]': j+=1
            stack[-1].append(('atom',i,j,text[i:j]));i=j
        elif c in "'`,":
            j=i+1
            if text.startswith(',@',i): j=i+2
            stack[-1].append(('atom',i,j,text[i:j]));i=j
        else:
            j=i
            while j<n and not text[j].isspace() and text[j] not in '()[]";': j+=1
            stack[-1].append(('atom',i,j,text[i:j]));i=j
    return stack[0]
def walk(f):
    yield f
    if f[0]=='list':
        for c in f[3]:
            yield from walk(c)
def head(f):
    return f[3][0][3] if f[0]=='list' and f[3] and f[3][0][0]=='atom' else None
