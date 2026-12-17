item(a,3). item(b,5). item(c,7). item(d,2).
1 { pick(I) : item(I,_) } 3.
:- pick(a), pick(b).
#minimize { W,I : pick(I), item(I,W) }.
