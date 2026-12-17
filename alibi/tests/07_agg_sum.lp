item(a,3). item(b,5). item(c,7).
{ pick(I) : item(I,_) }.
:- #sum { W,I : pick(I), item(I,W) } > 10.
ok :- #sum { W,I : pick(I), item(I,W) } >= 8.
