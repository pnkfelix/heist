w(a,-3). w(b,2). w(c,-1). w(d,4).
{ s(X) : w(X,_) }.
ok :- -2 <= #sum { W,X : s(X), w(X,W) } <= 2.
:- not ok.
