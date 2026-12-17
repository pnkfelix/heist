company(a;b;c;d). owns(a,b,60). owns(b,c,30). owns(a,c,30). owns(c,d,40). owns(d,a,10).
cv(X,X,Y,S) :- owns(X,Y,S).
cv(X,Z,Y,S) :- controls(X,Z), owns(Z,Y,S).
controls(X,Y) :- company(X), company(Y), #sum { S,Z : cv(X,Z,Y,S) } > 50.
#show controls/2.
