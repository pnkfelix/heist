% Literals joined by a number worked out from an atom's arguments (ground.fx, an index's `expr`), run with
% --compile so that the index is used: differences, sums and a product; what is known a variable, a
% number, an expression; arguments that are not numbers (such atoms have no value: they never match); a
% negative value; a variable twice; and a predicate that grows while the rule that reads it so derives.
#const n = 6.
p(1..n,1..n). p(a,1). p(2,b). p(-3,2).
diag(X1,Y1,X2,Y2) :- p(X1,Y1), p(X2,Y2), X1 < X2, X1 - Y1 = X2 - Y2, X1 < 3.
anti(X1,Y1,X2,Y2) :- p(X1,Y1), p(X2,Y2), X1 < X2, X1 + Y1 = X2 + Y2, Y1 > 4.
seven(X,Y) :- p(X,Y), 7 = X + Y.
prod(X,Y,K) :- k(K), p(X,Y), K = X * Y, X <= Y.
k(6). k(12). k(-6). k(a).
twice(X,Y) :- p(X,Y), p(Z,W), Z + Z = X + Y, W = 1, X < 3.
step(0,0). step(X,Y) :- step(A,B), p(X,Y), X + Y = A + B + 2, X - Y = A - B, X < 6.
far(X,Y) :- step(A,B), step(X,Y), X * Y = A + B + 5.
{ in(X,Y) : p(X,Y), X = Y } 3.
clash :- in(X1,Y1), in(X2,Y2), X1 < X2, X1 + Y1 = X2 + Y2 - 2.
:- clash.
#show diag/4. #show anti/4. #show seven/2. #show prod/3. #show twice/2. #show step/2. #show far/2. #show in/2.
