% What a rule's code is made for beside plain bodies (ground.fx, "bodies as code"), run with --compile so
% that it is: aggregates in bodies (a count, a sum, a min and a max; elements with tuples and `{ l : c }`;
% a bound that is a variable given the value; under not; classical negation in an element), conditional
% literals (over what is finished, and over what is not),
% and choices (with conditions and bounds, a comparison in a condition, a head aggregate).
#const k = 2.
n(1..5). w(1,3). w(2,1). w(3,4). w(4,1). w(5,2). e(1,2). e(2,3). e(3,4). e(4,5). e(5,1). e(1,3).
{ in(X) : n(X), X < 5 } k.
1 { col(X,C) : c(C) } 1 :- n(X), X <= 3.
c(r). c(g). c(b).
:- e(X,Y), col(X,C), col(Y,C).
2 <= #count { X : pick(X) : w(X,W), X > 2 } :- in(1).
deg(X,D) :- n(X), D = #count { Y : e(X,Y) ; Y : e(Y,X) }.
heavy(X) :- n(X), 4 <= #sum { W,Y : e(X,Y), w(Y,W) }.
least(M) :- M = #min { W : w(X,W), in(X) }, in(_).
most(M) :- M = #max { W,X : w(X,W), not in(X) }.
few(X) :- n(X), not 2 <= #count { Y : e(X,Y) }.
ins(N) :- N = { in(X) }.
-out(X) :- in(X).
kept(N) :- N = #count { X : -out(X) }.
alln(X) :- n(X), e(X,Y) : n(Y), Y = X + 1.
safe(X) :- n(X), in(Y) : e(X,Y).
reach(1). reach(Y) :- reach(X), e(X,Y), in(X).
wide :- 3 <= #count { X : reach(X) }.
done(X) :- n(X), reach(Y) : e(Y,X).
:- in(1), in(2).
#show in/1. #show col/2. #show pick/1. #show deg/2. #show heavy/1. #show least/1. #show most/1. #show few/1.
#show ins/1. #show kept/1. #show alln/1. #show safe/1. #show reach/1. #show wide/0. #show done/1.
