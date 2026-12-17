node(1..5).
edge(1,2). edge(2,3). edge(3,4). edge(4,5). edge(5,1).
edge(2,5). edge(3,1). edge(4,2).
1 { in(X,Y) : edge(X,Y) } 1 :- node(X).
1 { in(X,Y) : edge(X,Y) } 1 :- node(Y).
reach(1). reach(Y) :- reach(X), in(X,Y).
:- node(X), not reach(X).
