edge(1,2). edge(2,3). edge(3,1). edge(3,4).
reach(1). reach(Y) :- reach(X), edge(X,Y).
