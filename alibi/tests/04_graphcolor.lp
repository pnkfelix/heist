node(1..4). edge(1,2). edge(2,3). edge(3,4). edge(4,1). edge(1,3).
color(r). color(g). color(b).
1 { assign(N,C) : color(C) } 1 :- node(N).
:- edge(X,Y), assign(X,C), assign(Y,C).
