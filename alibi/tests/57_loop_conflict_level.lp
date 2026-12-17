% A loop formula raised on a total assignment can be violated since a
% lower decision level than the current one (regression: batsat's
% conflict analysis asserted on such conflicts in debug builds).
edge(1,2). edge(2,3). edge(3,1).
{ cut(X,Y) } :- edge(X,Y).
path(X,Y) :- edge(X,Y), not cut(X,Y).
path(X,Z) :- path(X,Y), path(Y,Z).
