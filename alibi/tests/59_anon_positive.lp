% Anonymous variables in positive body literals: projected away when the
% literal shares its body with others (the rule is then grounded once per
% binding of the named variables), left alone when it stands alone.

item(1..3). tag(a;b).
{ has(I,T) : tag(T) } :- item(I).
has(3,c).

% alone in the body: not projected
tagged(I) :- has(I,_).

% beside another literal or an aggregate: projected
:- has(I,_), #count{ T : has(I,T) } > 1, I < 3.
pair(I,J) :- has(I,_), has(J,_), I < J.
-lonely(I) :- item(I), has(I,_), not has(_,a).

% several anonymous positions, and nested ones
rel(I,f(T,I)) :- has(I,T).
deep(I) :- rel(I,f(_,_)), item(I).

% in #show conditions
#show tagged/1.
#show pair/2.
#show -lonely/1.
#show deep/1.
#show seen(I) : has(I,_), item(I).
