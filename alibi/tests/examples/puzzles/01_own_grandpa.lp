% I'm My Own Grandpa
%
% The 1947 novelty song: I married a widow who had a grown daughter.
% My father then married the daughter, so my step-daughter became my
% step-mother and my father became my son-in-law. The widow and I had
% a boy, who is my father's brother-in-law and my own uncle. My father
% and the daughter had a son, who is my brother and my grandchild. And
% since my step-mother's mother is my wife, my wife is my grandmother,
% and I'm my own grandpa.
%
% Every one of those "so"s is a derived relation, which is exactly
% what rules are for. The facts are the four marriages and births; the
% rules are ordinary definitions of step-parent, grandparent, sibling
% and uncle; and the song's punchline is a query. Notice that
% kin_parent/2 runs in a cycle (me -> daughter -> me) and that this is
% perfectly fine: unlike the loops in the tour's example 08, every
% link in it is a fact.

% Uses: rules and joins (01), recursion (08).

married(me, widow).       married(father, daughter).
parent(widow, daughter).  parent(father, me).
parent(widow, boy).       parent(me, boy).         % the widow's and my son
parent(daughter, son2).   parent(father, son2).    % the daughter's and my father's

married(X, Y) :- married(Y, X).

% A step-parent is the spouse of a parent (who is not a parent already).
stepparent(S, C) :- married(S, P), parent(P, C), not parent(S, C).

% The song's loose sense of "parent": blood or step.
kin_parent(P, C) :- parent(P, C).
kin_parent(P, C) :- stepparent(P, C).

grandparent(G, C) :- kin_parent(G, P), kin_parent(P, C).
sibling(X, Y)     :- kin_parent(P, X), kin_parent(P, Y), X != Y.
uncle(U, X)       :- sibling(U, P), kin_parent(P, X).

own_grandpa(X) :- grandparent(X, X).

#show own_grandpa/1.
#show stepparent/2.
#show grandparent/2.
#show uncle/2.

% Try it:
%   ratso 0 examples/puzzles/01_own_grandpa.lp
%
% own_grandpa(me), as promised -- along with uncle(boy, me),
% grandparent(me, son2), grandparent(widow, me) (my wife is my
% grandmother), and one the song leaves out: by the same loop run the
% other way, the daughter is her own grandma too.
