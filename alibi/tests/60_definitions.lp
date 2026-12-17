% Atoms defined by a single ordinary rule share their body's solver
% literal instead of getting a variable of their own. Cover the shapes
% that substitution must get right: chains, negative cycles through such
% definitions, atoms without rules, facts, classical negation, and
% definitions used inside aggregates and other definitions.

{ c(1..3) }.

% chains of single-rule definitions
d1 :- c(1).
d2 :- d1, not c(2).
d3 :- d2.
d4 :- not d3, c(3).

% negative cycles through single-rule definitions
a :- not b, c(1).
b :- not a.
p :- not q.
q :- not r.
r :- not p, c(2).

% an atom without rules, used positively and negatively
e :- nowhere, c(1).
f :- not nowhere.
g :- nowhere.

% a fact with a single rule, and a body that is a fact
fact.
h :- fact, c(3).

% classical negation on defined atoms
-k :- c(1).
k :- c(2).

% used in an aggregate and in a multi-rule head
n(N) :- N = #count{ X : c(X), d1 }.
m :- d1.
m :- d4.
