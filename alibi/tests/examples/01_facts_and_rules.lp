% 01: Facts and rules
%
% Corresponds to book §1.1-1.2 (Declarative vs. logic programming) and
% §2.1 (Rules).
%
% A logic program is a set of RULES. A rule
%
%   head :- body.
%
% reads "head is true IF body is true" -- but unlike an imperative
% statement, it is not a command to be executed in order. It is a
% declarative fact about the problem: a description of what a solution
% looks like, not a recipe for finding one. A FACT is a rule with an
% empty body (and no ":-"): it is unconditionally true.
%
% The solver's job is to find every "answer set" -- a self-consistent,
% minimal set of true atoms that respects every rule -- and here there
% is exactly one, because nothing in this program is undetermined.

% Facts: a small family tree.
parent(ann, bob).
parent(ann, cara).
parent(bob, dana).
parent(bob, eli).
parent(cara, finn).

% A rule with variables (capitalized names) and a JOIN: two occurrences
% of the shared variable Y force the two parent/2 facts to agree on the
% middle generation.
grandparent(X, Z) :- parent(X, Y), parent(Y, Z).

% Comparisons and a second join: X and Y share a parent P, and the
% "!=" keeps a person from being their own sibling.
sibling(X, Y) :- parent(P, X), parent(P, Y), X != Y.

#show grandparent/2.
#show sibling/2.

% Try it:
%   ratso 0 examples/01_facts_and_rules.lp
%
% Exercise: add parent(dana, gwen). and #show parent/2. -- what changes?
