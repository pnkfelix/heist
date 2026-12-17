% A library: rules shared by every encoding in this directory.
%
% There is no module system. All files in a run share ONE namespace,
% and a predicate is simply the union of every rule for it, wherever
% those rules live. That is what makes a library like this work at all
% -- the rule below extends clashes/2, whose facts come from an input
% file this library has never seen -- and it is also the one hazard
% to keep in mind: a helper predicate defined here is visible to, and
% mixed with, anything of the same name and arity anywhere else.
% Give helpers distinctive names.

% Clashes are given in either order.
clashes(X, Y) :- clashes(Y, X).

% Every unordered pair of candidates, each pair once.
pair(X, Y) :- candidate(X), candidate(Y), X < Y.
