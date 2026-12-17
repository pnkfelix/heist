% 08: Negation as failure, and why "stable" models matter
%
% Corresponds to book Chapters 4-5 (Propositional Programs and Minimal
% Models; Programs with Negation) -- the theory chapters, shown here as
% behavior instead of proofs.
%
% `not p` means "p cannot be derived" (default negation / negation as
% FAILURE), which is a very different thing from "p is false" in
% ordinary logic. It is what lets a program have MULTIPLE valid answer
% sets: each one is a self-consistent guess about which `not`-atoms
% hold, verified by checking that nothing in it needs support it
% doesn't have.
%
% A "loop with no external support" is not allowed to simply assert
% itself into existence -- a rule like `p :- p.` gives p no way to
% become true, even though {p} would trivially satisfy the rule as a
% classical implication. This is the "stability" (or "foundedness")
% condition that separates answer set semantics from ordinary logical
% consequence, and it is the single deepest idea in this book.

% --- Part A: default negation creates branching ----------------------
%
% Two answer sets: {on_call} and {backup_on_call}. Each is internally
% consistent (the atom that's "not" the other is indeed absent), and
% neither can be produced from the other by adding facts -- they are
% two genuinely different, equally valid guesses.
on_call         :- not backup_on_call.
backup_on_call  :- not on_call.

% --- Part B: recursion is fine when it is FOUNDED ---------------------
%
% reach/1 defined recursively is fine, because every derivation of
% reach(V) eventually bottoms out at the fact reach(start) -- there is
% a finite chain of support.
edge(start, a). edge(a, b). edge(b, c). edge(c, a).  % note the a-b-c-a cycle
reach(start).
reach(V) :- reach(U), edge(U, V).

% --- Part C: a loop with no external support has no stable model -----
%
% If you uncomment the next line, `phantom :- phantom.` becomes part of
% the program. Even though {..., phantom} still satisfies the rule as
% an implication, phantom has no rule whose body avoids relying on
% phantom itself -- there is no reason for it to be true, so no answer
% set contains it, and this program continues to have exactly the same
% answer sets as without the rule at all.
%
% phantom :- phantom.

#show on_call/0.
#show backup_on_call/0.
#show reach/1.

% Try it:
%   ratso 0 examples/08_negation_and_recursion.lp
%
% Exercise: comment out `on_call :- not backup_on_call.` and its
% partner, and instead add the single fact `p :- not p.` -- ratso (and
% clingo) will report UNSATISFIABLE. p can be true only if it is *not*
% derivable, and derivable only if it *is* true: neither guess is
% self-consistent, so there is no stable model at all.
