% 13: Classical negation
%
% Corresponds to book §6.5 (Classical Negation).
%
% `not p` (seen in examples 08-10) means "p is not derivable" -- a
% statement about what the PROGRAM can prove, not about the world.
% `-p` ("minus p") is a different thing entirely: a strong, explicit
% assertion that p is false, every bit as factual as p itself. -p is
% just an ordinary atom with an unusual name (clingo's grounder tracks
% it internally as "-p", distinct from "p"), so it can appear in facts,
% rule heads, and rule bodies just like any other atom -- the *only*
% special behavior is a built-in check that no program is ever allowed
% to conclude both p and -p at once.
%
% This gives ASP a three-valued flavor for any given atom: known true
% (p), known false (-p), or simply UNKNOWN (neither one is derivable --
% which is where default negation, `not p`, comes back in: it is true
% exactly when p is not known true, which includes both "-p" and
% "unknown").

% Facts state what is explicitly known, in either direction.
suspect(mars).
alibi(mars).            % has a verified alibi
-guilty(X) :- alibi(X). % a solid alibi is a strong, positive reason to rule someone out

suspect(bern).
% (bern has neither a known alibi nor a known confession: unknown)

suspect(cleo).
confessed(cleo).
guilty(X) :- confessed(X).

% "Presumed innocent": treat a suspect as free to go unless they are
% POSITIVELY known guilty. This is default negation over the classical
% atom guilty/1, and it is the natural way to combine the two kinds of
% negation: `not guilty(X)` is true for bern (unknown) and mars
% (positively -guilty), but not for cleo.
released(X) :- suspect(X), not guilty(X).

#show guilty/1.
#show -guilty/1.
#show released/1.

% --- The closed-world idiom ---------------------------------------------
%
% In the suspects story, "unknown" is a real, useful third state. Often
% it isn't: a departures board lists the delayed flights, and every
% flight NOT on the list is on time -- there is no third option. The
% rule that turns "not known to be delayed" into "known not to be
% delayed", for every flight in a known domain, is the CLOSED WORLD
% ASSUMPTION for that predicate. It is the one place the two negations
% meet in a single rule, and its whole purpose is to delete the unknown
% case.
flight(ba117; lh400; af22).
delayed(lh400).
-delayed(F) :- flight(F), not delayed(F).

#show delayed/1.
#show -delayed/1.

% Try it:
%   ratso 0 examples/13_classical_negation.lp
%
% mars is explicitly cleared (-guilty), cleo is explicitly guilty
% (guilty), and bern is simply unknown -- yet `released` fires for both
% mars and bern, because default negation only asks "is guilt proven?",
% not "is innocence proven?". Add `guilty(bern).` and `-guilty(bern).`
% together to see ratso reject the program as UNSATISFIABLE: the two
% classical facts directly contradict each other. Every flight, by
% contrast, is either delayed or -delayed: the world is closed.
