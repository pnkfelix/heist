% 12: Optimization
%
% Corresponds to book §6.4 (Optimization).
%
% A choice rule generates many candidate answer sets; #minimize (or its
% mirror image, #maximize) doesn't rule any of them out by itself --
% instead, it ranks them by a cost expression and asks the solver to
% report only the answer set(s) achieving the best score. This turns
% ASP from "find a solution" into "find the BEST solution," without
% writing any search or comparison logic.

task(refactor,  5, 8).   % task(Name, Hours, Value)
task(docs,      2, 3).
task(bugfix,    3, 6).
task(newfeature,6, 7).
task(cleanup,   1, 2).

hours_budget(8).

% GENERATE: do or skip each task.
{ do(T) : task(T, _, _) }.

% TEST: stay within the hours budget.
:- hours_budget(B), #sum { H, T : do(T), task(T, H, _) } > B.

% OPTIMIZE: of the candidates that fit the budget, prefer the ones with
% the highest total value.
#maximize { V, T : do(T), task(T, _, V) }.

#show do/1.

% Try it:
%   ratso 0 examples/12_optimization.lp
%
% Without -n given explicitly, ratso (like clingo) keeps searching
% until it has *proved* the reported answer set optimal, and prints
% "OPTIMUM FOUND" -- it is not simply the first candidate that fit.
%
% Exercise: change #maximize to #minimize -- now the "best" answer set
% is the empty one (doing nothing costs nothing). Combine it with a
% constraint like `:- #count { T : do(T) } < 2.` to see minimization
% do something less trivial.
