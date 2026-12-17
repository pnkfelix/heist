% 18: The blocks world, part 4 -- planning
%
% Corresponds to book §7.7 (Planning).
%
% This is where everything from 01-14 meets ASP's signature
% application: reasoning about CHANGE over discrete time. Prediction
% (16) fixed the actions and asked for the states; planning fixes the
% final state -- a GOAL -- and asks for the actions. In ASP the
% difference is a single line: the occurs/2 facts become a CHOICE
% (generate, as in 04-07), the laws in 15 connect each state to the
% next (constraints, as in 04-05; default persistence, as in 08), and
% a goal constraint at the last step throws away every candidate that
% doesn't finish the job. A PLAN is an answer set.

#const last = 2.
#include "15_blocks_world_laws.lp".

block(a; b; c).
holds(on(a, table), 0).
holds(on(b, a), 0).
holds(on(c, table), 0).

% GENERATE: at each step, at most one action -- or none.
{ occurs(A, T) : action(A) } 1 :- step(T).

% GOAL: by the last step the stack should read c, b, a from the
% bottom up -- the reverse of how it started.
:- not holds(on(c, table), last).
:- not holds(on(b, c), last).
:- not holds(on(a, b), last).

% Moves are optional (see the choice rule), so with a longer horizon
% nothing stops the solver from padding a plan with pointless ones --
% unless we ask for the SHORTEST plan, exactly as example 12 asked for
% the highest-value set of tasks.
#minimize { 1, A, T : occurs(A, T) }.

#show occurs/2.

% Try it:
%   ratso examples/18_blocks_world_planning.lp
%
% The plan: move b onto c, then a onto b. Two more things to try:
%
%   ratso -c last=1 examples/18_blocks_world_planning.lp
%
% UNSATISFIABLE: no one-move plan exists, and the solver has proved it.
% That is how a shortest plan is usually found in practice -- increase
% the horizon until a plan appears (the book's §7.7; clingo automates
% the loop with `#include <incmode>`, which ratso supports too).
%
%   ratso -c last=4 examples/18_blocks_world_planning.lp
%
% Now there is room for four actions, and #minimize is what keeps the
% answer at two moves. Leave the model count off so ratso keeps
% searching until it has *proved* the plan shortest (OPTIMUM FOUND),
% as in example 12.
