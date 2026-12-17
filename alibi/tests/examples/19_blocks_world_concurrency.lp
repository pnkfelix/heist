% 19: The blocks world, part 5 -- concurrent actions
%
% Corresponds to book §7.8 (Concurrency).
%
% A robot with two arms can move two blocks at once. Allowing that is a
% one-character change to the planning choice rule (18): the bound
% becomes 2. But laws written with one action per step in mind can be
% subtly wrong once actions overlap, and this file exists to show
% where.

#const last = 1.
#include "15_blocks_world_laws.lp".

block(a; b; c; d).
holds(on(a, table), 0).
holds(on(b, table), 0).
holds(on(c, table), 0).
holds(on(d, table), 0).

% GENERATE: up to two actions per step.
{ occurs(A, T) : action(A) } 2 :- step(T).

% GOAL: two separate two-block towers.
:- not holds(on(a, b), last).
:- not holds(on(c, d), last).

#minimize { 1, A, T : occurs(A, T) }.

#show occurs/2.

% Try it:
%   ratso examples/19_blocks_world_concurrency.lp
%
% Both moves happen at step 0 -- a plan no one-armed robot could carry
% out in a single step (put the bound back to 1 and last = 1 is
% UNSATISFIABLE).
%
% Now the subtlety. Change the goal to one three-block tower:
%
%   :- not holds(on(a, b), last).
%   :- not holds(on(b, c), last).
%
% Physically this needs two steps: b must be on c before a can go on
% b. But the sequential preconditions in 15 only check that b is clear
% at time 0, which it is. Without the two "concurrent actions"
% constraints at the end of 15, the solver reports moving a onto b at
% the same instant b is moved onto c -- and the resulting state at time
% 1 is a perfectly consistent tower. Nothing in the STATE is wrong; the
% ACTIONS were not jointly executable, and the laws didn't say so.
% Those two constraints rule out exactly that: putting something on a
% block that is itself moving, and putting two blocks on the same
% block. With them, last = 1 is UNSATISFIABLE for the tower goal and
% last = 2 finds the two-step plan.
