% 17: The blocks world, part 3 -- a nonexecutable action
%
% Corresponds to book §7.5 (Nonexecutable Actions).
%
% Same world as 16, but the script asks for something the laws forbid:
% moving a while b is still on top of it. The precondition constraint
% in 15 rejects every candidate answer set in which that action occurs
% -- and since occurs(move(a, c), 0) is a fact, that is every candidate.
% The program is UNSATISFIABLE, and that IS the answer: "this sequence
% of actions cannot be executed". No answer set is information, not an
% error.

#const last = 1.
#include "15_blocks_world_laws.lp".

block(a; b; c).
holds(on(a, table), 0).
holds(on(b, a), 0).
holds(on(c, table), 0).

occurs(move(a, c), 0).

#show holds/2.

% Try it:
%   ratso 0 examples/17_blocks_world_impossible.lp
%
% UNSATISFIABLE. Change the action to occurs(move(b, c), 0). -- b is
% clear, and so is c -- and a trajectory comes back.
