% 16: The blocks world, part 2 -- prediction
%
% Corresponds to book §7.6 (Prediction).
%
% The simplest question to ask of a dynamic system: given the initial
% state and a fixed sequence of actions, what happens? Nothing is
% chosen here -- the occurs/2 atoms are FACTS -- so the laws in 15
% determine every later state, and there is exactly one answer set:
% the trajectory. Planning (18) is this same program with the facts
% replaced by a choice.

#const last = 3.
#include "15_blocks_world_laws.lp".

block(a; b; c).

% Initial state: b on a; a and c on the table.
holds(on(a, table), 0).
holds(on(b, a), 0).
holds(on(c, table), 0).

% The script: unstack b, put c on a, then b on c.
occurs(move(b, table), 0).
occurs(move(c, a), 1).
occurs(move(b, c), 2).

#show holds/2.

% Try it:
%   ratso 0 examples/16_blocks_world_prediction.lp
%
% One answer set, listing where every block is at every time 0..3.
% Read off the holds/2 atoms for time 3: a on the table, c on a, b on
% c. Every atom for times 1..3 was derived either by the effect rule
% (the block just moved) or by inertia (everything else) -- no fact in
% this file mentions any time but 0.
%
% The two files can also be combined on the command line instead of
% through #include:
%   ratso 0 examples/15_blocks_world_laws.lp examples/16_blocks_world_prediction.lp
% (Loading the laws twice, by name and again through the #include, is
% harmless: the same rules a second time add nothing.)
