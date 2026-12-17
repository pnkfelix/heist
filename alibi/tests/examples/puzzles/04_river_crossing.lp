% The wolf, the goat and the cabbage
%
% A farmer must ferry a wolf, a goat and a cabbage across a river. The
% boat holds the farmer and at most one passenger. Left alone on a
% bank without the farmer, the wolf eats the goat and the goat eats
% the cabbage. How does everyone get across intact?
%
% This is planning, in exactly the shape of the tour's blocks world
% (15-19): a choice of one action per step, effect rules, inertia for
% whatever stayed put, a safety constraint on every state, and a goal
% at the last step. The horizon is a placeholder; the shortest plan is
% found by raising it until a plan appears.

% Uses: planning (18), compound terms (14), #const and -c (06).

#const last = 7.
item(wolf; goat; cabbage).
opposite(near, far; far, near).
time(0..last).
step(T) :- time(T), T < last.

% Initial state: everyone on the near bank.
at(farmer, near, 0).
at(I, near, 0) :- item(I).

% GENERATE: every step the farmer crosses, alone or with one item.
1 { cross(alone, T); cross(I, T) : item(I) } 1 :- step(T).

% A passenger has to be on the farmer's bank to board.
:- cross(I, T), item(I), at(farmer, B, T), not at(I, B, T).

% EFFECTS: the farmer always switches banks; so does the passenger.
at(farmer, B2, T + 1) :- at(farmer, B1, T), opposite(B1, B2), step(T).
at(I, B2, T + 1)      :- cross(I, T), item(I), at(I, B1, T), opposite(B1, B2).

% INERTIA: an item that didn't cross stays where it was.
at(I, B, T + 1) :- at(I, B, T), item(I), step(T), not cross(I, T).

% SAFETY: no predator alone with its prey.
eats(wolf, goat; goat, cabbage).
:- eats(X, Y), at(X, B, T), at(Y, B, T), not at(farmer, B, T).

% GOAL: everything on the far bank at the end.
:- item(I), not at(I, far, last).

#show cross/2.

% Try it:
%   ratso 0 examples/puzzles/04_river_crossing.lp
%
% Two answer sets, the two famous seven-crossing plans: take the goat
% over, come back, take the wolf (or the cabbage), bring the goat
% back, take the cabbage (or the wolf), come back, take the goat.
%
%   ratso 0 -c last=5 examples/puzzles/04_river_crossing.lp
%
% UNSATISFIABLE: there is no five-crossing plan, and neither is there
% a six -- an even number of crossings leaves the farmer on the near
% bank with the three of them together on the far one.
