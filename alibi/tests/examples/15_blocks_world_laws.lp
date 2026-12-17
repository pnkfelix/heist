% 15: The blocks world, part 1 -- the laws of the domain
%
% Corresponds to book §7.1-7.4 (The Blocks World, Transition Diagrams,
% Time, Effects of Actions).
%
% This file is not run on its own. It is the shared ENCODING for
% examples 16-19: the physics of a world of stackable blocks, with no
% initial state, no actions, and no question asked. Each of those files
% supplies its own instance and `#include`s this one. The split -- one
% reusable encoding, many small input files -- is how real ASP projects
% are organized: the encoding is written and tested once, and every new
% question costs a few lines of input.
%
% The state of the world is described by FLUENTS, statements whose
% truth changes over time, written as compound terms (14) inside
% holds/2: holds(on(b, a), 0) says block b sits on block a at time 0.
% Actions are terms inside occurs/2: occurs(move(b, table), 0) says b
% is moved to the table between time 0 and time 1.
%
% Expected from the including file: block/1 facts, holds/2 facts for
% time 0, `#const last` (the final time step), and the occurs/2 atoms --
% as facts (prediction, 16-17) or as a choice (planning, 18-19).

% --- Vocabulary ----------------------------------------------------------
location(table).
location(B) :- block(B).
fluent(on(B, L)) :- block(B), location(L), B != L.
action(move(B, L)) :- fluent(on(B, L)).
time(0..last).
step(T) :- time(T), T < last.        % the steps at which an action can occur

% --- Effects of actions --------------------------------------------------
% Moving B onto L puts it there at the next step.
holds(on(B, L), T + 1) :- occurs(move(B, L), T), step(T).

% --- Preconditions (executability) ---------------------------------------
% A block can be moved only if nothing is on top of it...
:- occurs(move(B, _), T), holds(on(_, B), T).
% ...and only onto a block that has nothing on top of it. (The table
% has room for everything.)
:- occurs(move(_, L), T), block(L), holds(on(_, L), T).

% --- Inertia: the commonsense law ----------------------------------------
% A block that isn't moved stays where it is. Without this rule the
% world would forget every location that nothing re-derives at T+1: an
% action's effects would be the ONLY facts about the next state.
holds(on(B, L), T + 1) :- holds(on(B, L), T), step(T), not moved(B, T).
moved(B, T) :- occurs(move(B, _), T).
%
% The book states inertia without the moved/2 helper, using a double
% negation of the very atom being derived:
%
%   holds(on(B, L), T + 1) :- holds(on(B, L), T), step(T),
%                             not not holds(on(B, L), T + 1).
%
% Read it as "a location persists unless there is reason to believe it
% doesn't". A rule of the form `p :- ..., not not p` is a choice (see
% 10): it can support p, but never forces it. What forces it is the
% uniqueness constraint below, which rules the old location out exactly
% when an effect has supplied a new one. The two formulations give the
% same answer sets on every instance in 16-19. The helper is easier to
% read; the book's form generalizes better to fluents whose reason to
% change is not one single action.

% --- State constraint ----------------------------------------------------
% Every block is in exactly one place at every time. With one action
% per step this already follows from the rules above, but it is cheap
% insurance -- and it is what makes the book's inertia rule work.
:- block(B), time(T), not 1 { holds(on(B, L), T) : location(L) } 1.

% --- Preconditions that only matter for concurrent actions ---------------
% Vacuous while at most one action occurs per step (16-18). Once two
% actions can happen at once (19), the sequential preconditions above
% are no longer enough; that file tells the story.
% A block that is being moved can't have something put on it...
:- occurs(move(_, L), T), occurs(move(L, _), T).
% ...and two blocks can't land on the same block at once.
:- occurs(move(B1, L), T), occurs(move(B2, L), T), block(L), B1 != B2.
