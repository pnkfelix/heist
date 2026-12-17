% 03: What the grounder sees -- shorthands, and safety
%
% Corresponds to book §2.1 (pooling, unsafe variables), §2.2 (#show),
% §2.3 (intervals and pooling as abbreviations for facts) and §2.8
% (anonymous variables).
%
% Before anything is solved, the GROUNDER rewrites the program into one
% with no variables at all, by substituting every value each variable
% can take. Two things follow from that. First, a handful of shorthands
% exist purely to save you from typing long runs of facts; they are
% expanded away before solving and change nothing about the meaning.
% Second, every variable must be tied to a FINITE set of values -- a
% rule that isn't is rejected as "unsafe", because there would be no
% end to the ground instances to write out.

% --- Shorthand 1: pooling ------------------------------------------------
%
% A `;` inside an atom's argument list stands for several atoms at
% once. The five facts
%
%   weekday(mon). weekday(tue). weekday(wed). weekday(thu). weekday(fri).
%
% can be written as one line:
weekday(mon; tue; wed; thu; fri).

% Whole argument lists pool too. This is three busy/2 facts, one per
% `;`-separated pair -- the form the book's own listings use constantly.
busy(tue, 10; tue, 11; wed, 14).

% To pool a single argument in the middle of a list, parenthesize it:
% this is half_day(wed, 13) and half_day(fri, 13). Without the parens,
% `half_day(wed; fri, 13)` would be half_day(wed) and half_day(fri, 13).
half_day((wed; fri), 13).

% --- Shorthand 2: intervals as facts ------------------------------------
%
% Example 02 used `lo..hi` in a rule body. A fact can use it too: this
% single line is nine facts, hour(9) through hour(17).
hour(9..17).

% The shorthands compose with ordinary rules: slot/2 has 45 ground
% instances, none of them typed by hand.
slot(D, H) :- weekday(D), hour(H).

% A half day means the afternoon is off. `_` is an ANONYMOUS variable:
% a placeholder for "some value, don't care which".
off(D, H) :- half_day(D, From), hour(H), H >= From.
free(D, H) :- slot(D, H), not busy(D, H), not off(D, H).

% --- Shorthand 3 (in reverse): #show by name AND arity ------------------
%
% busy/1 -- "the day has at least one booking" -- reuses the name busy,
% but it is a different predicate from busy/2: a predicate is
% identified by its name together with its number of arguments. The
% `not busy(D)` below therefore asks about the 1-argument predicate
% only, and `#show busy/1.` selects it alone; busy/2 stays hidden.
busy(D) :- busy(D, _).
quiet_day(D) :- weekday(D), not busy(D).

% --- Safety --------------------------------------------------------------
%
% Each variable in a rule must occur in some positive body literal that
% ranges over a known, finite set. Otherwise the grounder has no list
% of values to substitute, and the rule is rejected. Both of these are
% unsafe -- uncomment either one and ratso stops with an "unsafe
% variables in rule" error naming the variables at fault (clingo says
% "... 'H' is unsafe"):
%
% late(H) :- H > 15.                  % nothing says which H to try
% free(D, H) :- not busy(D, H).       % `not` never binds a variable;
%                                     % it only tests an already-known one
%
% The fix is always the same: add a positive literal that supplies the
% values. slot(D, H) does that job in the rule for free/2 above, and
% hour(H) does it here.
late(H) :- hour(H), H > 15.

#show busy/1.
#show quiet_day/1.
#show late/1.

% Try it:
%   ratso 0 examples/03_grounding.lp
%   ratso --text examples/03_grounding.lp     (print the ground program)
%
% The second command shows what the solver actually receives: every
% shorthand expanded, every variable replaced -- 45 slot/2 facts, the
% 33 free/2 atoms, and so on. Add `#show free/2.` to see the free slots
% in the answer set instead.
