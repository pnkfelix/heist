% 10: Disjunction in rule heads
%
% Corresponds to book §4.4-4.5 (disjunctive rules and their stable
% models), §5.4 (Excluded Middle and Double Negation) and §5.7.
%
% A rule head may list several atoms, separated by `;`: "if the body
% holds, at least one of these is true". Because answer sets are
% MINIMAL, "at least one" behaves like "exactly one" unless some other
% rule forces more -- so a disjunction is a third way to generate
% alternatives, alongside `not` (08) and choice rules (04), with a
% character of its own: it can never leave all of its atoms false, and
% it never caps how many are true.

ticket(1..3).
flagged(2).                % ticket 2 was flagged by the customer

% Every ticket gets one of three outcomes.
approve(T); reject(T); escalate(T) :- ticket(T).

% Only a flagged ticket may be escalated.
:- escalate(T), not flagged(T).

% Ticket 3 was pre-approved. That satisfies its disjunction outright,
% so minimality keeps reject(3) and escalate(3) out: no answer set
% carries two outcomes for one ticket, though nothing forbids it.
approve(3).

#show approve/1.
#show reject/1.
#show escalate/1.

% --- The comma spelling --------------------------------------------------
%
% Head atoms may also be separated by a comma, and the book's listings
% often are. `p, q.` is exactly `p; q.` -- one disjunctive rule, NOT
% two facts. Worth knowing precisely because it looks like two facts:
%
%   shipped(1), shipped(2).      % at least one of them shipped
%
% (The comma is only allowed after an atom without a condition; a
% condition like `p : q, r` swallows the commas that follow it.)

% --- The law of excluded middle -----------------------------------------
%
% A head may contain a negated atom. `not` in the head shifts to the
% body under one more negation, so
%
%   audit(1); not audit(1).
%
% is `audit(1) :- not not audit(1).` -- "audit(1) if it is not ruled
% out" -- and that is precisely the choice rule `{ audit(1) }.` Two
% answer sets, with and without the audit. Uncomment it here and the
% six answer sets below become twelve. The book takes this as the
% definition of choice: a choice rule is excluded middle in disguise.
%
% audit(1); not audit(1).

% Try it:
%   ratso 0 examples/10_disjunction.lp
%
% Six answer sets: two outcomes for ticket 1 times three for ticket 2,
% with ticket 3 fixed. Note what ratso supports: disjunction whose head
% atoms don't depend on one another through positive recursion
% ("head-cycle-free"), which covers every generate-alternatives use
% like this one. A rule such as `a; b.` alongside `a :- b. b :- a.`
% is rejected; clingo handles that case too.
