% Knights and knaves
%
% Raymond Smullyan's island: every inhabitant is a knight, who always
% tells the truth, or a knave, who always lies. You meet three of
% them.
%
%   ash says: "bo and I are both knaves."
%   bo  says: "cy is a knight."
%   cy  says: "ash and bo are different kinds."
%
% What is each of them?
%
% The encoding has three parts. A disjunction makes each islander one
% kind or the other. Each statement gets a rule saying when it would
% be TRUE, phrased in terms of who is what. And two constraints tie
% speakers to statements: a knight's must be true, a knave's must be
% false. No case analysis is written anywhere; the solver does it.

% Uses: disjunction (10), constraints (04).

islander(ash; bo; cy).

% GENERATE: everyone is a knight or a knave (minimality makes it
% exactly one; see 10).
knight(X); knave(X) :- islander(X).

% Who said what.
said(ash, s1).
said(bo,  s2).
said(cy,  s3).

% When each statement would be true.
truthful(s1) :- knave(ash), knave(bo).           % "bo and I are both knaves"
truthful(s2) :- knight(cy).                      % "cy is a knight"
truthful(s3) :- knight(ash), knave(bo).          % "ash and bo are different kinds"
truthful(s3) :- knave(ash), knight(bo).

% TEST: knights speak truly, knaves falsely.
:- knight(X), said(X, S), not truthful(S).
:- knave(X),  said(X, S), truthful(S).

#show knight/1.
#show knave/1.

% Try it:
%   ratso 0 examples/puzzles/02_knights_and_knaves.lp
%
% One answer set: ash is a knave, bo and cy are knights. The classic
% first step of the human solution -- "nobody can say 'I am a knave',
% so ash's statement must be false" -- is here just the observation
% that no answer set contains knight(ash): the two constraints leave
% none. Exercise: add a fourth islander who says "I am a knave" and
% the whole program becomes UNSATISFIABLE.
