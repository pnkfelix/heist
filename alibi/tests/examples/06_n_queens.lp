% 06: N-Queens -- combinatorial search in two dimensions
%
% Corresponds to book §3.10 (Search in Two Dimensions).
%
% Place N queens on an N x N board so that no two attack each other.
% This is *the* standard demonstration of declarative search: the
% program below is close to a direct transcription of the English
% rules of the puzzle, with no board-scanning algorithm anywhere in
% sight. Compare it to how you would write this with nested loops and
% backtracking in an imperative language.

#const n = 8.
row(1..n). col(1..n).      % interval facts (03): n rows, n columns

% GENERATE: exactly one queen per row, in some column.
1 { queen(R, C) : col(C) } 1 :- row(R).

% TEST: no two queens share a column...
:- queen(R1, C), queen(R2, C), R1 != R2.
% ...or a diagonal (same "R - C" or same "R + C").
:- queen(R1, C1), queen(R2, C2), R1 != R2, R1 - C1 == R2 - C2.
:- queen(R1, C1), queen(R2, C2), R1 != R2, R1 + C1 == R2 + C2.

#show queen/2.

% Try it:
%   ratso 1 examples/06_n_queens.lp        (one solution)
%   ratso -c n=4 0 examples/06_n_queens.lp  (all solutions for a 4x4 board)
%
% Rows never need a "no two in the same row" constraint: the choice
% rule's "1 { } 1" already forces exactly one queen per row, so that
% requirement is generated, not tested. Try relaxing it to `{ } 1` and
% see how many more (partial) placements show up.
