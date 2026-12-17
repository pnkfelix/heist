% 02: Arithmetic and comparison
%
% Corresponds to book §2.3 (Arithmetic).
%
% Terms can be built with +, -, *, /, \ (integer remainder), ** (power),
% and the interval notation lo..hi, which stands for every integer from
% lo to hi. Comparisons (<, <=, >, >=, =, !=) can be CHAINED: a <= b < c
% is the conjunction of a <= b and b < c, exactly as in ordinary math
% notation.

score(ada, 91).
score(bly, 68).
score(cid, 74).
score(deb, 55).
score(evo, 83).

% Classify each score using chained comparisons. Because these rule
% "bodies" partition the range 0..100, exactly one grade rule fires per
% student.
grade(S, "A") :- score(S, N), 90 <= N <= 100.
grade(S, "B") :- score(S, N), 80 <= N < 90.
grade(S, "C") :- score(S, N), 70 <= N < 80.
grade(S, "D") :- score(S, N), 60 <= N < 70.
grade(S, "F") :- score(S, N), 0  <= N < 60.

% Arithmetic in the head: compute a curved score directly as a term.
curved(S, N + 5) :- score(S, N), N < 90.
curved(S, N)      :- score(S, N), N >= 90.

% Interval notation generates a fact for every value in a range.
century(Y) :- Y = 1900..1999.

#show grade/2.
#show curved/2.

% Try it:
%   ratso 0 examples/02_arithmetic_and_comparison.lp
%
% Exercise: what would `not 90 <= N <= 100` mean in a rule body? (It is
% the negation of the *whole* chain -- true exactly when N is outside
% [90, 100].)
