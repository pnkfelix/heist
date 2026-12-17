#const n = 6.
row(1..n). col(1..n).
1 { q(R,C) : col(C) } 1 :- row(R).
:- q(R1,C), q(R2,C), R1 < R2.
:- q(R1,C1), q(R2,C2), R1 < R2, R1-C1 = R2-C2.
:- q(R1,C1), q(R2,C2), R1 < R2, R1+C1 = R2+C2.
