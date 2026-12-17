d(1..4).
cnt(N) :- N = #count { X : d(X) }.
mx(M) :- M = #max { X : d(X) }.
sm(S) :- S = #sum { X : d(X) }.
