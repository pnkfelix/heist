q(1). p :- #count{X : q(X)} >= 1. q(2) :- p.
r :- 2 <= #sum{ X : q(X) }.
