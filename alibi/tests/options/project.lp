{ a(1..2) }. { b(1..2) }. { c }.
d :- a(1), c.
#project a/1.
#project c/0.
#show a/1. #show c/0. #show d/0.
