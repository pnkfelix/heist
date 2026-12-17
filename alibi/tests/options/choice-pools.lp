% A pool in a choice's element (or a head aggregate's) is several elements of the one choice, and the
% bounds are of all of them: not several choices, each with the bounds (which alibi made of it until
% 2026-11-29, and so gave `1 { a(1;2) ; b } 1` the answer a(1) a(2)).
p(1..2). b(1). b(2).
1 { a(1;2) ; c } 1.
{ d(X;X+10) : p(X) } 1.
1 { e(1;2) : b(1;2) ; f } 2.
2 #count { X : g(X;X+1) : p(X) } 2.
{ h(1;2) } 1 :- b(1;2).
i(1;2) :- c.
#show a/1. #show c/0. #show d/1. #show e/1. #show f/0. #show g/1. #show h/1. #show i/1.
