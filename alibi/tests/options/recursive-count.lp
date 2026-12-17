{c}. a :- 1 { b; d }. b :- a. d :- b, c.
e :- #count { X : f(X) } >= 2. f(1) :- e. f(2) :- e. {f(3)}.
