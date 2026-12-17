{ p(1..3) }.
ok :- not #count { X : p(X) } > 1.
:- not ok.
