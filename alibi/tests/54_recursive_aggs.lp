player(1..4).
{ dead(P) : player(P) }.
alive(P) :- player(P), not dead(P).
n_alive(N) :- N = #count{ P : alive(P) }.
ability(P) :- alive(P), n_alive(N), N >= 3.
kill_ok :- #count{ P : ability(P) } >= 2.
extra_dead :- kill_ok, dead(1).
:- n_alive(0).
few :- #count{ P : alive(P) } <= 1.
:- few, dead(4).
