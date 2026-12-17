#const player_count = 8.
base_townsfolk(3) :- 5 <= player_count <= 6.
base_townsfolk(5) :- 7 <= player_count <= 9.
base_townsfolk(7) :- 10 <= player_count <= 12.
n(1..5).
mid(X) :- n(X), 2 <= X <= 4.
out(X) :- n(X), not 2 <= X <= 4.
tri(X) :- n(X), 1 < X < 5, not 3 = X = 3.
long(X) :- n(X), 1 <= X <= X <= 5.
