% 07: A pure-deduction puzzle
%
% Corresponds to book §3.2 (Who Owns the Jackal?).
%
% A third flavor of search, after the graph problem in 05 and the
% spatial one in 06: the "logic grid" puzzle. Nothing is optimized or
% packed; the clues are just facts about a hidden arrangement, and the
% job is to find the one arrangement consistent with all of them. The
% encoding is generate-and-test at its purest: a couple of choice rules
% say what an arrangement IS (every house has one color, every color
% has one house, ...), and then each clue becomes one constraint -- a
% near word-for-word translation of the English.

house(1..4).
value(color, red;  color, blue;   color, green; color, white).
value(pet,   cat;  pet,   dog;    pet,   fish;  pet,   bird).
value(drink, tea;  drink, coffee; drink, milk;  drink, juice).
kind(K) :- value(K, _).

% GENERATE: every value sits at exactly one house, and every house has
% exactly one value of each kind.
1 { at(V, H) : house(H) } 1 :- value(_, V).
1 { at(V, H) : value(K, V) } 1 :- house(H), kind(K).

% TEST: the clues.
% 1. The red house is at one end of the street.
:- at(red, H), H != 1, H != 4.
% 2. The dog lives next door to the green house.
:- at(dog, H1), at(green, H2), |H1 - H2| != 1.
% 3. Coffee is drunk in the blue house.
:- at(coffee, H), not at(blue, H).
% 4. The cat's owner drinks milk.
:- at(cat, H), not at(milk, H).
% 5. The white house is immediately to the right of the green one.
%    (For H = 1 there is no house 0, so at(green, 0) can never hold and
%    the constraint rules white out of house 1 -- as it should.)
:- at(white, H), not at(green, H - 1).
% 6. The fish lives in house 3.
:- not at(fish, 3).
% 7. Tea is drunk in house 1.
:- not at(tea, 1).
% 8. The bird lives in the red house.
:- at(bird, H), not at(red, H).

#show at/2.

% Try it:
%   ratso 0 examples/07_logic_puzzle.lp
%
% Exactly one answer set: the puzzle has a unique solution. Delete
% clue 8 and run again: three arrangements survive. That is how a
% puzzle setter checks a clue list -- too few solutions (none) means
% the clues contradict each other, too many means a clue is missing.
