% 11: Aggregates -- counting, summing, min, and max
%
% Corresponds to book §6.1-6.3 (Counting, Summation, Maximum and
% Minimum).
%
% An aggregate like #count{...} or #sum{...} reasons about a whole SET
% of instances at once, rather than one atom at a time. The braces
% contain a comma-separated TUPLE followed by a colon and a condition,
% much like the choice-rule syntax from example 04 -- and just like a
% choice, distinct tuples that satisfy the condition contribute once
% each, however they were derived.

item(hammer, 12, 3).   % item(Name, Price, Weight)
item(nails,   4, 1).
item(tape,    4, 1).   % same price and weight as nails -- see below
item(saw,    25, 2).
item(level,  18, 1).
item(drill,  60, 4).

stock(hammer, 7). stock(nails, 200). stock(tape, 15).
stock(saw, 2).    stock(level, 0).   stock(drill, 1).

order(hammer). order(nails). order(saw). order(tape).

% #count: how many items are on order?
n_items(N) :- N = #count { I : order(I) }.

% #sum: total price and total weight of the order (a "weighted"
% aggregate reads the first tuple element as the weight).
total_price(P)  :- P = #sum { Price, I : order(I), item(I, Price, _) }.
total_weight(W) :- W = #sum { Weight, I : order(I), item(I, _, Weight) }.

% #max / #min over prices in the whole catalog (not just the order).
priciest(P)  :- P = #max { Price, I : item(I, Price, _) }.
cheapest(P)  :- P = #min { Price, I : item(I, Price, _) }.

% Aggregates can also appear as a plain test in a rule body or a
% constraint -- no assignment variable needed.
heavy_order :- #sum { Weight, I : order(I), item(I, _, Weight) } > 5.
:- #count { I : order(I) } > 4.   % this shop only ships small orders

% --- Why the tuple has an I in it --------------------------------------
%
% An aggregate ranges over a SET of tuples, and a set has no duplicates.
% nails and tape both cost 4, so with `Price` alone as the tuple the two
% collapse into one element and a 4 goes missing:
price_as_set(P) :- P = #sum { Price : order(I), item(I, Price, _) }.
%
% total_price says 45; price_as_set says 41. Adding the item name to
% the tuple -- `Price, I` -- keeps the two 4s distinct. Always include
% enough of the condition's variables to tell contributions apart.

% --- Aggregates over nothing ---------------------------------------------
%
% No ordered item is out of stock, so backorder/1 is defined but empty.
backorder(I) :- order(I), stock(I, 0).
n_backordered(N) :- N = #count { I : backorder(I) }.
priciest_backorder(P) :- P = #max { Price, I : backorder(I), item(I, Price, _) }.
cheapest_backorder(P) :- P = #min { Price, I : backorder(I), item(I, Price, _) }.
%
% #count and #sum of nothing are 0. #max of nothing is #inf and #min of
% nothing is #sup -- the special terms that sit below and above every
% other term -- so that adding an element can only raise a #max or
% lower a #min. In particular, a test like `#max { ... } > 0` is simply
% false over an empty set, never an error.

#show n_items/1.
#show total_price/1.
#show price_as_set/1.
#show total_weight/1.
#show priciest/1.
#show cheapest/1.
#show heavy_order/0.
#show n_backordered/1.
#show priciest_backorder/1.
#show cheapest_backorder/1.

% Try it:
%   ratso 0 examples/11_aggregates.lp
