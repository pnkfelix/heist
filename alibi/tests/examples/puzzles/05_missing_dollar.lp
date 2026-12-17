% The missing dollar
%
% Three guests pay $30 for a room, $10 each. The clerk realizes the
% room costs $25 and sends the bellhop up with $5. The bellhop, unable
% to split $5 three ways, keeps $2 and returns $1 to each guest. So
% each guest paid $9: that's $27. The bellhop has $2: that's $29.
% Where is the missing dollar?
%
% This file is the odd one out in this directory. The others are
% problems a solver can search; this one is a *sentence* that leads
% you to add two numbers that are not parts of the same whole. There
% is nothing to search. It is here for a different reason: to see
% what happens when the story is written as a program, where every
% number has to be a total OF something.
%
% Below, the story is a ledger -- three transfers -- and every figure
% in the riddle is derived from it and labelled with what it is.

% Uses: #sum (11), #const and -c (06); a constraint as a check
% (engineering/04_tests).

#const refund = 3.            % what the bellhop hands back; he keeps the rest of the 5

party(guests; hotel; bellhop).

% The flows of money, in order.
paid(guests, hotel, 30).      % $10 each for the room
paid(hotel, bellhop, 5).      % the clerk sends back the overcharge...
paid(bellhop, guests, refund).% ...and the bellhop passes some of it on

% Each party's position: what came in, less what went out.
received(P, N) :- party(P), N = #sum { A, From : paid(From, P, A) }.
spent(P, N)    :- party(P), N = #sum { A, To   : paid(P, To, A) }.
position(P, R - S) :- received(P, R), spent(P, S).

% The riddle's figures, each labelled with what it is a total of.
guests_out(G)       :- position(guests, N), G = -N.               % 27: what the guests paid, net
where_it_went(H, B) :- position(hotel, H), position(bellhop, B).  % 25 + 2 = 27: who has it
refunded(R)         :- paid(bellhop, guests, R).                  % 3: back in the guests' pockets

% A CHECK, in the style of a known-answer test: the original 30 is
% the hotel's, the bellhop's, and the refund, or the program is
% UNSATISFIABLE. (Conservation itself is not worth checking: every
% transfer debits one party and credits another, so the positions sum
% to zero by construction. A check that can't fail isn't a check.)
:- where_it_went(H, B), refunded(R), H + B + R != 30.

% The riddle's sum, and what it says is missing.
riddle_sum(G + B) :- guests_out(G), position(bellhop, B).         % 29: 27 plus a 2 already inside it
missing(30 - S)   :- riddle_sum(S).                               % 1

% The riddle's implicit claim -- that its sum ought to be the 30 --
% written as a constraint. Commented out because it is false:
% uncomment it and the program is UNSATISFIABLE, which is the solver
% refusing the riddle's arithmetic.
%
% :- riddle_sum(S), S != 30.

#show position/2.
#show guests_out/1.
#show where_it_went/2.
#show riddle_sum/1.
#show missing/1.

% Try it:
%   ratso 0 examples/puzzles/05_missing_dollar.lp
%
% One answer set: guests -27, hotel +25, bellhop +2. The $27 is what
% the guests are out, and it is *made of* the hotel's 25 and the
% bellhop's 2. The riddle adds the bellhop's 2 to a total that already
% contains it. The "missing" dollar never existed: 27 plus the 3
% refunded is the original 30.
%
% Something to think about. The riddle is hard to see through in
% English because "$27 plus $2" never says what the 27 and the 2 are
% totals of; the program can't leave that out, and riddle_sum/1's own
% definition displays the double count. But is that the solver
% helping, or only the discipline of writing the ledger? One
% experiment:
%
%   ratso 0 -c refund=4 examples/puzzles/05_missing_dollar.lp
%
% The bellhop keeps $1 instead of $2, everything still balances, and
% the "missing" amount is now $3. With refund=2 it is -1, a dollar too
% many. In general it is 2*refund - 5: a number that measures the
% double count, not any dollar anyone had. Only for a refund of 3 does
% the artifact happen to be exactly one dollar -- which is what makes
% the story so convincing.
