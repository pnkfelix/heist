a. b :- 0 #count{ 1 : a } 2. c :- 1 #count{ 1 : a }. d :- 2 #sum{ 2 : a } 2.
{e}. 1 #count{ 1 : e } 1.
w(1..3). { s(X) : w(X) }. ok :- 1 #sum{ X : s(X), w(X) } 3. :- not ok.
