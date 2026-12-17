{ a; b; c; d }.
:- not a, not b.
:~ a. [1@2]
:~ b. [2@2]
:~ c. [1@1]
:~ a, c. [5@1]
#maximize { 1@0,X : d, X = d }.
