% Input for team.lp: the autumn roster -- the other way to combine files.
%
% Instead of naming both files on the command line, an input file can
% pull the encoding in itself with #include. The path is resolved
% relative to the directory of the file containing the directive, so
% this works from anywhere:
%
%   ratso 0 examples/engineering/01_split/autumn.lp
%
% Which to prefer? The command line keeps the encoding ignorant of its
% inputs, so a new roster is just a new file. #include makes an input
% self-describing -- one file, one command, no way to run it against
% the wrong encoding. Projects use both: #include for a fixed
% dependency, the command line for the thing that varies.
%
% Four answer sets: eli plus one of ada/ben plus one of cy/dee.

#include "team.lp".

#const size = 3.
#const captain = eli.

candidate(ada; ben; cy; dee; eli).
clashes(ada, ben).
clashes(cy, dee).
