:- module(_, _, [pmrule]).

% The sum of a list of numbers, with an accumulator
sumlist(Xs, S) =>
    sumlist_(Xs, 0, S).

sumlist_([], S0, S) => S = S0.
sumlist_([X|Xs], S0, S) =>
    S1 is S0 + X,
    sumlist_(Xs, S1, S).

% The members of a list (with a ?=> rule, a call to which no rule
% applies fails, as with ordinary clauses):
%
%   ?- pmember(X,[1,2,3]).
%
%   X = 1 ? ;
%
%   X = 2 ? ;
%
%   X = 3 ? ;
%
%   no
%   ?- pmember(X,aaa).
%
%   no

pmember(X,[Y|_]) ?=> X=Y.
pmember(X,[_|L]) => pmember(X,L).
