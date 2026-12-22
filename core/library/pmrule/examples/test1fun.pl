:- module(_, _, [pmrule, fsyntax]).

% The sum of a list of numbers, with functional heads (a rule without a
% body needs `=> true`, as a fact would need `:- true`)
sumlist(Xs) := ~sumlist_(Xs, 0).

sumlist_([], S) := S => true.
sumlist_([X|Xs], S0) := ~sumlist_(Xs, S1) => S1 is S0 + X.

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
