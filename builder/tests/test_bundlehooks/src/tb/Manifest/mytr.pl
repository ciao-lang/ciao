% A trait defined outside the builder, for :- impl(mytr) (optional
% members, as the steps of a grade)
:- module(mytr, [], [objtraits]).
:- trait(mytr, [hello/1]).
:- allow_undefined(mytr).
