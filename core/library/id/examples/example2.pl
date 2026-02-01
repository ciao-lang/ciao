:- module(_,_,[id,hiord]).

:- iterative(p/1,[
    init_cutoff=0,
    next_threshold_fun=(_(X,Y):- Y is X + 1),
    max_cost=2 % goals deeper than 2 will fail
]).

% Change the solutions' order to goal p(X). 
% :- iterative(p/1,[
%     init_cutoff=1,
%     next_threshold_fun=(_(X,Y):- Y is X + 3),
%     max_cost=2 % goals deeper than 2 will fail
% ]).

p(X) :- q(X).
p(a).

q(X) :- r(X).
q(b).

r(X) :- s(X).
r(c).

s(d).
